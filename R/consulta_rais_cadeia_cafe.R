###############################################################################
# consulta_rais_cadeia_cafe.R
#
# Consulta RAIS: cadeia produtiva do café no Brasil, da etapa de cultivo à
# intermediação de mão de obra (2002 em diante). Compila a consulta vinculada
# ao post "Setor de café no Brasil (2002-2025): quadros de referência RAIS e
# PNAD Contínua" (Fora da Curva, 30/11/2026):
#   https://foradacurva.distintive.com.br/blog/2026-11-30-emprego-setor-cafeeiro/
#
# O recorte do Quadro 1a do post define a cadeia em duas eras de CNAE, sempre
# lidas do banco PostgreSQL via R/consulta_rais.R (nunca hardcoded na saída):
#
#   CNAE 2.0 (2006 em diante), por subclasse (7 dígitos):
#     Cultivo / colheita:           0134200  Cultivo de café
#     Beneficiamento:               1081301  Beneficiamento de café
#                                    1081302  Torrefação e moagem de café
#     Produtos à base de café:      1082100  Fabricação de produtos à base
#     Apoio à agricultura:          0161003  Preparação de terreno/cultivo
#                                    0163600  Atividades de pós-colheita
#     Comércio atacadista:          4621400  Café em grão
#                                    4637101  Café torrado, moído e solúvel
#     Intermediação de mão de obra: 7820500  Locação de mão de obra temporária
#                                    7810800  Seleção e agenciamento
#
#   CNAE 1.0 (2002, 2004, 2005), por classe (5 dígitos, com dígito
#   verificador): 01325, 15717, 15725, 15890, 01619, 51217, 51390, 74500.
#   As classes 1.0 são mais agregadas que as subclasses 2.0 (ex.: 74500 cobre
#   o que hoje se divide entre 7820500 e 7810800; 15890 é muito ampla), então
#   as etapas de 2002-2005 são aproximações, não estritamente comparáveis às
#   de 2006 em diante. Em 2004/2005 as colunas cnae_2_0_* existem no banco
#   mas valem 0 (placeholder): a era CNAE 1.0 vale até 2005.
#
# Saídas (data/saidas/, UTF-8, sem row.names):
#   rais_cadeia_cafe.csv        detalhe ano x etapa x CNAE (contagem de
#                               vínculos, ativos em 31/12, tempo empregado e
#                               remunerações nominais do ano e de dezembro)
#   rais_cadeia_cafe_etapa.csv  resumo ano x etapa (somas e médias ponderadas
#                               exatas: soma/contagem dos vínculos com valor)
#   rais_cadeia_cafe_cbo.csv    top 20 ocupações (CBO 2002) da cadeia no
#                               último ano disponível, vínculos ativos
#
# Rodar (da raiz do repo; ~20-30 min, um seq scan por ano e consulta):
#   Rscript R/consulta_rais_cadeia_cafe.R
#
# Observações:
# - Credenciais do banco: variáveis dbrais/mte_rais/pwdrais/hostraispsql/
#   portarais (contrato do raisqlr). Se não estiverem no ambiente, o script
#   lê /home/borges/pRojetos/pndr_dashboard/.Renviron; não copiar segredos.
# - O banco não tem a RAIS 2003 (tabela ausente): o ano entra como lacuna e
#   um aviso é emitido. A RAIS 2025 já está carregada no banco, embora o
#   post a trate como "ainda não divulgada"; resultados de 2025 são
#   preliminares.
# - O filtro automático cnae= da rais_consulta() não casa subclasses com
#   zero à esquerda (o lpad é fixo em 4 dígitos); por isso o recorte usa
#   criterio = "<coluna> IN (códigos inteiros, como gravados no banco)",
#   que casa exato e permite agrupar pela mesma coluna.
# - Medidas com CASE WHEN não passam na validação de medidas do
#   consulta_rais.R; daí as duas consultas por ano (todos os vínculos e
#   somente os ativos), depois mescladas por ano x CNAE.
# - Em 2011 a coluna tempo_emprego veio como text com vírgula decimal
#   (única exceção no banco): AVG/CAST falham no SQL e replace() não passa
#   na validação de medidas. Para esse ano, as medidas de tempo rodam via
#   SQL direto -- CAST(NULLIF(replace(tempo_emprego, ',', '.'), '') AS
#   numeric) -- e são mescladas no detalhe; as demais medidas seguem pela
#   API normalmente.
# - "Vínculos" conta todos os vínculos do ano; "ativos" restringe a
#   vinculo_ativo_31_12 = 1 (a partir de 2024 exige também
#   ind_vinculo_abandonado = 0). Remunerações nominais: média do ano
#   (vl_remun_media_nom) sobre todos os vínculos; média de dezembro
#   (vl_remun_dezembro_nom) sobre os ativos.
###############################################################################

## ---- 1. preparação ----------------------------------------------------------

# Credenciais: usa o ambiente; se faltarem, cai para o .Renviron do
# pndr_dashboard (mesmas variáveis do contrato raisqlr/AEDi).
if (!nzchar(Sys.getenv("pwdrais")) || !nzchar(Sys.getenv("dbrais"))) {
  renv_fallback <- "/home/borges/pRojetos/pndr_dashboard/.Renviron"
  if (file.exists(renv_fallback)) {
    readRenviron(renv_fallback)
  } else {
    stop("Credenciais da RAIS ausentes: defina dbrais/mte_rais/pwdrais/",
         "hostraispsql/portarais ou providencie o .Renviron de fallback.",
         call. = FALSE)
  }
}

source("R/consulta_rais.R")

dir.create("data/saidas", recursive = TRUE, showWarnings = FALSE)

# Códigos da cadeia (Quadro 1a do post), como gravados no banco (integer, sem
# os zeros à esquerda que o PostgreSQL perdeu; a tradução repõe os zeros).
cadeia_2_0 <- data.frame(
  codigo = c(134200L, 1081301L, 1081302L, 1082100L, 161003L, 163600L,
             4621400L, 4637101L, 7820500L, 7810800L),
  etapa = c("Cultivo / colheita", "Beneficiamento", "Beneficiamento",
            "Produtos à base de café", "Apoio à agricultura",
            "Apoio à agricultura", "Comércio atacadista",
            "Comércio atacadista", "Intermediação de mão de obra",
            "Intermediação de mão de obra"),
  stringsAsFactors = FALSE)

cadeia_95 <- data.frame(
  codigo = c(1325L, 15717L, 15725L, 15890L, 1619L, 51217L, 51390L, 74500L),
  etapa = c("Cultivo / colheita", "Beneficiamento", "Beneficiamento",
            "Produtos à base de café", "Apoio à agricultura",
            "Comércio atacadista", "Comércio atacadista",
            "Intermediação de mão de obra"),
  stringsAsFactors = FALSE)

ETAPAS <- c("Cultivo / colheita", "Beneficiamento", "Produtos à base de café",
            "Apoio à agricultura", "Comércio atacadista",
            "Intermediação de mão de obra")

## ---- 2. detalhe por ano x CNAE ----------------------------------------------

con <- rais_conectar()
anos <- sort(rais_anos(tabela = "vinculo", con = con))
anos <- anos[anos >= 2002]

lacunas <- setdiff(2002:max(anos), anos)
if (length(lacunas))
  warning("Anos sem RAIS no banco (ficam como lacuna): ",
          paste(lacunas, collapse = ", "), call. = FALSE)

# Medidas dos vínculos do ano (todos): contagem, tempo empregado e
# remuneração média do ano, com soma/contagem para médias ponderadas exatas.
med_todos <- c(
  qtd_vinculos = "COUNT(*)",
  tempo_emprego_medio = "ROUND(CAST(AVG(tempo_emprego) AS numeric), 1)",
  tempo_emprego_soma = "SUM(tempo_emprego)",
  qtd_tempo_emprego = "COUNT(tempo_emprego)",
  remun_media_ano_nom = "ROUND(CAST(AVG(vl_remun_media_nom) AS numeric), 2)",
  remun_soma_ano_nom = "SUM(vl_remun_media_nom)",
  qtd_remun_ano = "COUNT(vl_remun_media_nom)")

# Variante sem as medidas de tempo, para o ano em que tempo_emprego é text
# (2011): nesses casos o tempo é calculado via SQL direto no loop.
med_todos_sem_tempo <- med_todos[!grepl("tempo", names(med_todos))]

# Medidas dos vínculos ativos em 31/12: contagem e remuneração de dezembro.
med_ativos <- c(
  qtd_vinculos_ativos = "COUNT(*)",
  remun_media_dezembro_nom = "ROUND(CAST(AVG(vl_remun_dezembro_nom) AS numeric), 2)",
  remun_soma_dezembro_nom = "SUM(vl_remun_dezembro_nom)",
  qtd_remun_dezembro = "COUNT(vl_remun_dezembro_nom)")

COLS_SAIDA <- c("ano", "era", "etapa", "cnae", "cnae_nome", "qtd_vinculos",
                "qtd_vinculos_ativos", "tempo_emprego_medio",
                "tempo_emprego_soma", "qtd_tempo_emprego",
                "remun_media_ano_nom", "remun_soma_ano_nom", "qtd_remun_ano",
                "remun_media_dezembro_nom", "remun_soma_dezembro_nom",
                "qtd_remun_dezembro")

detalhes <- vector("list", length(anos))
names(detalhes) <- as.character(anos)

for (ano in anos) {
  cat(sprintf("Ano %s: consultando ... ", ano))
  if (ano >= 2006) {
    cadeia <- cadeia_2_0
    col <- "cnae_2_0_subclasse"
    largura <- 7L
    dominio <- "cnae_2_0_subclasse"
    era <- "CNAE 2.0"
  } else {
    cadeia <- cadeia_95
    col <- "cnae_95_classe"
    largura <- 5L
    dominio <- "cnae_95_classe"
    era <- "CNAE 1.0"
  }
  criterio <- sprintf("%s IN (%s)", col, paste(cadeia$codigo, collapse = ", "))

  # Exceção 2011 (ver header): tempo_emprego é text com vírgula decimal.
  # As medidas de tempo não passam pela API nesse ano (replace() não passa
  # na validação de medidas); rodam via SQL direto logo abaixo.
  cols_ano <- rais_colunas(ano, "vinculo", con = con)
  tempo_texto <- identical(
    cols_ano$data_type[cols_ano$column_name == "tempo_emprego"], "text")
  med_ano <- if (tempo_texto) med_todos_sem_tempo else med_todos

  d_todos <- rais_consulta(ano, criterio = criterio, ativos = FALSE,
                           agrupar_por = col, con = con, medidas = med_ano)
  d_ativos <- rais_consulta(ano, criterio = criterio, ativos = TRUE,
                            agrupar_por = col, con = con, medidas = med_ativos)

  if (!nrow(d_todos)) {
    warning(sprintf("Nenhum vínculo na cadeia do café em %s; ano pulado.", ano))
    cat("vazio\n")
    next
  }

  if (tempo_texto) {
    warning(sprintf(paste0("%s: tempo_emprego é text com vírgula decimal; ",
                           "medidas de tempo calculadas via SQL direto ",
                           "com replace(',', '.')."), ano),
            call. = FALSE)
    expr_tempo <- "CAST(NULLIF(replace(tempo_emprego, ',', '.'), '') AS numeric)"
    sql_tempo <- sprintf(
      paste0("SELECT %s AS ano, %s, ",
             "ROUND(CAST(AVG(%s) AS numeric), 1) AS tempo_emprego_medio, ",
             "SUM(%s) AS tempo_emprego_soma, ",
             "COUNT(%s) AS qtd_tempo_emprego ",
             "FROM rais_vinculo_%s WHERE %s GROUP BY %s"),
      as.integer(ano), col, expr_tempo, expr_tempo, expr_tempo, ano,
      criterio, col)
    d_tempo <- DBI::dbGetQuery(con, sql_tempo)
    d_todos <- merge(d_todos, d_tempo, by = c("ano", col),
                     all.x = TRUE, sort = FALSE)
  }

  d <- merge(d_todos, d_ativos, by = c("ano", col), all.x = TRUE, sort = FALSE)

  # CNAE sem vínculo ativo no ano: contagens e somas de dezembro viram 0 (a
  # média de dezembro permanece NA, sem informação).
  for (v in c("qtd_vinculos_ativos", "qtd_remun_dezembro",
              "remun_soma_dezembro_nom")) {
    d[[v]][is.na(d[[v]])] <- 0
  }

  # Falha alta: todo CNAE retornado precisa estar na tabela da cadeia.
  m <- match(d[[col]], cadeia$codigo)
  if (any(is.na(m))) {
    fora <- sort(unique(d[[col]][is.na(m)]))
    stop(sprintf("CNAE fora da cadeia em %s: %s", ano,
                 paste(fora, collapse = ", ")), call. = FALSE)
  }
  d$etapa <- cadeia$etapa[m]

  # Repõe zeros à esquerda e traduz pelo dicionário da RAIS.
  d$cnae <- sprintf(paste0("%0", largura, "d"), as.integer(d[[col]]))
  d$cnae_nome <- rais_traduzir(d$cnae, dominio)
  if (any(is.na(d$cnae_nome)))
    warning(sprintf("%s: CNAE sem tradução no dicionário: %s", ano,
                    paste(d$cnae[is.na(d$cnae_nome)], collapse = ", ")),
             call. = FALSE)
  d$era <- era

  # Medida descartada pela validação (coluna ausente no ano) vira NA_real_,
  # com aviso: coluna de saída sempre presente.
  faltam <- setdiff(c(names(med_ano), names(med_ativos)), names(d))
  if (length(faltam))
    warning(sprintf("%s: medida(s) descartada(s) por coluna ausente: %s",
                    ano, paste(faltam, collapse = ", ")), call. = FALSE)
  for (v in faltam) d[[v]] <- NA_real_

  d <- d[, COLS_SAIDA]
  d$ano <- as.integer(d$ano)
  for (v in c("qtd_vinculos", "qtd_vinculos_ativos", "qtd_tempo_emprego",
              "qtd_remun_ano", "qtd_remun_dezembro")) {
    d[[v]] <- as.integer(d[[v]])
  }
  d$etapa <- factor(d$etapa, levels = ETAPAS)
  detalhes[[as.character(ano)]] <- d
  cat(sprintf("OK (%s CNAE, %s vínculos)\n", nrow(d),
              format(sum(d$qtd_vinculos), big.mark = ".",
                     decimal.mark = ",", scientific = FALSE)))
}

detalhes <- detalhes[!vapply(detalhes, is.null, logical(1))]
d <- do.call(rbind, detalhes)
rownames(d) <- NULL
if (!nrow(d)) stop("Nenhum dado retornado para a cadeia do café.", call. = FALSE)
d <- d[order(d$ano, d$etapa, d$cnae), ]

## ---- 3. resumo por ano x etapa ----------------------------------------------

# Médias ponderadas exatas a partir das somas e contagens por CNAE (só os
# vínculos com valor informado entram no denominador); guardas para
# denominador 0 devolvem NA.
ponderada <- function(soma, qtd) {
  q <- sum(qtd, na.rm = TRUE)
  if (q > 0) sum(soma, na.rm = TRUE) / q else NA_real_
}

resumo <- do.call(rbind, lapply(
  split(d, paste(d$ano, d$etapa, sep = "_")), function(g) {
    data.frame(
      ano = g$ano[[1]],
      era = g$era[[1]],
      etapa = as.character(g$etapa[[1]]),
      n_cnae = nrow(g),
      qtd_vinculos = sum(g$qtd_vinculos),
      qtd_vinculos_ativos = sum(g$qtd_vinculos_ativos),
      tempo_emprego_medio = round(ponderada(g$tempo_emprego_soma,
                                            g$qtd_tempo_emprego), 1),
      remun_media_ano_nom = round(ponderada(g$remun_soma_ano_nom,
                                            g$qtd_remun_ano), 2),
      remun_soma_ano_nom = sum(g$remun_soma_ano_nom, na.rm = TRUE),
      remun_media_dezembro_nom = round(ponderada(g$remun_soma_dezembro_nom,
                                                 g$qtd_remun_dezembro), 2),
      remun_soma_dezembro_nom = sum(g$remun_soma_dezembro_nom, na.rm = TRUE),
      stringsAsFactors = FALSE)
  }))
resumo$ano <- as.integer(resumo$ano)
resumo$etapa <- factor(resumo$etapa, levels = ETAPAS)
resumo <- resumo[order(resumo$ano, resumo$etapa), ]
rownames(resumo) <- NULL

## ---- 4. top 20 CBO no último ano (Quadro 2 do post) -------------------------

ano_cbo <- max(anos)
cadeia_cbo <- if (ano_cbo >= 2006) cadeia_2_0 else cadeia_95
col_cbo <- if (ano_cbo >= 2006) "cnae_2_0_subclasse" else "cnae_95_classe"
criterio_cbo <- sprintf("%s IN (%s)", col_cbo,
                        paste(cadeia_cbo$codigo, collapse = ", "))
cat(sprintf("\nAno %s: top 20 CBO na cadeia (vínculos ativos) ... ", ano_cbo))

# "agrupar_por = \"cbo\"" deixa o consulta_rais.R resolver a coluna de CBO
# da era (em 2025, cbo_ocupacao_2002); a coluna real vem no retorno.
q <- rais_consulta(ano_cbo, criterio = criterio_cbo, ativos = TRUE,
                   agrupar_por = "cbo", con = con,
                   medidas = c(qtd_vinculos = "COUNT(*)"), limite = 20)
if (!nrow(q))
  stop(sprintf("Nenhum CBO retornado para %s.", ano_cbo), call. = FALSE)
cbo_col <- setdiff(names(q), c("ano", "qtd_vinculos"))

cbo_codigo <- sprintf("%06d", as.integer(q[[cbo_col]]))
cbo <- data.frame(
  ano = as.integer(ano_cbo),
  cbo = cbo_codigo,
  cbo_nome = rais_traduzir(cbo_codigo, "cbo_2002"),
  qtd_vinculos = as.integer(q$qtd_vinculos),
  stringsAsFactors = FALSE)
if (any(is.na(cbo$cbo_nome)))
  warning(sprintf("%s: CBO sem tradução no dicionário: %s", ano_cbo,
                  paste(cbo$cbo[is.na(cbo$cbo_nome)], collapse = ", ")),
           call. = FALSE)
cat("OK\n")

## ---- 5. gravação e relatório ------------------------------------------------

arq_detalhe <- "data/saidas/rais_cadeia_cafe.csv"
arq_resumo <- "data/saidas/rais_cadeia_cafe_etapa.csv"
arq_cbo <- "data/saidas/rais_cadeia_cafe_cbo.csv"

utils::write.csv(d, arq_detalhe, row.names = FALSE, fileEncoding = "UTF-8")
utils::write.csv(resumo, arq_resumo, row.names = FALSE, fileEncoding = "UTF-8")
utils::write.csv(cbo, arq_cbo, row.names = FALSE, fileEncoding = "UTF-8")

DBI::dbDisconnect(con)

cat(sprintf("\n== Cadeia do café na RAIS, %s a %s ==\n", min(d$ano), max(d$ano)))
cat(sprintf("Detalhe : %s (%s linhas)\n", arq_detalhe, nrow(d)))
cat(sprintf("Resumo  : %s (%s linhas)\n", arq_resumo, nrow(resumo)))
cat(sprintf("CBO     : %s (%s linhas, ano %s)\n\n", arq_cbo, nrow(cbo), ano_cbo))
cat(sprintf("Último ano (%s), por etapa (vínculos | ativos | remun. média ano):\n",
            max(d$ano)))
ult <- resumo[resumo$ano == max(d$ano), ]
print(ult[, c("etapa", "qtd_vinculos", "qtd_vinculos_ativos",
              "remun_media_ano_nom")], row.names = FALSE)
