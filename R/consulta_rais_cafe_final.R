###############################################################################
# consulta_rais_cafe_final.R
#
# Consulta RAIS: cadeia produtiva do café no recorte ESPECÍFICO (só as 8
# subclasses café-específicas), sem intermediação de mão de obra e sem os 9
# códigos genéricos compartilhados com outros produtos, com os sazonais da
# colheita separados e o perfil dos vínculos por UF, gênero, raça/cor e
# escolaridade na SÉRIE COMPLETA (2002-2025; raça/cor e escolaridade de 2006
# em diante, quando as colunas existem). Última versão do
# consulta_rais_cafe_perfil.R, com três ajustes:
#
# 1) Recorte final: SÓ as 8 subclasses do post, exclusivas do café na CNAE
#    2.0 (134200, 161003, 163600, 1081301, 1081302, 1082100, 4621400,
#    4637101). Os 9 códigos vindos de data/cafe_cnaes.csv são
#    DESCONSIDERADOS por serem genéricos, compartilhados com outros itens
#    que não café: 0142300 (criação combinada), 2093200 (aditivos de uso
#    industrial), 2829199 (máquinas p/ indústrias em geral), 2862300
#    (máquinas p/ indústrias em geral), 4611700 (representantes de
#    comércio em geral), 4617600 (representantes de comércio em geral),
#    4665600 (com. atacad. de máquinas em geral), 4729699 (mercado de
#    bairro, produtos alimentícios em geral) e 7739099 (aluguel de máquinas
#    em geral). Na versão anterior (17 subclasses) eles somavam 584.524 dos
#    964.980 vínculos de 2025 (60,6%): ex., 4729699 sozinho respondia por
#    295.431 (30,6% do total). Intermediação segue fora (7820500 e
#    7810800; era 1.0: 74500). A era 1.0 (2002-2005) segue com as classes
#    do post MENOS a intermediação.
#
# 2) Perfil de gênero, raça/cor e escolaridade por UF E nacional, na série
#    completa (todos os anos com dado, não só os pivôs 2006/2015/2025).
#    Uma única consulta por ano com GROUPING SETS devolve de uma varredura:
#    total por UF, UF x sexo, UF x raça/cor, UF x escolaridade e o
#    cruzamento nacional sexo x raça/cor x escolaridade (2006+). O
#    subselect aplica COALESCE às colunas de dado (uf 999, sexo -1, etc.),
#    de modo que NULL só aparece por efeito do agrupamento: a
#    desambiguação entre os conjuntos é exata. 2002-2005 entram com UF e
#    gênero (raca_cor e escolaridade_apos_2005 só existem de 2006).
#    Escolaridade sai nos grupos pedidos e também nos códigos brutos da
#    RAIS (1-11). A RAIS NÃO tem "ensino técnico": quem tem formação
#    técnica cai no médio completo.
#
# 3) Sazonais da colheita nos CNAEs rurais do recorte final (134200,
#    161003, 163600 -- 142300 saiu por ser genérico), 2006+, com as duas
#    proxies independentes (a RAIS não tem "contrato de safra"):
#    - termo rural: tipo_vinculo IN (70, 75) (CLT rural com PJ/PF,
#      determinado), o instrumento legal do contrato de safra;
#    - janela da colheita: admitido entre maio e agosto e desligado no
#      mesmo ano, o timing da colheita;
#    - mais a interseção. "Demais" = total menos os de termo rural.
#
# Saídas (data/saidas/, UTF-8, sem row.names):
#   rais_cafe_final_cadeia.csv     detalhe ano x CNAE: vínculos, ativos em
#                                  31/12, tempo empregado e remunerações
#                                  nominais (ano e dezembro)
#   rais_cafe_final_etapa.csv      resumo ano x etapa (somas e médias
#                                  ponderadas exatas; 5 etapas)
#   rais_cafe_final_sazonal.csv    ano x CNAE rural: vínculos, ativos,
#                                  termo rural (70/75), janela da colheita,
#                                  interseção, demais e remuneração média do
#                                  ano (geral e dos de termo rural)
#   rais_cafe_final_marginal.csv   marginais nacionais long: ano x dimensão
#                                  (UF, Gênero, Raça/cor, Escolaridade RAIS,
#                                  Escolaridade grupos) x categoria
#   rais_cafe_final_uf_perfil.csv  perfil por UF long: ano x UF x dimensão
#                                  (Gênero, Raça/cor, Escolaridade grupos)
#                                  x categoria, com remuneração de dezembro
#   rais_cafe_final_cruzado.csv    ano x sexo x raça/cor x escolaridade
#                                  (códigos + rótulos + grupos), vínculos,
#                                  ativos e remuneração de dezembro (2006+)
#   rais_cafe_final_cbo.csv        top 20 ocupações (CBO 2002) do recorte
#                                  final no último ano, ativos
#
# Rodar (da raiz do repo; ~75-90 min: série 23 anos x 2 consultas, sazonais
# 20 x 1, perfil 24 x 1):
#   Rscript R/consulta_rais_cafe_final.R
#
# Observações (as do consulta_rais_cafe_perfil.R continuam valendo):
# - Credenciais: dbrais/mte_rais/pwdrais/hostraispsql/portarais (contrato
#   raisqlr); fallback no .Renviron do pndr_dashboard, sem copiar segredos.
#   Banco sem a RAIS 2003 (lacuna com aviso). RAIS 2025 preliminar.
# - O filtro cnae= da API não casa subclasses com zero à esquerda: o
#   recorte usa criterio = "<coluna> IN (inteiros, como gravados no banco)".
# - Medidas com FILTER/CASE/replace e o GROUPING SETS do perfil não passam
#   na validação de medidas da API: sazonais e perfil rodam via
#   DBI::dbGetQuery (SQL direto), como a exceção 2011 do script anterior.
#   Em 2011 tempo_emprego é text com vírgula decimal: as medidas de tempo
#   seguem via SQL direto e mescla.
# - "Ativos": vinculo_ativo_31_12 = 1 e, de 2024 em diante (quando a coluna
#   existe), também ind_vinculo_abandonado = 0 -- o mesmo predicado da API
#   rais_consulta(ativos = TRUE).
# - Rótulos de sexo, raça/cor e UF são hardcoded do layout da RAIS / código
#   IBGE (o dicionário não cobre esses domínios); escolaridade sai do
#   dicionário (rais_traduzir(..., "escolaridade")). Cuidado: o -1
#   (Ignorado) NÃO pode passar pelo rais_traduzir, que descarta o sinal e
#   casaria com o código 1 (Analfabeto).
# - Verificações de consistência com falha alta (stop()): o total de cada
#   conjunto do GROUPING SETS e de cada ano dos sazonais tem que bater com
#   o detalhe do mesmo ano; CNAE retornado fora da tabela da cadeia também
#   aborta.
# - COUNT(*) volta como integer64 do RPostgres: as.integer() funciona,
#   mas sum()/order(-x) direto sobre o cru dá lixo (bit pattern). As
#   contagens são SEMPRE convertidas com as.integer() logo após cada
#   dbGetQuery/rais_consulta, antes de qualquer soma ou ordenação.
###############################################################################

## ---- 1. preparação -----------------------------------------------------------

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

## ---- 2. recorte final: 8 subclasses café-específicas --------------------------

# Recorte CNAE 2.0 (2006 em diante), por subclasse (7 dígitos, sem o
# verificador, como gravados no banco): as 8 subclasses do post. Intermediação
# e os 9 genéricos de data/cafe_cnaes.csv ficam fora (ver cabeçalho).
etapas_2_0 <- data.frame(
  codigo = c(134200L, 161003L, 163600L,
             1081301L, 1081302L,
             1082100L,
             4621400L, 4637101L),
  etapa = c("Cultivo / colheita", "Apoio à agricultura", "Apoio à agricultura",
            "Beneficiamento", "Beneficiamento",
            "Produtos à base de café",
            "Comércio atacadista", "Comércio atacadista"),
  stringsAsFactors = FALSE)

# Fora do recorte por decisão do usuário (documentados no cabeçalho).
intermediacao <- c(7820500L, 7810800L)
excluidos_genericos <- c(142300L, 2093200L, 2829199L, 2862300L, 4611700L,
                         4617600L, 4665600L, 4729699L, 7739099L)
stopifnot(!any(c(intermediacao, excluidos_genericos) %in% etapas_2_0$codigo))

# Recorte CNAE 1.0 (2002, 2004, 2005), por classe (5 dígitos): as classes do
# post MENOS a 74500 (intermediação). Os genéricos não têm correspondente 1.0.
cadeia_95 <- data.frame(
  codigo = c(1325L, 1619L, 15717L, 15725L, 15890L, 51217L, 51390L),
  etapa = c("Cultivo / colheita", "Apoio à agricultura", "Beneficiamento",
            "Beneficiamento", "Produtos à base de café", "Comércio atacadista",
            "Comércio atacadista"),
  stringsAsFactors = FALSE)

ETAPAS <- c("Cultivo / colheita", "Apoio à agricultura", "Beneficiamento",
            "Produtos à base de café", "Comércio atacadista")

cat(sprintf(paste0("Recorte CNAE 2.0: %s subclasses café-específicas do ",
                   "post; intermediação e 9 genéricos fora.\n"),
            nrow(etapas_2_0)))

## ---- 3. detalhe por ano x CNAE (base da série) --------------------------------

con <- rais_conectar()
anos <- sort(rais_anos(tabela = "vinculo", con = con))
anos <- anos[anos >= 2002]
anos_int <- as.integer(anos)

lacunas <- setdiff(2002:max(anos_int), anos_int)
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

COLS_SAIDA <- c("ano", "era", "etapa", "cnae", "cnae_nome",
                "qtd_vinculos", "qtd_vinculos_ativos", "tempo_emprego_medio",
                "tempo_emprego_soma", "qtd_tempo_emprego",
                "remun_media_ano_nom", "remun_soma_ano_nom", "qtd_remun_ano",
                "remun_media_dezembro_nom", "remun_soma_dezembro_nom",
                "qtd_remun_dezembro")

# Checkpoint de retomada: se /tmp/cafe_final_ckpt.rds existir, a série (§3) e
# os sazonais (§5) — as partes caras, consulta por consulta — são lidos do
# arquivo e os dois loops pulam. Apagar o arquivo força a rodada completa.
CKPT <- "/tmp/cafe_final_ckpt.rds"
retomar <- file.exists(CKPT)
ck <- if (retomar) readRDS(CKPT) else NULL

detalhes <- vector("list", length(anos))
names(detalhes) <- as.character(anos)

for (ano in if (retomar) integer(0) else anos) {
  cat(sprintf("Ano %s: consultando ... ", ano))
  if (ano >= 2006) {
    cadeia <- etapas_2_0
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

if (retomar) {
  d <- ck$d
} else {
  detalhes <- detalhes[!vapply(detalhes, is.null, logical(1))]
  d <- do.call(rbind, detalhes)
  rownames(d) <- NULL
  if (!nrow(d))
    stop("Nenhum dado retornado para a cadeia do café.", call. = FALSE)
  d <- d[order(d$ano, d$etapa, d$cnae), ]
}

## ---- 4. resumo por ano x etapa ------------------------------------------------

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

## ---- 5. sazonais da colheita (CNAEs rurais, 2006+) ----------------------------

# CNAEs rurais do recorte final: cultivo, preparação de terreno e
# pós-colheita (142300, produção de mudas, saiu por ser genérico). As duas
# proxies da instrução 3 só fazem sentido no campo. Medidas via SQL direto:
# COUNT(*) FILTER não passa na API.
cnaes_rurais <- c(134200L, 161003L, 163600L)
anos_rurais <- anos_int[anos_int >= 2006]

# Predicado de ativos igual ao da API (vinculo_ativo_31_12 = 1 e, de 2024
# em diante, também ind_vinculo_abandonado = 0 quando a coluna existe).
.pred_ativo_sql <- function(ano) {
  p <- "vinculo_ativo_31_12 = 1"
  cols <- rais_colunas(ano, "vinculo", con = con)
  if (as.integer(ano) >= 2024 && "ind_vinculo_abandonado" %in% cols$column_name)
    p <- paste(p, "AND ind_vinculo_abandonado = 0")
  p
}

sazonais <- vector("list", length(anos_rurais))
names(sazonais) <- as.character(anos_rurais)
for (ano in if (retomar) integer(0) else anos_rurais) {
  cat(sprintf("Ano %s: sazonais da colheita ... ", ano))
  pa <- .pred_ativo_sql(ano)
  sql <- sprintf(paste0(
    "SELECT %s AS ano, cnae_2_0_subclasse AS cnae_cod, ",
    "COUNT(*) AS qtd_vinculos, ",
    "COUNT(*) FILTER (WHERE %s) AS qtd_ativos, ",
    "COUNT(*) FILTER (WHERE tipo_vinculo IN (70, 75)) AS qtd_termo_rural, ",
    "COUNT(*) FILTER (WHERE tipo_vinculo IN (70, 75) AND %s) ",
    "AS qtd_termo_rural_ativos, ",
    "COUNT(*) FILTER (WHERE mes_admissao BETWEEN 5 AND 8 ",
    "AND mes_desligamento BETWEEN 1 AND 12) AS qtd_janela_colheita, ",
    "COUNT(*) FILTER (WHERE tipo_vinculo IN (70, 75) ",
    "AND mes_admissao BETWEEN 5 AND 8 ",
    "AND mes_desligamento BETWEEN 1 AND 12) AS qtd_termo_e_janela, ",
    "ROUND(CAST(AVG(vl_remun_media_nom) AS numeric), 2) AS remun_media_ano_nom, ",
    "ROUND(CAST(AVG(vl_remun_media_nom) ",
    "FILTER (WHERE tipo_vinculo IN (70, 75)) AS numeric), 2) ",
    "AS remun_media_ano_termo ",
    "FROM rais_vinculo_%s WHERE cnae_2_0_subclasse IN (%s) ",
    "GROUP BY cnae_2_0_subclasse"),
    as.integer(ano), pa, pa, as.integer(ano),
    paste(cnaes_rurais, collapse = ", "))
  s <- DBI::dbGetQuery(con, sql)
  # COUNT(*) volta como integer64 do RPostgres (bit pattern: sum direto
  # dá lixo); as.integer funciona -- converte antes de qualquer soma.
  for (v in c("qtd_vinculos", "qtd_ativos", "qtd_termo_rural",
              "qtd_termo_rural_ativos", "qtd_janela_colheita",
              "qtd_termo_e_janela")) {
    s[[v]] <- as.integer(s[[v]])
  }
  sazonais[[as.character(ano)]] <- s
  cat(sprintf("OK (%s vínculos)\n",
              format(sum(s$qtd_vinculos), big.mark = ".",
                     decimal.mark = ",", scientific = FALSE)))
}

if (retomar) {
  sazonal <- ck$sazonal
} else {
  sazonal <- do.call(rbind, sazonais)
  rownames(sazonal) <- NULL
  if (!nrow(sazonal))
    stop("Nenhum dado de sazonais retornado (CNAEs rurais).", call. = FALSE)

  m <- match(sazonal$cnae_cod, etapas_2_0$codigo)
  if (any(is.na(m)))
    stop("CNAE fora da tabela 2.0 nos sazonais: ",
         paste(sort(unique(sazonal$cnae_cod[is.na(m)])), collapse = ", "),
         call. = FALSE)
  sazonal$etapa <- etapas_2_0$etapa[m]
  sazonal$cnae <- sprintf("%07d", as.integer(sazonal$cnae_cod))
  sazonal$cnae_nome <- rais_traduzir(sazonal$cnae, "cnae_2_0_subclasse")
  if (any(is.na(sazonal$cnae_nome)))
    warning("CNAE sem tradução nos sazonais: ",
            paste(sazonal$cnae[is.na(sazonal$cnae_nome)], collapse = ", "),
            call. = FALSE)
  sazonal$ano <- as.integer(sazonal$ano)
  sazonal$qtd_demais <- sazonal$qtd_vinculos - sazonal$qtd_termo_rural
  sazonal <- sazonal[order(sazonal$ano, sazonal$cnae), ]
  sazonal <- sazonal[, c("ano", "etapa", "cnae", "cnae_nome", "qtd_vinculos",
                         "qtd_ativos", "qtd_termo_rural",
                         "qtd_termo_rural_ativos", "qtd_janela_colheita",
                         "qtd_termo_e_janela", "qtd_demais",
                         "remun_media_ano_nom", "remun_media_ano_termo")]

  saveRDS(list(d = d, sazonal = sazonal), CKPT)
}

# Consistência (falha alta): o total dos sazonais bate com o detalhe.
for (ano in unique(sazonal$ano)) {
  esp <- sprintf("%07d", cnaes_rurais)
  base <- sum(d$qtd_vinculos[d$ano == ano & d$cnae %in% esp])
  tot <- sum(sazonal$qtd_vinculos[sazonal$ano == ano])
  if (base != tot)
    stop(sprintf("Sazonais %s: %s vínculos difere do detalhe (%s).",
                 ano, format(tot), format(base)), call. = FALSE)
}

## ---- 6. perfil por UF e nacional: gênero, raça/cor, escolaridade (série) ------

# Série completa: um GROUPING SETS por ano devolve, de uma única varredura,
# o total por UF, o detalhe por UF x sexo, UF x raça/cor e UF x
# escolaridade (2006+) e o cruzamento nacional sexo x raça/cor x
# escolaridade (2006+). 2002-2005 têm só UF e sexo (raca_cor e
# escolaridade_apos_2005 não existem; o SQL externo não as referencia
# nesses anos, senão o Postros reclama "column must appear in the GROUP
# BY"). O subselect aplica COALESCE às colunas de dado (uf 999, sexo -1,
# raca -1, escolaridade -1): NULL no resultado só vem do agrupamento, então
# o conjunto de cada linha é identificado sem ambiguidade.
anos_perfil <- sort(unique(d$ano))

# Rótulos hardcoded do layout da RAIS / código IBGE de UF (o dicionário não
# cobre sexo, raça/cor nem UF; escolaridade sai do dicionário).
SEXO_NOMES <- c("-1" = "Ignorado", "1" = "Masculino", "2" = "Feminino")
RACA_NOMES <- c("-1" = "Ignorado", "1" = "Indígena", "2" = "Branca",
                "4" = "Preta", "6" = "Amarela", "8" = "Parda",
                "9" = "Não identificada")
UF_NOMES <- c(
  "11" = "Rondônia", "12" = "Acre", "13" = "Amazonas", "14" = "Roraima",
  "15" = "Pará", "16" = "Amapá", "17" = "Tocantins",
  "21" = "Maranhão", "22" = "Piauí", "23" = "Ceará",
  "24" = "Rio Grande do Norte", "25" = "Paraíba", "26" = "Pernambuco",
  "27" = "Alagoas", "28" = "Sergipe", "29" = "Bahia",
  "31" = "Minas Gerais", "32" = "Espírito Santo", "33" = "Rio de Janeiro",
  "35" = "São Paulo", "41" = "Paraná", "42" = "Santa Catarina",
  "43" = "Rio Grande do Sul", "50" = "Mato Grosso do Sul",
  "51" = "Mato Grosso", "52" = "Goiás", "53" = "Distrito Federal")
UF_ORDEM <- c(as.integer(names(UF_NOMES)), 999L)

# Escolaridade (RAIS 2005+, códigos 1-11) nos grupos pedidos. Sem categoria
# "ensino técnico" na RAIS: fica embutida no médio completo.
ESC_GRUPOS <- c(
  "1" = "Analfabeto",
  "2" = "Fundamental incompleto", "3" = "Fundamental incompleto",
  "4" = "Fundamental incompleto",
  "5" = "Fundamental completo",
  "6" = "Médio incompleto",
  "7" = "Médio completo",
  "8" = "Superior incompleto",
  "9" = "Superior completo",
  "10" = "Mestrado ou doutorado", "11" = "Mestrado ou doutorado")
NIVEIS_ESC_GRUPOS <- c("Analfabeto", "Fundamental incompleto",
                       "Fundamental completo", "Médio incompleto",
                       "Médio completo", "Superior incompleto",
                       "Superior completo", "Mestrado ou doutorado",
                       "Ignorado")

# Ordem estável das categorias (Ignorado por último).
SEXO_ORDEM <- c(1L, 2L, -1L)
RACA_ORDEM <- c(1L, 2L, 4L, 6L, 8L, 9L, -1L)
ESC_ORDEM <- c(1L:11L, -1L)
DIMS_PERFIL <- c("Gênero", "Raça/cor", "Escolaridade (grupos)")
DIMS_MARGINAIS <- c("UF", "Gênero", "Raça/cor", "Escolaridade (RAIS)",
                    "Escolaridade (grupos)")

# Mapa código -> rótulo com fallback "Ignorado" (código inexistente ou NA).
# O -1 de escolaridade nunca vai ao rais_traduzir: o casamento por prefixo
# de dígitos casaria com o 1 (Analfabeto).
.rotulo <- function(x, mapa) {
  r <- mapa[as.character(x)]
  r[is.na(r)] <- "Ignorado"
  unname(r)
}
.rotulo_esc <- function(x) {
  nomes <- rep("Ignorado", length(x))
  ok <- !is.na(x) & x %in% 1:11
  nomes[ok] <- rais_traduzir(x[ok], "escolaridade")
  nomes
}

perfis <- vector("list", length(anos_perfil))
names(perfis) <- as.character(anos_perfil)
for (ano in anos_perfil) {
  cat(sprintf("Ano %s: perfil UF x gênero/raça/escolaridade ... ", ano))
  pa <- .pred_ativo_sql(ano)
  cols_ano <- rais_colunas(ano, "vinculo", con = con)
  tem_raca <- "raca_cor" %in% cols_ano$column_name
  tem_esc <- "escolaridade_apos_2005" %in% cols_ano$column_name
  if (ano >= 2006) {
    col <- "cnae_2_0_subclasse"
    codigos <- etapas_2_0$codigo
  } else {
    col <- "cnae_95_classe"
    codigos <- cadeia_95$codigo
  }
  criterio <- sprintf("%s IN (%s)", col, paste(codigos, collapse = ", "))

  # Subselect normalizado: NULL de dado nunca chega ao agrupamento
  # (uf 999 marca município ausente; -1 marca valor ignorado).
  sub <- sprintf(paste0(
    "SELECT COALESCE(CAST(municipio / 10000 AS integer), 999) AS uf, ",
    "COALESCE(sexo_trabalhador, -1) AS sexo, ",
    "%s AS raca, ",
    "%s AS escolaridade, ",
    "(%s) AS ativo, ",
    "vl_remun_dezembro_nom AS remun ",
    "FROM rais_vinculo_%s WHERE %s"),
    # raca_cor é text em 2009 (só dígitos); o cast casa o tipo em todos os anos.
    if (tem_raca) "COALESCE(CAST(raca_cor AS integer), -1)"
    else "CAST(NULL AS integer)",
    if (tem_esc) "COALESCE(escolaridade_apos_2005, -1)"
    else "CAST(NULL AS integer)",
    pa, as.integer(ano), criterio)

  sel_extra <- paste(c(if (tem_raca) "t.raca",
                       if (tem_esc) "t.escolaridade"),
                     collapse = ", ")
  if (nchar(sel_extra)) sel_extra <- paste0(sel_extra, ", ")
  sets_extra <- paste(c(if (tem_raca) "(t.uf, t.raca)",
                        if (tem_esc) "(t.uf, t.escolaridade)",
                        if (tem_raca && tem_esc)
                          "(t.sexo, t.raca, t.escolaridade)"),
                      collapse = ", ")
  if (nchar(sets_extra)) sets_extra <- paste0(", ", sets_extra)

  sql <- sprintf(paste0(
    "SELECT %s AS ano, t.uf, t.sexo, %s",
    "COUNT(*) AS qtd_vinculos, ",
    "COUNT(*) FILTER (WHERE t.ativo) AS qtd_vinculos_ativos, ",
    "SUM(t.remun) FILTER (WHERE t.ativo) AS remun_soma_dezembro_nom, ",
    "COUNT(t.remun) FILTER (WHERE t.ativo) AS qtd_remun_dezembro ",
    "FROM (%s) t ",
    "GROUP BY GROUPING SETS ((t.uf), (t.uf, t.sexo)%s)"),
    as.integer(ano), sel_extra, sub, sets_extra)

  q <- DBI::dbGetQuery(con, sql)
  if (!tem_raca) q$raca <- NA_integer_
  if (!tem_esc) q$escolaridade <- NA_integer_
  q$ano <- as.integer(q$ano)
  q$uf <- as.integer(q$uf)
  q$sexo <- as.integer(q$sexo)
  q$raca <- as.integer(q$raca)
  q$escolaridade <- as.integer(q$escolaridade)
  for (v in c("qtd_vinculos", "qtd_vinculos_ativos", "qtd_remun_dezembro")) {
    q[[v]] <- as.integer(q[[v]])
  }

  # Conjunto de cada linha, pela nullness: "cruzado" agrega fora da UF (uf
  # NULL, sexo presente); os "uf_*" têm uf presente; "uf" é o total da UF.
  q$conjunto <- ifelse(is.na(q$uf) & !is.na(q$sexo), "cruzado",
                ifelse(!is.na(q$sexo), "uf_sexo",
                ifelse(!is.na(q$raca), "uf_raca",
                ifelse(!is.na(q$escolaridade), "uf_esc", "uf"))))

  # Consistência (falha alta): cada conjunto soma o total do detalhe do ano.
  tot_ano <- sum(d$qtd_vinculos[d$ano == ano])
  for (cj in unique(q$conjunto)) {
    s <- sum(q$qtd_vinculos[q$conjunto == cj])
    if (s != tot_ano)
      stop(sprintf("Perfil %s: conjunto %s soma %s, detalhe do ano é %s.",
                   ano, cj, format(s), format(tot_ano)), call. = FALSE)
  }

  perfis[[as.character(ano)]] <- q
  cat(sprintf("OK (%s linhas)\n", nrow(q)))
}

q_todos <- do.call(rbind, perfis)
rownames(q_todos) <- NULL
if (!nrow(q_todos))
  stop("Nenhum dado de perfil retornado.", call. = FALSE)

# Long por UF x dimensão (uma linha por ano x UF x categoria): Gênero em
# todos os anos; Raça/cor e Escolaridade (grupos) só onde existem.
.longo <- function(df, var_cod, dim, rot) {
  g <- df[!is.na(df[[var_cod]]), ]
  data.frame(
    ano = g$ano,
    uf = g$uf,
    uf_nome = .rotulo(g$uf, UF_NOMES),
    dimensao = dim,
    categoria = rot(g[[var_cod]]),
    cod = g[[var_cod]],
    qtd_vinculos = g$qtd_vinculos,
    qtd_vinculos_ativos = g$qtd_vinculos_ativos,
    remun_soma_dezembro_nom = g$remun_soma_dezembro_nom,
    qtd_remun_dezembro = g$qtd_remun_dezembro,
    stringsAsFactors = FALSE)
}

long <- rbind(
  .longo(q_todos[q_todos$conjunto == "uf_sexo", ], "sexo", "Gênero",
         function(x) .rotulo(x, SEXO_NOMES)),
  if (any(q_todos$conjunto == "uf_raca"))
    .longo(q_todos[q_todos$conjunto == "uf_raca", ], "raca", "Raça/cor",
           function(x) .rotulo(x, RACA_NOMES)) else NULL,
  if (any(q_todos$conjunto == "uf_esc"))
    .longo(q_todos[q_todos$conjunto == "uf_esc", ], "escolaridade",
           "Escolaridade (grupos)", function(x) .rotulo(x, ESC_GRUPOS))
  else NULL)

# Ordem estável: dimensão, categoria (Ignorado por último) e UF por código.
long$.dim_ord <- match(long$dimensao, DIMS_PERFIL)
long$.cat_ord <- NA_integer_
for (dm in DIMS_PERFIL) {
  i <- long$dimensao == dm
  vals <- if (dm == "Gênero") SEXO_ORDEM else
    if (dm == "Raça/cor") RACA_ORDEM else ESC_ORDEM
  long$.cat_ord[i] <- match(long$cod[i], vals)
}

# Perfil por UF (saída): média de dezembro exata via soma/contagem dos
# vínculos com valor informado.
uf_perfil <- long
uf_perfil$remun_media_dezembro_nom <- ifelse(
  uf_perfil$qtd_remun_dezembro > 0,
  round(uf_perfil$remun_soma_dezembro_nom / uf_perfil$qtd_remun_dezembro, 2),
  NA_real_)
uf_perfil <- uf_perfil[order(uf_perfil$ano, uf_perfil$.dim_ord,
                             uf_perfil$uf, uf_perfil$.cat_ord), ]
uf_perfil$ano <- as.integer(uf_perfil$ano)
uf_perfil$uf <- as.integer(uf_perfil$uf)
uf_perfil$qtd_vinculos <- as.integer(uf_perfil$qtd_vinculos)
uf_perfil$qtd_vinculos_ativos <- as.integer(uf_perfil$qtd_vinculos_ativos)
uf_perfil$qtd_remun_dezembro <- as.integer(uf_perfil$qtd_remun_dezembro)
uf_perfil <- uf_perfil[, c("ano", "uf", "uf_nome", "dimensao", "categoria",
                           "qtd_vinculos", "qtd_vinculos_ativos",
                           "remun_media_dezembro_nom",
                           "remun_soma_dezembro_nom", "qtd_remun_dezembro")]
rownames(uf_perfil) <- NULL

# Marginais nacionais: UF direto do conjunto "uf"; gênero/raça/escolaridade
# agregadas das linhas por-UF do long (a soma comuta, então o marginal é
# exato); Escolaridade (RAIS) bruta agrega por código antes de rotular.
.marginal_agg <- function(df, var, dimensao, rot, ordem) {
  partes <- lapply(split(df, paste(df$ano, df[[var]], sep = "___")),
                   function(g) {
    qtd <- sum(g$qtd_remun_dezembro, na.rm = TRUE)
    data.frame(
      ano = g$ano[[1]],
      dimensao = dimensao,
      categoria = rot(g[[var]][[1]]),
      qtd_vinculos = sum(g$qtd_vinculos),
      qtd_vinculos_ativos = sum(g$qtd_vinculos_ativos),
      remun_media_dezembro_nom = if (qtd > 0)
        round(sum(g$remun_soma_dezembro_nom, na.rm = TRUE) / qtd, 2)
      else NA_real_,
      ord = match(g[[var]][[1]], ordem),
      stringsAsFactors = FALSE)
  })
  do.call(rbind, partes)
}

uf_c <- q_todos[q_todos$conjunto == "uf", ]
marg_uf <- data.frame(
  ano = uf_c$ano,
  dimensao = "UF",
  categoria = .rotulo(uf_c$uf, UF_NOMES),
  qtd_vinculos = uf_c$qtd_vinculos,
  qtd_vinculos_ativos = uf_c$qtd_vinculos_ativos,
  remun_media_dezembro_nom = ifelse(uf_c$qtd_remun_dezembro > 0,
    round(uf_c$remun_soma_dezembro_nom / uf_c$qtd_remun_dezembro, 2),
    NA_real_),
  ord = match(uf_c$uf, UF_ORDEM),
  stringsAsFactors = FALSE)

tem_raca_any <- any(q_todos$conjunto == "uf_raca")
tem_esc_any <- any(q_todos$conjunto == "uf_esc")

marginais <- rbind(
  marg_uf,
  .marginal_agg(long[long$dimensao == "Gênero", ], "cod", "Gênero",
                function(x) .rotulo(x, SEXO_NOMES), SEXO_ORDEM),
  if (tem_raca_any)
    .marginal_agg(long[long$dimensao == "Raça/cor", ], "cod", "Raça/cor",
                  function(x) .rotulo(x, RACA_NOMES), RACA_ORDEM) else NULL,
  if (tem_esc_any)
    .marginal_agg(long[long$dimensao == "Escolaridade (grupos)", ], "cod",
                  "Escolaridade (RAIS)", .rotulo_esc, ESC_ORDEM) else NULL,
  if (tem_esc_any)
    .marginal_agg(long[long$dimensao == "Escolaridade (grupos)", ],
                  "categoria", "Escolaridade (grupos)",
                  function(x) as.character(x), NIVEIS_ESC_GRUPOS) else NULL)
marginais$.dim_ord <- match(marginais$dimensao, DIMS_MARGINAIS)
marginais <- marginais[order(marginais$ano, marginais$.dim_ord,
                             marginais$ord), ]
marginais$ord <- NULL
marginais$.dim_ord <- NULL
marginais$ano <- as.integer(marginais$ano)
marginais$qtd_vinculos <- as.integer(marginais$qtd_vinculos)
marginais$qtd_vinculos_ativos <- as.integer(marginais$qtd_vinculos_ativos)
rownames(marginais) <- NULL

# Cruzamento nacional sexo x raça/cor x escolaridade (2006+): do conjunto
# "cruzado", uma linha por combinação observada em cada ano.
cruz_todos <- q_todos[q_todos$conjunto == "cruzado", ]
if (!nrow(cruz_todos))
  stop("Sem linhas do cruzado sexo x raça x escolaridade (2006+).",
       call. = FALSE)
cruz_todos$sexo_nome <- .rotulo(cruz_todos$sexo, SEXO_NOMES)
cruz_todos$raca_nome <- .rotulo(cruz_todos$raca, RACA_NOMES)
cruz_todos$escolaridade_nome <- .rotulo_esc(cruz_todos$escolaridade)
cruz_todos$escolaridade_grupo <- .rotulo(cruz_todos$escolaridade, ESC_GRUPOS)
cruz_todos$remun_media_dezembro_nom <- ifelse(
  cruz_todos$qtd_remun_dezembro > 0,
  round(cruz_todos$remun_soma_dezembro_nom / cruz_todos$qtd_remun_dezembro,
        2),
  NA_real_)
cruz_todos$.sexo_ord <- match(cruz_todos$sexo, SEXO_ORDEM)
cruz_todos$.raca_ord <- match(cruz_todos$raca, RACA_ORDEM)
cruz_todos$.esc_ord <- match(cruz_todos$escolaridade, ESC_ORDEM)
cruz_todos$.grupo_ord <- match(cruz_todos$escolaridade_grupo,
                               NIVEIS_ESC_GRUPOS)
cruz_todos <- cruz_todos[order(cruz_todos$ano, cruz_todos$.sexo_ord,
                               cruz_todos$.raca_ord,
                               cruz_todos$.esc_ord), ]
cruzado <- cruz_todos[, c("ano", "sexo", "sexo_nome", "raca", "raca_nome",
                          "escolaridade", "escolaridade_nome",
                          "escolaridade_grupo", "qtd_vinculos",
                          "qtd_vinculos_ativos", "qtd_remun_dezembro",
                          "remun_soma_dezembro_nom",
                          "remun_media_dezembro_nom")]
rownames(cruzado) <- NULL

## ---- 7. top 20 CBO no último ano ----------------------------------------------

ano_cbo <- max(anos_int)
cadeia_cbo <- if (ano_cbo >= 2006) etapas_2_0 else cadeia_95
col_cbo <- if (ano_cbo >= 2006) "cnae_2_0_subclasse" else "cnae_95_classe"
criterio_cbo <- sprintf("%s IN (%s)", col_cbo,
                        paste(cadeia_cbo$codigo, collapse = ", "))
cat(sprintf("\nAno %s: top 20 CBO no recorte final (ativos) ... ", ano_cbo))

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

## ---- 8. gravação e relatório ---------------------------------------------------

arq_detalhe <- "data/saidas/rais_cafe_final_cadeia.csv"
arq_resumo <- "data/saidas/rais_cafe_final_etapa.csv"
arq_sazonal <- "data/saidas/rais_cafe_final_sazonal.csv"
arq_marginais <- "data/saidas/rais_cafe_final_marginal.csv"
arq_uf_perfil <- "data/saidas/rais_cafe_final_uf_perfil.csv"
arq_cruzado <- "data/saidas/rais_cafe_final_cruzado.csv"
arq_cbo <- "data/saidas/rais_cafe_final_cbo.csv"

utils::write.csv(d, arq_detalhe, row.names = FALSE, fileEncoding = "UTF-8")
utils::write.csv(resumo, arq_resumo, row.names = FALSE, fileEncoding = "UTF-8")
utils::write.csv(sazonal, arq_sazonal, row.names = FALSE,
                 fileEncoding = "UTF-8")
utils::write.csv(marginais, arq_marginais, row.names = FALSE,
                 fileEncoding = "UTF-8")
utils::write.csv(uf_perfil, arq_uf_perfil, row.names = FALSE,
                 fileEncoding = "UTF-8")
utils::write.csv(cruzado, arq_cruzado, row.names = FALSE,
                 fileEncoding = "UTF-8")
utils::write.csv(cbo, arq_cbo, row.names = FALSE, fileEncoding = "UTF-8")

DBI::dbDisconnect(con)

cat(sprintf(paste0("\n== Cadeia do café, recorte final (8 subclasses ",
                   "café-específicas), %s a %s ==\n"), min(d$ano), max(d$ano)))
cat(sprintf("Detalhe   : %s (%s linhas)\n", arq_detalhe, nrow(d)))
cat(sprintf("Resumo    : %s (%s linhas)\n", arq_resumo, nrow(resumo)))
cat(sprintf("Sazonal   : %s (%s linhas)\n", arq_sazonal, nrow(sazonal)))
cat(sprintf("Marginais : %s (%s linhas)\n", arq_marginais, nrow(marginais)))
cat(sprintf("Perfil UF : %s (%s linhas)\n", arq_uf_perfil, nrow(uf_perfil)))
cat(sprintf("Cruzado   : %s (%s linhas)\n", arq_cruzado, nrow(cruzado)))
cat(sprintf("CBO       : %s (%s linhas, ano %s)\n\n", arq_cbo, nrow(cbo),
            ano_cbo))

cat(sprintf("Último ano (%s), por etapa (vínculos | ativos | remun. média ano):\n",
            max(d$ano)))
ult <- resumo[resumo$ano == max(d$ano), ]
print(ult[, c("etapa", "qtd_vinculos", "qtd_vinculos_ativos",
              "remun_media_ano_nom")], row.names = FALSE)

cat(sprintf(paste0("\nSazonais da colheita nos CNAEs rurais (%s): ",
                   "vínculos, termo rural 70/75, janela maio-agosto e ",
                   "interseção:\n"), max(sazonal$ano)))
saz_ult <- sazonal[sazonal$ano == max(sazonal$ano), ]
print(data.frame(
  medida = c("vínculos", "ativos em 31/12", "termo rural (70/75)",
             "janela da colheita", "termo + janela", "demais vínculos"),
  qtd = c(sum(saz_ult$qtd_vinculos), sum(saz_ult$qtd_ativos),
          sum(saz_ult$qtd_termo_rural), sum(saz_ult$qtd_janela_colheita),
          sum(saz_ult$qtd_termo_e_janela), sum(saz_ult$qtd_demais)),
  stringsAsFactors = FALSE), row.names = FALSE)

ano_p <- max(d$ano)
cat(sprintf("\nPerfil nacional %s (vínculos | ativos | remun. média dezembro):\n",
            ano_p))
marg_p <- marginais[marginais$ano == ano_p, ]
for (dm in c("Gênero", "Raça/cor", "Escolaridade (grupos)")) {
  cat(sprintf("\n%s:\n", dm))
  print(marg_p[marg_p$dimensao == dm,
               c("categoria", "qtd_vinculos", "qtd_vinculos_ativos",
                 "remun_media_dezembro_nom")], row.names = FALSE)
}
u <- marg_p[marg_p$dimensao == "UF", ]
u <- u[order(-u$qtd_vinculos), ]
cat("\nUF (5 maiores, vínculos):\n")
print(head(u[, c("categoria", "qtd_vinculos", "qtd_vinculos_ativos",
                 "remun_media_dezembro_nom")], 5), row.names = FALSE)

# Destaques do perfil por UF no último ano: share de mulheres nas 3 maiores
# UFs da cadeia (sinal rápido de que o uf_perfil saiu bem formado).
ufp <- uf_perfil[uf_perfil$ano == ano_p &
                   uf_perfil$dimensao == "Gênero" &
                   uf_perfil$categoria == "Feminino", ]
ufp <- ufp[match(head(u$categoria, 3), ufp$uf_nome), ]
ufp$share_mulheres <- round(100 * ufp$qtd_vinculos /
                              u$qtd_vinculos[match(ufp$uf_nome,
                                                   u$categoria)], 1)
cat(sprintf("\nShare de mulheres nas 3 maiores UFs (%s):\n", ano_p))
print(ufp[, c("uf_nome", "qtd_vinculos", "share_mulheres")],
      row.names = FALSE)
