###############################################################################
# consulta_rais_cafe_perfil.R
#
# Consulta RAIS: cadeia produtiva do café SEM intermediação de mão de obra,
# com os sazonais da colheita separados e o perfil dos vínculos por UF,
# gênero, raça/cor e escolaridade (2002 em diante; perfil e sazonais só de
# 2006 em diante, era CNAE 2.0). É a versão do consulta_rais_cadeia_cafe.R
# que atende quatro ajustes pedidos sobre a consulta original:
#
# 1) Intermediação FORA das estimativas do café. As subclasses 7820500
#    (locação de mão de obra temporária) e 7810800 (seleção, agenciamento e
#    colocação de mão de obra) e a classe CNAE 1.0 74500 saem do recorte: a
#    RAIS registra o CNAE do empregador (a intermediadora), não o da
#    empresa cliente, então esses vínculos não são atribuíveis à cadeia do
#    café.
#
# 2) Setores de data/cafe_cnaes.csv ainda não incluídos entram no recorte.
#    O arquivo (sem cabeçalho, sep = ";", coluna 1 = CNAE com dígito
#    verificador) é lido em runtime e os códigos fora do recorte do post
#    são incorporados; hoje são 9 subclasses novas (ver etapas_2_0):
#    0142300, 2093200, 2829199, 2862300, 4611700, 4617600, 4665600, 4729699
#    e 7739099. ATENÇÃO: quase todas são subclasses GENÉRICAS, em que o
#    café divide o código com outros produtos e atividades (ex.: 2093200
#    cobre todos os aditivos de uso industrial; 4729699 é o mercado de
#    bairro / produtos alimentícios em geral). O arquivo indica que há café
#    nelas, mas as contagens superestimam a parte do café. Essas subclasses
#    só existem na era CNAE 2.0: 2002-2005 ficam sem esses setores, e a
#    era 1.0 segue com as classes do post MENOS a intermediação.
#
# 3) Sazonais da colheita separados dos demais, nos CNAEs rurais da cadeia
#    (cultivo de café, preparação de terreno, pós-colheita e produção de
#    mudas), 2006 em diante. A RAIS não tem o campo "contrato de safra",
#    então são medidas DUAS proxies independentes, nunca uma medida exata:
#    - contrato por prazo determinado rural: tipo_vinculo IN (70, 75) (CLT
#      rural com PJ/PF, determinado), o instrumento legal do contrato de
#      safra;
#    - janela da colheita: admitido entre maio e agosto e desligado no
#      mesmo ano (mes_admissao 5-8 e mes_desligamento 1-12), o timing da
#      colheita do café;
#    - mais a interseção das duas. "Demais" vínculos = total menos os de
#      prazo determinado rural.
#
# 4) Perfil por UF, gênero, raça/cor e escolaridade nos anos-pivô 2006,
#    2015 e 2025 (raca_cor e escolaridade_apos_2005 só existem de 2006 em
#    diante): marginais por dimensão e o cruzamento completo
#    sexo x raça/cor x escolaridade. A escolaridade sai nos grupos pedidos
#    (analfabeto; fundamental incompleto; fundamental completo; médio
#    incompleto; médio completo; superior incompleto; superior completo;
#    mestrado ou doutorado) e também nos códigos brutos da RAIS (1-11).
#    A RAIS NÃO tem categoria "ensino técnico": quem tem formação técnica
#    cai no "médio completo" da RAIS.
#
# Saídas (data/saidas/, UTF-8, sem row.names):
#   rais_cafe_perfil_cadeia.csv   detalhe ano x CNAE: vínculos, ativos em
#                                 31/12, tempo empregado, remunerações
#                                 nominais (ano e dezembro) e origem do CNAE
#                                 no recorte (post ou cafe_cnaes.csv)
#   rais_cafe_perfil_etapa.csv    resumo ano x etapa (somas e médias
#                                 ponderadas exatas; 9 etapas)
#   rais_cafe_perfil_sazonal.csv  ano x CNAE rural: vínculos, ativos,
#                                 termo rural (70/75), janela da colheita,
#                                 interseção, demais e remuneração média do
#                                 ano (geral e dos de termo rural)
#   rais_cafe_perfil.csv          marginais long: ano-pivô x dimensão (UF,
#                                 gênero, raça/cor, escolaridade RAIS e
#                                 escolaridade em grupos) x categoria
#   rais_cafe_perfil_cruzado.csv  ano-pivô x sexo x raça/cor x escolaridade
#                                 (códigos + rótulos + grupos), vínculos,
#                                 ativos e remuneração de dezembro
#   rais_cafe_perfil_cbo.csv      top 20 ocupações (CBO 2002) da cadeia sem
#                                 intermediação no último ano, ativos
#
# Rodar (da raiz do repo; ~40-50 min: uma varredura por consulta, ~75 no
# total):
#   Rscript R/consulta_rais_cafe_perfil.R
#
# Observações (as do consulta_rais_cadeia_cafe.R continuam valendo):
# - Credenciais: dbrais/mte_rais/pwdrais/hostraispsql/portarais (contrato
#   raisqlr); fallback no .Renviron do pndr_dashboard, sem copiar segredos.
#   Banco sem a RAIS 2003 (lacuna com aviso). RAIS 2025 preliminar.
# - O filtro cnae= da API não casa subclasses com zero à esquerda: o
#   recorte usa criterio = "<coluna> IN (inteiros, como gravados no banco)".
# - Medidas com FILTER/CASE/replace não passam na validação de medidas da
#   API: sazonais e perfil rodam via DBI::dbGetQuery (SQL direto), como a
#   exceção 2011 do script anterior. Em 2011 tempo_emprego é text com
#   vírgula decimal: as medidas de tempo seguem via SQL direto e mescla.
# - "Ativos": vinculo_ativo_31_12 = 1 e, de 2024 em diante (quando a coluna
#   existe), também ind_vinculo_abandonado = 0 -- o mesmo predicado da API
#   rais_consulta(ativos = TRUE).
# - Rótulos de sexo, raça/cor e UF são hardcoded do layout da RAIS / código
#   IBGE (o dicionário não cobre esses domínios); escolaridade sai do
#   dicionário (rais_traduzir(..., "escolaridade")). Cuidado: o -1
#   (Ignorado) NÃO pode passar pelo rais_traduzir, que descarta o sinal e
#   casaria com o código 1 (Analfabeto).
# - Verificações de consistência com falha alta (stop()): o total de cada
#   consulta de sazonais e de perfil tem que bater com o detalhe do mesmo
#   ano; CNAE retornado fora da tabela da cadeia também aborta.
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

## ---- 2. recorte: post (sem intermediação) + data/cafe_cnaes.csv --------------

# Códigos do Quadro 1a do post, já sem a intermediação (instrução 1).
post_2_0 <- c(134200L, 1081301L, 1081302L, 1082100L, 161003L, 163600L,
              4621400L, 4637101L)
intermediacao <- c(7820500L, 7810800L)

# Recorte CNAE 2.0 (2006 em diante), por subclasse (7 dígitos, sem o
# verificador, como gravados no banco). "origem" marca de onde cada código
# veio: "post" (Quadro 1a) ou "cafe_cnaes.csv" (instrução 2). Se o CSV
# ganhar um código novo sem etapa aqui, o script aborta com instrução de
# edição -- o recorte é data-driven, mas o mapeamento de etapa é explícito.
etapas_2_0 <- data.frame(
  codigo = c(134200L, 161003L, 163600L, 142300L,
             1081301L, 1081302L,
             1082100L, 2093200L,
             2829199L, 2862300L,
             4621400L, 4637101L, 4665600L,
             4611700L, 4617600L,
             4729699L,
             7739099L),
  etapa = c("Cultivo / colheita", "Apoio à agricultura", "Apoio à agricultura",
            "Apoio à agricultura",
            "Beneficiamento", "Beneficiamento",
            "Produtos à base de café", "Produtos à base de café",
            "Máquinas e equipamentos", "Máquinas e equipamentos",
            "Comércio atacadista", "Comércio atacadista", "Comércio atacadista",
            "Representação comercial", "Representação comercial",
            "Comércio varejista",
            "Aluguel de máquinas de café"),
  stringsAsFactors = FALSE)
etapas_2_0$origem <- ifelse(etapas_2_0$codigo %in% post_2_0,
                            "post", "cafe_cnaes.csv")

# Recorte CNAE 1.0 (2002, 2004, 2005), por classe (5 dígitos): as classes do
# post MENOS a 74500 (intermediação, instrução 1). As subclasses novas do
# CSV não têm correspondente 1.0.
cadeia_95 <- data.frame(
  codigo = c(1325L, 1619L, 15717L, 15725L, 15890L, 51217L, 51390L),
  etapa = c("Cultivo / colheita", "Apoio à agricultura", "Beneficiamento",
            "Beneficiamento", "Produtos à base de café", "Comércio atacadista",
            "Comércio atacadista"),
  origem = rep("post", 7L),
  stringsAsFactors = FALSE)

ETAPAS <- c("Cultivo / colheita", "Apoio à agricultura", "Beneficiamento",
            "Produtos à base de café", "Máquinas e equipamentos",
            "Comércio atacadista", "Representação comercial",
            "Comércio varejista", "Aluguel de máquinas de café")

# Arquivo indicado pelo usuário: coluna 1 = CNAE com dígito verificador.
arq_cnaes <- "data/cafe_cnaes.csv"
if (!file.exists(arq_cnaes))
  stop("Arquivo ", arq_cnaes, " não encontrado (a instrução 2 depende dele).",
       call. = FALSE)
csv_cnaes <- read.csv(arq_cnaes, sep = ";", header = FALSE,
                      colClasses = "character", fileEncoding = "UTF-8",
                      stringsAsFactors = FALSE)
csv_codigos <- sort(unique(as.integer(gsub("\\D", "", csv_cnaes[[1]]))))
if (anyNA(csv_codigos))
  stop("CNAE sem dígitos em ", arq_cnaes, ".", call. = FALSE)

# Instrução 1 é inegociável: intermediação no CSV aborta (pediria revisão).
if (length(intersect(csv_codigos, intermediacao)))
  stop("CNAE de intermediação em ", arq_cnaes, " (instrução 1 exclui): ",
       paste(intersect(csv_codigos, intermediacao), collapse = ", "),
       call. = FALSE)

# Instrução 2: todo código do CSV precisa ter etapa no recorte 2.0.
sem_etapa <- setdiff(csv_codigos, etapas_2_0$codigo)
if (length(sem_etapa))
  stop("CNAE de ", arq_cnaes, " sem etapa definida (edite etapas_2_0): ",
       paste(sem_etapa, collapse = ", "), call. = FALSE)

novos <- setdiff(csv_codigos, post_2_0)
cat(sprintf("Recorte CNAE 2.0: %s subclasses (%s do post + %s de %s).\n",
            nrow(etapas_2_0), sum(etapas_2_0$origem == "post"),
            sum(etapas_2_0$origem == "cafe_cnaes.csv"), arq_cnaes))
cat(sprintf("Novos do CSV: %s\n",
            paste(sprintf("%07d", novos), collapse = ", ")))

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

COLS_SAIDA <- c("ano", "era", "etapa", "cnae", "cnae_nome", "origem_cnae",
                "qtd_vinculos", "qtd_vinculos_ativos", "tempo_emprego_medio",
                "tempo_emprego_soma", "qtd_tempo_emprego",
                "remun_media_ano_nom", "remun_soma_ano_nom", "qtd_remun_ano",
                "remun_media_dezembro_nom", "remun_soma_dezembro_nom",
                "qtd_remun_dezembro")

detalhes <- vector("list", length(anos))
names(detalhes) <- as.character(anos)

for (ano in anos) {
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
  d$origem_cnae <- cadeia$origem[m]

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

# CNAEs rurais da cadeia: cultivo, preparação de terreno, pós-colheita e
# produção de mudas (as duas proxies da instrução 3 só fazem sentido no
# campo). Medidas via SQL direto: COUNT(*) FILTER não passa na API.
cnaes_rurais <- c(134200L, 161003L, 163600L, 142300L)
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
for (ano in anos_rurais) {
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
  sazonais[[as.character(ano)]] <- s
  cat(sprintf("OK (%s vínculos)\n",
              format(sum(s$qtd_vinculos), big.mark = ".",
                     decimal.mark = ",", scientific = FALSE)))
}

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
for (v in c("qtd_vinculos", "qtd_ativos", "qtd_termo_rural",
            "qtd_termo_rural_ativos", "qtd_janela_colheita",
            "qtd_termo_e_janela")) {
  sazonal[[v]] <- as.integer(sazonal[[v]])
}
sazonal$qtd_demais <- sazonal$qtd_vinculos - sazonal$qtd_termo_rural
sazonal <- sazonal[order(sazonal$ano, sazonal$cnae), ]
sazonal <- sazonal[, c("ano", "etapa", "cnae", "cnae_nome", "qtd_vinculos",
                       "qtd_ativos", "qtd_termo_rural",
                       "qtd_termo_rural_ativos", "qtd_janela_colheita",
                       "qtd_termo_e_janela", "qtd_demais",
                       "remun_media_ano_nom", "remun_media_ano_termo")]

# Consistência (falha alta): o total dos sazonais bate com o detalhe.
for (ano in unique(sazonal$ano)) {
  esp <- sprintf("%07d", cnaes_rurais)
  base <- sum(d$qtd_vinculos[d$ano == ano & d$cnae %in% esp])
  tot <- sum(sazonal$qtd_vinculos[sazonal$ano == ano])
  if (base != tot)
    stop(sprintf("Sazonais %s: %s vínculos difere do detalhe (%s).",
                 ano, format(tot), format(base)), call. = FALSE)
}

## ---- 6. perfil: UF, gênero, raça/cor e escolaridade (anos-pivô) ---------------

# Anos-pivô: 2006, 2015 e 2025 (raça/cor e escolaridade só existem de 2006).
anos_perfil <- as.integer(intersect(c(2006L, 2015L, 2025L), anos_int))
faltam_piv <- setdiff(c(2006L, 2015L, 2025L), anos_perfil)
if (length(faltam_piv))
  warning("Anos-pivô sem RAIS no banco (perfil fica sem eles): ",
          paste(faltam_piv, collapse = ", "), call. = FALSE)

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

criterio_2_0 <- sprintf("cnae_2_0_subclasse IN (%s)",
                        paste(etapas_2_0$codigo, collapse = ", "))

cruzados <- vector("list", length(anos_perfil))
ufs <- vector("list", length(anos_perfil))
for (ano in anos_perfil) {
  pa <- .pred_ativo_sql(ano)

  cat(sprintf("Ano %s: perfil (sexo x raça x escolaridade) ... ", ano))
  sql_cruz <- sprintf(paste0(
    "SELECT %s AS ano, ",
    "sexo_trabalhador AS sexo, raca_cor AS raca, ",
    "escolaridade_apos_2005 AS escolaridade, ",
    "COUNT(*) AS qtd_vinculos, ",
    "COUNT(*) FILTER (WHERE %s) AS qtd_vinculos_ativos, ",
    "SUM(vl_remun_dezembro_nom) FILTER (WHERE %s) AS remun_soma_dezembro_nom, ",
    "COUNT(vl_remun_dezembro_nom) FILTER (WHERE %s) AS qtd_remun_dezembro ",
    "FROM rais_vinculo_%s WHERE %s ",
    "GROUP BY sexo_trabalhador, raca_cor, escolaridade_apos_2005"),
    as.integer(ano), pa, pa, pa, as.integer(ano), criterio_2_0)
  cruz <- DBI::dbGetQuery(con, sql_cruz)

  cat(sprintf("UF ... "))
  sql_uf <- sprintf(paste0(
    "SELECT %s AS ano, CAST(municipio / 10000 AS integer) AS uf, ",
    "COUNT(*) AS qtd_vinculos, ",
    "COUNT(*) FILTER (WHERE %s) AS qtd_vinculos_ativos, ",
    "SUM(vl_remun_dezembro_nom) FILTER (WHERE %s) AS remun_soma_dezembro_nom, ",
    "COUNT(vl_remun_dezembro_nom) FILTER (WHERE %s) AS qtd_remun_dezembro ",
    "FROM rais_vinculo_%s WHERE %s ",
    "GROUP BY CAST(municipio / 10000 AS integer)"),
    as.integer(ano), pa, pa, pa, as.integer(ano), criterio_2_0)
  uf <- DBI::dbGetQuery(con, sql_uf)

  # Consistência (falha alta): totais têm que bater com o detalhe do ano.
  tot_ano <- sum(d$qtd_vinculos[d$ano == ano])
  if (sum(cruz$qtd_vinculos) != tot_ano || sum(uf$qtd_vinculos) != tot_ano)
    stop(sprintf(paste0("Perfil %s: totais de sexo x raça x escolaridade ",
                        "(%s) ou UF (%s) diferem do detalhe (%s)."), ano,
                 format(sum(cruz$qtd_vinculos)), format(sum(uf$qtd_vinculos)),
                 format(tot_ano)), call. = FALSE)

  cruz$ano <- as.integer(cruz$ano)
  cruz$sexo <- as.integer(cruz$sexo)
  cruz$raca <- as.integer(cruz$raca)
  cruz$escolaridade <- as.integer(cruz$escolaridade)
  cruz$sexo_nome <- .rotulo(cruz$sexo, SEXO_NOMES)
  cruz$raca_nome <- .rotulo(cruz$raca, RACA_NOMES)
  cruz$escolaridade_nome <- .rotulo_esc(cruz$escolaridade)
  cruz$escolaridade_grupo <- .rotulo(cruz$escolaridade, ESC_GRUPOS)
  cruz$qtd_vinculos <- as.integer(cruz$qtd_vinculos)
  cruz$qtd_vinculos_ativos <- as.integer(cruz$qtd_vinculos_ativos)
  cruz$qtd_remun_dezembro <- as.integer(cruz$qtd_remun_dezembro)
  cruz$remun_media_dezembro_nom <- ifelse(cruz$qtd_remun_dezembro > 0,
    round(cruz$remun_soma_dezembro_nom / cruz$qtd_remun_dezembro, 2),
    NA_real_)

  uf$ano <- as.integer(uf$ano)
  uf$uf <- as.integer(uf$uf)
  uf$uf_nome <- .rotulo(uf$uf, UF_NOMES)
  uf$qtd_vinculos <- as.integer(uf$qtd_vinculos)
  uf$qtd_vinculos_ativos <- as.integer(uf$qtd_vinculos_ativos)
  uf$qtd_remun_dezembro <- as.integer(uf$qtd_remun_dezembro)
  uf$remun_media_dezembro_nom <- ifelse(uf$qtd_remun_dezembro > 0,
    round(uf$remun_soma_dezembro_nom / uf$qtd_remun_dezembro, 2), NA_real_)

  cruzados[[as.character(ano)]] <- cruz
  ufs[[as.character(ano)]] <- uf
  cat(sprintf("OK (%s grupos, %s UFs)\n", nrow(cruz), nrow(uf)))
}

cruz_todos <- do.call(rbind, cruzados)
uf_todos <- do.call(rbind, ufs)
rownames(cruz_todos) <- NULL
rownames(uf_todos) <- NULL

# Ordem estável das categorias (Ignorado por último) para o cruzado e para
# as marginais: colunas de posição calculadas sobre os dados internos; o
# CSV do cruzado sai sem elas.
cruz_todos$.sexo_ord <- match(cruz_todos$sexo, c(1, 2, -1))
cruz_todos$.raca_ord <- match(cruz_todos$raca, c(1, 2, 4, 6, 8, 9, -1))
cruz_todos$.esc_ord <- match(cruz_todos$escolaridade, c(1:11, -1))
cruz_todos$.grupo_ord <- match(cruz_todos$escolaridade_grupo, NIVEIS_ESC_GRUPOS)
cruz_todos <- cruz_todos[order(cruz_todos$ano, cruz_todos$.sexo_ord,
                               cruz_todos$.raca_ord, cruz_todos$.esc_ord), ]

cruzado <- cruz_todos[, c("ano", "sexo", "sexo_nome", "raca", "raca_nome",
                          "escolaridade", "escolaridade_nome",
                          "escolaridade_grupo", "qtd_vinculos",
                          "qtd_vinculos_ativos", "qtd_remun_dezembro",
                          "remun_soma_dezembro_nom", "remun_media_dezembro_nom")]

# Marginais long (uma linha por ano x dimensão x categoria): médias de
# dezembro exatas via soma/contagem dos vínculos com valor.
.marginal <- function(df, var, dimensao, ordem) {
  partes <- lapply(split(df, paste(df$ano, df[[var]], sep = "___")),
                   function(g) {
    q <- sum(g$qtd_remun_dezembro, na.rm = TRUE)
    data.frame(
      ano = g$ano[[1]],
      dimensao = dimensao,
      categoria = as.character(g[[var]][[1]]),
      qtd_vinculos = sum(g$qtd_vinculos),
      qtd_vinculos_ativos = sum(g$qtd_vinculos_ativos),
      remun_media_dezembro_nom = if (q > 0)
        round(sum(g$remun_soma_dezembro_nom, na.rm = TRUE) / q, 2)
      else NA_real_,
      ord = g[[ordem]][[1]],
      stringsAsFactors = FALSE)
  })
  g <- do.call(rbind, partes)
  g <- g[order(g$ano, g$ord), ]
  g$ord <- NULL
  rownames(g) <- NULL
  g
}

uf_todos$.uf_ord <- match(uf_todos$uf, as.integer(names(UF_NOMES)))

marginais <- rbind(
  .marginal(uf_todos, "uf_nome", "UF", ".uf_ord"),
  .marginal(cruz_todos, "sexo_nome", "Gênero", ".sexo_ord"),
  .marginal(cruz_todos, "raca_nome", "Raça/cor", ".raca_ord"),
  .marginal(cruz_todos, "escolaridade_nome", "Escolaridade (RAIS)",
            ".esc_ord"),
  .marginal(cruz_todos, "escolaridade_grupo", "Escolaridade (grupos)",
            ".grupo_ord"))
marginais$ano <- as.integer(marginais$ano)
marginais$qtd_vinculos <- as.integer(marginais$qtd_vinculos)
marginais$qtd_vinculos_ativos <- as.integer(marginais$qtd_vinculos_ativos)

## ---- 7. top 20 CBO no último ano ----------------------------------------------

ano_cbo <- max(anos_int)
cadeia_cbo <- if (ano_cbo >= 2006) etapas_2_0 else cadeia_95
col_cbo <- if (ano_cbo >= 2006) "cnae_2_0_subclasse" else "cnae_95_classe"
criterio_cbo <- sprintf("%s IN (%s)", col_cbo,
                        paste(cadeia_cbo$codigo, collapse = ", "))
cat(sprintf("\nAno %s: top 20 CBO na cadeia sem intermediação (ativos) ... ",
            ano_cbo))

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

## ---- 8. gravação e relatório --------------------------------------------------

arq_detalhe <- "data/saidas/rais_cafe_perfil_cadeia.csv"
arq_resumo <- "data/saidas/rais_cafe_perfil_etapa.csv"
arq_sazonal <- "data/saidas/rais_cafe_perfil_sazonal.csv"
arq_marginais <- "data/saidas/rais_cafe_perfil.csv"
arq_cruzado <- "data/saidas/rais_cafe_perfil_cruzado.csv"
arq_cbo <- "data/saidas/rais_cafe_perfil_cbo.csv"

utils::write.csv(d, arq_detalhe, row.names = FALSE, fileEncoding = "UTF-8")
utils::write.csv(resumo, arq_resumo, row.names = FALSE, fileEncoding = "UTF-8")
utils::write.csv(sazonal, arq_sazonal, row.names = FALSE, fileEncoding = "UTF-8")
utils::write.csv(marginais, arq_marginais, row.names = FALSE,
                 fileEncoding = "UTF-8")
utils::write.csv(cruzado, arq_cruzado, row.names = FALSE,
                 fileEncoding = "UTF-8")
utils::write.csv(cbo, arq_cbo, row.names = FALSE, fileEncoding = "UTF-8")

DBI::dbDisconnect(con)

cat(sprintf(paste0("\n== Cadeia do café sem intermediação, %s a %s ",
                   "(+ %s subclasses do %s) ==\n"),
            min(d$ano), max(d$ano), sum(etapas_2_0$origem == "cafe_cnaes.csv"),
            arq_cnaes))
cat(sprintf("Detalhe  : %s (%s linhas)\n", arq_detalhe, nrow(d)))
cat(sprintf("Resumo   : %s (%s linhas)\n", arq_resumo, nrow(resumo)))
cat(sprintf("Sazonal  : %s (%s linhas)\n", arq_sazonal, nrow(sazonal)))
cat(sprintf("Marginais: %s (%s linhas)\n", arq_marginais, nrow(marginais)))
cat(sprintf("Cruzado  : %s (%s linhas)\n", arq_cruzado, nrow(cruzado)))
cat(sprintf("CBO      : %s (%s linhas, ano %s)\n\n", arq_cbo, nrow(cbo),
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

ano_p <- max(anos_perfil)
cat(sprintf("\nPerfil %s (vínculos | ativos | remun. média dezembro):\n", ano_p))
marg_p <- marginais[marginais$ano == ano_p, ]
for (dm in c("Gênero", "Raça/cor", "Escolaridade (grupos)")) {
  cat(sprintf("\n%s:\n", dm))
  print(marg_p[marg_p$dimensao == dm,
               c("categoria", "qtd_vinculos", "qtd_vinculos_ativos",
                 "remun_media_dezembro_nom")], row.names = FALSE)
}
u <- marg_p[marg_p$dimensao == "UF", ]
u <- u[order(-u$qtd_vinculos_ativos), ]
cat("\nUF (5 maiores, ativos):\n")
print(head(u[, c("categoria", "qtd_vinculos", "qtd_vinculos_ativos",
                 "remun_media_dezembro_nom")], 5), row.names = FALSE)
