# =============================================================================
# extrair_dados.R - Extração de dados das planilhas fonte do Novo CAGED
# =============================================================================
# Lê os 4 arquivos fonte de um mês (tabelas, atípicos, características,
# salário) e devolve uma lista única com tudo organizado, pronto para
# alimentar tanto a planilha de Apresentação (R/atualizar_planilha.R) quanto
# o PPT.
#
# Port de extrair_dados.py (openpyxl). Cada aba da fonte é lida com
# readxl::read_excel(col_types = "list", range ancorado em A1), que
# preserva o tipo de CADA célula (número, texto, data, vazio) e devolve a
# grade completa de linhas x colunas - equivalente ao
# iter_rows(values_only = TRUE) do openpyxl. O "range ancorado em A1" é
# essencial: sem ele o readxl poda colunas vazias à esquerda e desalinha
# as posições das colunas.
#
# `source("R/extrair_dados.R")` apenas carrega as funções (mesmo contrato
# do .py, que é módulo de importação). O ponto de entrada do mês é
# R/atualizar_mes.R.
#
# Uso típico:
#   source("R/extrair_dados.R")
#   dados <- extrair_tudo(
#     "tabelas_Junho_de_2026.xlsx", "202606atipicos.xlsx",
#     "202606caracteristicas.xlsx", "202606salario.xlsx", 2026, 6)
#
# Estrutura devolvida (mesmas chaves do original em Python):
#   $ano $mes $mes_vigente $meses_13 $meses_13_fmt
#   $tabela_5_1 $tabela_5 $tabela_9 $tabela_6_1 $tabela_7_1
#   $tabela_6 $tabela_2 $tabela_1
#   $atipicos_mes $atipicos_acum $caracteristicas $salario
#   (+ $s37_t_cached, injetado por atualizar_mes.R)
#
# Convenção de chaves: dicionários Python com chaves mistas (int/str)
# viram listas nomeadas com chaves sempre character (ex.: 202606 vira
# "202606"). Use .pegar(lista, chave) para consultar.
# =============================================================================

# índice 1 = Janeiro, ..., 12 = Dezembro (meses em R são 1-based)
MESES_PT <- c(
  "Janeiro", "Fevereiro", "Março", "Abril", "Maio", "Junho",
  "Julho", "Agosto", "Setembro", "Outubro", "Novembro", "Dezembro"
)

# Ex.: nome_mes(2026, 6) -> "Junho/2026"
nome_mes <- function(ano, mes) paste0(MESES_PT[as.integer(mes)], "/", ano)

# devolve c(ano, mes) do mês anterior
mes_anterior <- function(ano, mes) {
  if (as.integer(mes) == 1L) c(ano - 1L, 12L) else c(ano, as.integer(mes) - 1L)
}

# Vetor de nomes de mês (mais antigo -> mais recente), incluindo o mês vigente.
# Ex.: ultimos_n_meses(2026, 6, 13) -> c("Junho/2025", ..., "Junho/2026")
ultimos_n_meses <- function(ano, mes, n) {
  meses <- character(0)
  am <- c(ano, as.integer(mes))
  for (i in seq_len(n)) {
    meses <- c(meses, nome_mes(am[1], am[2]))
    am <- mes_anterior(am[1], am[2])
  }
  rev(meses)
}

# ---------------------------------------------------------------------------
# Helpers privados (equivalentes dos _helpers do Python)
# ---------------------------------------------------------------------------

# célula de uma "linha" (lista); NULL se fora da grade
.get <- function(linha, col) {
  if (is.null(linha) || is.null(col) || col > length(linha)) NULL else linha[[col]]
}

# valor presente e não-NA (equivalente ao "x is not None" do Python)
.nn <- function(x) !is.null(x) && length(x) == 1 && !is.na(x)

# numérico válido (equivalente ao isinstance(x, (int, float)))
.eh_num <- function(x) .nn(x) && is.numeric(x)

# inteiro de verdade (equivalente ao isinstance(x, int); readxl devolve double)
.eh_inteiro <- function(x) .eh_num(x) && x == trunc(x)

# lookup tolerante em listas nomeadas (equivalente ao dict.get); a chave é
# sempre convertida para character (chaves numéricas do Python viram texto)
.pegar <- function(lista, chave, padrao = NULL) {
  if (is.null(lista)) return(padrao)
  nms <- names(lista)
  if (is.null(nms)) return(padrao)
  k <- as.character(chave)
  if (k %in% nms) lista[[k]] else padrao
}

# numeric-or-zero: equivalente do "v or 0" do Python para domínio numérico
.num0 <- function(x) if (.eh_num(x)) x else 0

# ---------------------------------------------------------------------------
# Leitura célula a célula (equivalente ao iter_rows(values_only = TRUE))
# ---------------------------------------------------------------------------

# Lê a aba como lista de linhas; cada linha é a lista das células daquela
# linha, cada uma com seu tipo original (vazio vira NA lógico).
.grade_celulas <- function(arquivo, aba) {
  grade <- readxl::read_excel(
    arquivo,
    sheet       = aba,
    col_names   = FALSE,
    col_types   = "list",
    range       = cellranger::cell_limits(c(1L, 1L))
  )
  if (nrow(grade) == 0) return(list())
  lapply(seq_len(nrow(grade)), \(i) lapply(grade, \(coluna) coluna[[i]]))
}

# Varre uma linha de cabeçalho e devolve lista {nome_mes_ou_rotulo: indice_coluna}
# (índices 1-based). sufixo_filtro: se informado (ex.: "sem ajuste"), só inclui
# colunas cujo texto contém o sufixo.
.mapear_colunas_mes <- function(linha_cabecalho, sufixo_filtro = NULL) {
  mapa <- list()
  for (j in seq_along(linha_cabecalho)) {
    v <- linha_cabecalho[[j]]
    if (!.nn(v) || !is.character(v)) next
    if (grepl("/", v, fixed = TRUE) ||
        grepl("Acumulado", v, fixed = TRUE) ||
        grepl("Últimos", v, fixed = TRUE)) {
      if (is.null(sufixo_filtro) || grepl(sufixo_filtro, v, fixed = TRUE)) {
        mapa[[v]] <- j
      }
    }
  }
  mapa
}

# ---------------------------------------------------------------------------
# Fonte: tabelas_<Mês>_de_<Ano>.xlsx (equivalente à classe FonteTabelas)
# ---------------------------------------------------------------------------

# Lê as 8 abas de tabelas de uma vez e devolve a lista com os mesmos nomes
# usados pelo restante do pipeline (tabela_5_1, tabela_5, ...).
ler_fonte_tabelas <- function(caminho) {
  linhas <- list(
    "Tabela 5.1" = .grade_celulas(caminho, "Tabela 5.1"),
    "Tabela 5"   = .grade_celulas(caminho, "Tabela 5"),
    "Tabela 9"   = .grade_celulas(caminho, "Tabela 9"),
    "Tabela 6.1" = .grade_celulas(caminho, "Tabela 6.1"),
    "Tabela 7.1" = .grade_celulas(caminho, "Tabela 7.1"),
    "Tabela 6"   = .grade_celulas(caminho, "Tabela 6"),
    "Tabela 2"   = .grade_celulas(caminho, "Tabela 2"),
    "Tabela 1"   = .grade_celulas(caminho, "Tabela 1")
  )
  list(
    tabela_5_1 = .serie_simples(linhas[["Tabela 5.1"]], col_mes = 2L,
      campos = c("estoque", "adm", "desl", "saldo", "vr")),
    tabela_5 = .serie_simples(linhas[["Tabela 5"]], col_mes = 2L,
      campos = c("estoque", "adm", "desl", "saldo", "vr")),
    tabela_9 = .serie_simples(linhas[["Tabela 9"]], col_mes = 2L,
      campos = c("adm", "desl")),
    tabela_6_1 = .tabela_6_1(linhas[["Tabela 6.1"]]),
    tabela_7_1 = .tabela_7_1(linhas[["Tabela 7.1"]]),
    tabela_6 = .matriz_por_grupo(linhas[["Tabela 6"]], linha_cabecalho = 5L,
      sufixo_filtro = "sem ajuste", campos = c("adm", "desl", "saldo", "vr")),
    tabela_2 = .matriz_por_grupo(linhas[["Tabela 2"]], linha_cabecalho = 5L,
      sufixo_filtro = "sem ajuste", campos = c("adm", "desl", "saldo", "vr")),
    tabela_1 = .matriz_por_grupo(linhas[["Tabela 1"]], linha_cabecalho = 5L,
      sufixo_filtro = "sem ajuste", campos = c("adm", "desl", "saldo", "vr"))
  )
}

# Para abas tipo Tabela 5.1 / Tabela 5 / Tabela 9, que têm uma linha por mês
# (não uma matriz mês x grupo). col_mes é 1-based (coluna do nome do mês);
# campos são as colunas seguintes, na ordem.
.serie_simples <- function(linhas, col_mes, campos) {
  saida <- list()
  for (linha in linhas) {
    mes <- .get(linha, col_mes)
    if (.nn(mes) && !identical(mes, "Mês")) {
      bloco <- list()
      for (i in seq_along(campos)) {
        bloco[[campos[i]]] <- .get(linha, col_mes + i)
      }
      saida[[as.character(mes)]] <- bloco
    }
  }
  saida
}

# Para abas matriciais (Tabela 6.1, 7.1, 6, 2, 1): uma linha por grupo/UF,
# blocos de N colunas por mês. Devolve
# {rotulo: {mes_ou_rotulo_coluna: {campo: valor}}}.
# linha_cabecalho é 1-based (linha que contém os nomes dos meses); os dados
# começam duas linhas abaixo dela. col_rotulo é 1-based.
.matriz_por_grupo <- function(linhas, linha_cabecalho, col_rotulo = 2L,
                              sufixo_filtro = NULL,
                              campos = c("estoque", "adm", "desl", "saldo", "vr")) {
  resultado <- list()
  if (length(linhas) < linha_cabecalho) return(resultado)
  cabecalho <- linhas[[linha_cabecalho]]
  mapa_col <- .mapear_colunas_mes(cabecalho, sufixo_filtro)

  inicio <- linha_cabecalho + 2L
  if (length(linhas) < inicio) return(resultado)
  for (ri in inicio:length(linhas)) {
    linha <- linhas[[ri]]
    rotulo <- .get(linha, col_rotulo)
    if (!.nn(rotulo) || !is.character(rotulo) || !nzchar(rotulo)) next
    if (startsWith(rotulo, "*") || grepl("Fonte:", rotulo, fixed = TRUE)) next
    bloco <- list()
    for (nome_col in names(mapa_col)) {
      idx <- mapa_col[[nome_col]]
      campos_bloco <- list()
      for (i in seq_along(campos)) {
        campos_bloco[[campos[i]]] <- .get(linha, idx + i - 1L)
      }
      bloco[[nome_col]] <- campos_bloco
    }
    resultado[[rotulo]] <- bloco
  }
  resultado
}

# O bloco "Acumulado do Ano" tem só 4 colunas (adm, desl, saldo, vr), sem a
# coluna de Estoque que os blocos mensais têm. Por isso precisa ser extraído
# separadamente, sem reaproveitar o deslocamento de 5 campos.
.normalizar_chave_acum <- function(resultado, linhas, linha_cabecalho, col_rotulo = 2L) {
  if (length(linhas) < linha_cabecalho) return(resultado)
  cabecalho <- linhas[[linha_cabecalho]]
  col_acum <- NULL
  for (j in seq_along(cabecalho)) {
    v <- cabecalho[[j]]
    if (.nn(v) && is.character(v) && startsWith(v, "Acumulado do Ano")) {
      col_acum <- j
      break
    }
  }
  if (is.null(col_acum)) return(resultado)

  inicio <- linha_cabecalho + 2L
  if (length(linhas) < inicio) return(resultado)
  for (ri in inicio:length(linhas)) {
    linha <- linhas[[ri]]
    rotulo <- .get(linha, col_rotulo)
    ch <- if (.nn(rotulo) && is.character(rotulo)) rotulo else NULL
    if (is.null(ch) || !(ch %in% names(resultado))) next
    resultado[[ch]]$acum <- list(
      adm   = .get(linha, col_acum),
      desl  = .get(linha, col_acum + 1L),
      saldo = .get(linha, col_acum + 2L),
      vr    = .get(linha, col_acum + 3L)
    )
  }
  resultado
}

# Com ajustes, por grupamento. campos: estoque, adm, desl, saldo, vr
.tabela_6_1 <- function(linhas) {
  r <- .matriz_por_grupo(linhas, linha_cabecalho = 5L)
  .normalizar_chave_acum(r, linhas, linha_cabecalho = 5L)
}

# Com ajustes, por UF. campos: estoque, adm, desl, saldo, vr
.tabela_7_1 <- function(linhas) {
  r <- .matriz_por_grupo(linhas, linha_cabecalho = 5L)
  .normalizar_chave_acum(r, linhas, linha_cabecalho = 5L)
}

# ---------------------------------------------------------------------------
# Fonte: <AAAAMM>atipicos.xlsx (equivalente à classe FonteAtipicos)
# ---------------------------------------------------------------------------

# {codigo_aaaamm: {tipicos_adm, tipicos_desl, tipicos_saldo}}
# Nota: o nome 'tipicos_*' aqui se refere às colunas 4,5,6 da fonte
# (tipo = 1 = NÃO típicos). Mantido o nome usado no restante do pipeline
# por compatibilidade; ver uso em atualizar_planilha.R.
atipicos_por_competencia <- function(caminho) {
  linhas <- .grade_celulas(caminho, "Sheet1")
  saida <- list()
  for (linha in linhas) {
    cod <- .get(linha, 1L)
    if (.eh_inteiro(cod)) {
      saida[[as.character(cod)]] <- list(
        tipicos_adm    = .get(linha, 5L),
        tipicos_desl   = .get(linha, 6L),
        tipicos_saldo  = .get(linha, 7L)
      )
    }
  }
  saida
}

# Soma jan..mes_ate do ano informado (campo 'não típicos' = tipo 1).
atipicos_acumulado_ano <- function(caminho, ano, mes_ate) {
  dados <- atipicos_por_competencia(caminho)
  acc <- list(adm = 0, desl = 0, saldo = 0)
  for (m in seq_len(as.integer(mes_ate))) {
    cod <- ano * 100 + m
    v <- .pegar(dados, cod, list())
    acc$adm   <- acc$adm   + .num0(.pegar(v, "tipicos_adm"))
    acc$desl  <- acc$desl  + .num0(.pegar(v, "tipicos_desl"))
    acc$saldo <- acc$saldo + .num0(.pegar(v, "tipicos_saldo"))
  }
  acc
}

# ---------------------------------------------------------------------------
# Fonte: <AAAAMM>caracteristicas.xlsx (equivalente à classe FonteCaracteristicas)
# ---------------------------------------------------------------------------

# dimensão -> coluna (1-based) na aba Sheet1 da fonte
.DIMENSOES <- c(
  sexo          = 2L,
  faixaetaria   = 3L,
  faixasalarial = 4L,
  raca          = 5L,
  deficiencia   = 6L,
  instrucao     = 7L
)

# Devolve {dimensao: {mes: {codigo: c(adm, desl, saldo)},
#                     acum: {codigo: c(adm, desl, saldo)}}}
# mes = mês vigente (acumulado é janeiro..mes_vigente do mesmo ano).
caracteristicas_agregadas <- function(caminho, ano, mes) {
  linhas <- .grade_celulas(caminho, "Sheet1")
  cod_mes <- ano * 100 + as.integer(mes)
  cods_acum <- vapply(seq_len(as.integer(mes)), \(m) ano * 100 + m, numeric(1))

  dims <- list()
  for (dm in names(.DIMENSOES)) {
    dims[[dm]] <- list(mes = list(), acum = list())
  }

  for (linha in linhas) {
    comp <- .get(linha, 1L)
    if (!.eh_inteiro(comp)) next
    adm    <- .num0(.get(linha, 8L))
    desl   <- .num0(.get(linha, 9L))
    saldo  <- .num0(.get(linha, 10L))
    for (dm in names(.DIMENSOES)) {
      chave <- .get(linha, .DIMENSOES[[dm]])
      if (!.nn(chave)) next
      ch <- as.character(chave)
      if (comp == cod_mes) {
        atual <- .pegar(dims[[dm]]$mes, ch, c(0, 0, 0))
        dims[[dm]]$mes[[ch]] <- atual + c(adm, desl, saldo)
      }
      if (comp %in% cods_acum) {
        atual <- .pegar(dims[[dm]]$acum, ch, c(0, 0, 0))
        dims[[dm]]$acum[[ch]] <- atual + c(adm, desl, saldo)
      }
    }
  }
  dims
}

# ---------------------------------------------------------------------------
# Fonte: <AAAAMM>salario.xlsx (equivalente à classe FonteSalario)
# ---------------------------------------------------------------------------

# {nome_aba: {chave: valor}} - chave pode ser texto (sexo/UF nome) ou código.
# Chaves sempre character (ver nota no cabeçalho).
salario_todas_abas <- function(caminho) {
  rotulos_cabecalho <- c(
    "tipomovimentaçãoagregadacódigo", "sexo", "atípicos",
    "grandegrupamento", "uf", "região"
  )
  abas <- readxl::excel_sheets(caminho)
  saida <- list()
  for (aba in abas) {
    linhas <- .grade_celulas(caminho, aba)
    d <- list()
    for (linha in linhas) {
      chave <- .get(linha, 1L)
      if (!.nn(chave)) next
      if (is.character(chave) && chave %in% rotulos_cabecalho) next
      d[[as.character(chave)]] <- .get(linha, 2L)
    }
    saida[[aba]] <- d
  }
  saida
}

# ---------------------------------------------------------------------------
# Ponto de entrada único
# ---------------------------------------------------------------------------

# Lê os 4 arquivos fonte de um mês e devolve a lista consolidada, pronta
# para uso em atualizar_planilha.R (e no PPT).
extrair_tudo <- function(caminho_tabelas, caminho_atipicos,
                         caminho_caracteristicas, caminho_salario,
                         ano, mes) {
  mes_vigente <- nome_mes(ano, mes)
  meses_13 <- ultimos_n_meses(ano, mes, 13)  # usado em S22/S23/S27/S28/S29/S30/S43
  # "Junho/2025" -> "2025/06"
  meses_13_fmt <- vapply(meses_13, \(m) {
    partes <- strsplit(m, "/", fixed = TRUE)[[1]]
    sprintf("%s/%02d", partes[2], which(MESES_PT == partes[1]))
  }, character(1))

  tab <- ler_fonte_tabelas(caminho_tabelas)

  atipicos_mes <- .pegar(atipicos_por_competencia(caminho_atipicos), ano * 100 + mes, list())

  list(
    ano = ano,
    mes = as.integer(mes),
    mes_vigente = mes_vigente,
    meses_13 = meses_13,
    meses_13_fmt = meses_13_fmt,

    tabela_5_1 = tab$tabela_5_1,
    tabela_5 = tab$tabela_5,
    tabela_9 = tab$tabela_9,
    tabela_6_1 = tab$tabela_6_1,
    tabela_7_1 = tab$tabela_7_1,
    tabela_6 = tab$tabela_6,
    tabela_2 = tab$tabela_2,
    tabela_1 = tab$tabela_1,

    atipicos_mes = atipicos_mes,
    atipicos_acum = atipicos_acumulado_ano(caminho_atipicos, ano, mes),

    caracteristicas = caracteristicas_agregadas(caminho_caracteristicas, ano, mes),

    salario = salario_todas_abas(caminho_salario)
  )
}
