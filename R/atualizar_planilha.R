# =============================================================================
# atualizar_planilha.R - Atualização da planilha de Apresentação do Novo CAGED
# =============================================================================
# Port de atualizar_planilha.py (openpyxl) para R/openxlsx2.
#
# Atualiza a planilha "Apresentação_<Mês>_de_<Ano>_gráficos_e_tabelas.xlsx" a
# partir da lista produzida por extrair_tudo() (R/extrair_dados.R).
#
# Recebe a planilha do MÊS ANTERIOR já preenchida (copiada para o mês vigente
# antes de chamar este script) e atualiza aba a aba.
#
# Convenção: todas as funções recebem `wb` (Workbook openxlsx2, não read-only)
# e `d` (lista de extrair_tudo) e modificam `wb` in-place. Onde o Python
# recebia o `ws` de uma aba, aqui a função recebe `wb` + nome da `aba`.
#
# Dependências: source("R/extrair_dados.R") fornece .pegar()/.nn()/.eh_num()/
# .eh_inteiro()/.num0()/nome_mes()/MESES_PT. Pacote exigido: openxlsx2.
#
# Uso típico (o ponto de entrada do mês é R/atualizar_mes.R):
#   source("R/extrair_dados.R"); source("R/atualizar_planilha.R")
#   wb <- openxlsx2::wb_load(planilha_anterior_copiada)
#   atualizar_planilha(wb, dados, deflator, requerentes)
#   openxlsx2::wb_save(wb, caminho)
#
# Notas do port (openpyxl -> openxlsx2), todas verificadas experimentalmente:
# - Índices de linha/coluna são 1-based nos dois (ws.cell(row, col)).
# - Escrita: .set_celula() roteia para wb$add_data()/wb$add_formula()
#   (fórmula SEM "=" no openxlsx2; string que começa com "=" vira fórmula).
#   Date ganha numfmt de data automaticamente. Overwrites são limpos.
# - Leitura em lote: .valores() = wb_to_df(col_names = FALSE,
#   show_formula = TRUE) - colunas por LETRA, rownames por linha (chr), datas
#   viram texto "AAAA-MM-DD" (daí .eh_data()/.como_data()), fórmulas como
#   texto SEM "=". Snapshot do estado em memória: NUNCA cachear através de
#   escritas que afetam as células lidas.
# - Leitura célula a célula (paridade ws.cell().value do openpyxl):
#   .ler_celula() - fórmula devolve "=...", shared string/inlineStr devolvem
#   texto puro, número devolve numeric, célula ausente devolve NA.
# - Merged cells: .ancora_merge() redireciona a escrita para a célula-mestre
#   (equivalente ao sv() do Python).
# - insert_rows: openxlsx2 não tem equivalente; .inserir_linha() desloca cc +
#   row_attr + dimension (e merges abaixo da linha), SEM ajustar o texto das
#   fórmulas - mesma semântica do openpyxl insert_rows.
#
# Código morto do original (NÃO portado, documentado por paridade):
# _trocar_datas_genericas(), _adicionar_coluna_serie(), label() da S38,
# leituras t_antiga_l7/j_antiga_l6 da S37, try/except do sv(), import
# openpyxl da s11, parâmetro meses_13 de _deflacionar_e_adicionar().
# =============================================================================

# Rótulos curtos usados em algumas abas -> nome completo da fonte (Tabela 6.1)
MAPA_GRUPAMENTO <- c(
  "Comércio" = "Comércio; reparação de veículos automotores e motocicletas",
  "Agropecuária" = "Agricultura, pecuária, produção florestal, pesca e aquicultura",
  "Indústria" = "Indústria geral",
  "Não identificado" = "Não identificado***"
)

# Traduz rótulos curtos usados em algumas abas para o nome completo da fonte.
.norm <- function(rotulo_curto) {
  r <- MAPA_GRUPAMENTO[as.character(rotulo_curto)]
  if (is.na(r)) as.character(rotulo_curto) else r
}

# S18/S19: linha de cada código de característica (chave "mes" = mês vigente)
MAPA_S18 <- list(
  sexo          = list("1" = 7, "3" = 8),
  instrucao     = list("1" = 10, "2" = 11, "3" = 12, "4" = 13, "5" = 14, "6" = 15, "7" = 16, "9" = 17),
  faixaetaria   = list("1" = 19, "2" = 20, "3" = 21, "4" = 23, "5" = 24, "6" = 25, "7" = 26),
  deficiencia   = list("0" = 28, "1" = 29, "2" = 30, "3" = 31, "4" = 32, "5" = 33, "6" = 34),
  raca          = list("1" = 36, "2" = 37, "3" = 38, "4" = 39, "5" = 40, "6" = 41, "9" = 42),
  faixasalarial = list("1" = 44, "2" = 45, "3" = 46, "4" = 47, "5" = 48, "6" = 49, "7" = 50, "9" = 51)
)
LINHA_30MAIS_S18 <- 22

# S34: igual à S18, deslocada 1 linha (chave "acum" = acumulado do ano).
# cod=9 (instrução "Não Identificado") omitido: linha 17 é merge do rótulo
# 'Faixa Etária' e sv() redireciona indevidamente.
MAPA_S34 <- list(
  sexo          = list("1" = 7, "3" = 8),
  instrucao     = list("1" = 10, "2" = 11, "3" = 12, "4" = 13, "5" = 14, "6" = 15, "7" = 16),
  faixaetaria   = list("1" = 18, "2" = 19, "3" = 20, "4" = 22, "5" = 23, "6" = 24, "7" = 25),
  deficiencia   = list("0" = 27, "1" = 28, "2" = 29, "3" = 30, "4" = 31, "5" = 32, "6" = 33),
  raca          = list("1" = 35, "2" = 36, "3" = 37, "4" = 38, "5" = 39, "6" = 40, "9" = 41),
  faixasalarial = list("1" = 43, "2" = 44, "3" = 45, "4" = 46, "5" = 47, "6" = 48, "7" = 49, "9" = 50)
)
LINHA_30MAIS_S34 <- 21

# Código IBGE (como TEXTO: chaves de d$salario$UF são character) por UF
UF_CODIGO_IBGE <- c(
  "Rondônia" = "11", "Acre" = "12", "Amazonas" = "13", "Roraima" = "14",
  "Pará" = "15", "Amapá" = "16", "Tocantins" = "17", "Maranhão" = "21",
  "Piauí" = "22", "Ceará" = "23", "Rio Grande do Norte" = "24",
  "Paraíba" = "25", "Pernambuco" = "26", "Alagoas" = "27", "Sergipe" = "28",
  "Bahia" = "29", "Minas Gerais" = "31", "Espírito Santo" = "32",
  "Rio de Janeiro" = "33", "São Paulo" = "35", "Paraná" = "41",
  "Santa Catarina" = "42", "Rio Grande do Sul" = "43",
  "Mato Grosso do Sul" = "50", "Mato Grosso" = "51", "Goiás" = "52",
  "Distrito Federal" = "53"
)
REGIAO_CODIGO <- c(
  "Norte" = "1", "Nordeste" = "2", "Sudeste" = "3", "Sul" = "4",
  "Centro-Oeste" = "5"
)

# ---------------------------------------------------------------------------
# Núcleo openxlsx2 (equivalente dos helpers de célula do openpyxl)
# ---------------------------------------------------------------------------

# colunas do cc são character com "" para vazio; garante texto sem NA
.txt <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x)) "" else as.character(x)
}

# número da coluna (1-based) -> letra(s): 1 = "A", 27 = "AA", 52 = "AZ"
.col_letra <- function(n) {
  n <- as.integer(n)
  if (n < 1) stop("índice de coluna inválido: ", n)
  if (n <= 26) return(LETTERS[n])
  paste0(.col_letra((n - 1) %/% 26), LETTERS[((n - 1) %% 26) + 1])
}

# letra(s) -> número da coluna (1-based): "AZ" = 52
.col_int <- function(letra) {
  soma <- 0L
  for (ch in strsplit(toupper(letra), "")[[1]]) {
    soma <- soma * 26L + match(ch, LETTERS)
  }
  soma
}

# índice (1-based) da aba no workbook; erro claro se a aba não existe
.indice_aba <- function(wb, aba) {
  idx <- which(wb$sheet_names == aba)
  if (length(idx) == 0) stop("aba inexistente: ", aba)
  idx
}

# objeto worksheet da aba
.ws <- function(wb, aba) wb$worksheets[[.indice_aba(wb, aba)]]

# refs "A1:B2" de todos os merges da aba
.refs_merge <- function(wb, aba) {
  mg <- .ws(wb, aba)$mergeCells
  if (length(mg) == 0) return(character(0))
  txt <- paste(mg, collapse = "")
  unlist(regmatches(txt, gregexpr("[A-Z]+[0-9]+:[A-Z]+[0-9]+", txt)))
}

# célula-mestre (âncora) do merge que contém (row, col); se ninguém cobre,
# devolve as próprias coordenadas. Equivalente ao redirecionamento do sv().
.ancora_merge <- function(wb, aba, row, col) {
  row <- as.integer(row)
  col <- as.integer(col)
  for (ref in .refs_merge(wb, aba)) {
    rc <- openxlsx2::dims_to_rowcol(ref)
    r_min <- min(as.integer(rc$row))
    r_max <- max(as.integer(rc$row))
    c_min <- min(.col_int(rc$col))
    c_max <- max(.col_int(rc$col))
    if (r_min <= row && row <= r_max && c_min <= col && col <= c_max) {
      return(c(r_min, c_min))
    }
  }
  c(row, col)
}

# ---------------------------------------------------------------------------
# Helpers de data (wb_to_df devolve datas como texto "AAAA-MM-DD")
# ---------------------------------------------------------------------------

.eh_data <- function(v) {
  inherits(v, "Date") || (is.character(v) && length(v) == 1 &&
    grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", v))
}

.como_data <- function(v) {
  if (inherits(v, "Date")) return(v)
  if (is.character(v) && length(v) == 1 &&
      grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", v)) return(as.Date(v))
  v
}

# primeiro dia do mês/ano indicados
.data_de <- function(ano, mes) {
  as.Date(sprintf("%04d-%02d-01", as.integer(ano), as.integer(mes)))
}

.ano_de <- function(x) as.integer(format(x, "%Y"))

# ATENÇÃO: %m (mês), nunca %M (minuto)
.mes_de <- function(x) as.integer(format(x, "%m"))

# ---------------------------------------------------------------------------
# Leitura
# ---------------------------------------------------------------------------

# Snapshot da aba como data.frame: colunas por LETRA (colnames), linhas por
# número (rownames, chr), fórmulas como texto SEM "=", datas como texto
# "AAAA-MM-DD". Cada chamada reflete o estado atual em memória.
.valores <- function(wb, aba) {
  openxlsx2::wb_to_df(wb, sheet = aba, col_names = FALSE, show_formula = TRUE)
}

# célula (row, col) do snapshot de .valores(); NA se fora da grade
.pegar_valor <- function(val, r, c) {
  r_ch <- as.character(as.integer(r))
  letra <- .col_letra(c)
  if (!(r_ch %in% rownames(val)) || !(letra %in% colnames(val))) return(NA)
  v <- val[[r_ch, letra]]
  if (length(v) > 1) v[[1]] else v
}

# Extrai o texto de um snippet XML de shared string / inlineStr.
# Rich text (<si><r><t>a</t></r><r><t>b</t></r></si>) tem vários <t>: concatena.
.texto_shared <- function(xml) {
  xml <- .txt(xml)
  if (!nzchar(xml)) return("")
  pedacos <- regmatches(xml, gregexpr("<t[^>]*>[^<]*</t>", xml))[[1]]
  if (length(pedacos) == 0) return("")
  pedacos <- gsub("<t[^>]*>|</t>", "", pedacos)
  # unescape básico de entidades (&amp; por último, para não re-decodificar)
  pedacos <- gsub("&lt;", "<", pedacos, fixed = TRUE)
  pedacos <- gsub("&gt;", ">", pedacos, fixed = TRUE)
  pedacos <- gsub("&quot;", '"', pedacos, fixed = TRUE)
  pedacos <- gsub("&apos;", "'", pedacos, fixed = TRUE)
  pedacos <- gsub("&amp;", "&", pedacos, fixed = TRUE)
  paste(pedacos, collapse = "")
}

# Leitura exata de UMA célula, direto do cc (paridade ws.cell().value do
# openpyxl com data_only = FALSE):
#   fórmula presente  -> "=FORMULA" (com "=")
#   shared string (t="s", v = índice 0-based) -> texto de wb$sharedStrings
#   inlineStr         -> texto do XML em cc$is
#   demais            -> as.numeric(v) (NA se vazio)
#   célula ausente    -> NA
.ler_celula <- function(wb, aba, row, col) {
  cc <- .ws(wb, aba)$sheet_data$cc
  if (!nrow(cc)) return(NA)
  ref <- paste0(.col_letra(col), as.integer(row))
  idx <- which(cc$r == ref)
  if (length(idx) == 0) return(NA)
  idx <- idx[1]
  f <- .txt(cc$f[idx])
  if (nzchar(f)) return(paste0("=", f))
  c_t <- .txt(cc$c_t[idx])
  if (identical(c_t, "s")) {
    ss <- wb$sharedStrings
    if (length(ss) == 0) return(NA)
    i <- suppressWarnings(as.integer(.txt(cc$v[idx])))
    if (is.na(i) || i < 0 || i >= length(ss)) return("")
    .texto_shared(ss[i + 1])
  } else if (identical(c_t, "inlineStr")) {
    .texto_shared(cc$is[idx])
  } else {
    v <- .txt(cc$v[idx])
    if (!nzchar(v)) return(NA)
    suppressWarnings(as.numeric(v))
  }
}

# rótulo presente (equivalente ao "if rotulo:" do Python)
.rotulo_ok <- function(v) {
  !is.null(v) && length(v) == 1 && !is.na(v) &&
    !(is.character(v) && !nzchar(v))
}

# ---------------------------------------------------------------------------
# Escrita
# ---------------------------------------------------------------------------

# Escrita direta numa célula (SEM redirecionamento de merge):
#   NULL/vazio/NA        -> limpa a célula
#   string com "="       -> fórmula (openxlsx2 guarda SEM "=")
#   demais (número, texto, Date) -> valor (Date ganha numfmt de data)
.set_celula <- function(wb, aba, row, col, val) {
  dims <- openxlsx2::rowcol_to_dims(as.integer(row), as.integer(col))
  if (is.null(val) || length(val) == 0 || (length(val) == 1 && is.na(val))) {
    .limpar_celula(wb, aba, row, col)
  } else if (is.character(val) && startsWith(val, "=")) {
    wb$add_formula(aba, x = sub("^=", "", val), dims = dims)
  } else {
    wb$add_data(aba, x = val, dims = dims)
  }
}

# Remove a célula do cc (valor e estilo); persiste após wb_save
.limpar_celula <- function(wb, aba, row, col) {
  ws <- .ws(wb, aba)
  ref <- paste0(.col_letra(col), as.integer(row))
  cc <- ws$sheet_data$cc
  if (nrow(cc) && any(cc$r == ref)) {
    ws$sheet_data$cc <- cc[cc$r != ref, , drop = FALSE]
  }
  invisible(NULL)
}

# id de estilo (c_s) da célula; NULL se ausente ou sem estilo
# (equivalente ao cell.has_style do openpyxl)
.estilo_celula <- function(wb, aba, row, col) {
  cc <- .ws(wb, aba)$sheet_data$cc
  if (!nrow(cc)) return(NULL)
  idx <- which(cc$r == paste0(.col_letra(col), as.integer(row)))
  if (length(idx) == 0) return(NULL)
  s <- .txt(cc$c_s[idx[1]])
  if (nzchar(s)) s else NULL
}

# aplica o id de estilo à célula; cria célula vazia se ela não existir
.definir_estilo <- function(wb, aba, row, col, estilo) {
  if (is.null(estilo)) return(invisible(NULL))
  ws <- .ws(wb, aba)
  ref <- paste0(.col_letra(col), as.integer(row))
  idx <- which(ws$sheet_data$cc$r == ref)
  if (length(idx) == 0) {
    wb$add_data(aba, x = "", dims = openxlsx2::rowcol_to_dims(as.integer(row), as.integer(col)))
    idx <- which(ws$sheet_data$cc$r == ref)
    if (length(idx) == 0) return(invisible(NULL))
  }
  cc <- ws$sheet_data$cc
  cc$c_s[idx[1]] <- as.character(estilo)
  ws$sheet_data$cc <- cc
  invisible(NULL)
}

# copia o estilo da célula origem para o destino (só se a origem tem estilo;
# equivalente ao "if src.has_style: tgt._style = copy(src._style)")
.copiar_estilo <- function(wb, aba, row, col, row_orig, col_orig) {
  s <- .estilo_celula(wb, aba, row_orig, col_orig)
  if (!is.null(s)) .definir_estilo(wb, aba, row, col, s)
}

# Set value respeitando merged cells (escreve na célula-mestre).
sv <- function(wb, aba, row, col, val) {
  anc <- .ancora_merge(wb, aba, row, col)
  .set_celula(wb, aba, anc[1], anc[2], val)
}

# ---------------------------------------------------------------------------
# Varreduras de última linha/coluna (range start..max-1, como no Python)
# ---------------------------------------------------------------------------

ultima_linha <- function(wb, aba, col, max_row = 300, start = 1) {
  val <- .valores(wb, aba)
  last <- start
  for (r in start:(max_row - 1)) {
    v <- .pegar_valor(val, r, col)
    if (.rotulo_ok(v)) last <- r
  }
  last
}

ultima_coluna <- function(wb, aba, row, max_col = 40, start = 1) {
  val <- .valores(wb, aba)
  last <- start
  for (c in start:(max_col - 1)) {
    v <- .pegar_valor(val, row, c)
    if (.rotulo_ok(v)) last <- c
  }
  last
}

# ---------------------------------------------------------------------------
# Inserção de linha (equivalente ao ws.insert_rows(linha) do openpyxl)
# ---------------------------------------------------------------------------

# O escritor do openxlsx2 só emite linhas presentes em row_attr, e não existe
# insert nativo que mantenha o cc consistente. Este helper:
#   1. desloca as células do cc (row_r, r, key) das linhas >= linha;
#   2. desloca as entradas de row_attr (r >= linha) e reatribui rownames;
#   3. completa row_attr para toda linha do cc que não tem entrada;
#   4. soma 1 ao max-row da dimension;
#   5. desloca merges cuja âncora está em linha >= linha.
# NÃO ajusta o texto das fórmulas (mesma semântica do openpyxl insert_rows).
.inserir_linha <- function(wb, aba, linha) {
  ws <- .ws(wb, aba)

  # 1. cc: desloca células de linhas >= linha
  cc <- ws$sheet_data$cc
  if (nrow(cc)) {
    for (i in seq_len(nrow(cc))) {
      rr <- as.integer(cc$row_r[i])
      if (rr >= linha) {
        nova <- rr + 1L
        cc$row_r[i] <- as.character(nova)
        cc$r[i] <- paste0(cc$c_r[i], nova)
        cc$key[i] <- as.character(as.integer(cc$key[i]) + 16384L)
      }
    }
    ws$sheet_data$cc <- cc
  }

  # 2. row_attr: desloca r >= linha e reatribui rownames
  ra <- ws$sheet_data$row_attr
  if (is.data.frame(ra) && nrow(ra)) {
    rn <- as.integer(ra$r)
    rn[rn >= linha] <- rn[rn >= linha] + 1L
    ra$r <- as.character(rn)
    rownames(ra) <- rn
    ws$sheet_data$row_attr <- ra
  }

  # 3. completa rows do cc sem entrada em row_attr (senão o save descarta)
  ra <- ws$sheet_data$row_attr
  faltantes <- setdiff(unique(ws$sheet_data$cc$row_r), ra$r)
  if (length(faltantes)) {
    novos <- ra[rep(1, length(faltantes)), , drop = FALSE]
    for (j in names(novos)) novos[[j]] <- ""
    novos$r <- faltantes
    rownames(novos) <- faltantes
    ra <- rbind(ra, novos)
    ra <- ra[order(as.integer(ra$r)), , drop = FALSE]
    ws$sheet_data$row_attr <- ra
  }

  # 4. dimension: soma 1 no max-row
  d <- ws$dimension
  if (length(d) && nzchar(d)) {
    m <- regmatches(d, regexpr('ref="([^"]+)"', d))
    if (length(m)) {
      ref <- sub('ref="([^"]+)"', "\\1", m)
      partes <- strsplit(ref, ":")[[1]]
      if (length(partes) == 1) partes <- c(partes, partes)
      m2 <- regmatches(partes[2], regexpr("([A-Z]+)([0-9]+)", partes[2]))
      if (length(m2)) {
        letras <- sub("([A-Z]+)([0-9]+)", "\\1", m2)
        num <- as.integer(sub("([A-Z]+)([0-9]+)", "\\2", m2))
        ws$dimension <- sprintf('<dimension ref="%s:%s%d"/>', partes[1], letras, num + 1L)
      }
    }
  }

  # 5. merges com âncora em linha >= linha descem 1
  mg <- ws$mergeCells
  if (length(mg)) {
    refs <- .refs_merge(wb, aba)
    if (length(refs)) {
      for (j in seq_along(refs)) {
        ref <- refs[j]
        pr <- strsplit(ref, ":")[[1]]
        r_min <- as.integer(sub("^[A-Z]+", "", pr[1]))
        if (r_min >= linha) {
          pr_novo <- vapply(pr, \(p) {
            paste0(sub("[0-9]+$", "", p), as.integer(sub("^[A-Z]+", "", p)) + 1L)
          }, character(1))
          ref_nova <- paste(pr_novo, collapse = ":")
          mg[j] <- sub('ref="[^"]+"', paste0('ref="', ref_nova, '"'), mg[j])
        }
      }
      ws$mergeCells <- mg
    }
  }
  invisible(NULL)
}

# ═════════════════════════════════════════════════════════════════════════════
# S4/S5, S6 - SEMPRE reescritas do zero (há ajustes retroativos todo mês)
# ═════════════════════════════════════════════════════════════════════════════

# Reescreve a série inteira (13 meses) com os valores mais recentes da
# Tabela 5.1, pois meses anteriores recebem ajustes a cada divulgação.
atualizar_s4_s5_s6 <- function(wb, d) {
  tab51 <- .pegar(d, "tabela_5_1")
  meses <- .pegar(d, "meses_13")

  aba <- "S4 e S5"
  linha_inicio <- 9  # primeira linha de dados (ver estrutura observada)
  for (i in seq_along(meses)) {
    r <- linha_inicio + i - 1
    v <- .pegar(tab51, meses[i], list())
    sv(wb, aba, r, 2, meses[i])
    sv(wb, aba, r, 3, .pegar(v, "adm"))
    sv(wb, aba, r, 4, .pegar(v, "desl"))
    sv(wb, aba, r, 5, .pegar(v, "saldo"))
  }

  aba <- "S6"
  linha_inicio <- 4
  for (i in seq_along(meses)) {
    r <- linha_inicio + i - 1
    v <- .pegar(tab51, meses[i], list())
    sv(wb, aba, r, 1, meses[i])
    sv(wb, aba, r, 2, .pegar(v, "estoque"))
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S7 - requerentes do seguro-desemprego (valor manual)
# ═════════════════════════════════════════════════════════════════════════════

atualizar_s7 <- function(wb, d, requerentes) {
  if (is.null(requerentes)) return(invisible(NULL))
  aba <- "S7"
  last <- ultima_linha(wb, aba, 1, start = 2)
  r <- last + 1
  sv(wb, aba, r, 1, sprintf("%d/%02d", .pegar(d, "ano"), .pegar(d, "mes")))
  sv(wb, aba, r, 2, requerentes)
  invisible(NULL)
}

# ═════════════════════════════════════════════════════════════════════════════
# S8 - estoque típicos/não típicos (C5/C7, e F7 soma em F5... conforme guia)
# ═════════════════════════════════════════════════════════════════════════════

atualizar_s8 <- function(wb, d) {
  aba <- "S8"
  total <- .pegar(.pegar(.pegar(d, "tabela_6_1"), "Total"), .pegar(d, "mes_vigente"))
  partes <- strsplit(.pegar(d, "mes_vigente"), "/", fixed = TRUE)[[1]]
  # C4: texto do mês vigente (ex: "CAGEDJunho 2026*")
  sv(wb, aba, 4, 3, paste0("CAGED", partes[1], " ", partes[2], "*"))
  sv(wb, aba, 5, 3, .pegar(total, "estoque"))             # C5: estoque do mês vigente
  sv(wb, aba, 7, 6, .pegar(.pegar(d, "atipicos_acum"), "saldo"))  # F7: saldo acum. não típicos
}

# ═════════════════════════════════════════════════════════════════════════════
# S9 - admissões/desligamentos/saldo, típicos x não típicos, MÊS vigente
# ═════════════════════════════════════════════════════════════════════════════

atualizar_s9 <- function(wb, d) {
  aba <- "S9"
  total <- .pegar(.pegar(.pegar(d, "tabela_6_1"), "Total"), .pegar(d, "mes_vigente"))
  at <- .pegar(d, "atipicos_mes")

  ta <- .pegar(total, "adm"); td <- .pegar(total, "desl"); ts <- .pegar(total, "saldo")
  nta <- .num0(.pegar(at, "tipicos_adm"))
  ntd <- .num0(.pegar(at, "tipicos_desl"))
  nts <- .num0(.pegar(at, "tipicos_saldo"))

  sv(wb, aba, 5, 2, ta); sv(wb, aba, 5, 3, td); sv(wb, aba, 5, 4, ts)
  sv(wb, aba, 6, 2, ta - nta); sv(wb, aba, 6, 3, td - ntd); sv(wb, aba, 6, 4, ts - nts)
  sv(wb, aba, 7, 2, nta); sv(wb, aba, 7, 3, ntd); sv(wb, aba, 7, 4, nts)
}

# ═════════════════════════════════════════════════════════════════════════════
# S10 - acumulado do ano, típicos x não típicos
# ═════════════════════════════════════════════════════════════════════════════

atualizar_s10 <- function(wb, d) {
  aba <- "S10"
  total_acum <- .pegar(.pegar(.pegar(d, "tabela_6_1"), "Total"), "acum")
  at_acum <- .pegar(d, "atipicos_acum")

  sv(wb, aba, 3, 2, .pegar(total_acum, "adm"))
  sv(wb, aba, 3, 3, .pegar(total_acum, "desl"))
  sv(wb, aba, 3, 4, .pegar(total_acum, "saldo"))
  sv(wb, aba, 5, 2, .pegar(at_acum, "adm"))
  sv(wb, aba, 5, 3, .pegar(at_acum, "desl"))
  sv(wb, aba, 5, 4, .pegar(at_acum, "saldo"))  # D5: saldo acum. atípicos
  # Linha 4 (Típicos) = Total - Não típicos, SEMPRE por fórmula (nunca valor
  # fixo, que fica desatualizado/digitado errado: ex. Agosto e Setembro/2026).
  letras <- c("B", "C", "D")
  for (i in 2:4) {
    sv(wb, aba, 4, i, paste0("=", letras[i - 1], "3-", letras[i - 1], "5"))
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S12 - acumulado do ano por grupamento (com ajuste)
# ═════════════════════════════════════════════════════════════════════════════

atualizar_s12 <- function(wb, d) {
  aba <- "S12"
  g61 <- .pegar(d, "tabela_6_1")
  val <- .valores(wb, aba)
  for (r in 6:13) {
    rotulo <- .pegar_valor(val, r, 1)
    if (.rotulo_ok(rotulo)) {
      chave <- .norm(rotulo)
      if (!is.null(.pegar(g61, chave))) {
        sv(wb, aba, r, 2, .pegar(.pegar(.pegar(g61, chave), "acum"), "saldo"))
      }
    }
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S13 e S33 - acumulado do ano por UF (com ajuste)
# ═════════════════════════════════════════════════════════════════════════════

atualizar_s13_s33 <- function(wb, d) {
  aba <- "S13 e S33"
  uf71 <- .pegar(d, "tabela_7_1")
  val <- .valores(wb, aba)
  for (r in 6:54) {
    rotulo <- .pegar_valor(val, r, 1)
    if (.rotulo_ok(rotulo) && !is.null(.pegar(uf71, rotulo))) {
      acum <- .pegar(.pegar(uf71, rotulo), "acum")
      sv(wb, aba, r, 2, .pegar(acum, "adm"))
      sv(wb, aba, r, 3, .pegar(acum, "desl"))
      sv(wb, aba, r, 4, .pegar(acum, "saldo"))
      sv(wb, aba, r, 5, .pegar(acum, "vr"))
    }
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S11 - transposta da coluna H ("Saldo Acumulado Ajustado") da aba S26
# ═════════════════════════════════════════════════════════════════════════════

# S11 linha 3: anos como cabeçalho. S11 linha 4: saldo acumulado ajustado de
# cada ano. Estratégia mais robusta (idem original): ler S37 col A (data) e
# col D (saldo), acumular por ano. Só células de VALOR contam (fórmulas são
# texto e caem fora do .eh_num). Os anos usados são exatamente os que
# existem na S26 col F. RODAR POR ÚLTIMO: depende da S26 e da S37 já
# atualizadas (snapshots frescos).
atualizar_s11 <- function(wb) {
  aba <- "S11"
  val37 <- .valores(wb, "S37")
  val26 <- .valores(wb, "S26")

  # {data: saldo_do_mes} - col A (data) x col D (saldo) da S37
  saldo_por_data <- list()
  for (rr in rownames(val37)) {
    data <- .pegar_valor(val37, rr, 1)
    saldo <- .pegar_valor(val37, rr, 4)
    if (.eh_data(data) && .eh_num(saldo)) {
      saldo_por_data[[format(.como_data(data), "%Y%m")]] <- saldo
    }
  }

  # S26 col F define quais anos/meses aparecem na S11
  acum_por_ano <- list()
  for (rr in rownames(val26)) {
    comp <- .pegar_valor(val26, rr, 6)
    if (!.eh_data(comp)) next
    comp <- .como_data(comp)
    # acumular de Janeiro até comp.month do ano comp.year usando a S37
    total <- 0
    for (chave in names(saldo_por_data)) {
      ano_s <- as.integer(substr(chave, 1, 4))
      mes_s <- as.integer(substr(chave, 5, 6))
      if (ano_s == .ano_de(comp) && mes_s <= .mes_de(comp)) {
        total <- total + saldo_por_data[[chave]]
      }
    }
    if (total != 0) acum_por_ano[[as.character(.ano_de(comp))]] <- total
  }

  sv(wb, aba, 3, 1, "Conteúdo")
  sv(wb, aba, 4, 1, "Saldo acumulado ")  # espaço final intencional
  anos <- names(acum_por_ano)
  if (length(anos)) {
    anos <- anos[order(as.integer(anos))]
    for (i in seq_along(anos)) {
      sv(wb, aba, 3, 1 + i, as.integer(anos[i]))
      sv(wb, aba, 4, 1 + i, acum_por_ano[[anos[i]]])
    }
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S14 - avançar o mês das datas da coluna B
# ═════════════════════════════════════════════════════════════════════════════

# Coluna B tem uma série de datas (2002-hoje) todas com o mesmo mês de
# referência. Assim como S26, precisa avançar o mês em todas as linhas - as
# fórmulas C/D usam XLOOKUP em S37 pela data de B, então só B precisa mudar.
atualizar_s14 <- function(wb, d) {
  aba <- "S14"
  val <- .valores(wb, aba)
  for (r in 7:34) {
    v <- .pegar_valor(val, r, 2)
    if (.eh_data(v)) {
      sv(wb, aba, r, 2, .data_de(.ano_de(.como_data(v)), .pegar(d, "mes")))
    }
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S15 - saldo do MÊS por grupamento (Tabela 6.1, com ajuste)
# ═════════════════════════════════════════════════════════════════════════════

atualizar_s15 <- function(wb, d) {
  aba <- "S15"
  g61 <- .pegar(d, "tabela_6_1")
  sv(wb, aba, 4, 2, sprintf("Saldos %02d/%d", .pegar(d, "mes"), .pegar(d, "ano")))
  val <- .valores(wb, aba)
  for (r in 5:17) {
    rotulo <- .pegar_valor(val, r, 1)
    if (.rotulo_ok(rotulo)) {
      chave <- .norm(rotulo)
      if (!is.null(.pegar(g61, chave))) {
        sv(wb, aba, r, 2, .pegar(.pegar(.pegar(g61, chave), .pegar(d, "mes_vigente")), "saldo"))
      }
    }
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S16 - saldo do MÊS, subgrupos de Serviços (Tabela 6.1, NÃO Tabela 6!)
# ═════════════════════════════════════════════════════════════════════════════

# Confirmado em Maio/2026: os valores corretos vêm da Tabela 6.1.
atualizar_s16 <- function(wb, d) {
  aba <- "S16"
  g61 <- .pegar(d, "tabela_6_1")
  sv(wb, aba, 4, 2, sprintf("Saldos %02d/%d", .pegar(d, "mes"), .pegar(d, "ano")))
  val <- .valores(wb, aba)
  for (r in 5:17) {
    rotulo <- .pegar_valor(val, r, 1)
    if (.rotulo_ok(rotulo) && !is.null(.pegar(g61, rotulo))) {
      sv(wb, aba, r, 2, .pegar(.pegar(.pegar(g61, rotulo), .pegar(d, "mes_vigente")), "saldo"))
    }
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S17/S42 - Tabela 2 sem ajuste, mês vigente, por UF
# ═════════════════════════════════════════════════════════════════════════════

atualizar_s17_s42 <- function(wb, d) {
  aba <- "S17 e S42"
  uf2 <- .pegar(d, "tabela_2")
  mes_vigente <- .pegar(d, "mes_vigente")
  sv(wb, aba, 5, 3, paste0(mes_vigente, " - sem ajuste"))  # C5: cabeçalho do mês
  val <- .valores(wb, aba)
  for (r in 7:54) {
    rotulo <- .pegar_valor(val, r, 2)
    if (.rotulo_ok(rotulo) && !is.null(.pegar(uf2, rotulo))) {
      bloco <- .pegar(uf2, rotulo)
      v <- .pegar(bloco, paste0(mes_vigente, " - sem ajuste"))
      if (is.null(v)) v <- .pegar(bloco, mes_vigente)
      if (is.null(v)) next
      sv(wb, aba, r, 3, .pegar(v, "adm"))
      sv(wb, aba, r, 4, .pegar(v, "desl"))
      sv(wb, aba, r, 5, .pegar(v, "saldo"))
      sv(wb, aba, r, 6, .pegar(v, "vr"))
    }
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S18/S19, S34 - características individuais (tabela dinâmica)
# ═════════════════════════════════════════════════════════════════════════════

# Preenche cols 3/4/5 (adm/desl/saldo) das linhas mapeadas por código.
# A linha "30+" (faixa etária) é a soma componente a componente dos códigos
# 4/5/6/7 (30-39, 40-49, 50-64, 65+).
.preencher_caracteristicas <- function(wb, aba, dims, mapa, linha_30mais, chave_periodo) {
  for (dm in names(mapa)) {
    mapa_cod <- mapa[[dm]]
    for (cod in names(mapa_cod)) {
      linhas <- mapa_cod[[cod]]
      vals <- .pegar(.pegar(.pegar(dims, dm, list()), chave_periodo, list()), cod, c(0, 0, 0))
      for (r in linhas) {
        sv(wb, aba, r, 3, vals[1]); sv(wb, aba, r, 4, vals[2]); sv(wb, aba, r, 5, vals[3])
      }
    }
  }
  fa <- .pegar(.pegar(dims, "faixaetaria", list()), chave_periodo, list())
  soma <- vapply(1:3, \(i) {
    sum(vapply(c(4, 5, 6, 7), \(k) .num0(.pegar(.pegar(fa, k, c(0, 0, 0)), i)), numeric(1)))
  }, numeric(1))
  sv(wb, aba, linha_30mais, 3, soma[1]); sv(wb, aba, linha_30mais, 4, soma[2]); sv(wb, aba, linha_30mais, 5, soma[3])
}

atualizar_s18_s19 <- function(wb, d) {
  aba <- "S18 e S19"
  total <- .pegar(.pegar(.pegar(d, "tabela_6_1"), "Total"), .pegar(d, "mes_vigente"))
  sv(wb, aba, 5, 3, .pegar(total, "adm"))
  sv(wb, aba, 5, 4, .pegar(total, "desl"))
  sv(wb, aba, 5, 5, .pegar(total, "saldo"))
  .preencher_caracteristicas(wb, aba, .pegar(d, "caracteristicas"), MAPA_S18, LINHA_30MAIS_S18, "mes")
}

atualizar_s34 <- function(wb, d) {
  aba <- "S34"
  total_acum <- .pegar(.pegar(.pegar(d, "tabela_6_1"), "Total"), "acum")
  sv(wb, aba, 5, 3, .pegar(total_acum, "adm"))
  sv(wb, aba, 5, 4, .pegar(total_acum, "desl"))
  sv(wb, aba, 5, 5, .pegar(total_acum, "saldo"))
  .preencher_caracteristicas(wb, aba, .pegar(d, "caracteristicas"), MAPA_S34, LINHA_30MAIS_S34, "acum")
}

# ═════════════════════════════════════════════════════════════════════════════
# S21 - nova linha de salário médio real de admissão/desligamento
# ═════════════════════════════════════════════════════════════════════════════

# S21 é uma janela de 13 meses (igual S22/S23/S43), começando na linha 3.
# Não usar ultima_linha ingenuamente: a planilha pode ter lixo solto
# (ex: deflator residual de edição manual) logo abaixo da série.
atualizar_s21 <- function(wb, d) {
  aba <- "S21"
  meses <- .pegar(d, "meses_13")
  tab9 <- .pegar(d, "tabela_9")
  for (i in seq_along(meses)) {
    r <- 2 + i  # linha_inicio (3) + i - 1
    v <- .pegar(tab9, meses[i], list())
    partes <- strsplit(meses[i], "/", fixed = TRUE)[[1]]
    # mes está como "Maio/2026" -> precisamos do formato "AAAA/MM"
    idx_mes <- which(MESES_PT == partes[1])
    sv(wb, aba, r, 1, sprintf("%s/%02d", partes[2], idx_mes))
    sv(wb, aba, r, 2, .pegar(v, "adm"))
    sv(wb, aba, r, 3, .pegar(v, "desl"))
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S22, S23, S24, S43 - salário com deflação. SEMPRE 13 meses na janela.
# ═════════════════════════════════════════════════════════════════════════════

# Devolve os índices de coluna cujo cabeçalho contém "VR" (ou similar), a
# partir da linha_header. Essas colunas ficam sempre logo após o último mês
# e precisam ser preservadas/deslocadas, não sobrescritas.
.localizar_colunas_vr <- function(wb, aba, linha_header, col_busca_max = 30) {
  val <- .valores(wb, aba)
  cols <- integer(0)
  for (c in 2:(col_busca_max - 1)) {
    v <- .pegar_valor(val, linha_header, c)
    if (is.character(v) && length(v) == 1 && !is.na(v) &&
        (grepl("VR", v, fixed = TRUE) || grepl("Variação", v, fixed = TRUE))) {
      cols <- c(cols, c)
    }
  }
  cols
}

# Mantém os últimos 13 meses, deflaciona os 12 anteriores e insere o mês novo
# na posição correta - ou seja, ANTES de eventuais colunas de VR% que já
# existem fixas à direita da série de meses (essas colunas têm fórmula própria
# e não devem ser tratadas como dado de mês).
# Leitura/escrita célula a célula (.ler_celula/.set_celula via sv): fórmulas
# sobrevivem ao deslocamento como fórmulas (paridade openpyxl).
.deflacionar_e_adicionar <- function(wb, aba, linha_header, linhas_dados,
                                     mapa_rotulo_chave, valores_novos, deflator,
                                     formato_data) {
  primeira_col <- 2
  cols_vr <- .localizar_colunas_vr(wb, aba, linha_header)
  limite_mes <- if (length(cols_vr)) {
    min(cols_vr) - 1
  } else {
    ultima_coluna(wb, aba, linha_header, start = primeira_col)
  }
  n_meses_existentes <- limite_mes - primeira_col + 1

  if (n_meses_existentes >= 13) {
    # desloca série de meses 1 coluna para a esquerda (preserva colunas de
    # VR% fisicamente mais à direita, que não precisam mover)
    for (r in c(linha_header, linhas_dados)) {
      for (cc_atual in primeira_col:(limite_mes - 1)) {
        .set_celula(wb, aba, r, cc_atual, .ler_celula(wb, aba, r, cc_atual + 1))
      }
    }
    col_nova <- limite_mes
  } else {
    col_nova <- limite_mes + 1
    # se há colunas de VR fixas logo depois, abrir espaço empurrando-as 1 para
    # a direita. ATENÇÃO - paridade bug-for-bug com o Python: range(max,
    # col_nova, -1) EXCLUI col_nova, então só colunas > col_nova são
    # empurradas; uma coluna VR posicionada exatamente em col_nova acaba
    # sobrescrita pelo mês novo.
    cs <- if (length(cols_vr) && max(cols_vr) > col_nova) max(cols_vr):(col_nova + 1) else integer(0)
    for (r in c(linha_header, linhas_dados)) {
      for (cc_atual in cs) {
        .set_celula(wb, aba, r, cc_atual + 1, .ler_celula(wb, aba, r, cc_atual))
      }
    }
  }

  sv(wb, aba, linha_header, col_nova, formato_data)

  for (r in linhas_dados) {
    for (cc_atual in primeira_col:(col_nova - 1)) {
      v <- .ler_celula(wb, aba, r, cc_atual)
      if (.eh_num(v)) sv(wb, aba, r, cc_atual, v * deflator)
    }
    rotulo <- .pegar(mapa_rotulo_chave, r)
    novo_valor <- .pegar(valores_novos, rotulo)
    if (!is.null(novo_valor) && !is.na(novo_valor)) {
      sv(wb, aba, r, col_nova, novo_valor)
    }
  }

  col_nova  # útil para quem precisa recalcular VR% depois
}

atualizar_s22 <- function(wb, d, deflator) {
  aba <- "S22"
  sal <- .pegar(d, "salario")
  valores <- list(
    "Total"    = .pegar(.pegar(sal, "Movimentacao"), "1"),
    "Homens"   = .pegar(.pegar(sal, "Sexo"), "1"),
    "Mulheres" = .pegar(.pegar(sal, "Sexo"), "3")
  )
  mapa <- c("3" = "Total", "4" = "Homens", "5" = "Mulheres")
  formato <- sprintf("%d/%02d", .pegar(d, "ano"), .pegar(d, "mes"))
  col_nova <- .deflacionar_e_adicionar(
    wb, aba, linha_header = 2, linhas_dados = 3:5,
    mapa_rotulo_chave = mapa, valores_novos = valores,
    deflator = deflator, formato_data = formato
  )
  # Recalcular VR% (mês anterior e mesmo mês ano anterior) na linha Total (3).
  # As colunas de VR ficam logo após col_nova.
  col_vr_mes_ant <- col_nova + 1
  col_vr_ano_ant <- col_nova + 2
  v_atual <- .ler_celula(wb, aba, 3, col_nova)
  v_mes_ant <- .ler_celula(wb, aba, 3, col_nova - 1)
  if (.eh_num(v_atual) && .eh_num(v_mes_ant) && v_mes_ant != 0) {
    sv(wb, aba, 3, col_vr_mes_ant, (v_atual / v_mes_ant - 1) * 100)
  }
  v_ano_ant_col <- col_nova - 12
  if (v_ano_ant_col >= 2) {
    v_ano_ant <- .ler_celula(wb, aba, 3, v_ano_ant_col)
    if (.eh_num(v_atual) && .eh_num(v_ano_ant) && v_ano_ant != 0) {
      sv(wb, aba, 3, col_vr_ano_ant, (v_atual / v_ano_ant - 1) * 100)
    }
  }
}

atualizar_s23 <- function(wb, d, deflator) {
  aba <- "S23"
  sal <- .pegar(d, "salario")
  grp <- .pegar(sal, "Grande Grupamento")
  valores <- list(
    "Total"        = .pegar(.pegar(sal, "Movimentacao"), "1"),
    "Agropecuária" = .pegar(grp, "Agropecuária"),
    "Indústria"    = .pegar(grp, "Indústria"),
    "Construção"   = .pegar(grp, "Construção"),
    "Comércio"     = .pegar(grp, "Comércio"),
    "Serviços"     = .pegar(grp, "Serviços")
  )
  mapa <- c(
    "2" = "Total", "3" = "Agropecuária", "4" = "Indústria", "5" = "Construção",
    "6" = "Comércio", "7" = "Serviços"
  )
  formato <- sprintf("%d/%02d", .pegar(d, "ano"), .pegar(d, "mes"))
  .deflacionar_e_adicionar(
    wb, aba, linha_header = 1, linhas_dados = 2:7,
    mapa_rotulo_chave = mapa, valores_novos = valores,
    deflator = deflator, formato_data = formato
  )
}

atualizar_s24 <- function(wb, d, deflator) {
  # S24 é uma série longa - deflaciona tudo e adiciona nova linha copiando
  # o formato de número da linha anterior (para manter consistência visual).
  aba <- "S24"
  last <- ultima_linha(wb, aba, 1, start = 3)
  for (r in 3:last) {
    for (c in 2:3) {
      v <- .ler_celula(wb, aba, r, c)
      if (.eh_num(v)) sv(wb, aba, r, c, v * deflator)
    }
  }
  r <- last + 1
  sal_at <- .pegar(.pegar(d, "salario"), "Atipicos")
  sv(wb, aba, r, 1, sprintf("%d/%02d", .pegar(d, "ano"), .pegar(d, "mes")))
  sv(wb, aba, r, 2, .pegar(sal_at, "0"))  # típicos
  sv(wb, aba, r, 3, .pegar(sal_at, "1"))  # não típicos
  # Copiar formato de número da linha anterior para a nova linha
  for (c in 1:3) .copiar_estilo(wb, aba, r, c, last, c)
}

atualizar_s43 <- function(wb, d, deflator) {
  aba <- "S43"
  sal_uf <- .pegar(.pegar(d, "salario"), "UF")
  sal_reg <- .pegar(.pegar(d, "salario"), "Região")
  sal_brasil <- .pegar(.pegar(d, "salario"), "Movimentacao") |> (\(m) .pegar(m, "1"))()

  val <- .valores(wb, aba)
  linhas_dados <- integer(0)
  mapa_rotulo <- list()
  for (r in 2:34) {
    rotulo <- .pegar_valor(val, r, 1)
    if (.rotulo_ok(rotulo)) {
      linhas_dados <- c(linhas_dados, r)
      mapa_rotulo[[as.character(r)]] <- rotulo
    }
  }

  valores <- list()
  for (chave_r in names(mapa_rotulo)) {
    rotulo <- mapa_rotulo[[chave_r]]
    if (identical(rotulo, "Brasil")) {
      valores[[rotulo]] <- sal_brasil
    } else if (rotulo %in% names(REGIAO_CODIGO)) {
      valores[[rotulo]] <- .pegar(sal_reg, REGIAO_CODIGO[[rotulo]])
    } else if (rotulo %in% names(UF_CODIGO_IBGE)) {
      valores[[rotulo]] <- .pegar(sal_uf, UF_CODIGO_IBGE[[rotulo]])
    }
  }

  formato <- sprintf("%d/%02d", .pegar(d, "ano"), .pegar(d, "mes"))
  .deflacionar_e_adicionar(
    wb, aba, linha_header = 1, linhas_dados = linhas_dados,
    mapa_rotulo_chave = mapa_rotulo, valores_novos = valores,
    deflator = deflator, formato_data = formato
  )
}

# ═════════════════════════════════════════════════════════════════════════════
# S26, S35/S36 - nova linha com data na coluna F / coluna B
# ═════════════════════════════════════════════════════════════════════════════

# A coluna F (Competência, série anual no mesmo mês) precisa avançar um mês
# em TODAS as linhas, não só ganhar uma linha nova - as fórmulas G/H/I fazem
# XLOOKUP em S35/S36 pela data de F, então a data é o único valor que muda.
atualizar_s26 <- function(wb, d) {
  aba <- "S26"
  last <- ultima_linha(wb, aba, 6, start = 5)  # coluna F = competência
  novo_mes <- .pegar(d, "mes")
  novo_ano_base <- .pegar(d, "ano")
  val <- .valores(wb, aba)
  for (r in 5:last) {
    v <- .pegar_valor(val, r, 6)
    if (.eh_data(v)) {
      sv(wb, aba, r, 6, .data_de(.ano_de(.como_data(v)), novo_mes))
    }
  }
  # Garantir que a última linha (ano vigente) está com o ano certo
  sv(wb, aba, last, 6, .data_de(novo_ano_base, novo_mes))
}

# Coluna B ('Atual - Atualizar') tem datas de 2002 a hoje, todas com o mesmo
# mês. Precisa avançar o mês em todas as linhas - o XLOOKUP de S35/S36 busca
# em S37 pela data de B, por isso é suficiente só atualizar B.
atualizar_s35_s36 <- function(wb, d) {
  aba <- "S35 e S36"
  val <- .valores(wb, aba)
  for (r in 4:34) {
    v <- .pegar_valor(val, r, 2)
    if (.eh_data(v)) {
      sv(wb, aba, r, 2, .data_de(.ano_de(.como_data(v)), .pegar(d, "mes")))
    }
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S27, S28, S29, S30 - nova coluna com o mês vigente (janela de 13 meses)
# ═════════════════════════════════════════════════════════════════════════════

# Reescreve a série inteira (13 meses) com estoque por seção CNAE.
atualizar_s27 <- function(wb, d) {
  aba <- "S27"
  g61 <- .pegar(d, "tabela_6_1")
  meses_13 <- .pegar(d, "meses_13")
  meses_fmt <- .pegar(d, "meses_13_fmt")
  val <- .valores(wb, aba)
  linhas <- integer(0)
  mapa <- list()
  for (r in 4:34) {
    rotulo <- .pegar_valor(val, r, 1)
    if (.rotulo_ok(rotulo)) {
      linhas <- c(linhas, r)
      mapa[[as.character(r)]] <- rotulo
    }
  }
  for (i in seq_along(meses_fmt)) {
    sv(wb, aba, 3, 1 + i, meses_fmt[i])
  }
  for (r in linhas) {
    rotulo <- mapa[[as.character(r)]]
    for (i in seq_along(meses_13)) {
      v <- .pegar(.pegar(.pegar(g61, rotulo, list()), meses_13[i], list()), "estoque")
      sv(wb, aba, r, 1 + i, v)
    }
  }
}

# Reescreve a série inteira (13 meses) - ajustes retroativos chegam todo mês.
atualizar_s28 <- function(wb, d) {
  aba <- "S28"
  g61 <- .pegar(d, "tabela_6_1")
  meses_13 <- .pegar(d, "meses_13")       # ex: Maio/2025 ... Maio/2026
  meses_fmt <- .pegar(d, "meses_13_fmt")  # ex: 2025/05 ... 2026/05
  val <- .valores(wb, aba)
  linhas <- integer(0)
  mapa <- list()
  for (r in 5:39) {
    rotulo <- .pegar_valor(val, r, 1)
    if (.rotulo_ok(rotulo)) {
      linhas <- c(linhas, r)
      mapa[[as.character(r)]] <- rotulo
    }
  }
  # Reescrever cabeçalho
  for (i in seq_along(meses_fmt)) {
    sv(wb, aba, 4, 1 + i, meses_fmt[i])
  }
  # Reescrever valores
  for (r in linhas) {
    rotulo <- mapa[[as.character(r)]]
    chave <- .norm(rotulo)
    for (i in seq_along(meses_13)) {
      v <- .pegar(.pegar(.pegar(g61, chave, list()), meses_13[i], list()), "saldo")
      sv(wb, aba, r, 1 + i, v)
    }
  }
}

# Reescreve a série inteira (13 meses) - ajustes retroativos chegam todo mês.
atualizar_s29 <- function(wb, d) {
  aba <- "S29"
  g61 <- .pegar(d, "tabela_6_1")
  meses_13 <- .pegar(d, "meses_13")
  meses_fmt <- .pegar(d, "meses_13_fmt")
  val <- .valores(wb, aba)
  linhas <- integer(0)
  mapa <- list()
  for (r in 4:39) {
    rotulo <- .pegar_valor(val, r, 1)
    if (.rotulo_ok(rotulo)) {
      linhas <- c(linhas, r)
      mapa[[as.character(r)]] <- rotulo
    }
  }
  for (i in seq_along(meses_fmt)) {
    sv(wb, aba, 3, 1 + i, meses_fmt[i])
  }
  for (r in linhas) {
    chave <- .norm(mapa[[as.character(r)]])
    for (i in seq_along(meses_13)) {
      v <- .pegar(.pegar(.pegar(g61, chave, list()), meses_13[i], list()), "saldo")
      sv(wb, aba, r, 1 + i, v)
    }
  }
}

# Reescreve a série inteira (13 meses) - ajustes retroativos chegam todo mês.
atualizar_s30 <- function(wb, d) {
  aba <- "S30"
  uf71 <- .pegar(d, "tabela_7_1")
  meses_13 <- .pegar(d, "meses_13")
  meses_fmt <- .pegar(d, "meses_13_fmt")
  val <- .valores(wb, aba)
  linhas <- integer(0)
  mapa <- list()
  for (r in 4:54) {
    rotulo <- .pegar_valor(val, r, 1)
    if (.rotulo_ok(rotulo)) {
      linhas <- c(linhas, r)
      mapa[[as.character(r)]] <- rotulo
    }
  }
  for (i in seq_along(meses_fmt)) {
    sv(wb, aba, 3, 1 + i, meses_fmt[i])
  }
  for (r in linhas) {
    rotulo <- mapa[[as.character(r)]]
    for (i in seq_along(meses_13)) {
      v <- .pegar(.pegar(.pegar(uf71, rotulo, list()), meses_13[i], list()), "saldo")
      sv(wb, aba, r, 1 + i, v)
    }
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S31 - acumulado Jan até o mês vigente, com/sem ajuste (SUMIFS sobre a S37)
# ═════════════════════════════════════════════════════════════════════════════

# Linha 2: datas de competência - avança o mês.
# Linha 4: B4 e C4 são competências do mês em texto (ex: 'Jan a Mai 2025 - com ajuste').
# Linha 8: B8/C8 = início do ano de B2/C2 (fórmula =DATE(YEAR(B2),1,1)).
# Linhas 5/6: Admissões/Desligamentos acumulados via SUMIFS em S37 (sempre
#   atuais, pois recalculam a partir dos dados de S37 já revisados no mês).
# Linha 7: Saldo = Admissões - Desligamentos (fórmula).
# Colunas D/E: Variação Absoluta e Variação % (fórmulas) para as 3 linhas.
atualizar_s31 <- function(wb, d) {
  aba <- "S31"
  mes <- .pegar(d, "mes")
  ano <- .pegar(d, "ano")
  # Avançar datas na linha 2 (cols B e C)
  val <- .valores(wb, aba)
  for (c in 2:3) {
    v <- .pegar_valor(val, 2, c)
    if (.eh_data(v)) {
      sv(wb, aba, 2, c, .data_de(.ano_de(.como_data(v)), mes))
    }
  }

  # Linha 4: B4 = acumulado ano anterior, C4 = acumulado ano vigente (texto descritivo)
  mes_abrev <- substr(MESES_PT[as.integer(mes)], 1, 3)
  # \u00a0 = NBSP e \u200b = ZWSP, presentes no literal do original - mantidos
  sv(wb, aba, 4, 2, sprintf("Jan a %s %d -\u00a0com ajuste*\u200b", mes_abrev, ano - 1))
  sv(wb, aba, 4, 3, sprintf("Jan a %s %d -\u00a0com ajuste**\u200b", mes_abrev, ano))

  # Linha 8: início do ano de B2/C2 (fórmula, não precisa reescrever todo mês
  # mas garantimos que está correto caso a aba tenha sido criada do zero)
  sv(wb, aba, 8, 2, "=DATE(YEAR(B2),1,1)")
  sv(wb, aba, 8, 3, "=DATE(YEAR(C2),1,1)")

  # Linhas 5/6: Admissões/Desligamentos acumulados via SUMIFS em S37
  sv(wb, aba, 5, 2, '=SUMIFS(S37!B:B,S37!A:A,">="&B8,S37!A:A,"<="&B2)')
  sv(wb, aba, 5, 3, '=SUMIFS(S37!B:B,S37!A:A,">="&C8,S37!A:A,"<="&C2)')
  sv(wb, aba, 6, 2, '=SUMIFS(S37!C:C,S37!A:A,">="&B8,S37!A:A,"<="&B2)')
  sv(wb, aba, 6, 3, '=SUMIFS(S37!C:C,S37!A:A,">="&C8,S37!A:A,"<="&C2)')

  # Linha 7: Saldo = Admissões - Desligamentos
  sv(wb, aba, 7, 2, "=B5-B6")
  sv(wb, aba, 7, 3, "=C5-C6")

  # Colunas D/E: Variação Absoluta e Variação % para as 3 linhas
  for (linha in 5:7) {
    sv(wb, aba, linha, 4, paste0("=C", linha, "-B", linha))
    sv(wb, aba, linha, 5, paste0("=D", linha, "/B", linha))
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S32 - acumulado do ano por grupamento + seção CNAE (com ajuste)
# ═════════════════════════════════════════════════════════════════════════════

atualizar_s32 <- function(wb, d) {
  aba <- "S32"
  g61 <- .pegar(d, "tabela_6_1")
  val <- .valores(wb, aba)
  for (r in 5:39) {
    rotulo <- .pegar_valor(val, r, 1)
    if (.rotulo_ok(rotulo)) {
      chave <- .norm(rotulo)
      if (!is.null(.pegar(g61, chave))) {
        acum <- .pegar(.pegar(g61, chave), "acum")
        sv(wb, aba, r, 2, .pegar(acum, "adm"))
        sv(wb, aba, r, 3, .pegar(acum, "desl"))
        sv(wb, aba, r, 4, .pegar(acum, "saldo"))
        sv(wb, aba, r, 5, .pegar(acum, "vr"))
      }
    }
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S37 - nova linha no TOPO (ordem invertida) + média móvel 12m (com e sem ajuste)
# ═════════════════════════════════════════════════════════════════════════════

# S37 - ordem invertida (mais recente = linha 6).
#
# Estrutura confirmada pelo gabarito:
# - B/C/D : adm/desl/saldo COM ajuste (Tabela 5.1)
# - E/F   : valor da MM12m na L6 (calculado, não fórmula); =AVERAGE nas demais
# - G     : =AVERAGE(D) em todas
# - H/I/J : adm/desl/saldo SEM ajuste (Tabela 5)
# - T(20) : só L6 tem fórmula =T7+J6; L7+ são valores fixos
# - U/V/W (21/22/23): fórmula referenciando A PRÓPRIA linha
# - AA(27): L6 vazia; L7=data mês vigente; L8=data mês ant...
# - AD/AE (30/31): L6 vazia; L7=E6; L8=E7... (fórmulas =E(r-1))
atualizar_s37 <- function(wb, d) {
  aba <- "S37"
  tab51 <- .pegar(d, "tabela_5_1")
  tab5  <- .pegar(d, "tabela_5")
  ano <- .pegar(d, "ano")
  mes <- .pegar(d, "mes")
  mes_vigente <- .pegar(d, "mes_vigente")

  meses_tab51_desc <- rev(names(tab51))
  meses_tab51_desc <- meses_tab51_desc[grepl("/", meses_tab51_desc, fixed = TRUE) &
                                         !startsWith(meses_tab51_desc, "*")]

  # ---- Atualizar título --------------------------------------------------
  # (as leituras t_antiga_l7/j_antiga_l6 do original são código morto -
  #  não portadas; o valor de T vem via d$s37_t_cached, lido com
  #  data_only=True pelo orquestrador na planilha base)
  titulo <- .ler_celula(wb, aba, 1, 1)
  if (.nn(titulo) && is.character(titulo)) {
    .set_celula(wb, aba, 1, 1,
                gsub("2\\d{3}(?= - Com ajuste)", as.character(ano), titulo, perl = TRUE))
  }

  # ---- Valores de T da base (cacheado pelo orquestrador) ------------------
  s37_t_cached <- .pegar(d, "s37_t_cached", list())
  t7_valor <- if (length(s37_t_cached) >= 1 && .eh_num(s37_t_cached[[1]])) s37_t_cached[[1]] else NULL
  t8_valor <- if (length(s37_t_cached) >= 2 && .eh_num(s37_t_cached[[2]])) s37_t_cached[[2]] else NULL

  # ---- Salvar estilos da L6 antes do insert -------------------------------
  estilos_l6 <- list()
  for (col in 1:34) {
    s <- .estilo_celula(wb, aba, 6, col)
    if (!is.null(s)) estilos_l6[[as.character(col)]] <- s
  }

  # ---- insert_rows(6) ------------------------------------------------------
  .inserir_linha(wb, aba, 6)

  # ---- Calcular MM 12m para E/F da L6 (valor) ------------------------------
  idx12 <- seq_len(min(12L, length(meses_tab51_desc)))
  adm_12  <- vapply(meses_tab51_desc[idx12], \(m) .num0(.pegar(.pegar(tab51, m, list()), "adm")),  numeric(1))
  desl_12 <- vapply(meses_tab51_desc[idx12], \(m) .num0(.pegar(.pegar(tab51, m, list()), "desl")), numeric(1))
  mm_adm  <- sum(adm_12)  / 12
  mm_desl <- sum(desl_12) / 12

  # ---- Preencher L6 (mês vigente) ------------------------------------------
  r <- 6
  sv(wb, aba, r, 1, .data_de(ano, mes))
  v_aj <- .pegar(tab51, mes_vigente, list())
  sv(wb, aba, r, 2, .pegar(v_aj, "adm"))
  sv(wb, aba, r, 3, .pegar(v_aj, "desl"))
  sv(wb, aba, r, 4, .pegar(v_aj, "saldo"))
  sv(wb, aba, r, 5, mm_adm)          # valor, não fórmula
  sv(wb, aba, r, 6, mm_desl)         # valor, não fórmula
  sv(wb, aba, r, 7, sprintf("=AVERAGE(D%d:D%d)", r, r + 11))
  v_sa <- .pegar(tab5, mes_vigente, list())
  sv(wb, aba, r, 8,  .pegar(v_sa, "adm"))
  sv(wb, aba, r, 9,  .pegar(v_sa, "desl"))
  sv(wb, aba, r, 10, .pegar(v_sa, "saldo"))
  sv(wb, aba, r, 20, sprintf("=T%d+J%d", r + 1, r))  # única fórmula em T
  sv(wb, aba, r, 21, sprintf("=(T%d-T%d)/T%d", r, r + 1, r))
  sv(wb, aba, r, 22, sprintf("=MIN(B%d:C%d)/T%d", r, r, r))
  sv(wb, aba, r, 23, sprintf("=MIN(AVERAGE(B%d:B%d),AVERAGE(C%d:C%d))/AVERAGE(T%d:T%d)",
                             r, r + 11, r, r + 11, r, r + 11))
  # AA/AD/AE: L6 fica vazia

  # Limpar célula Y (col 25) que pode ter sido deslocada pelo insert_rows
  # (era uma fórmula isolada em L18 da base, vai para L19 após insert)
  .limpar_celula(wb, aba, 19, 25)

  # ---- Copiar formatação da antiga L6 (agora L7) para L6 --------------------
  for (col in names(estilos_l6)) {
    .definir_estilo(wb, aba, 6, as.integer(col), estilos_l6[[col]])
  }

  # ---- Corrigir L7: T7=valor fixo, U/V/W referenciam L7 --------------------
  if (!is.null(t7_valor)) sv(wb, aba, 7, 20, t7_valor)  # valor fixo (= T6 calculado da base)
  if (!is.null(t8_valor)) sv(wb, aba, 8, 20, t8_valor)  # idem T8
  sv(wb, aba, 7, 21, "=(T7-T8)/T7")
  sv(wb, aba, 7, 22, "=MIN(B7:C7)/T7")
  sv(wb, aba, 7, 23, "=MIN(AVERAGE(B7:B18),AVERAGE(C7:C18))/AVERAGE(T7:T18)")

  # ---- Preencher L7 da tabela auxiliar --------------------------------------
  sv(wb, aba, 7, 27, .data_de(ano, mes))  # AA = data mês vigente
  sv(wb, aba, 7, 30, "=E6")   # AD = E da linha principal correspondente (L6)
  sv(wb, aba, 7, 31, "=F6")   # AE = F da linha principal correspondente (L6)

  # ---- Reescrever B/C/D e H/I/J para todos os meses da Tab5.1 ---------------
  for (i in seq_along(meses_tab51_desc)) {
    mes_ch <- meses_tab51_desc[i]
    row <- 6 + i - 1
    partes <- strsplit(mes_ch, "/", fixed = TRUE)[[1]]
    idx_mes <- which(MESES_PT == partes[1])
    .set_celula(wb, aba, row, 1, .data_de(as.integer(partes[2]), idx_mes))
    v_aj <- .pegar(tab51, mes_ch, list())
    sv(wb, aba, row, 2, .pegar(v_aj, "adm"))
    sv(wb, aba, row, 3, .pegar(v_aj, "desl"))
    sv(wb, aba, row, 4, .pegar(v_aj, "saldo"))
    sv(wb, aba, row, 5, sprintf("=AVERAGE(B%d:B%d)", row, row + 11))
    sv(wb, aba, row, 6, sprintf("=AVERAGE(C%d:C%d)", row, row + 11))
    sv(wb, aba, row, 7, sprintf("=AVERAGE(D%d:D%d)", row, row + 11))
    v_sa <- .pegar(tab5, mes_ch, list())
    sv(wb, aba, row, 8,  .pegar(v_sa, "adm"))
    sv(wb, aba, row, 9,  .pegar(v_sa, "desl"))
    sv(wb, aba, row, 10, .pegar(v_sa, "saldo"))
    if (i > 1) {
      for (col in 1:34) {
        .copiar_estilo(wb, aba, row, col, row + 1, col)
      }
    }
  }

  # L6 E/F precisam ser valores (o loop acima colocou =AVERAGE)
  sv(wb, aba, 6, 5, mm_adm)
  sv(wb, aba, 6, 6, mm_desl)

  # ---- Corrigir U/V/W para L8+ (referências deslocadas pelo insert_rows) ----
  # Cada linha row: U==(T(row)-T(row+1))/T(row), V==MIN(B:C)/T, W==MIN(AVERAGE...)/AVERAGE(T)
  # Última linha com data na coluna A (fim da série histórica)
  val37 <- .valores(wb, aba)  # snapshot FRESCO: já reflete a reescrita acima
  ultima_data <- 6
  for (rr in 6:699) {
    v <- .pegar_valor(val37, rr, 1)
    if (.eh_data(v)) ultima_data <- rr else break
  }
  if (ultima_data >= 8) {
    for (row in 8:ultima_data) {
      t_val <- .ler_celula(wb, aba, row, 20)
      if (is.na(t_val)) break
      # Bloco histórico (<= dez/2019): T é fórmula legada "=T(r-1)-D(r-1)" (estoque do mês
      # anterior ao mais novo menos o saldo do mês mais novo). insert_rows NÃO atualiza o texto
      # das fórmulas, então a referência derivava +1 linha a cada mês. Reescrevemos sempre.
      if (is.character(t_val) && grepl("^=T[0-9]+-D[0-9]+$", t_val)) {
        sv(wb, aba, row, 20, sprintf("=T%d-D%d", row - 1, row - 1))
      }
      if (row < ultima_data) {  # U precisa de T(row+1); última linha da série fica sem U
        sv(wb, aba, row, 21, sprintf("=(T%d-T%d)/T%d", row, row + 1, row))
      }
      sv(wb, aba, row, 22, sprintf("=MIN(B%d:C%d)/T%d", row, row, row))
      sv(wb, aba, row, 23, sprintf("=MIN(AVERAGE(B%d:B%d),AVERAGE(C%d:C%d))/AVERAGE(T%d:T%d)",
                                   row, row + 11, row, row + 11, row, row + 11))
    }
  }

  # ---- Tabela auxiliar AA/AD/AE L8+: fórmulas =E(r-1)/=F(r-1) ----------------
  r_aux <- 8
  repeat {
    dt <- .pegar_valor(val37, r_aux, 27)
    if (!.eh_data(dt)) break
    .set_celula(wb, aba, r_aux, 30, sprintf("=E%d", r_aux - 1))
    .set_celula(wb, aba, r_aux, 31, sprintf("=F%d", r_aux - 1))
    r_aux <- r_aux + 1
    if (r_aux > 500) break
  }
}

# ═════════════════════════════════════════════════════════════════════════════
# S38 - mês vigente x mês anterior x mesmo mês do ano anterior (com ajuste)
# ═════════════════════════════════════════════════════════════════════════════

# Linha 3: rótulos das 3 competências rotacionam a cada mês.
# Linha 6-8: valores de admissões/desligamentos/saldo para cada competência.
# Col 2 = mesmo mês ano anterior, col 3 = mês anterior, col 4 = mês vigente.
# (a função label() do original é código morto - não portada)
atualizar_s38 <- function(wb, d) {
  aba <- "S38"
  tab51 <- .pegar(d, "tabela_5_1")
  ano <- .pegar(d, "ano")
  mes <- .pegar(d, "mes")
  mes_vigente <- .pegar(d, "mes_vigente")

  ano_ant_mes <- nome_mes(ano - 1, mes)       # ex: Maio/2025
  am <- mes_anterior(ano, mes)
  mes_ant <- nome_mes(am[1], am[2])           # ex: Abril/2026

  p1 <- strsplit(ano_ant_mes, "/", fixed = TRUE)[[1]]
  p2 <- strsplit(mes_ant, "/", fixed = TRUE)[[1]]
  p3 <- strsplit(mes_vigente, "/", fixed = TRUE)[[1]]

  # Rótulos no formato: "Maio 2025**", "Abril 2026*", "Maio 2026**"
  sv(wb, aba, 3, 2, paste0(p1[1], " ", p1[2], "**"))
  sv(wb, aba, 3, 3, paste0(p2[1], " ", p2[2], "*"))
  sv(wb, aba, 3, 4, paste0(p3[1], " ", p3[2], "**"))

  v1 <- .pegar(tab51, ano_ant_mes, list())
  v2 <- .pegar(tab51, mes_ant, list())
  v3 <- .pegar(tab51, mes_vigente, list())

  sv(wb, aba, 6, 2, .pegar(v1, "adm"));  sv(wb, aba, 7, 2, .pegar(v1, "desl"));  sv(wb, aba, 8, 2, .pegar(v1, "saldo"))
  sv(wb, aba, 6, 3, .pegar(v2, "adm"));  sv(wb, aba, 7, 3, .pegar(v2, "desl"));  sv(wb, aba, 8, 3, .pegar(v2, "saldo"))
  sv(wb, aba, 6, 4, .pegar(v3, "adm"));  sv(wb, aba, 7, 4, .pegar(v3, "desl"));  sv(wb, aba, 8, 4, .pegar(v3, "saldo"))
}

# ═════════════════════════════════════════════════════════════════════════════
# S39, S40/S41 - Tabela 1 sem ajuste (mês vigente)
# ═════════════════════════════════════════════════════════════════════════════

atualizar_s39 <- function(wb, d) {
  aba <- "S39"
  g1 <- .pegar(d, "tabela_1")
  mes_vigente <- .pegar(d, "mes_vigente")
  # Atualizar texto do cabeçalho na célula (3,2)
  sv(wb, aba, 3, 2, paste0(mes_vigente, " - sem ajuste"))
  chave_col <- paste0(mes_vigente, " - sem ajuste")
  val <- .valores(wb, aba)
  for (r in 5:39) {
    rotulo <- .pegar_valor(val, r, 1)
    if (.rotulo_ok(rotulo)) {
      chave <- .norm(rotulo)
      bloco <- .pegar(g1, chave)
      v <- .pegar(bloco, chave_col)
      if (is.null(v)) v <- .pegar(bloco, mes_vigente)
      if (is.null(v)) next
      sv(wb, aba, r, 2, .pegar(v, "adm")); sv(wb, aba, r, 3, .pegar(v, "desl"))
      sv(wb, aba, r, 4, .pegar(v, "saldo")); sv(wb, aba, r, 5, .pegar(v, "vr"))
    }
  }
}

# Col B linha 4 = data do mês vigente. Dados de saldo por seção CNAE em col B a
# partir da linha 5. Fonte: Tabela 1 sem ajuste.
atualizar_s40_s41 <- function(wb, d) {
  aba <- "S40 e S41"
  g1 <- .pegar(d, "tabela_1")
  mes_vigente <- .pegar(d, "mes_vigente")
  # Atualizar a data do cabeçalho (linha 4, col B)
  sv(wb, aba, 4, 2, .data_de(.pegar(d, "ano"), .pegar(d, "mes")))
  # Preencher saldos por seção CNAE
  chave_col <- paste0(mes_vigente, " - sem ajuste")
  val <- .valores(wb, aba)
  for (r in 5:54) {
    rotulo <- .pegar_valor(val, r, 1)
    if (!.rotulo_ok(rotulo)) next
    bloco <- .pegar(g1, rotulo)
    v <- .pegar(bloco, chave_col)
    if (is.null(v)) v <- .pegar(bloco, mes_vigente)
    if (is.null(v)) next
    sv(wb, aba, r, 2, .pegar(v, "saldo"))
  }
}

# ---------------------------------------------------------------------------
# Orquestrador
# ---------------------------------------------------------------------------

atualizar_planilha <- function(wb, d, deflator, requerentes) {
  # Executa todas as atualizações na ordem correta.
  # IMPORTANTE: S37 precisa rodar ANTES de S35/S36 (depende da S26, que é
  # independente).
  atualizar_s4_s5_s6(wb, d)
  atualizar_s7(wb, d, requerentes)
  atualizar_s8(wb, d)
  atualizar_s9(wb, d)
  atualizar_s10(wb, d)
  atualizar_s12(wb, d)
  atualizar_s13_s33(wb, d)
  atualizar_s14(wb, d)
  atualizar_s15(wb, d)
  atualizar_s16(wb, d)
  atualizar_s17_s42(wb, d)
  atualizar_s18_s19(wb, d)
  atualizar_s21(wb, d)
  atualizar_s22(wb, d, deflator)
  atualizar_s23(wb, d, deflator)
  atualizar_s24(wb, d, deflator)
  atualizar_s26(wb, d)
  atualizar_s27(wb, d)
  atualizar_s28(wb, d)
  atualizar_s29(wb, d)
  atualizar_s30(wb, d)
  atualizar_s31(wb, d)
  atualizar_s32(wb, d)
  atualizar_s34(wb, d)
  atualizar_s37(wb, d)           # antes da s35/36
  atualizar_s35_s36(wb, d)
  atualizar_s38(wb, d)
  atualizar_s39(wb, d)
  atualizar_s40_s41(wb, d)
  atualizar_s43(wb, d, deflator)
  # S11 por último: depende da S26 já atualizada
  atualizar_s11(wb)
  invisible(NULL)
}
