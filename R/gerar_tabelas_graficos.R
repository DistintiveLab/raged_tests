# =============================================================================
# gerar_tabelas_graficos.R - Geração do "Tabelas e Gráficos" do Novo CAGED
# =============================================================================
# Gera "Tabelas e Gráficos outubro de 2026.xlsx" a partir do template do mês
# anterior ("Tabelas e Gráficos setembro  de 2026.xlsx", com dois espaços no
# nome original) sobrescrevendo apenas os caches/valores das abas de dados.
# Gráficos, imagens, merges e estilos NÃO são tocados: o Excel relê as células
# ao abrir (o numCache dos charts fica defasado no XML, documentado e aceito,
# mesmo comportamento do ../mte_novocaged).
#
# FONTES (mês corrente, comp 202610):
#   - 202610ufseção.xlsx        : adm/desl/saldo por UF x letra CNAE (tabelas
#                                 1, 2 e figuras 1/2 da T1)
#   - Tabelas_202610.xlsx       : aba "Tabela 7.1" por refs exatas (OQ..OU da
#                                 comp 202610) - tabelas 3 e figura 2. LER POR
#                                 REFS: o readxl compacta colunas vazias e
#                                 desloca índices neste arquivo.
#   - 202610salário.xlsx        : salário médio (tabela 4)
#   - Apresentação_Outubro...   : abas S9 (tabela 6), "S18 e S19" (Gráficos) e
#                                 S43 (tabela 5); S43 M2 serve de conferência
#                                 do deflacionado da T4.
#   - data/mte/deflator_inpc.csv: índice INPC (K1 da T4 = valor_out/valor_set,
#                                 divisão completa, NÃO o multiplicador do csv)
#
# SEMÂNTICA DE ESCRITA (.cc_valores, variante do .cc_sobrescrever do
# mte_novocaged/R/excel.R):
#   - célula com fórmula: atualiza APENAS o cache (v): resultado numérico ->
#     c_t=""/v numérico; resultado texto (ex.: G51/G53 referenciam células com
#     "-") -> c_t="str"/v texto. f/f_attr preservadas (recalc-safe: as células
#     referenciadas recebem os mesmos valores).
#   - célula literal: caminho completo (c_t/v/is; limpa f/f_attr; preserva c_s).
#   - numérico via .numero_texto_vetor (%.15g com fallback %.17g).
#   - traço: "-" vira inlineStr; célula NA/vazia vira <is><t/></is> (o
#     fechamento explícito é exigido pelo pugixml do openxlsx2).
#
# REGRA DO TRAÇO (validada contra setembro): na Tabela 2 escreve "-" quando
# TODAS as letras do grupo x aquela UF são NA no ufseção; senão escreve a soma
# numérica (NA -> 0, inclusive 0 numérico). A coluna AD (Total da linha) é
# sempre numérica. Nas fórmulas do bloco 2, SUM sobre células "-" devolve 0.
#
# PENDÊNCIAS (sem insumo de outubro; abas ocultas mantidas com valores de
# setembro, bug-for-bug): Figura 3 (Intermitente), Figura 4 (Parcial),
# Tabela 5/6 Verde e amarelo, Figura 5 (Acordo). Os chartEx da Figura 1/2 não
# têm fonte de dados no arquivo (Power Query pendurada) - nada a atualizar.
#
# USO:
#   Rscript R/gerar_tabelas_graficos.R \
#     --template "/home/borges/ddd/insumos/Tabelas e Gráficos setembro  de 2026.xlsx" \
#     --ufsecao "/home/borges/ddd/insumos/202610ufseção.xlsx" \
#     --tabelas "/home/borges/ddd/insumos/Tabelas_202610.xlsx" \
#     --salario "/home/borges/ddd/insumos/202610salário.xlsx" \
#     --apresentacao "/home/borges/ddd/insumos/Apresentação_Outubro_de_2026.xlsx" \
#     --deflator data/mte/deflator_inpc.csv \
#     --comp 202610 \
#     --saida "/home/borges/ddd/insumos/Tabelas e Gráficos outubro de 2026.xlsx"
#
# Sem flags: roda com os padrões de outubro de 2026 acima (deflator resolvido
# a partir da raiz do script). source() apenas carrega as funções.
#
# CAMINHOS COM ACENTO: 202610ufseção/salário e Apresentação_Outubro têm bytes
# NFD no disco; caminhos literais falham. resolve_arq() resolve via list.files
# + padrão ASCII. A saída "Tabelas e Gráficos outubro de 2026.xlsx" (um só
# espaço, NFC) é criada por nós.
#
# REEMPACOTAMENTO (.restaurar_zip): o wb_save do openxlsx2 descarta partes do
# pacote (calcChain, connections, printerSettings, themeOverride dos charts e
# rels órfãos). Sem a reinjeção o arquivo fica INVÁLIDO: os chartX.xml.rels
# continuam apontando para ../theme/themeOverrideN.xml ausente. O AVISO do
# wb_save sobre themeOverride é esperado - ocorre ANTES da reinjeção, que em
# seguida repõe as 34 partes, redeclara os content-types, acrescenta os
# relationships de connections/calcChain com rIds novos e re-empacota o zip
# com [Content_Types].xml na primeira entrada e sem entradas de diretório.
# =============================================================================

suppressMessages(library(openxlsx2))

# ---------------------------------------------------------------------------
# Parser manual de flags (mesmo formato do atualizar_mes.R)
.ler_flag <- function(args, nome, padrao = NULL) {
  i <- grep(paste0("^", nome, "$"), args)
  if (length(i) == 0) {
    i <- grep(paste0("^", nome, "="), args)
    if (length(i) == 0) return(padrao)
    return(sub(paste0("^", nome, "="), "", args[i[[1]]]))
  }
  if (i[[1]] >= length(args)) stop(sprintf("flag %s sem valor", nome))
  args[i[[1]] + 1]
}

# Normaliza texto p/ chave de busca: minúsculo, sem acentos (trata NFC e NFD:
# a forma decomposta perde o combining mark no gsub final).
.sem_acento <- function(x) {
  x <- chartr("áàâãäéèêëíìîïóòôõöúùûüçÁÀÂÃÄÉÈÊËÍÌÎÏÓÒÔÕÖÚÙÛÜÇ",
              "aaaaaeeeeiiiiooooouuuucAAAAAEEEEIIIIOOOOOUUUUC", as.character(x))
  gsub("[\u0300-\u036F]", "", x)
}

.norm <- function(x) tolower(trimws(.sem_acento(x)))

resolve_arq <- function(arq) {
  if (file.exists(arq)) return(normalizePath(arq, mustWork = TRUE))
  d <- dirname(arq); b <- basename(arq)
  pal <- regmatches(b, gregexpr("[A-Za-z0-9]+", b, useBytes = TRUE))[[1]]
  pal <- pal[nchar(pal) >= 3]
  pat <- paste0(".*", paste(pal, collapse = ".*"), ".*")
  cand <- list.files(d, full.names = TRUE)
  hit <- cand[grepl(pat, basename(cand), ignore.case = TRUE, useBytes = TRUE)]
  if (length(hit) == 1) return(hit)
  stop("não achei: ", b, " -> padrão ", pat, " (candidatos: ",
       paste(basename(hit), collapse = ", "), ")")
}

# ---------------------------------------------------------------------------
# Constantes de layout
#
# Ordem das 27 UFs (igual à da Tabela 2/3 e da 7.1) + 99 (Não identificado).
UF_COD <- c(11, 12, 13, 14, 15, 16, 17,             # Norte: RO AC AM RR PA AP TO
            21, 22, 23, 24, 25, 26, 27, 28, 29,     # Nordeste: MA PI CE RN PB PE AL SE BA
            31, 32, 33, 35,                          # Sudeste: MG ES RJ SP
            41, 42, 43,                              # Sul: PR SC RS
            50, 51, 52, 53)                          # CO: MS MT GO DF
UF99 <- 99

# 22 letras CNAE do ufseção: A..U (pula V,W,X,Y) + Z.
LETRAS_CNAE <- c(LETTERS[1:21], "Z")

# Tabela 2, bloco 1 (linhas 7-34): letras de cada grupo. A linha 7 (Total) é
# a soma de todos os grupos; as demais linhas de drill-down não somam sozinhas.
GRUPOS_T2 <- list(
  "7"  = LETRAS_CNAE,
  "8"  = "A",
  "9"  = c("B", "C", "D", "E"),
  "10" = "B",
  "11" = "C",
  "12" = "D",
  "13" = "E",
  "14" = "F",
  "15" = "G",
  "16" = c("H", "I", "J", "K", "L", "M", "N", "O", "P", "Q", "R", "S", "T", "U"),
  "17" = "H",
  "18" = "I",
  "19" = c("J", "K", "L", "M", "N"),
  "20" = "J",
  "21" = "K",
  "22" = "L",
  "23" = "M",
  "24" = "N",
  "25" = c("O", "P", "Q"),
  "26" = "O",
  "27" = "P",
  "28" = "Q",
  "29" = "T",
  "30" = c("R", "S", "U"),
  "31" = "R",
  "32" = "S",
  "33" = "U",
  "34" = "Z"
)

# Tabela 1 (linhas 3-16): mesma semântica de grupos.
GRUPOS_T1 <- list(
  "3"  = "A", "4" = c("B", "C", "D", "E"), "5" = "C", "6" = "F", "7" = "G",
  "8"  = c("H", "I", "J", "K", "L", "M", "N", "O", "P", "Q", "R", "S", "T", "U"),
  "9"  = "H", "10" = "I",
  "11" = c("J", "K", "L", "M", "N"),
  "12" = c("O", "P", "Q"),
  "13" = "T",
  "14" = c("R", "S", "U"),
  "15" = "Z",
  "16" = LETRAS_CNAE
)

# Tabela 2, bloco 2 (linhas 41-54): linha do bloco 1 que cada linha agrega.
BLOCO2_T2 <- c("41" = "8", "42" = "9", "43" = "11", "44" = "14", "45" = "15",
               "46" = "16", "47" = "17", "48" = "18", "49" = "19", "50" = "25",
               "51" = "29", "52" = "30", "53" = "34", "54" = "7")

# Índices (1..27) das UFs por região no vetor UF_COD.
REG_T2 <- list(Norte = 1:7, Nordeste = 8:16, Sudeste = 17:20, Sul = 21:23,
               `Centro-Oeste` = 24:27)

# Tabela 4 (linhas 3-13): aba e chave do 202610salário.xlsx de cada linha;
# a linha 14 (Total) vem da aba Movimentacao, chave "1".
T4_FONTES <- data.frame(
  linha = 3:13,
  aba = c("Grupamento", "Grupamento", "Seção", "Grupamento", "Grupamento",
          "Grande Grupamento", "Grupamento", "Grupamento", "Grupamento",
          "Grupamento", "Grupamento"),
  chave = c("1", "2", "C", "3", "4", "Serviços", "5", "6", "7", "8", "9"),
  stringsAsFactors = FALSE
)

# Figura 1 (linhas 39-43): letras do grupo de cada rótulo.
FIG1_GRUPOS <- list("39" = "A", "40" = "F", "41" = "G", "42" = c("B", "C", "D", "E"),
                    "43" = c("H", "I", "J", "K", "L", "M", "N", "O", "P", "Q",
                             "R", "S", "T", "U"))

# Gráficos: mapa (código -> linha) por bloco, e linhas correspondentes na aba
# "S18 e S19" da Apresentação. A linha 9 (Sexo 9) fica vazia - não escrever.
GRAF_BLOCOS <- list(
  Sexo = list(linhas = c("1" = 7, "3" = 8), s18 = c("1" = 7, "3" = 8)),
  Grau = list(linhas = setNames(11:18, as.character(c(1:7, 9))),
              s18 = setNames(10:17, as.character(c(1:7, 9)))),
  Faixa = list(linhas = setNames(20:27, c("1", "2", "3", "---", "4", "5", "6", "7")),
               s18 = setNames(19:26, c("1", "2", "3", "---", "4", "5", "6", "7"))),
  Deficiencia = list(linhas = setNames(29:35, as.character(0:6)),
                     s18 = setNames(28:34, as.character(0:6))),
  Raca = list(linhas = setNames(37:43, as.character(c(1:6, 9))),
              s18 = setNames(36:42, as.character(c(1:6, 9)))),
  `Faixa Salarial` = list(linhas = setNames(45:52, as.character(c(1:7, 9))),
                          s18 = setNames(44:51, as.character(c(1:7, 9))))
)

# Fórmulas de subtotal da aba Gráficos (I): linha -> linhas somadas em E.
GRAF_I <- list("7" = 7:8, "13" = 11:18, "23" = 20:23, "32" = 29:35,
              "40" = 37:43, "48" = 45:52)

# Tabela 7.1 (Tabelas_202610.xlsx): refs exatas da comp 202610 (cols 407-411).
# ATENÇÃO: o readxl compacta colunas vazias neste arquivo - ler SEMPRE por cc.
REFS_71 <- c(codigo = "A", estoque = "OQ", adm = "OR", desl = "OS",
             saldo = "OT", var = "OU")
LINHAS_71_UF <- c(4:10, 12:20, 22:25, 27:29, 31:34)  # 27 UFs (ordem da T3)

# ---------------------------------------------------------------------------
# Helpers de endereços e XML (portados do mte_novocaged/R/excel.R)
.escapar_xml <- function(texto) {
  texto <- gsub("&", "&amp;", texto, fixed = TRUE)
  texto <- gsub("<", "&lt;", texto, fixed = TRUE)
  gsub(">", "&gt;", texto, fixed = TRUE)
}

index_col <- function(label) {
  label <- toupper(as.character(label))
  vapply(label, function(l) {
    ch <- strsplit(l, "", fixed = TRUE)[[1]]
    sum(match(ch, LETTERS) * 26^((length(ch) - 1):0))
  }, numeric(1), USE.NAMES = FALSE)
}

nome_col <- function(j) {
  vapply(j, function(x) {
    letras <- character(0)
    while (x > 0) {
      letras <- c(LETTERS[(x - 1) %% 26 + 1], letras)
      x <- (x - 1) %/% 26
    }
    paste0(letras, collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

.numero_texto_vetor <- function(x) {
  x <- as.numeric(x)
  inteiro <- !is.na(x) & abs(x) < 2^53 & x == trunc(x)
  out <- sprintf("%.15g", x)
  ruim <- !inteiro & (is.na(out) | suppressWarnings(as.numeric(out)) != x)
  if (any(ruim)) out[ruim] <- sprintf("%.17g", x[ruim])
  out[inteiro] <- sprintf("%.0f", x[inteiro])
  out
}

.garantir_linhas <- function(ws, linhas) {
  if (length(linhas) == 0L) return(invisible(NULL))
  ra <- ws$sheet_data$row_attr
  if (is.null(ra) || nrow(ra) == 0L) {
    ra <- data.frame(
      collapsed = "", customFormat = "", customHeight = "",
      `x14ac:dyDescent` = "", ht = "", hidden = "", outlineLevel = "",
      r = "", ph = "", spans = "", s = "", thickBot = "", thickTop = "",
      stringsAsFactors = FALSE, check.names = FALSE
    )[0L, , drop = FALSE]
  }
  existentes <- as.character(ra$r)
  alvo <- as.character(as.integer(linhas))
  faltando <- unique(alvo[!(alvo %in% existentes)])
  if (length(faltando) == 0L) {
    ws$sheet_data$row_attr <- ra
    return(invisible(NULL))
  }
  modelo <- ra[1L, , drop = FALSE]
  novos <- modelo[rep(1L, length(faltando)), , drop = FALSE]
  rownames(novos) <- NULL
  novos$r <- faltando
  for (coluna in setdiff(names(novos), "r")) novos[[coluna]] <- ""
  combinado <- rbind(ra, novos)
  rownames(combinado) <- NULL
  ws$sheet_data$row_attr <- combinado[
    order(as.numeric(as.character(combinado$r))), ,
    drop = FALSE
  ]
  invisible(NULL)
}

# Variante do .cc_sobrescrever (mte_novocaged/R/excel.R): células com fórmula
# válida recebem apenas o cache atualizado (v; c_t "str" p/ resultado texto),
# preservando f/f_attr (recalc-safe). Células literais seguem o caminho
# completo; células inexistentes são criadas. Estilo c_s sempre preservado.
.cc_valores <- function(ws, refs, valores) {
  if (length(refs) == 0L) return(invisible(NULL))
  if (length(refs) != length(valores)) {
    stop("Quantidade de células e valores divergente.", call. = FALSE)
  }
  duplicado <- duplicated(refs, fromLast = TRUE)
  if (any(duplicado)) {
    refs <- refs[!duplicado]
    valores <- valores[!duplicado]
  }
  cc <- ws$sheet_data$cc
  pos <- match(refs, cc$r)
  n <- length(refs)

  # Classificação dos valores: 1 = numérico finito, 2 = texto, 0 = vazio/NA.
  tipo <- vapply(valores, function(x) {
    if (is.numeric(x) || is.logical(x)) {
      return(if (length(x) == 1L && is.finite(as.numeric(x))) 1L else 0L)
    }
    if (is.character(x)) {
      return(if (length(x) == 1L && !is.na(x)) 2L else 0L)
    }
    0L
  }, integer(1L), USE.NAMES = FALSE)
  c_t <- character(n); v <- character(n); is <- character(n)
  eh_num <- tipo == 1L
  if (any(eh_num)) {
    v[eh_num] <- .numero_texto_vetor(unlist(valores[eh_num], use.names = FALSE))
  }
  eh_txt <- tipo == 2L
  if (any(eh_txt)) {
    c_t[eh_txt] <- "inlineStr"
    is[eh_txt] <- paste0("<is><t>",
                         .escapar_xml(unlist(valores[eh_txt], use.names = FALSE)),
                         "</t></is>")
  }
  vazio <- tipo == 0L
  if (any(vazio)) {
    c_t[vazio] <- "inlineStr"
    is[vazio] <- "<is><t/></is>"
  }

  existe <- !is.na(pos)
  if (any(existe)) {
    alvo <- pos[existe]
    tem_f <- nzchar(cc$f[alvo])
    # Células com fórmula: só o cache (numérico -> c_t ""; texto -> c_t "str").
    if (any(tem_f)) {
      af <- alvo[tem_f]
      txt_f <- eh_txt[existe][tem_f]
      cc$c_t[af] <- ifelse(txt_f, "str", "")
      cc$v[af] <- ifelse(txt_f, as.character(unlist(valores[existe][tem_f],
                                                    use.names = FALSE)),
                         v[existe][tem_f])
      cc$is[af] <- ""
    }
    # Células literais existentes: caminho completo, preserva c_s.
    if (any(!tem_f)) {
      al <- alvo[!tem_f]
      cc$c_t[al] <- c_t[existe][!tem_f]
      cc$v[al] <- v[existe][!tem_f]
      cc$is[al] <- is[existe][!tem_f]
      cc$f[al] <- ""
      cc$f_attr[al] <- ""
    }
  }
  if (any(!existe)) {
    refs_novos <- refs[!existe]
    c_r <- sub("[0-9]+$", "", refs_novos)
    rw <- sub("^[A-Z]+", "", refs_novos)
    novos <- data.frame(
      key = as.numeric(rw) * 16384 + index_col(c_r),
      r = refs_novos, row_r = rw, c_r = c_r, c_s = "",
      c_t = c_t[!existe], v = v[!existe], f = "", f_attr = "",
      is = is[!existe], stringsAsFactors = FALSE
    )
    cc <- rbind(cc, novos)
  }
  ws$sheet_data$cc <- cc
  .garantir_linhas(ws, as.numeric(sub("^[A-Z]+", "", refs)))
  invisible(NULL)
}

.ws <- function(wb, aba) {
  i <- match(aba, wb$sheet_names)
  if (is.na(i)) stop("aba inexistente: ", aba, call. = FALSE)
  wb$worksheets[[i]]
}

# Lê valores crus de refs num wb carregado (completo!): retorna character
# (texto de sharedStrings resolvido; NA_character_ se a célula não existe).
.ler_cc <- function(wb, aba, refs) {
  cc <- .ws(wb, aba)$sheet_data$cc
  ss <- gsub("<[^>]*>", "", wb$sharedStrings)
  out <- vapply(refs, function(r) {
    p <- match(r, cc$r)
    if (is.na(p)) return(NA_character_)
    ct <- cc$c_t[p]; vv <- cc$v[p]
    if (identical(ct, "s") && nzchar(vv)) vv <- ss[as.numeric(vv) + 1L]
    if (identical(ct, "inlineStr")) vv <- gsub("<[^>]*>", "", cc$is[p])
    vv
  }, character(1), USE.NAMES = FALSE)
  unname(out)
}

.num_ou <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  ifelse(is.na(x), "-", x)
}

# ---------------------------------------------------------------------------
# Leitores das fontes
#
# ufseção: readxl col_names=FALSE; col 1 = comp AAAAMM (com linha extra de
# rodapé texto - filtrar numérico), col 2 = código UF (28 linhas por comp,
# incluindo 99), depois 22 letras x 3 (admitidos/desligados/saldo): a letra i
# ocupa as colunas 3*i, 3*i+1 e 3*i+2.
.ler_ufsecao <- function(arq, comp) {
  raw <- readxl::read_excel(arq, col_names = FALSE, progress = FALSE)
  comps <- suppressWarnings(as.numeric(raw[[1]]))
  ok <- !is.na(comps) & comps == comp
  if (!any(ok)) stop("comp ", comp, " não encontrada no ufseção.", call. = FALSE)
  bloco <- raw[ok, , drop = FALSE]
  ufs <- as.numeric(bloco[[2]])
  if (length(ufs) != 28L) {
    stop("ufseção: esperadas 28 linhas (27 UFs + 99), vieram ", length(ufs),
         call. = FALSE)
  }
  extrai <- function(fun) {
    m <- matrix(NA_real_, nrow = 28L, ncol = length(LETRAS_CNAE),
                dimnames = list(as.character(ufs), LETRAS_CNAE))
    for (i in seq_along(LETRAS_CNAE)) {
      col <- 3L * i + switch(fun, adm = 0L, desl = 1L, saldo = 2L)
      m[, i] <- suppressWarnings(as.numeric(bloco[[col]]))
    }
    m
  }
  list(codigos = ufs, adm = extrai("adm"), desl = extrai("desl"),
       saldo = extrai("saldo"))
}

# Tabela 7.1: leitura por refs exatas via cc (o readxl desloca colunas).
# Retorna lista com vetores indexados por linha (2..35: 0=Brasil, regiões,
# 27 UFs na ordem da T3, 99).
.ler_7_1 <- function(arq) {
  wb <- wb_load(resolve_arq(arq))
  linhas <- 2:35
  grade <- vapply(names(REFS_71), function(nm) {
    .ler_cc(wb, "Tabela 7.1", paste0(REFS_71[[nm]], linhas))
  }, character(length(linhas)), USE.NAMES = TRUE)
  adm <- as.numeric(grade[, "adm"])
  desl <- as.numeric(grade[, "desl"])
  saldo <- as.numeric(grade[, "saldo"])
  var <- suppressWarnings(as.numeric(grade[, "var"]))
  list(linhas = linhas, codigo = as.numeric(grade[, "codigo"]),
       adm = adm, desl = desl, saldo = saldo, var = var,
       var_txt = grade[, "var"])
}

# salário: 8 abas; cabeçalho em todas exceto Movimentacao - o normalizador
# abaixo descarta linhas cuja 2ª coluna não é numérica, então serve para
# todas. Chaves viram texto ("1".."11", letras, nomes).
.ler_salario <- function(arq) {
  abas <- readxl::excel_sheets(arq)
  chaves <- list()
  for (aba in abas) {
    raw <- readxl::read_excel(arq, sheet = aba, col_names = FALSE,
                              progress = FALSE)
    if (ncol(raw) < 2L) next
    v2 <- suppressWarnings(as.numeric(raw[[2]]))
    ok <- !is.na(v2)
    if (!any(ok)) next
    k1 <- raw[[1]][ok]
    k <- if (is.numeric(k1)) sprintf("%.0f", k1) else trimws(as.character(k1))
    chaves[[.norm(aba)]] <- setNames(v2[ok], .norm(k))
  }
  chaves
}

# Apresentação: S9 (tipicidade), "S18 e S19" (características), S43 (salário
# por UF x comp). Lidas via cc com refs EXATAS de planilha: o readxl desloca
# a âncora de linhas na "S18 e S19" (linhas iniciais em branco), então todo
# acesso usa coordenadas de planilha: x[[coluna]][[linha]] devolve character
# (ou NA_character_ se a célula não existe).
.ler_apresentacao <- function(arq) {
  wb <- wb_load(arq)
  norm <- .norm(wb$sheet_names)
  pegar <- function(alvo) {
    i <- match(alvo, norm)
    if (is.na(i)) stop("aba ", alvo, " não encontrada na Apresentação.",
                       call. = FALSE)
    wb$sheet_names[[i]]
  }
  col_refs <- function(aba, n_col, n_lin) {
    lapply(seq_len(n_col), function(j) {
      .ler_cc(wb, aba, paste0(nome_col(j), seq_len(n_lin)))
    })
  }
  list(
    s9  = col_refs(pegar("s9"), 4L, 8L),
    s18 = col_refs(pegar("s18 e s19"), 5L, 55L),
    s43 = col_refs(pegar("s43"), 16L, 40L)
  )
}

.ler_deflator <- function(arq) {
  df <- read.csv(arq, stringsAsFactors = FALSE)
  df
}

# ---------------------------------------------------------------------------
# Cálculos agregados (posições: 1..27 = UFs na ordem da T2; 28 = Não ident.)
.pos28 <- function(uf) {
  p <- c(match(UF_COD, uf$codigos), match(UF99, uf$codigos))
  if (anyNA(p)) {
    stop("ufseção: UFs ausentes: ",
         paste(c(UF_COD, UF99)[is.na(p)], collapse = ", "), call. = FALSE)
  }
  p
}

.soma_grupo <- function(medida, pos, letras) {
  sub <- medida[pos, letras, drop = FALSE]
  list(val = rowSums(sub, na.rm = TRUE),
       dash = rowSums(is.na(sub)) == ncol(sub))
}

.comp_anterior <- function(comp) {
  ano <- comp %/% 100L; mes <- comp %% 100L
  if (mes == 1L) (ano - 1L) * 100L + 12L else comp - 1L
}

MESES_NOME <- c("janeiro", "fevereiro", "março", "abril", "maio", "junho",
                "julho", "agosto", "setembro", "outubro", "novembro",
                "dezembro")

# ---------------------------------------------------------------------------
# Escritores por aba. Todos devolvem a lista de refs/valores escritos (usada
# pela verificação pós-save). A Tabela 4 vem primeiro: lê a coluna B do
# template (mês anterior) ANTES de sobrescrever.

.atualizar_t4 <- function(wb, sal, defl, comp) {
  ws <- .ws(wb, "Tabela 4")
  ant <- as.numeric(.ler_cc(wb, "Tabela 4", paste0("B", 3:14)))
  if (anyNA(ant)) {
    stop("Tabela 4: coluna B do template sem valores.", call. = FALSE)
  }
  comp_ant <- .comp_anterior(comp)
  v_out <- defl$valor[defl$periodo == comp]
  v_ant <- defl$valor[defl$periodo == comp_ant]
  if (length(v_out) != 1L || length(v_ant) != 1L || is.na(v_out) || is.na(v_ant)) {
    stop("deflator: faltam índices das comps ", comp_ant, " ou ", comp,
         call. = FALSE)
  }
  k1 <- v_out / v_ant
  b <- vapply(seq_len(nrow(T4_FONTES)), function(i) {
    sal[[.norm(T4_FONTES$aba[i])]][[.norm(T4_FONTES$chave[i])]]
  }, numeric(1))
  b14 <- sal[["movimentacao"]][["1"]]
  if (anyNA(b) || is.na(b14)) {
    stop("salário: chaves ausentes para a Tabela 4.", call. = FALSE)
  }
  b <- c(b, b14)
  d <- ant * k1
  refs <- c(paste0("B", 3:14), paste0("G", 3:14), paste0("D", 3:14),
            paste0("H", 3:14), paste0("C", 3:14), "K1", "C17", "C18")
  vals <- c(as.list(b), as.list(ant), as.list(d), as.list(d),
            as.list(((b - d) / d) * 100), list(k1), list(d[[12]]),
            list(b14 - d[[12]]))
  .cc_valores(ws, refs, vals)
  list(refs = refs, vals = vals)
}

.atualizar_t1 <- function(wb, uf) {
  ws <- .ws(wb, "Tabela 1")
  pos <- .pos28(uf)
  refs <- character(0); vals <- list()
  for (rw in 3:16) {
    letras <- GRUPOS_T1[[as.character(rw)]]
    trio <- vapply(list(uf$adm, uf$desl, uf$saldo), function(m) {
      sum(.soma_grupo(m, pos, letras)$val)
    }, numeric(1))
    refs <- c(refs, paste0(c("B", "C", "D"), rw))
    vals <- c(vals, list(trio[[1]], trio[[2]], trio[[3]]))
  }
  .cc_valores(ws, refs, vals)
  list(refs = refs, vals = vals)
}

.atualizar_t2 <- function(wb, uf) {
  ws <- .ws(wb, "Tabela 2")
  pos <- .pos28(uf)
  cols <- nome_col(2:30)  # B..AD: 27 UFs, AC (Não ident.), AD (Total da linha)
  refs <- character(0); vals <- list()
  for (rw in 7:34) {
    letras <- GRUPOS_T2[[as.character(rw)]]
    g <- .soma_grupo(uf$saldo, pos, letras)
    for (j in seq_along(cols)) {
      refs <- c(refs, paste0(cols[j], rw))
      if (j <= 28L) {
        vals <- c(vals, list(if (g$dash[j]) "-" else g$val[j]))
      } else {
        vals <- c(vals, list(sum(g$val)))
      }
    }
  }
  # Bloco 2 (linhas 41-54): B..F = regiões (SUM ignora células "-"), G = Não
  # ident. (as fórmulas G51/G53 referenciam células com traço: o cache vira
  # "str"), H = total da linha (fórmula em 41/42/54, literal nas demais).
  for (rw in 41:54) {
    letras <- GRUPOS_T2[[BLOCO2_T2[[as.character(rw)]]]]
    g <- .soma_grupo(uf$saldo, pos, letras)
    reg <- vapply(REG_T2, function(idx) sum(g$val[idx]), numeric(1))
    refs <- c(refs, paste0(c("B", "C", "D", "E", "F", "G", "H"), rw))
    vals <- c(vals, as.list(reg),
              list(if (g$dash[28]) "-" else g$val[28]), list(sum(g$val)))
  }
  .cc_valores(ws, refs, vals)
  list(refs = refs, vals = vals)
}

.atualizar_t3 <- function(wb, t71) {
  ws <- .ws(wb, "Tabela 3")
  refs <- character(0); vals <- list()
  for (rw in 3:36) {
    i <- if (rw == 36L) 1L else rw - 1L  # t71: índice 1 = linha 2 (Brasil)
    refs <- c(refs, paste0(c("C", "D", "E", "F"), rw))
    f <- if (is.na(t71$var[i])) "-" else t71$var[i]
    vals <- c(vals, list(t71$adm[i], t71$desl[i], t71$saldo[i], f))
  }
  .cc_valores(ws, refs, vals)
  list(refs = refs, vals = vals)
}

.atualizar_t5 <- function(wb, s43) {
  if (length(s43) < 16L) {
    stop("S43: layout inesperado (menos de 16 colunas).", call. = FALSE)
  }
  ws <- .ws(wb, "Tabela 5")
  refs <- character(0); vals <- list()
  for (rw in 3:35) {
    i <- if (rw == 35L) 2L else rw
    trio <- vapply(14:16, function(j) as.numeric(s43[[j]][[i]]), numeric(1))
    if (anyNA(trio)) stop("S43: valores ausentes na linha ", i, call. = FALSE)
    refs <- c(refs, paste0(c("C", "D", "E"), rw))
    vals <- c(vals, list(trio[[1]], trio[[2]], trio[[3]]))
  }
  .cc_valores(ws, refs, vals)
  list(refs = refs, vals = vals)
}

.atualizar_t6 <- function(wb, s9) {
  ws <- .ws(wb, "Tabela 6")
  pegar <- function(i, j) as.numeric(s9[[j]][[i]])
  tot <- vapply(5:7, function(i) pegar(i, 4), numeric(1))  # S9 D: saldo
  refs <- character(0); vals <- list()
  for (k in 1:3) {
    refs <- c(refs, paste0(c("C", "D", "E"), k + 2L))
    vals <- c(vals, list(pegar(4 + k, 2), pegar(4 + k, 3), pegar(4 + k, 4)))
  }
  refs <- c(refs, "E10", "E11")
  vals <- c(vals, list(tot[[2]] / tot[[1]], tot[[3]] / tot[[1]]))
  .cc_valores(ws, refs, vals)
  list(refs = refs, vals = vals)
}

.atualizar_graficos <- function(wb, s18) {
  ws <- .ws(wb, "Gráficos")
  cod_s18 <- function(i) {
    x <- s18[[1]][[i]]
    if (is.numeric(x)) sprintf("%.0f", x) else trimws(as.character(x))
  }
  refs <- character(0); vals <- list()
  e_por_linha <- numeric(0)
  add <- function(gr, sr) {
    trio <- vapply(3:5, function(j) as.numeric(s18[[j]][[sr]]), numeric(1))
    if (anyNA(trio)) stop("S18: valores ausentes na linha ", sr, call. = FALSE)
    refs <<- c(refs, paste0(c("C", "D", "E"), gr))
    vals <<- c(vals, list(trio[[1]], trio[[2]], trio[[3]]))
    e_por_linha[gr] <<- trio[[3]]
  }
  add(5, 5)  # Total
  for (bloco in GRAF_BLOCOS) {
    for (cd in names(bloco$linhas)) {
      gr <- bloco$linhas[[cd]]; sr <- bloco$s18[[cd]]
      obs <- cod_s18(sr)
      if (obs != cd) {
        stop("S18: código ", obs, " na linha ", sr, " (esperado ", cd, ")",
             call. = FALSE)
      }
      add(gr, sr)
    }
  }
  for (ln in names(GRAF_I)) {
    refs <- c(refs, paste0("I", ln))
    vals <- c(vals, list(sum(e_por_linha[GRAF_I[[ln]]])))
  }
  .cc_valores(ws, refs, vals)
  list(refs = refs, vals = vals)
}

.atualizar_fig1 <- function(wb, uf) {
  ws <- .ws(wb, "Figura 1 - Página 1")
  pos <- .pos28(uf)
  refs <- character(0); vals <- list()
  for (rw in names(FIG1_GRUPOS)) {
    refs <- c(refs, paste0("D", rw))
    vals <- c(vals, list(sum(.soma_grupo(uf$saldo, pos, FIG1_GRUPOS[[rw]])$val)))
  }
  .cc_valores(ws, refs, vals)
  list(refs = refs, vals = vals)
}

.atualizar_fig2 <- function(wb, t71) {
  ws <- .ws(wb, "Figura 2 - Mapa")
  idx <- LINHAS_71_UF - 1L
  if (anyNA(t71$var[idx])) {
    stop("7.1: variação não numérica para UFs da Figura 2.", call. = FALSE)
  }
  refs <- paste0("C", 5:31)
  vals <- as.list(t71$var[idx])
  .cc_valores(ws, refs, vals)
  list(refs = refs, vals = vals)
}

# ---------------------------------------------------------------------------
# Conferências entre fontes (antes de escrever): ufseção x 7.1 x S9 x S18 x
# S43 x salário. As fontes independentes têm que bater entre si.
.checar_fontes <- function(uf, t71, sal, apr, comp, defl) {
  pos <- .pos28(uf)
  falhas <- character(0)
  tot_uf <- vapply(list(uf$adm, uf$desl, uf$saldo), function(m) {
    sum(m[pos, , drop = FALSE], na.rm = TRUE)
  }, numeric(1))
  tot_71 <- c(t71$adm[1], t71$desl[1], t71$saldo[1])
  if (!isTRUE(all.equal(tot_uf, tot_71))) {
    falhas <- c(falhas, sprintf("ufseção x 7.1 (Brasil): %s vs %s",
                                paste(tot_uf, collapse = "/"),
                                paste(tot_71, collapse = "/")))
  }
  idx_uf <- LINHAS_71_UF - 1L
  saldo_uf <- c(rowSums(uf$saldo[pos[1:27], , drop = FALSE], na.rm = TRUE),
                rowSums(uf$saldo[pos[28], , drop = FALSE], na.rm = TRUE))
  saldo_71 <- c(t71$saldo[idx_uf], t71$saldo[34])
  if (any(abs(saldo_uf - saldo_71) > 0.5)) {
    ru <- c(UF_COD, UF99)[abs(saldo_uf - saldo_71) > 0.5][[1]]
    falhas <- c(falhas, sprintf("ufseção x 7.1 (saldo por UF): UF %d difere",
                                ru))
  }
  s9t <- vapply(2:4, function(j) as.numeric(apr$s9[[j]][[5]]), numeric(1))
  if (!isTRUE(all.equal(s9t, tot_71))) {
    falhas <- c(falhas, "S9 (Total) x 7.1: divergente")
  }
  s18t <- vapply(3:5, function(j) as.numeric(apr$s18[[j]][[5]]), numeric(1))
  if (!isTRUE(all.equal(s18t, tot_71))) {
    falhas <- c(falhas, "S18 (Total) x 7.1: divergente")
  }
  m1 <- sal[["movimentacao"]][["1"]]
  n2 <- as.numeric(apr$s43[[14]][[2]])
  if (is.na(m1) || is.na(n2) || abs(m1 - n2) > 1e-6) {
    falhas <- c(falhas, sprintf("salário Mov.1 (%s) x S43 N2 (%s) divergem",
                                m1, n2))
  }
  comp_ant <- .comp_anterior(comp)
  if (!(comp %in% defl$periodo) || !(comp_ant %in% defl$periodo)) {
    falhas <- c(falhas, sprintf("deflator sem as comps %d/%d", comp_ant, comp))
  }
  if (length(falhas) > 0L) {
    stop("conferência entre fontes falhou:\n- ",
         paste(falhas, collapse = "\n- "), call. = FALSE)
  }
  cat("fontes conferidas: ufseção, 7.1, S9, S18, S43, salário, deflator OK\n")
  invisible(NULL)
}

# ---------------------------------------------------------------------------
# Verificação pós-save: reload + round-trip de tudo que foi escrito +
# preservação das fórmulas + estrutura do zip (charts/drawings/media) +
# conferência dourada (T4 D14 x S43 M2).
.verificar <- function(saida, template, escritas, s43) {
  falhas <- character(0)
  z1 <- sort(unzip(template, list = TRUE)$Name)
  z2 <- sort(unzip(saida, list = TRUE)$Name)
  if (!setequal(z1, z2)) {
    falhas <- c(falhas, sprintf(
      "zip: só no template (%s); só na saída (%s)",
      paste(setdiff(z1, z2), collapse = ", "),
      paste(setdiff(z2, z1), collapse = ", ")))
  }
  wb2 <- wb_load(saida)
  n_cel <- 0L
  for (aba in names(escritas)) {
    refs <- escritas[[aba]]$refs; vals <- escritas[[aba]]$vals
    lido <- .ler_cc(wb2, aba, refs)
    for (k in seq_along(refs)) {
      esp <- vals[[k]]
      ok <- if (is.numeric(esp)) {
        !is.na(lido[k]) && !is.na(suppressWarnings(as.numeric(lido[k]))) &&
          as.numeric(lido[k]) == esp
      } else {
        !is.na(lido[k]) && lido[k] == esp
      }
      if (!ok) {
        falhas <- c(falhas, sprintf("%s!%s: lido=%s esperado=%s",
                                    aba, refs[k], lido[k], esp))
      }
      n_cel <- n_cel + 1L
    }
  }
  .f_de <- function(aba, ref) {
    cc <- .ws(wb2, aba)$sheet_data$cc
    cc$f[match(ref, cc$r)]
  }
  for (chk in list(c("Tabela 2", "G51"), c("Tabela 2", "G53"),
                   c("Tabela 2", "H54"), c("Tabela 4", "C14"),
                   c("Tabela 4", "H14"), c("Tabela 4", "C17"),
                   c("Tabela 6", "E10"), c("Tabela 6", "E11"),
                   c("Gráficos", "I7"), c("Gráficos", "I13"),
                   c("Gráficos", "I23"), c("Gráficos", "I32"),
                   c("Gráficos", "I40"), c("Gráficos", "I48"))) {
    if (is.na(.f_de(chk[[1]], chk[[2]])) || !nzchar(.f_de(chk[[1]], chk[[2]]))) {
      falhas <- c(falhas, sprintf("fórmula perdida em %s!%s", chk[[1]], chk[[2]]))
    }
  }
  d14 <- as.numeric(.ler_cc(wb2, "Tabela 4", "D14"))
  m2 <- as.numeric(s43[[13]][[2]])
  if (is.na(d14) || is.na(m2) || abs(d14 - m2) > 1e-6) {
    falhas <- c(falhas, sprintf("conferência dourada: T4 D14=%s x S43 M2=%s",
                                d14, m2))
  }
  if (length(falhas) > 0L) {
    stop("verificação do arquivo gerado falhou (",
         length(falhas), " problemas; primeiros 10):\n- ",
         paste(utils::head(falhas, 10), collapse = "\n- "), call. = FALSE)
  }
  cat(sprintf("verificação: %d células conferidas, fórmulas e zip intactos, ",
              n_cel))
  cat("D14 == S43 M2 OK\n")
  invisible(saida)
}

# ---------------------------------------------------------------------------
# Reinjeção das partes que o wb_save do openxlsx2 descarta (calcChain,
# connections, printerSettings, themeOverride dos charts e rels órfãos).
# Sem isso o arquivo gerado fica INVÁLIDO: os chartX.xml.rels continuam
# apontando para ../theme/themeOverrideN.xml, que deixa de existir. Repõe as
# declarações em [Content_Types].xml, acrescenta os relationships de
# connections/calcChain no workbook com rIds NOVOS (o openxlsx2 renumera os
# existentes) e re-empacota o zip com [Content_Types].xml na primeira
# entrada e sem entradas de diretório (o template não as tem).
.restaurar_zip <- function(saida, template) {
  d_out <- tempfile("tg_out"); d_tpl <- tempfile("tg_tpl")
  dir.create(d_out); dir.create(d_tpl)
  on.exit(unlink(c(d_out, d_tpl), recursive = TRUE), add = TRUE)
  utils::unzip(saida, exdir = d_out)
  utils::unzip(template, exdir = d_tpl)
  em_dir <- function(d) list.files(d, recursive = TRUE, all.files = TRUE,
                                    no.. = TRUE)
  faltam <- setdiff(em_dir(d_tpl), em_dir(d_out))
  for (f in faltam) {
    dest <- file.path(d_out, f)
    dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
    ok <- file.copy(file.path(d_tpl, f), dest)
    if (!ok) stop("falha ao repor a parte ", f, call. = FALSE)
  }
  ler <- function(p) paste(readLines(p, warn = FALSE), collapse = "")
  # [Content_Types].xml: declarações das partes repostas
  ct_p <- file.path(d_out, "[Content_Types].xml")
  ct <- ler(ct_p); ct_tpl <- ler(file.path(d_tpl, "[Content_Types].xml"))
  ovs <- regmatches(ct_tpl, gregexpr("<Override [^>]*/>", ct_tpl))[[1]]
  add <- ovs[vapply(ovs, function(o) {
    any(vapply(sprintf('PartName="/%s"', faltam),
               function(q) grepl(q, o, fixed = TRUE), logical(1)))
  }, logical(1))]
  if (any(grepl("printerSettings", faltam)) && !grepl('Extension="bin"', ct)) {
    add <- c(add, regmatches(ct_tpl,
      gregexpr('<Default [^>]*Extension="bin"[^>]*/>', ct_tpl))[[1]])
  }
  if (length(add) > 0L) {
    ct <- sub("</Types>", paste0(paste(add, collapse = ""), "</Types>"),
              ct, fixed = TRUE)
    writeLines(ct, ct_p, useBytes = TRUE)
  }
  # workbook.xml.rels: connections + calcChain com rIds novos (sem colisão)
  rp <- file.path(d_out, "xl/_rels/workbook.xml.rels")
  rels <- ler(rp); rels_tpl <- ler(file.path(d_tpl, "xl/_rels/workbook.xml.rels"))
  ids <- suppressWarnings(as.numeric(gsub("[^0-9]", "", regmatches(
    rels, gregexpr('Id="rId[0-9]+"', rels))[[1]])))
  nxt <- max(c(ids, 0), na.rm = TRUE) + 1L
  add_rel <- character(0)
  for (alvo in c("connections", "calcChain")) {
    if (!paste0("xl/", alvo, ".xml") %in% faltam) next
    r <- regmatches(rels_tpl, gregexpr(
      paste0('<Relationship [^>]*Target="', alvo, '.xml"[^>]*/>'), rels_tpl))[[1]]
    if (length(r) != 1L) next
    add_rel <- c(add_rel, sub('Id="rId[0-9]+"', sprintf('Id="rId%d"', nxt), r))
    nxt <- nxt + 1L
  }
  if (length(add_rel) > 0L) {
    rels <- sub("</Relationships>",
                paste0(paste(add_rel, collapse = ""), "</Relationships>"),
                rels, fixed = TRUE)
    writeLines(rels, rp, useBytes = TRUE)
  }
  # re-empacotar: [Content_Types].xml primeiro, só arquivos, sem dirs
  arqs <- em_dir(d_out)
  ordem <- c("[Content_Types].xml", setdiff(arqs, "[Content_Types].xml"))
  if (file.exists(saida)) file.remove(saida)
  zip::zip(saida, ordem, root = d_out, recurse = FALSE)
  if (!file.exists(saida)) {
    stop("falha ao re-empacotar ", saida, call. = FALSE)
  }
  invisible(faltam)
}

# ---------------------------------------------------------------------------
# Função principal
gerar_tabelas_graficos <- function(template, ufsecao, tabelas, salario,
                                   apresentacao, deflator, comp, saida) {
  uf <- .ler_ufsecao(resolve_arq(ufsecao), comp)
  t71 <- .ler_7_1(tabelas)
  sal <- .ler_salario(resolve_arq(salario))
  apr <- .ler_apresentacao(resolve_arq(apresentacao))
  defl <- .ler_deflator(deflator)
  .checar_fontes(uf, t71, sal, apr, comp, defl)

  arq_tpl <- resolve_arq(template)
  wb <- wb_load(arq_tpl)
  escritas <- list()
  # Ordem importa: a Tabela 4 lê a coluna B do template antes de sobrescrever.
  escritas[["Tabela 4"]] <- .atualizar_t4(wb, sal, defl, comp)
  escritas[["Tabela 1"]] <- .atualizar_t1(wb, uf)
  escritas[["Tabela 2"]] <- .atualizar_t2(wb, uf)
  escritas[["Tabela 3"]] <- .atualizar_t3(wb, t71)
  escritas[["Tabela 5"]] <- .atualizar_t5(wb, apr$s43)
  escritas[["Tabela 6"]] <- .atualizar_t6(wb, apr$s9)
  escritas[["Gráficos"]] <- .atualizar_graficos(wb, apr$s18)
  escritas[["Figura 1 - Página 1"]] <- .atualizar_fig1(wb, uf)
  escritas[["Figura 2 - Mapa"]] <- .atualizar_fig2(wb, t71)

  wb_save(wb, saida, overwrite = TRUE)
  cat("salvo:", saida, "\n")
  repostas <- .restaurar_zip(saida, arq_tpl)
  if (length(repostas) > 0L) {
    cat(sprintf("partes do template repostas no zip: %d\n", length(repostas)))
  }
  .verificar(saida, arq_tpl, escritas, apr$s43)
  invisible(saida)
}

# ---------------------------------------------------------------------------
# CLI (Rscript): padrões derivados da comp - roda outubro de 2026 sem flags.
# O guard compara o --file= com o nome deste arquivo: source() a partir de
# outro Rscript (ex.: sondagens, chunks do Rmd) carrega só as funções.
if (length(grep("gerar_tabelas_graficos[.]R$", grep(
       "^--file=", commandArgs(), value = TRUE))) > 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  raiz <- dirname(dirname(normalizePath(sub(
    "^--file=", "", grep("^--file=", commandArgs(), value = TRUE)))))
  ins <- .ler_flag(args, "--insumos", "/home/borges/ddd/insumos")
  comp <- as.numeric(.ler_flag(args, "--comp", "202610"))
  comp_ant <- .comp_anterior(comp)
  cap <- function(s) paste0(toupper(substr(s, 1, 1)), substr(s, 2, nchar(s)))
  gerar_tabelas_graficos(
    template = .ler_flag(args, "--template", file.path(
      ins, sprintf("Tabelas e Gráficos %s de %d.xlsx",
                   MESES_NOME[comp_ant %% 100], comp_ant %/% 100))),
    ufsecao = .ler_flag(args, "--ufsecao",
                        file.path(ins, sprintf("%dufseção.xlsx", comp))),
    tabelas = .ler_flag(args, "--tabelas",
                        file.path(ins, sprintf("Tabelas_%d.xlsx", comp))),
    salario = .ler_flag(args, "--salario",
                        file.path(ins, sprintf("%dsalário.xlsx", comp))),
    apresentacao = .ler_flag(args, "--apresentacao", file.path(
      ins, sprintf("Apresentação_%s_de_%d.xlsx",
                   cap(MESES_NOME[comp %% 100]), comp %/% 100))),
    deflator = .ler_flag(args, "--deflator",
                         file.path(raiz, "data/mte/deflator_inpc.csv")),
    comp = comp,
    saida = .ler_flag(args, "--saida", file.path(
      ins, sprintf("Tabelas e Gráficos %s de %d.xlsx",
                   MESES_NOME[comp %% 100], comp %/% 100)))
  )
}
