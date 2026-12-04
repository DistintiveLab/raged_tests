# =============================================================================
# atualizar_mes.R - Atualização mensal da Apresentação do Novo CAGED
# =============================================================================
# Ponto de entrada do mês: extrai os dados das fontes, copia a planilha do
# mês anterior e aplica todas as atualizações (R/atualizar_planilha.R).
#
# Port de atualizar_mes.py (argparse + openpyxl). O parser de linha de
# comando é manual: aceita --flag valor ou --flag=valor (equivalente
# funcional do argparse; sem ajuda automática).
#
# USO:
#   Rscript R/atualizar_mes.R \
#     --planilha-anterior "Apresentação_Maio_de_2026_gráficos_e_tabelas.xlsx" \
#     --tabelas "tabelas_Junho_de_2026.xlsx" \
#     --atipicos "202606atipicos.xlsx" \
#     --caracteristicas "202606caracteristicas.xlsx" \
#     --salario "202606salario.xlsx" \
#     --ano 2026 --mes 6 \
#     --deflator 1.00xxxxx \
#     --requerentes 123456 \
#     --saida "Apresentação_Junho_de_2026_gráficos_e_tabelas.xlsx"
#
# Se --requerentes não for passado, a aba S7 simplesmente não é tocada (o
# usuário pode informar depois e rodar só essa parte, ou editar manualmente).
#
# resolvedor T (S37): os valores da coluna T são fórmulas que o openpyxl/
# openxlsx2 não calculam - o cache do Excel traz vazios quando o arquivo
# nunca foi aberto pelo Excel. Em vez de depender disso, lemos os
# valores/fórmulas crus das colunas T (20), J (10) e D (4) da S37 da
# planilha-base e resolvemos a cadeia T[r] = T[r+1] + J[r] nós mesmos, de
# baixo (valor numérico fixo) para cima. Só resolvemos uma janela pequena
# no topo (linhas 6-11): na prática, apenas a linha 6 (mês vigente) é
# fórmula - linhas 7+ já são valores numéricos fixos (histórico congelado).
# Mais abaixo na planilha (anos antigos) o padrão de fórmula muda (ex:
# "=T293-D293"), então não tentamos resolver a cadeia inteira - só o
# suficiente para cobrir as linhas 6-11.
# =============================================================================

# ---------------------------------------------------------------------------
# Parser manual de flags (equivalente do argparse)
# ---------------------------------------------------------------------------

# devolve o valor de --nome (aceita "--nome valor" e "--nome=valor") ou
# padrao se a flag não foi passada
.ler_flag <- function(args, nome, padrao = NULL) {
  i <- which(args == nome)
  if (length(i)) {
    if (i >= length(args)) stop(sprintf("flag %s sem valor", nome))
    return(args[i + 1])
  }
  pref <- paste0(nome, "=")
  i <- which(startsWith(args, pref))
  if (length(i)) return(sub(pref, "", args[i[1]], fixed = TRUE))
  padrao
}

# ---------------------------------------------------------------------------
# Resolvedor da cadeia de fórmulas T da S37 (planilha-base, antes de editar)
# ---------------------------------------------------------------------------

# raw: lista nomeada por número de linha -> list(t = T, j = J, d = D) lidos
# da S37 da planilha-base com .ler_celula (fórmulas voltam como "=...",
# valores como número, célula vazia como NA).
# Resolve T[r]: valor fixo, ou fórmula "=T<r2>[+-][J|D]<r3>" resolvida de
# forma recursiva (com guarda de ciclos). Devolve NULL quando não dá para
# resolver (equivalente ao None do Python).
.resolver_T <- function(raw, r, visitados = integer(0)) {
  chave <- as.character(r)
  if (r %in% visitados || !chave %in% names(raw)) return(NULL)
  visitados <- c(visitados, r)
  tv <- raw[[chave]]$t
  jv <- raw[[chave]]$j
  dv <- raw[[chave]]$d
  if (.eh_num(tv)) return(tv)
  if (is.character(tv) && startsWith(tv, "=")) {
    m <- regmatches(tv, regexec("^=T([0-9]+)([+\\-])([JD])([0-9]+)", tv))[[1]]
    if (length(m) == 5) {
      ref_row <- as.integer(m[2])
      sinal <- m[3]
      col_ref <- m[4]
      base_val <- .resolver_T(raw, ref_row, visitados)
      if (is.null(base_val)) return(NULL)
      delta <- if (identical(col_ref, "J")) jv else dv
      delta <- .num0(delta)
      if (identical(sinal, "+")) base_val + delta else base_val - delta
    } else {
      NULL
    }
  } else {
    NULL
  }
}

# ---------------------------------------------------------------------------
# Execução principal
# ---------------------------------------------------------------------------

# carregar os módulos irmãos (mesmo diretório deste script; cai para "R"
# quando sourced numa sessão com o projeto aberto)
.dir_script <- local({
  f <- grep("^--file=", commandArgs(), value = TRUE)
  if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]), mustWork = FALSE))
  else if (dir.exists("R")) "R"
  else "."
})
source(file.path(.dir_script, "extrair_dados.R"))
source(file.path(.dir_script, "atualizar_planilha.R"))

atualizar_mes_main <- function(args) {
  planilha_anterior <- .ler_flag(args, "--planilha-anterior")
  tabelas           <- .ler_flag(args, "--tabelas")
  atipicos          <- .ler_flag(args, "--atipicos")
  caracteristicas   <- .ler_flag(args, "--caracteristicas")
  salario           <- .ler_flag(args, "--salario")
  ano               <- .ler_flag(args, "--ano")
  mes               <- .ler_flag(args, "--mes")
  deflator          <- .ler_flag(args, "--deflator")
  requerentes       <- .ler_flag(args, "--requerentes")
  saida             <- .ler_flag(args, "--saida")

  obrigatorias <- list(
    "--planilha-anterior" = planilha_anterior, "--tabelas" = tabelas,
    "--atipicos" = atipicos, "--caracteristicas" = caracteristicas,
    "--salario" = salario, "--ano" = ano, "--mes" = mes,
    "--deflator" = deflator, "--saida" = saida
  )
  faltam <- names(obrigatorias)[vapply(obrigatorias, is.null, logical(1))]
  if (length(faltam)) {
    stop("flags obrigatórias ausentes: ", paste(faltam, collapse = ", "),
         call. = FALSE)
  }
  ano <- as.integer(ano)
  mes <- as.integer(mes)
  deflator <- as.numeric(deflator)
  # requerentes é opcional: sem ele a aba S7 não é tocada
  if (!is.null(requerentes)) requerentes <- as.integer(requerentes)

  cat("== Atualizando para", nome_mes(ano, mes), "==\n")

  cat("1/3 - extraindo dados das fontes...\n")
  dados <- extrair_tudo(tabelas, atipicos, caracteristicas, salario, ano, mes)

  cat("2/3 - copiando planilha base e aplicando atualizações...\n")
  if (!file.copy(planilha_anterior, saida, overwrite = TRUE)) {
    stop("não foi possível copiar ", planilha_anterior, " para ", saida,
         call. = FALSE)
  }

  # Calcular valores da col T (S37) ANTES de editar (resolução descrita no
  # cabeçalho): ler valores/fórmulas crus das colunas T/J/D da S37 da
  # planilha-base e resolver a cadeia para as linhas 6-11.
  wb_base <- openxlsx2::wb_load(planilha_anterior)
  raw <- list()  # linha -> list(t = T, j = J, d = D)
  for (r in 6:24) {
    raw[[as.character(r)]] <- list(
      t = .ler_celula(wb_base, "S37", r, 20),
      j = .ler_celula(wb_base, "S37", r, 10),
      d = .ler_celula(wb_base, "S37", r, 4)
    )
  }
  rm(wb_base)
  dados$s37_t_cached <- lapply(6:11, \(r) .resolver_T(raw, r))

  wb <- openxlsx2::wb_load(saida)
  atualizar_planilha(wb, dados, deflator = deflator, requerentes = requerentes)
  openxlsx2::wb_save(wb, saida)

  cat("3/3 - concluído:", saida, "\n")
  if (is.null(requerentes)) {
    cat("AVISO: --requerentes não informado, aba S7 não foi atualizada.\n")
  }
  invisible(NULL)
}

# Rscript: roda sempre (sem flags, erro de uso acima). Sessão interativa
# (source no RStudio): apenas carrega as funções, sem efeito colateral.
if (!interactive()) {
  atualizar_mes_main(commandArgs(trailingOnly = TRUE))
}
