# =============================================================================
# dicionario_rais.R - Dicionário de códigos e variáveis da RAIS
# =============================================================================
# Lê o layout oficial (data/mte/RAIS_vinculos_layout2020.xls) e constrói um
# dicionário para trocar códigos por nomes: CNAE (2.0 subclasse/classe e 1.0),
# CBO 2002 (família/ocupação), município, bairros (SP/Fortaleza/RJ), distritos
# SP, regiões administrativas DF, faixas (etária, remuneração, horas),
# escolaridade, mês e categorias embutidas no layout (causas de afastamento
# etc.), além da descrição das próprias variáveis (colunas).
#
# Rodar `Rscript R/dicionario_rais.R` (re)constrói e salva:
#   data/mte/dicionario_rais.rds     (lista organizada, uso via API)
#   data/mte/dicionario_rais.csv.gz  (versão plana dominio/codigo/descricao)
# `source("R/dicionario_rais.R")` apenas carrega as funções.
#
# Uso típico:
#   source("R/dicionario_rais.R")
#   dic <- rais_dic_carregar()
#   rais_traduzir(c("0111-3", 111), "cnae")            # nomes de classes
#   rais_traduzir(c("121016", 1210), "cbo")            # família e ocupação
#   rais_traduzir(c(355030, 110020), "municipio")
#   rais_rotular(df)                                   # acrescenta *_nome
#   # integração com consulta_rais.R:
#   # rais_rotular(rais_distintos(2023, "cnae", municipio = "110020"))
# =============================================================================

RAIS_DIC_XLS   <- file.path("data", "mte", "RAIS_vinculos_layout2020.xls")
RAIS_DIC_RDS   <- file.path("data", "mte", "dicionario_rais.rds")
RAIS_DIC_CSVGZ <- file.path("data", "mte", "dicionario_rais.csv.gz")

# apelidos -> domínio canônico e largura de zeros à esquerda no código
.RAIS_DIC_ALIAS <- c(
  cnae = "cnae_2_0_classe", cnae_2_0 = "cnae_2_0_classe",
  cnae_2_0_classe = "cnae_2_0_classe",
  cnae_2_0_subclasse = "cnae_2_0_subclasse",
  cnae_95 = "cnae_95_classe", cnae_95_classe = "cnae_95_classe",
  cbo = "cbo_2002", cbo_2002 = "cbo_2002", cbo_ocupacao_2002 = "cbo_2002",
  cbo_familia = "cbo_2002_familia", cbo_2002_familia = "cbo_2002_familia",
  municipio = "municipio")

.RAIS_DIC_LARGURA <- c(
  cnae_2_0_classe = 4, cnae_95_classe = 4, cbo_2002 = 4,
  cbo_2002_familia = 6, cnae_2_0_subclasse = 7, municipio = 6)

# colunas típicas do banco -> domínio do dicionário (para rais_rotular)
.RAIS_DIC_AUTOMAP <- c(
  cnae = "cnae_2_0_classe",
  cbo = "cbo_2002",
  cnae_2_0_classe = "cnae_2_0_classe",
  cnae_2_0_subclasse = "cnae_2_0_subclasse",
  cnae_95_classe = "cnae_95_classe",
  cbo_ocupacao_2002 = "cbo_2002",
  cbo_2002_familia = "cbo_2002_familia",
  municipio = "municipio",
  escolaridade_apos_2005 = "escolaridade",
  grau_instrucao_apos_2005 = "escolaridade",
  causa_afastamento1 = "causa_afastamento",
  causa_afastamento2 = "causa_afastamento",
  causa_afastamento3 = "causa_afastamento",
  bairros_sp = "bairros_sp",
  bairros_fortaleza = "bairros_fortaleza",
  bairros_rj = "bairros_rj",
  distritos_sp = "distritos_sp",
  regioes_administrativas_df = "regioes_administrativas_df",
  faixa_etaria = "faixa_etaria",
  faixa_remuneracao_media_dezembro = "faixa_remuneracao_media_dezembro",
  faixa_remuneracao_media_ano = "faixa_remuneracao_media_ano",
  faixa_hora_contratual = "faixa_hora_contratual",
  mes_admissao = "mes",
  mes_desligamento = "mes")

# ---- leitura das abas -------------------------------------------------------

.rais_dic_aba <- function(arquivo, aba) {
  if (!requireNamespace("readxl", quietly = TRUE))
    stop("Pacote readxl necessário.")
  as.data.frame(readxl::read_excel(arquivo, sheet = aba,
                                   col_names = FALSE, col_types = "text"),
                stringsAsFactors = FALSE)
}

# Remove rodapés de exportação (Total, Seleções vigentes, Variável, ...) e
# linhas vazias de um par código/descrição.
.rais_dic_limpa <- function(d) {
  lixo <- grepl("^(Total|Sele(ç|c)(õ|o)es vigentes|Vari(á|a)vel|Compet(ê|e)ncia Declarada)$",
                d$codigo)
  d <- d[!lixo & !is.na(d$codigo) & !is.na(d$descricao) &
           nzchar(d$codigo) & nzchar(d$descricao), , drop = FALSE]
  d[!duplicated(d$codigo), , drop = FALSE]
}

# Abas no formato "codigo:descricao" em uma única coluna.
.rais_dic_par <- function(arquivo, aba) {
  d <- .rais_dic_aba(arquivo, aba)[[1]]
  d <- d[!is.na(d)]
  i <- regexpr(":", d)
  d <- d[i > 0]
  i <- regexpr(":", d)
  .rais_dic_limpa(data.frame(
    codigo = trimws(substring(d, 1, i - 1)),
    descricao = trimws(substring(d, i + 1)),
    stringsAsFactors = FALSE))
}

# Abas de duas colunas (código, descrição), com título na 1a linha.
.rais_dic_duas <- function(arquivo, aba) {
  d <- .rais_dic_aba(arquivo, aba)
  res <- data.frame(codigo = trimws(d[[1]]), descricao = trimws(d[[2]]),
                    stringsAsFactors = FALSE)
  .rais_dic_limpa(res[-1, , drop = FALSE])
}

# Abas de bairros (Categorias, Descrição, Valor na Fonte).
.rais_dic_bairros <- function(arquivo, aba) {
  d <- .rais_dic_aba(arquivo, aba)
  res <- data.frame(codigo = trimws(d[[3]]), descricao = trimws(d[[2]]),
                    stringsAsFactors = FALSE)
  .rais_dic_limpa(res[-1, , drop = FALSE])
}

# Aba FAIXAS: blocos empilhados de (código, descrição) na folha.
.rais_dic_faixas <- function(arquivo) {
  d <- .rais_dic_aba(arquivo, "FAIXAS")
  bloco <- function(col_cod, col_des, titulo) {
    ini <- grep(titulo, d[[col_cod]], ignore.case = TRUE)[1]
    if (is.na(ini)) return(NULL)
    fim <- ini + which(is.na(d[[col_cod]][(ini + 1):nrow(d)]) |
                         d[[col_cod]][(ini + 1):nrow(d)] == "")[1]
    if (is.na(fim)) fim <- nrow(d)
    res <- data.frame(codigo = trimws(d[[col_cod]][(ini + 1):fim]),
                      descricao = trimws(d[[col_des]][(ini + 1):fim]),
                      stringsAsFactors = FALSE)
    .rais_dic_limpa(res)
  }
  list(
    faixa_etaria = bloco(1, 2, "^FAIXA ET"),
    faixa_remuneracao_media_dezembro = bloco(1, 2, "DE DEZEMBRO"),
    faixa_hora_contratual = bloco(1, 2, "HORA CONTRATUAL"),
    faixa_remuneracao_media_ano = bloco(7, 8, "^FAIXA REMUNERA"))
}

# Aba de escolaridade: rótulos na 1a coluna, valores na 3a.
.rais_dic_escolaridade <- function(arquivo) {
  d <- .rais_dic_aba(arquivo, "escolaridade ou g instruçao")
  .rais_dic_limpa(data.frame(codigo = trimws(d[[3]]),
                             descricao = trimws(d[[1]]),
                             stringsAsFactors = FALSE))
}

# Aba RAISD - layout: descrição das variáveis (colunas 1-3) e categorias
# embutidas empilhadas abaixo de cada variável (colunas 4-5).
.rais_dic_layout <- function(arquivo) {
  d <- .rais_dic_aba(arquivo, "RAISD - layout")
  nome <- trimws(d[[1]]); desc <- trimws(d[[2]]); tam <- trimws(d[[3]])
  cat_ <- trimws(d[[4]]); val <- trimws(d[[5]])
  eh_var <- !is.na(nome) & !nome %in% "Nome" & !is.na(desc)
  variaveis <- data.frame(
    variavel = nome[eh_var],
    descricao = desc[eh_var],
    tamanho = tam[eh_var],
    stringsAsFactors = FALSE)
  var_corrente <- NA_character_
  cats <- list()
  for (i in seq_along(nome)) {
    if (eh_var[i]) var_corrente <- nome[i]
    if (!is.na(cat_[i]) && !is.na(val[i]) && !is.na(var_corrente) &&
        !grepl("^\\(ver planilha", cat_[i])) {
      cats[[length(cats) + 1]] <- data.frame(
        variavel = var_corrente, codigo = val[i], descricao = cat_[i],
        stringsAsFactors = FALSE)
    }
  }
  list(variaveis = variaveis,
       categorias = if (length(cats)) do.call(rbind, cats) else
         data.frame(variavel = character(), codigo = character(),
                    descricao = character(), stringsAsFactors = FALSE))
}

# Agrega um dicionário a um nível superior pelo prefixo do código,
# herdando a descrição da primeira ocorrência (aproximação).
.rais_dic_agrega <- function(d, n_digitos) {
  cod <- substr(d$codigo, 1, n_digitos)
  i <- !duplicated(cod)
  data.frame(codigo = cod[i], descricao = d$descricao[i],
             stringsAsFactors = FALSE)
}

# ---- construção, gravação e carga ------------------------------------------

rais_dicionario <- function(arquivo = RAIS_DIC_XLS) {
  if (!file.exists(arquivo))
    stop("Arquivo '", arquivo, "' não encontrado.", call. = FALSE)
  lay <- .rais_dic_layout(arquivo)
  municipios <- .rais_dic_par(arquivo, "municipio")
  tem_uf <- grepl("^[A-Za-zçÇ]{2}-", municipios$descricao)
  municipio <- data.frame(
    codigo = municipios$codigo,
    uf = ifelse(tem_uf, toupper(substr(municipios$descricao, 1, 2)), NA_character_),
    nome_municipio = ifelse(tem_uf, sub("^[A-Za-zçÇ]{2}-", "", municipios$descricao),
                            municipios$descricao),
    descricao = municipios$descricao,
    stringsAsFactors = FALSE)
  familia <- .rais_dic_par(arquivo, "ocupação")
  faixas <- .rais_dic_faixas(arquivo)
  dominios <- list(
    cbo_2002_familia = familia,
    cbo_2002_ocupacao = .rais_dic_agrega(familia, 4),
    municipio = municipio,
    cnae_2_0_subclasse = .rais_dic_par(arquivo, "subclasse 2.0"),
    cnae_95_classe = .rais_dic_par(arquivo, "classe 1.0 ou 95"),
    bairros_sp = .rais_dic_bairros(arquivo, "BAIRRO_SP"),
    bairros_fortaleza = .rais_dic_bairros(arquivo, "BAIRRO FORT"),
    bairros_rj = .rais_dic_bairros(arquivo, "BAIRRO_RJ"),
    distritos_sp = .rais_dic_duas(arquivo, "Distrito SP"),
    regioes_administrativas_df = .rais_dic_duas(arquivo, "REG ADM DF"),
    escolaridade = .rais_dic_escolaridade(arquivo),
    mes = .rais_dic_duas(arquivo, "mes adm ou desl"),
    faixa_etaria = faixas$faixa_etaria,
    faixa_remuneracao_media_dezembro = faixas$faixa_remuneracao_media_dezembro,
    faixa_remuneracao_media_ano = faixas$faixa_remuneracao_media_ano,
    faixa_hora_contratual = faixas$faixa_hora_contratual)
  dominios$cnae_2_0_classe <-
    .rais_dic_agrega(dominios$cnae_2_0_subclasse, 5)
  causa <- lay$categorias[lay$categorias$variavel %in%
                            paste0("CAUS AFAST ", 1:3), c("codigo", "descricao")]
  dominios$causa_afastamento <- causa[!duplicated(causa$codigo), ,
                                      drop = FALSE]
  list(variaveis = lay$variaveis,
       categorias = lay$categorias,
       dominios = dominios,
       arquivo = arquivo,
       gerado_em = Sys.time())
}

rais_dic_salvar <- function(dic, rds = RAIS_DIC_RDS, csvgz = RAIS_DIC_CSVGZ) {
  saveRDS(dic, rds)
  plano <- do.call(rbind, lapply(names(dic$dominios), function(nm) {
    d <- dic$dominios[[nm]]
    data.frame(dominio = nm, codigo = d$codigo, descricao = d$descricao,
               stringsAsFactors = FALSE)
  }))
  utils::write.csv(plano, gzfile(csvgz), row.names = FALSE)
  invisible(dic)
}

rais_dic_carregar <- function(rds = RAIS_DIC_RDS, arquivo = RAIS_DIC_XLS,
                              reconstruir = FALSE) {
  if (!reconstruir && file.exists(rds)) return(readRDS(rds))
  rais_dic_salvar(rais_dicionario(arquivo), rds = rds)
}

rais_dominios <- function(dic = NULL) {
  dic <- if (is.null(dic)) rais_dic_carregar() else dic
  data.frame(dominio = names(dic$dominios),
             n = vapply(dic$dominios, nrow, integer(1)),
             stringsAsFactors = FALSE)
}

# ---- tradução de códigos ----------------------------------------------------

.rais_dic_norm <- function(x, largura) {
  x <- gsub("\\D", "", as.character(x))
  i <- nchar(x) > 0 & nchar(x) < largura
  x[i] <- paste0(strrep("0", largura - nchar(x[i])), x[i])
  x
}

# Troca códigos por nomes. Casamento por código normalizado (só dígitos,
# zeros à esquerda repostos); quando o código é mais curto que o nível do
# dicionário (ex.: classe 0111 contra subclasse 0111301), aceita o prefixo
# somente se ele identificar um único nome no domínio; caso contrário devolve
# NA (ou o código original, com manter_origem = TRUE).
rais_traduzir <- function(x, dominio, dic = NULL, manter_origem = FALSE) {
  dic <- if (is.null(dic)) rais_dic_carregar() else dic
  dom <- if (dominio %in% names(.RAIS_DIC_ALIAS)) .RAIS_DIC_ALIAS[[dominio]] else dominio
  if (!dom %in% c(names(dic$dominios), "cbo_2002"))
    stop("Domínio '", dominio, "' não existe. Use rais_dominios().", call. = FALSE)
  largura <- if (dom %in% names(.RAIS_DIC_LARGURA)) .RAIS_DIC_LARGURA[[dom]] else 0
  
  resolver <- function(xn, d) {
    dn <- .rais_dic_norm(d$codigo, largura)
    keep <- !duplicated(dn)
    dn <- dn[keep]
    de <- d$descricao[keep]
    res <- de[match(xn, dn)]
    larg <- as.integer(names(sort(table(nchar(dn)), decreasing = TRUE))[1])
    falta <- which(is.na(res) & nchar(xn) > 0 & largura > 0)
    for (i in falta) {
      hit <- unique(de[startsWith(dn, xn[i])])
      if (length(hit) == 1) {
        res[i] <- hit
      } else if (nchar(xn[i]) > larg) {
        # código mais longo que o nível do domínio: trunca ao comprimento padrão
        k <- match(substr(xn[i], 1, larg), dn)
        if (!is.na(k)) res[i] <- de[k]
      }
    }
    res
  }
  
  xn <- .rais_dic_norm(x, largura)
  if (dom == "cbo_2002") {
    out <- resolver(xn, dic$dominios$cbo_2002_familia)
    falta <- which(is.na(out) & nchar(xn) > 0)
    out[falta] <- resolver(xn[falta], dic$dominios$cbo_2002_ocupacao)
  } else {
    out <- resolver(xn, dic$dominios[[dom]])
  }
  if (manter_origem) {
    orig <- as.character(x)
    out[is.na(out)] <- orig[is.na(out)]
  }
  out
}

# Acrescenta colunas <coluna>_nome aos data.frames com colunas reconhecidas
# (mapa automático) ou às indicadas em `colunas` (vetor nomeado coluna->dominio).
rais_rotular <- function(df, colunas = NULL, dic = NULL, sufixo = "_nome") {
  dic <- if (is.null(dic)) rais_dic_carregar() else dic
  if (is.null(colunas)) {
    comuns <- intersect(names(df), names(.RAIS_DIC_AUTOMAP))
    colunas <- .RAIS_DIC_AUTOMAP[comuns]
  }
  if (!length(colunas)) return(df)
  originais <- names(df)
  for (col in names(colunas)) {
    df[[paste0(col, sufixo)]] <- rais_traduzir(df[[col]], colunas[[col]], dic = dic)
  }
  ordem <- unlist(lapply(originais, function(nm)
    if (nm %in% names(colunas)) c(nm, paste0(nm, sufixo)) else nm),
    use.names = FALSE)
  df[, ordem, drop = FALSE]
}

# ---- construção via Rscript --------------------------------------------------
if (length(grep("^--file=", commandArgs()))) {
  dic <- rais_dic_salvar(rais_dicionario())
  cat("Dicionário construído a partir de:", dic$arquivo, "\n")
  cat("Variáveis descritas:", nrow(dic$variaveis),
      "| categorias embutidas:", nrow(dic$categorias), "\n\n")
  print(rais_dominios(dic))
}



# =============================================================================
# consulta_rais.R - Consulta à RAIS no PostgreSQL pelo contrato do raisqlr
# =============================================================================
# Adaptado do módulo AEDi upload_raispsql.R para uso em script (sem Shiny).
# O banco segue o contrato do pacote raisqlr: tabelas rais_vinculo_<ano> e
# rais_estabelecimento_<ano> no schema public, nomes de colunas legados.
# A coluna correta de CNAE/CBO em cada ano/era é resolvida com
# raisqlr::rais_coluna() (CNAE 2.0/CBO 2002 de 2006 em diante; CNAE 1.0 até
# 2005; CBO 94 até 2003), com verificação contra o information_schema.
#
# Credenciais no ~/.Renviron (as mesmas variáveis do raisqlr/AEDi):
#   dbrais=meu_banco
#   mte_rais=meu_usuario
#   pwdrais=minha_senha
#   hostraispsql=localhost
#   portarais=5432        # opcional, default 5432
#
# Performance: se o banco ainda não tiver os índices históricos
# ((vinculo_ativo_31_12, municipio), cnae, cbo), rode
# raisqlr::rais_create_indexes().
#
# Uso típico:
#   source("R/consulta_rais.R")
#   rais_anos()                                            # anos no banco
#   rais_colunas(2023)                                     # colunas do ano
#   d <- rais_consulta(2023, cnae = "01", cbo = "1210")     # por município
#   rais_microdados(2023, cnae = "0111", limite = 20)       # linhas cruas
#   rais_distintos(2023, "cnae", municipio = "35")          # códigos em SP
# =============================================================================

NUMERICOS <- c("numeric", "double precision", "integer", "smallint",
               "bigint", "real")

# ---- conexão ----------------------------------------------------------------

rais_conectar <- function(dbname = Sys.getenv("dbrais", "mte_rais"),
                          host = Sys.getenv("hostraispsql", "localhost"),
                          user = Sys.getenv("mte_rais", "mte_rais"),
                          password = Sys.getenv("pwdrais"),
                          port = as.integer(Sys.getenv("portarais", "5432"))) {
  if (!requireNamespace("DBI", quietly = TRUE))
    stop("Pacote DBI necessário.")
  drv <- if (requireNamespace("RPostgres", quietly = TRUE)) {
    RPostgres::Postgres()
  } else if (requireNamespace("RPostgreSQL", quietly = TRUE)) {
    RPostgreSQL::PostgreSQL()
  } else {
    stop("Instale o RPostgres: install.packages('RPostgres').")
  }
  DBI::dbConnect(drv, dbname = dbname, host = host, user = user,
                 password = password, port = port)
}

.rais_con_automatica <- function(con) {
  if (!is.null(con)) return(list(con = con, fechar = FALSE))
  if (!nzchar(Sys.getenv("pwdrais")) && !nzchar(Sys.getenv("dbrais")))
    warning("Variáveis dbrais/mte_rais/pwdrais/hostraispsql ausentes no .Renviron; ",
            "a conexão tende a falhar.")
  con <- tryCatch(
    rais_conectar(),
    error = function(e)
      stop("Falha ao conectar (", conditionMessage(e),
           "). Confira dbrais/mte_rais/pwdrais/hostraispsql no .Renviron.",
           call. = FALSE))
  list(con = con, fechar = TRUE)
}

# ---- metadados --------------------------------------------------------------

rais_tabelas <- function(con = NULL) {
  ca <- .rais_con_automatica(con)
  on.exit(if (ca$fechar) DBI::dbDisconnect(ca$con), add = TRUE)
  DBI::dbGetQuery(ca$con, paste0(
    "SELECT table_name FROM information_schema.tables ",
    "WHERE table_schema = 'public' ",
    "AND table_name ~ '^rais_(vinculo|estabelecimento)_[0-9]{4}$' ",
    "ORDER BY table_name"))$table_name
}

# Anos disponíveis no banco (derivados dos nomes das tabelas).
rais_anos <- function(tabela = c("ambas", "vinculo", "estabelecimento"),
                      con = NULL) {
  tabela <- match.arg(tabela)
  tabs <- rais_tabelas(con)
  if (tabela != "ambas")
    tabs <- tabs[grepl(paste0("^rais_", tabela, "_"), tabs)]
  sort(unique(as.numeric(sub(".*_([0-9]{4})$", "\\1", tabs))),
       decreasing = TRUE)
}

.rais_cols <- function(con, tabela_db) {
  res <- DBI::dbGetQuery(con, paste0(
    "SELECT column_name, data_type FROM information_schema.columns ",
    "WHERE table_schema = 'public' AND table_name = '", tabela_db, "'"))
  if (!nrow(res))
    stop("Tabela public.", tabela_db, " inexistente. Anos disponíveis: ",
         paste(rais_anos(con = con), collapse = ", "), call. = FALSE)
  res
}

# Colunas (nome + tipo no PostgreSQL) da tabela do ano.
rais_colunas <- function(ano, tabela = c("vinculo", "estabelecimento"),
                         con = NULL) {
  tabela <- match.arg(tabela)
  ca <- .rais_con_automatica(con)
  on.exit(if (ca$fechar) DBI::dbDisconnect(ca$con), add = TRUE)
  .rais_cols(ca$con, sprintf("rais_%s_%s", tabela, ano))
}

# ---- resolução de coluna por conceito/era e construção de predicados --------

.rais_safe_coluna <- function(ano, tabela, conceito) {
  tryCatch(raisqlr::rais_coluna(ano, tabela, conceito),
           error = function(e) NA_character_)
}

.rais_col_conceito <- function(cols, ano, tabela, conceito) {
  cand <- switch(
    conceito,
    cnae = c(.rais_safe_coluna(ano, tabela, "cnae_2_0"),
             .rais_safe_coluna(ano, tabela, "cnae_95")),
    cbo = c(.rais_safe_coluna(ano, tabela, "cbo_2002"),
            .rais_safe_coluna(ano, tabela, "cbo_94")))
  cand <- c(cand, grep(if (conceito == "cnae") "^cnae" else "^cbo",
                       cols$column_name, value = TRUE))
  hit <- cand[!is.na(cand) & cand %in% cols$column_name]
  if (!length(hit)) return(list(coluna = NA_character_, tipo = NA_character_))
  list(coluna = hit[1],
       tipo = cols$data_type[match(hit[1], cols$column_name)])
}

# Predicado SQL de códigos CNAE/CBO. Semântica de prefixo: informe o código
# sem dígito verificador ("0111" casa com 0111, 0111-3 e 01113; "01" casa com
# toda a divisão 01). Em coluna numérica, o texto é completado com zeros à
# esquerda para repor zeros perdidos na gravação (ex.: 0111 gravado como 111).
.rais_pred_codigos <- function(col, tipo, codigos, pad = 4, negar = FALSE) {
  if (is.null(codigos)) return(NULL)
  codigos <- trimws(as.character(codigos))
  prefs <- sub("^([0-9]+).*$", "\\1", codigos)
  prefs <- unique(prefs[grepl("^[0-9]+$", prefs)])
  if (!length(prefs)) {
    warning("Filtro de código sem dígitos foi ignorado.")
    return(NULL)
  }
  pats <- if (tipo %in% NUMERICOS) {
    sprintf("lpad(CAST(%s AS text), %d, '0') LIKE '%s%%'", col, pad, prefs)
  } else {
    sprintf("%s LIKE '%s%%'", col, prefs)
  }
  pred <- paste(pats, collapse = " OR ")
  if (length(pats) > 1) pred <- paste0("(", pred, ")")
  if (negar) pred <- paste0("NOT (", pred, ")")
  pred
}

# Predicado SQL de município: códigos completos de 6 dígitos ou prefixo de
# UF com 2 dígitos (ex.: "35" para todo o estado de SP).
.rais_pred_municipio <- function(col, tipo, municipios) {
  if (is.null(municipios)) return(NULL)
  m <- gsub("[^0-9]", "", trimws(as.character(municipios)))
  m <- unique(m[nzchar(m)])
  if (!length(m)) return(NULL)
  ufs <- m[nchar(m) <= 2]
  cods <- m[nchar(m) > 2]
  pats <- character(0)
  if (length(cods)) {
    pats <- c(pats, if (tipo %in% NUMERICOS) {
      sprintf("%s IN (%s)", col, paste(cods, collapse = ", "))
    } else {
      sprintf("CAST(%s AS text) IN ('%s')", col, paste(cods, collapse = "','"))
    })
  }
  if (length(ufs)) {
    pats <- c(pats, if (tipo %in% NUMERICOS) {
      sprintf("trunc(%s / 10000) IN (%s)", col, paste(ufs, collapse = ", "))
    } else {
      paste(sprintf("CAST(%s AS text) LIKE '%s%%'", col, ufs), collapse = " OR ")
    })
  }
  pred <- paste(pats, collapse = " AND ")
  if (length(pats) > 1) pred <- paste0("(", pred, ")")
  pred
}

.rais_blacklist_sql <- c(
  "count", "sum", "avg", "min", "max", "round", "cast", "as", "text",
  "nullif", "coalesce", "trunc", "lpad", "and", "or", "not", "distinct",
  "abs", "greatest", "least", "integer", "smallint", "bigint", "numeric",
  "double", "precision", "real")

# Valida medidas contra as colunas da tabela; descarta as que citam colunas
# inexistentes (avisando), para tolerar variações de layout entre anos.
.rais_valida_medidas <- function(medidas, cols, tabela_db) {
  nms <- names(medidas)
  if (is.null(nms) || any(!nzchar(nms))) {
    nms <- if (is.null(nms)) rep("", length(medidas)) else nms
    nms <- ifelse(!nzchar(nms), gsub("[^0-9a-zA-Z]", "_", medidas), nms)
    names(medidas) <- nms
  }
  names(medidas) <- make.unique(gsub("[^0-9a-zA-Z_]", "_", names(medidas)))
  keep <- vapply(seq_along(medidas), function(i) {
    toks <- regmatches(medidas[i],
                       gregexpr("[A-Za-z_][A-Za-z_0-9]*", medidas[i]))[[1]]
    falta <- setdiff(tolower(toks),
                     c(.rais_blacklist_sql, tolower(cols$column_name)))
    if (length(falta)) {
      warning(sprintf(
        "Medida '%s' cita coluna(s) ausente(s) em %s (%s); descartada.",
        names(medidas)[i], tabela_db, paste(falta, collapse = ", ")))
      return(FALSE)
    }
    TRUE
  }, logical(1))
  medidas[keep]
}

# Prepara conexão, colunas e cláusula WHERE compartilhada pelas consultas.
.rais_prepara <- function(ano, tabela, cnae, cbo, municipio, negar, ativos,
                          criterio, con) {
  ca <- .rais_con_automatica(con)
  tabela_db <- sprintf("rais_%s_%s", tabela, ano)
  cols <- .rais_cols(ca$con, tabela_db)
  ccnae <- .rais_col_conceito(cols, ano, tabela, "cnae")
  ccbo <- .rais_col_conceito(cols, ano, tabela, "cbo")
  
  preds <- character(0)
  if (tabela == "vinculo" && isTRUE(ativos) &&
      "vinculo_ativo_31_12" %in% cols$column_name) {
    tv <- cols$data_type[match("vinculo_ativo_31_12", cols$column_name)]
    preds <- c(preds, if (tv %in% NUMERICOS) "vinculo_ativo_31_12 = 1"
               else "vinculo_ativo_31_12 = '1'")
    # RAIS 2024+: vínculo ativo exige também não estar abandonado
    if (as.integer(ano) >= 2024 &&
        "ind_vinculo_abandonado" %in% cols$column_name) {
      ta <- cols$data_type[match("ind_vinculo_abandonado", cols$column_name)]
      preds <- c(preds, if (ta %in% NUMERICOS) "ind_vinculo_abandonado = 0"
                 else "ind_vinculo_abandonado = '0'")
    }
  }
  if (!is.null(cnae)) {
    if (is.na(ccnae$coluna))
      stop("Nenhuma coluna de CNAE em ", tabela_db, call. = FALSE)
    preds <- c(preds,
               .rais_pred_codigos(ccnae$coluna, ccnae$tipo, cnae, negar = negar))
  }
  if (!is.null(cbo)) {
    if (is.na(ccbo$coluna))
      stop("Nenhuma coluna de CBO em ", tabela_db,
           " (CBO só existe na tabela vinculo).", call. = FALSE)
    preds <- c(preds,
               .rais_pred_codigos(ccbo$coluna, ccbo$tipo, cbo, negar = negar))
  }
  if (!is.null(municipio) && "municipio" %in% cols$column_name) {
    tm <- cols$data_type[match("municipio", cols$column_name)]
    preds <- c(preds, .rais_pred_municipio("municipio", tm, municipio))
  }
  if (!is.null(criterio) && nzchar(trimws(criterio)))
    preds <- c(preds, trimws(criterio))
  
  list(con = ca$con, fechar = ca$fechar, tabela_db = tabela_db, cols = cols,
       cnae = ccnae$coluna, cbo = ccbo$coluna,
       where = if (length(preds)) paste("WHERE", paste(preds, collapse = " AND "))
       else "")
}

.rais_monta_select <- function(ano, tabela_db, where, medidas, grp,
                               ordenar = TRUE, limite = NULL) {
  sel <- c(sprintf("%s AS ano", as.integer(ano)),
           if (length(grp)) grp,
           sprintf("%s AS %s", medidas, names(medidas)))
  sql <- sprintf("SELECT %s FROM %s %s",
                 paste(sel, collapse = ", "), tabela_db, where)
  if (length(grp)) sql <- paste0(sql, " GROUP BY ", paste(grp, collapse = ", "))
  if (ordenar && length(grp) && grepl("^(COUNT|SUM|AVG)", medidas[[1]]))
    sql <- paste0(sql, " ORDER BY ", length(grp) + 2, " DESC")
  if (!is.null(limite) && is.finite(limite))
    sql <- paste0(sql, " LIMIT ", as.integer(limite))
  sql
}

.rais_rodar <- function(con, sql) {
  tryCatch(
    DBI::dbGetQuery(con, sql),
    error = function(e)
      stop("Consulta falhou: ", conditionMessage(e), "\nSQL: ", sql,
           call. = FALSE))
}

# ---- consultas --------------------------------------------------------------

# Consulta agregada à RAIS por ano, com filtros por CNAE, CBO e município.
#
# ano: ano (ou vetor de anos; resultados empilhados com coluna `ano`)
# tabela: "vinculo" ou "estabelecimento"
# cnae/cbo: código ou vetor de códigos, sem dígito verificador, com
#   semântica de prefixo ("01" = divisão 01; "0111" = classe 0111-3;
#   "1210" = CBO 1210 e famílias 1210xx)
# municipio: código de 6 dígitos ou prefixo de UF com 2 dígitos ("35" = SP)
# negar: TRUE exclui os códigos de cnae/cbo informados
# ativos: TRUE restringe a vínculos ativos em 31/12 (só tabela vinculo);
#   a partir de 2024 exige também ind_vinculo_abandonado = 0
# medidas: named vector de expressões SQL (default: contagem e remunerações)
# agrupar_por: "municipio" (default), "cnae", "cbo", outro nome de coluna ou
#   vetor com combinações; NULL agrega tudo
# criterio: condição SQL extra (ex.: "CAST(cbo_ocupacao_2002 AS text) ~* '^13'")
# limite: limite de linhas (NULL não limita)
# con: conexão DBI aberta; NULL abre/fecha automaticamente
rais_consulta <- function(ano, tabela = c("vinculo", "estabelecimento"),
                          cnae = NULL, cbo = NULL, municipio = NULL,
                          negar = FALSE, ativos = TRUE, medidas = NULL,
                          agrupar_por = "municipio", criterio = NULL,
                          ordenar = TRUE, limite = NULL, con = NULL) {
  if (length(ano) > 1) {
    res <- lapply(ano, function(a)
      rais_consulta(a, tabela = tabela, cnae = cnae, cbo = cbo,
                    municipio = municipio, negar = negar, ativos = ativos,
                    medidas = medidas, agrupar_por = agrupar_por,
                    criterio = criterio, ordenar = ordenar, limite = limite,
                    con = con))
    out <- if (requireNamespace("data.table", quietly = TRUE)) {
      as.data.frame(data.table::rbindlist(res, fill = TRUE))
    } else {
      do.call(rbind, res)
    }
    rownames(out) <- NULL
    return(out)
  }
  tabela <- match.arg(tabela)
  p <- .rais_prepara(ano, tabela, cnae, cbo, municipio, negar, ativos,
                     criterio, con)
  on.exit(if (p$fechar) DBI::dbDisconnect(p$con), add = TRUE)
  
  if (is.null(medidas)) {
    medidas <- if (tabela == "vinculo") {
      c(qtd_vinculos = "COUNT(*)",
        remun_media_dezembro = "ROUND(CAST(AVG(vl_remun_dezembro_nom) AS numeric), 2)",
        remun_total_dezembro = "SUM(vl_remun_dezembro_nom)")
    } else {
      c(qtd_estabelecimentos = "COUNT(*)")
    }
  }
  medidas <- .rais_valida_medidas(medidas, p$cols, p$tabela_db)
  if (!length(medidas))
    stop("Nenhuma medida válida restante para ", p$tabela_db, call. = FALSE)
  
  grp <- character(0)
  if (!is.null(agrupar_por)) {
    grp <- vapply(agrupar_por, function(g) {
      if (g == "cnae" && !is.na(p$cnae)) return(p$cnae)
      if (g == "cbo" && !is.na(p$cbo)) return(p$cbo)
      if (g == "municipio" && "municipio" %in% p$cols$column_name)
        return("municipio")
      if (g %in% p$cols$column_name) return(g)
      stop("Agrupamento '", g, "' inexistente em ", p$tabela_db,
           ". Use rais_colunas(", ano, ", '", tabela, "') para listar.",
           call. = FALSE)
    }, character(1), USE.NAMES = FALSE)
  }
  sql <- .rais_monta_select(ano, p$tabela_db, p$where, medidas, grp,
                            ordenar, limite)
  .rais_rodar(p$con, sql)
}

# Amostra de microdados (linhas cruas) com os mesmos filtros.
rais_microdados <- function(ano, tabela = c("vinculo", "estabelecimento"),
                            colunas = NULL, cnae = NULL, cbo = NULL,
                            municipio = NULL, negar = FALSE, ativos = TRUE,
                            criterio = NULL, limite = 100, con = NULL) {
  tabela <- match.arg(tabela)
  p <- .rais_prepara(ano, tabela, cnae, cbo, municipio, negar, ativos,
                     criterio, con)
  on.exit(if (p$fechar) DBI::dbDisconnect(p$con), add = TRUE)
  
  if (is.null(colunas)) {
    cand <- c("municipio", p$cnae, p$cbo, "vinculo_ativo_31_12",
              "vl_remun_media_nom", "vl_remun_dezembro_nom",
              "vl_remun_janeiro_nom", "idade", "sexo_trabalhador",
              "escolaridade_apos_2005", "grau_instrucao_apos_2005",
              "tempo_emprego", "qtd_hora_contr", "tipo_vinculo",
              "tamanho_estabelecimento", "ind_cei_vinculado",
              "natureza_juridica")
    colunas <- cand[!is.na(cand) & cand %in% p$cols$column_name]
  } else {
    falta <- setdiff(colunas, p$cols$column_name)
    if (length(falta))
      stop("Coluna(s) inexistente(s) em ", p$tabela_db, ": ",
           paste(falta, collapse = ", "), call. = FALSE)
  }
  sql <- sprintf("SELECT %s FROM %s %s",
                 paste(colunas, collapse = ", "), p$tabela_db, p$where)
  if (!is.null(limite) && is.finite(limite))
    sql <- paste0(sql, " LIMIT ", as.integer(limite))
  .rais_rodar(p$con, sql)
}

# Distribuição dos valores de uma coluna (códigos presentes e contagem),
# aceitando os apelidos "cnae", "cbo", "municipio" ou nome real de coluna.
rais_distintos <- function(ano, coluna = "cnae",
                           tabela = c("vinculo", "estabelecimento"),
                           cnae = NULL, cbo = NULL, municipio = NULL,
                           negar = FALSE, ativos = TRUE, criterio = NULL,
                           limite = NULL, con = NULL) {
  tabela <- match.arg(tabela)
  p <- .rais_prepara(ano, tabela, cnae, cbo, municipio, negar, ativos,
                     criterio, con)
  on.exit(if (p$fechar) DBI::dbDisconnect(p$con), add = TRUE)
  
  col <- if (coluna == "cnae") {
    p$cnae
  } else if (coluna == "cbo") {
    p$cbo
  } else if (coluna == "municipio" && "municipio" %in% p$cols$column_name) {
    "municipio"
  } else if (coluna %in% p$cols$column_name) {
    coluna
  }
  if (!length(col) || is.na(col))
    stop("Coluna '", coluna, "' não disponível em ", p$tabela_db, call. = FALSE)
  
  sql <- sprintf("SELECT %s AS %s, COUNT(*) AS qtd FROM %s %s GROUP BY 1 ORDER BY 2 DESC",
                 col, coluna, p$tabela_db, p$where)
  if (!is.null(limite) && is.finite(limite))
    sql <- paste0(sql, " LIMIT ", as.integer(limite))
  .rais_rodar(p$con, sql)
}

# ---- exemplos ---------------------------------------------------------------
# source("R/consulta_rais.R")
#
# con <- rais_conectar()                    # usa dbrais/mte_rais/pwdrais/...
# rais_anos(con = con)                      # anos carregados no banco
# rais_colunas(2023, con = con)             # colunas e tipos do ano
#
# # Vínculos ativos por município, CNAE divisão 01 (agropecuária), SP:
# rais_consulta(2023, cnae = "01", municipio = "35", con = con)
#
# # Série de vínculos e massa salarial por município, classe 0111-3:
# rais_consulta(2019:2023, cnae = "0111", con = con)
#
# # Estabelecimentos por município e CNAE, sem vínculo ativo em CBO 1210:
#   rais_consulta(2023, tabela = "estabelecimento", cnae = "10",
#               cbo = "1210", negar = TRUE, con = con)
#
# # Ocupações mais comuns dentro de um recorte:
# rais_distintos(2023, "cbo", cnae = "01", municipio = "35", con = con)
#
# # Amostra de microdados com filtros:
# rais_microdados(2023, cnae = "0111", cbo = "6220", municipio = "355030",
#                 limite = 50, con = con)
#
# # Medidas próprias (expressões SQL nomeadas):
# rais_consulta(2023, cnae = "01",
#               medidas = c(n = "COUNT(*)",
#                           idade_media = "ROUND(AVG(idade), 1)"),
#               agrupar_por = "cnae", con = con)
#
# DBI::dbDisconnect(con)
