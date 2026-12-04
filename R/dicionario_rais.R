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
