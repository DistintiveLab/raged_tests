###############################################################################
# processa_cafecaged.R
#
# Processa as tabelas do CAGED do setor cafeeiro já extraídas (nenhum acesso
# a banco: tudo é lido dos CSVs em data/saidas/cafecaged/) e grava as tabelas
# definitivas (tidy) que alimentam o relatório HTML do CAGED
# (data/saidas/consulta_cafecaged.html, gerado por /tmp/gera_html_cafecaged.R).
#
# Fontes (NÃO modificar; dardo exportado em 01/12/2026):
#   consulta28559376.csv                    E = massa salarial das movimentações (R$)
#   consulta61153888.csv                    S = saldo (admissões - desligamentos)
#   consulta6138711.csv                     X = tempo de emprego acumulado (meses-homem)
#   consulta70190965_qtd_movimentacoes.csv  M = quantidade de movimentações (adm + desl)
#   Q1.csv ... Q5.csv                       Novo CAGED (Teradata), 202001-202609
#
# Formato dos 4 CSVs do dardo (CAGEDEST, recorte de 6 subclasses CNAE 2.0:
# 0134200, 1081301, 1081302, 1082100, 4621400, 4637101; "Seleções vigentes"
# idênticas nos 4 arquivos; 420 meses pedidos Jan/1985-Dez/2019, dados
# retornados apenas de Jan/2007 em diante, com 2007 severamente parcial):
#   - sep = ";", encoding latin-1, valores INTEIROS (sem separador de milhar);
#   - linhas (1-based; a linha em branco após "Total" é pulada pelo read.csv):
#     [1] dimensões, [2] meses, [3] subatividades, [4:30] 27 UFs, [31] "Total",
#     [33] "Seleções vigentes", [34] cabeçalho de critérios, [35:] critérios;
#   - colunas: [1] rótulo de linha + 156 blocos de 5 colunas (mês x 5
#     subatividades, ordem DECRESCENTE Dez/2019 -> Jan/2007) + bloco "Total"
#     em [782:786] (soma dos 156 meses);
#   - subatividades (posição k dentro do bloco): 0 Agricultura e Silvicultura;
#     1 Beneficiamento, Moagem, Torrefação e Fábrica de Produtos Alimentares;
#     2 Produtos Agrícolas Não-Beneficiados; 3 Produtos Agropecuários Prod
#     Extrativos; 4 Total. Mapeamento para CNAE por semântica + eliminação:
#     0134200; 1081301 + 1081302 + 1082100; 4621400 (grão); 4637101 (torrado).
#
# Medidas identificadas por inferência (ver seção 2 do relatório HTML): E/M é
# o salário médio por movimentação da época; X/M são meses de emprego por
# movimentação (X = "TEMP EMP P", "acumulado = soma", do layout CAGEDEST);
# admissoes = (M + S) / 2 e desligamentos = (M - S) / 2 (paridade exata
# validada em todas as 21.980 células).
#
# Saídas (data/saidas/, UTF-8, 8 CSVs):
#   caged_cafe_dardo_mensal.csv     156 meses x 28 linhas (27 UFs + Brasil) x 5 subatividades
#   caged_cafe_dardo_anual.csv      ano x 5 subatividades (Brasil) + razões derivadas
#   caged_cafe_dardo_uf_anual.csv   ano x 28 linhas (Brasil + 27 UFs), recorte total
#   caged_cafe_novo_mensal.csv      Q1 (202001-202609) + ano/mes
#   caged_cafe_novo_municipios.csv  Q2 com nomes de município (dicionário RAIS)
#   caged_cafe_novo_perfil.csv      Q3 com rótulos de sexo/raça do Novo CAGED
#   caged_cafe_novo_sazonal.csv     Q4 + saldo médio por mês-do-ano no dardo (2008-2019 e 2015-2019)
#   caged_cafe_novo_cbo.csv         Q5 com nomes de CBO (dicionário RAIS)
#
# Uso (da raiz do repositório):
#   Rscript R/processa_cafecaged.R
#
# O script é AUTOVALIDANTE: soma das 27 UFs = linha Total, soma das 4
# subatividades = coluna Total, bloco Total geral = soma dos 156 meses,
# paridade de admissões/desligamentos, totais de referência do dardo e
# recomputação de Q1/Q2/Q3/Q4/Q5 - qualquer divergência aborta com stop()
# ANTES de gravar qualquer saída. source() em sessão interativa apenas
# carrega as definições (guarda --file=, padrão de R/gerar_tabelas_graficos.R).
#
# Observação: sourcing de R/dicionario_rais.R sob Rscript reconstrói o
# dicionário (~5s + avisos "New names" do readxl) - ruído esperado.
###############################################################################

options(stringsAsFactors = FALSE)

## ---- 0. Config -----------------------------------------------------------------

ARQ_DARDO <- c(
  massa_salarial = "data/saidas/cafecaged/consulta28559376.csv",
  saldo          = "data/saidas/cafecaged/consulta61153888.csv",
  tempo_emprego  = "data/saidas/cafecaged/consulta6138711.csv",
  movimentacoes  = "data/saidas/cafecaged/consulta70190965_qtd_movimentacoes.csv"
)

ARQ_Q <- c(
  mensal     = "data/saidas/cafecaged/Q1.csv",
  municipios = "data/saidas/cafecaged/Q2.csv",
  perfil     = "data/saidas/cafecaged/Q3.csv",
  sazonal    = "data/saidas/cafecaged/Q4.csv",
  cbo        = "data/saidas/cafecaged/Q5.csv"
)

ARQ_DICIONARIO <- "R/dicionario_rais.R"
DIR_SAIDA      <- "data/saidas"

MEDIDAS <- c("movimentacoes", "saldo", "massa_salarial", "tempo_emprego")

SAIDAS <- c(
  dardo_mensal    = "caged_cafe_dardo_mensal.csv",
  dardo_anual     = "caged_cafe_dardo_anual.csv",
  dardo_uf_anual  = "caged_cafe_dardo_uf_anual.csv",
  novo_mensal     = "caged_cafe_novo_mensal.csv",
  novo_municipios = "caged_cafe_novo_municipios.csv",
  novo_perfil     = "caged_cafe_novo_perfil.csv",
  novo_sazonal    = "caged_cafe_novo_sazonal.csv",
  novo_cbo        = "caged_cafe_novo_cbo.csv"
)

## UFs do dardo (código IBGE -> sigla/nome); uf_cod 0 = linha "Total" (Brasil)
.UFS <- data.frame(
  cod = c(11L, 12L, 13L, 14L, 15L, 16L, 17L, 21L, 22L, 23L, 24L, 25L, 26L,
          27L, 28L, 29L, 31L, 32L, 33L, 35L, 41L, 42L, 43L, 50L, 51L, 52L, 53L),
  sigla = c("RO", "AC", "AM", "RR", "PA", "AP", "TO", "MA", "PI", "CE", "RN",
            "PB", "PE", "SE", "AL", "BA", "MG", "ES", "RJ", "SP", "PR", "SC",
            "RS", "MS", "MT", "GO", "DF"),
  nome = c("Rondônia", "Acre", "Amazonas", "Roraima", "Pará", "Amapá",
           "Tocantins", "Maranhão", "Piauí", "Ceará", "Rio Grande do Norte",
           "Paraíba", "Pernambuco", "Sergipe", "Alagoas", "Bahia",
           "Minas Gerais", "Espírito Santo", "Rio de Janeiro", "São Paulo",
           "Paraná", "Santa Catarina", "Rio Grande do Sul",
           "Mato Grosso do Sul", "Mato Grosso", "Goiás", "Distrito Federal")
)

## Subatividade do dardo (posição k) -> etapa da cadeia e CNAEs correspondentes
.SUBATIV <- data.frame(
  k = 0:4,
  etapa = c("Cultivo / colheita",
            "Beneficiamento e produtos à base de café",
            "Atacadista de café em grão",
            "Atacadista de café torrado",
            "Total (6 subclasses)"),
  cnae = c("0134200",
           "1081301;1081302;1082100",
           "4621400",
           "4637101",
           "0134200;1081301;1081302;1082100;4621400;4637101")
)

## Rótulos do Novo CAGED (codificação PRÓPRIA, distinta da RAIS/CAGEDEST)
.RACA_NOVO <- c("1" = "Branca", "2" = "Preta", "3" = "Parda", "4" = "Amarela",
                "5" = "Indígena", "6" = "Não informada", "9" = "Não identificada")
.SEXO_NOVO <- c("M" = "Masculino", "F" = "Feminino", "ND" = "Não identificado")
.FLUXO_NOVO <- c("Admissao" = "Admissão", "Desligamento" = "Desligamento")

.MES_ABR <- c(Jan = 1L, Fev = 2L, Mar = 3L, Abr = 4L, Mai = 5L, Jun = 6L,
              Jul = 7L, Ago = 8L, Set = 9L, Out = 10L, Nov = 11L, Dez = 12L)
.MES_NOME <- c("janeiro", "fevereiro", "março", "abril", "maio", "junho",
               "julho", "agosto", "setembro", "outubro", "novembro", "dezembro")

## ---- 1. Helpers ------------------------------------------------------------------

.ler_dardo <- function(arq) {
  read.csv(arq, sep = ";", header = FALSE, colClasses = "character",
           fileEncoding = "latin1", check.names = FALSE)
}

## Lê os Q*.csv: campos com aspas e espaços à direita -> lê como character,
## aplica trimws e converte para número apenas as colunas 100% numéricas.
.ler_q <- function(arq) {
  x <- read.csv(arq, header = TRUE, colClasses = "character",
                fileEncoding = "UTF-8", check.names = FALSE)
  for (nm in names(x)) {
    x[[nm]] <- trimws(x[[nm]])
    v <- suppressWarnings(as.numeric(x[[nm]]))
    if (length(v) > 0 && !anyNA(v)) x[[nm]] <- v
  }
  x
}

.num <- function(x) {
  x <- trimws(as.character(x))
  x[!nzchar(x)] <- NA_character_
  suppressWarnings(as.numeric(x))
}

.ck <- function(rotulo, ok) {
  if (!isTRUE(all(ok))) stop("FALHOU: ", rotulo, call. = FALSE)
  cat("  [OK] ", rotulo, "\n", sep = "")
}

.comp_de_lab <- function(lab) {
  ## "Dez/2019" -> 201912L (AAAAMM)
  mes <- .MES_ABR[sub("^([A-Za-z]{3})/([0-9]{4})$", "\\1", lab)]
  ano <- as.integer(sub("^([A-Za-z]{3})/([0-9]{4})$", "\\2", lab))
  ano * 100L + mes
}

.achatar_dardo <- function(d) {
  ## Achata um CSV do dardo em formato long: 28 linhas de dados (27 UFs +
  ## "Total") x 157 blocos (156 meses + "Total geral") x 5 subatividades.
  ## uf_cod 0 = linha "Total" (Brasil); competencia NA = bloco "Total geral"
  ## (soma dos 156 meses, colunas 782-786).
  lin_dados <- 4:31
  uf_lab <- trimws(as.character(unlist(d[lin_dados, 1], use.names = FALSE)))
  uf_cod <- rep(NA_integer_, length(uf_lab))
  sel <- uf_lab != "Total"
  uf_cod[sel] <- as.integer(sub("^([0-9]+) - .*$", "\\1", uf_lab[sel]))
  uf_cod[!sel] <- 0L
  col_bloco <- c(5L * (0:155) + 2L, 782L)
  comp <- c(vapply(0:155, function(j) .comp_de_lab(d[2, 5L * j + 2L]), integer(1)),
            NA_integer_)
  m <- as.matrix(d[lin_dados, 2:786])
  lin <- rep(seq_len(28L), each = 157L * 5L)
  blo <- rep(rep(seq_len(157L), each = 5L), times = 28L)
  kk <- rep(1:5, times = 28L * 157L)
  cols <- col_bloco[blo] + (kk - 1L)
  data.frame(
    uf_cod = uf_cod[lin],
    competencia = comp[blo],
    subativ_k = kk - 1L,
    subatividade = trimws(as.character(unlist(d[3, cols], use.names = FALSE))),
    valor = .num(m[cbind(lin, cols - 1L)])
  )
}

.gravar <- function(objeto, arq) {
  utils::write.csv(objeto, file.path(DIR_SAIDA, arq), row.names = FALSE,
                   fileEncoding = "UTF-8", na = "")
}

## ---- 2. Processamento ------------------------------------------------------------

processa_cafecaged <- function() {

  cat("== processa_cafecaged.R ==\n")
  cat("Fontes: 4 CSVs dardo (CAGEDEST) + Q1-Q5 (Novo CAGED) em data/saidas/cafecaged/\n\n")

  ## -- 2.1 Dardo: leitura e achatamento ------------------------------------------

  brutos <- lapply(ARQ_DARDO, .ler_dardo)

  ## meses, subatividades e UFs identicos nos 4 arquivos?
  .rotulos <- function(dd) {
    c(as.character(unlist(dd[2:3, 1:786], use.names = FALSE)),
      as.character(unlist(dd[4:31, 1], use.names = FALSE)))
  }
  rot <- vapply(brutos, .rotulos, character(1600))
  .ck("dardo: rótulos (meses, subatividades, UFs) idênticos nos 4 arquivos",
      all(rot == rot[, 1]))

  chaves <- c("uf_cod", "competencia", "subativ_k", "subatividade")
  longos <- lapply(names(ARQ_DARDO), function(md) {
    a <- .achatar_dardo(brutos[[md]])
    names(a)[names(a) == "valor"] <- md
    a[, c(chaves, md)]
  })
  d <- Reduce(function(x, y) merge(x, y, by = chaves, all = TRUE), longos)

  .ck("dardo: 21.980 células (28 linhas x 157 blocos x 5 subatividades), nenhuma medida ausente",
      nrow(d) == 28 * 157 * 5 && !anyNA(d[, MEDIDAS]))

  ## -- 2.2 Integridades do dardo --------------------------------------------------

  .batem <- function(mx, rotulo, n_esperado) {
    ok <- nrow(mx) == n_esperado
    for (v in MEDIDAS) {
      ok <- ok && isTRUE(all(mx[[paste0(v, ".s")]] == mx[[paste0(v, ".r")]]))
    }
    .ck(rotulo, ok)
  }

  mens <- subset(d, !is.na(competencia))

  sA <- aggregate(subset(mens, uf_cod != 0)[, MEDIDAS],
                  by = list(competencia = subset(mens, uf_cod != 0)$competencia,
                            subativ_k = subset(mens, uf_cod != 0)$subativ_k),
                  FUN = sum)
  rA <- subset(mens, uf_cod == 0)[, c("competencia", "subativ_k", MEDIDAS)]
  .batem(merge(sA, rA, by = c("competencia", "subativ_k"), suffixes = c(".s", ".r")),
         "dardo: soma das 27 UFs = linha Total (156 meses x 5 subativ. x 4 medidas)",
         156 * 5)

  sB <- aggregate(subset(mens, subativ_k != 4)[, MEDIDAS],
                  by = list(uf_cod = subset(mens, subativ_k != 4)$uf_cod,
                            competencia = subset(mens, subativ_k != 4)$competencia),
                  FUN = sum)
  rB <- subset(mens, subativ_k == 4)[, c("uf_cod", "competencia", MEDIDAS)]
  .batem(merge(sB, rB, by = c("uf_cod", "competencia"), suffixes = c(".s", ".r")),
         "dardo: soma das 4 subatividades = coluna Total (28 linhas x 156 meses x 4 medidas)",
         28 * 156)

  sC <- aggregate(mens[, MEDIDAS],
                  by = list(uf_cod = mens$uf_cod, subativ_k = mens$subativ_k),
                  FUN = sum)
  rC <- subset(d, is.na(competencia))[, c("uf_cod", "subativ_k", MEDIDAS)]
  .batem(merge(sC, rC, by = c("uf_cod", "subativ_k"), suffixes = c(".s", ".r")),
         "dardo: bloco Total geral = soma dos 156 meses (28 linhas x 5 subativ. x 4 medidas)",
         28 * 5)

  ## -- 2.3 Derivações e rótulos ---------------------------------------------------

  .ck("dardo: paridade (M + S par e |S| <= M) nas 21.980 células",
      all((d$movimentacoes + d$saldo) %% 2 == 0) &&
        all(abs(d$saldo) <= d$movimentacoes))

  d$admissoes <- (d$movimentacoes + d$saldo) / 2
  d$desligamentos <- (d$movimentacoes - d$saldo) / 2

  d$uf_sigla <- ifelse(d$uf_cod == 0, "BR", .UFS$sigla[match(d$uf_cod, .UFS$cod)])
  d$uf_nome <- ifelse(d$uf_cod == 0, "Brasil", .UFS$nome[match(d$uf_cod, .UFS$cod)])
  .ck("dardo: 27 UFs mapeadas por código IBGE (linha Total -> Brasil)",
      all(!is.na(d$uf_sigla)) && all(!is.na(d$uf_nome)))

  ## (etapa/cnae ainda não existem: junte agora pelo k)
  labs <- data.frame(subativ_k = 0:4,
                     subatividade = unique(d$subatividade[order(d$subativ_k)]),
                     etapa = .SUBATIV$etapa, cnae = .SUBATIV$cnae)
  d$etapa <- labs$etapa[match(d$subativ_k, labs$subativ_k)]
  d$cnae <- labs$cnae[match(d$subativ_k, labs$subativ_k)]

  mens <- subset(d, !is.na(competencia))
  mens$ano <- mens$competencia %/% 100L

  ## -- 2.4 Agregações do dardo ------------------------------------------------------

  an <- aggregate(
    cbind(movimentacoes, admissoes, desligamentos, saldo, massa_salarial,
          tempo_emprego) ~ ano + subativ_k,
    data = subset(mens, uf_cod == 0), FUN = sum)
  an <- merge(an, labs, by = "subativ_k")
  an$salario_medio_por_mov <- an$massa_salarial / an$movimentacoes
  an$tempo_emprego_por_mov <- an$tempo_emprego / an$movimentacoes
  an$tempo_emprego_por_deslig <- ifelse(an$desligamentos > 0,
                                        an$tempo_emprego / an$desligamentos,
                                        NA_real_)
  an$ano_parcial <- an$ano == 2007
  an <- an[order(an$ano, an$subativ_k), ]

  uf_an <- aggregate(
    cbind(movimentacoes, admissoes, desligamentos, saldo, massa_salarial,
          tempo_emprego) ~ ano + uf_cod,
    data = subset(mens, subativ_k == 4), FUN = sum)
  uf_an$uf_sigla <- ifelse(uf_an$uf_cod == 0, "BR", .UFS$sigla[match(uf_an$uf_cod, .UFS$cod)])
  uf_an$uf_nome <- ifelse(uf_an$uf_cod == 0, "Brasil", .UFS$nome[match(uf_an$uf_cod, .UFS$cod)])
  uf_an <- uf_an[order(uf_an$ano, uf_an$uf_cod), ]

  ## Referências descobertas na inspeção (sessão de 01/12/2026)
  tt <- an[an$subativ_k == 4, ]
  tg <- subset(d, is.na(competencia) & subativ_k == 4 & uf_cod == 0)
  .ck("dardo: 2019 = M 204.822, S -4.306, E 220.495.691, X 1.235.096 (adm 100.258, desl 104.564)",
      tt$movimentacoes[tt$ano == 2019] == 204822 &&
        tt$saldo[tt$ano == 2019] == -4306 &&
        tt$massa_salarial[tt$ano == 2019] == 220495691 &&
        tt$tempo_emprego[tt$ano == 2019] == 1235096 &&
        tt$admissoes[tt$ano == 2019] == 100258 &&
        tt$desligamentos[tt$ano == 2019] == 104564)
  .ck("dardo: M 2008 = 435.137 (X/M = 3,77); 2007 parcial = 21.498",
      tt$movimentacoes[tt$ano == 2008] == 435137 &&
        isTRUE(all.equal(tt$tempo_emprego_por_mov[tt$ano == 2008],
                         3.769755, tolerance = 1e-4)) &&
        tt$movimentacoes[tt$ano == 2007] == 21498)
  .ck("dardo: totais gerais M 3.634.367, S -30.917, E 2.739.048.311, X 16.710.421",
      tg$movimentacoes == 3634367 && tg$saldo == -30917 &&
        tg$massa_salarial == 2739048311 && tg$tempo_emprego == 16710421)
  .ck("dardo: E/M reproduz o salário médio por movimentação (2007: 422,53; 2008: 485,49; 2019: 1.076,56)",
      isTRUE(all.equal(tt$salario_medio_por_mov[tt$ano == 2007], 422.53, tolerance = 0.01)) &&
        isTRUE(all.equal(tt$salario_medio_por_mov[tt$ano == 2008], 485.49, tolerance = 0.01)) &&
        isTRUE(all.equal(tt$salario_medio_por_mov[tt$ano == 2019], 1076.56, tolerance = 0.01)))

  ## Sazonalidade do dardo: saldo médio por mês-do-ano (Brasil, recorte total)
  b <- subset(mens, uf_cod == 0 & subativ_k == 4)
  b$mes <- b$competencia %% 100L
  a08 <- aggregate(saldo ~ mes, data = subset(b, ano >= 2008), FUN = mean)
  names(a08)[2] <- "saldo_medio_dardo_2008_2019"
  a15 <- aggregate(saldo ~ mes, data = subset(b, ano >= 2015), FUN = mean)
  names(a15)[2] <- "saldo_medio_dardo_2015_2019"

  ## -- 2.5 Novo CAGED (Q1-Q5) ------------------------------------------------------

  q1 <- .ler_q(ARQ_Q[["mensal"]])
  idx <- (q1$competencia %/% 100L) * 12L + (q1$competencia %% 100L)
  .ck("Q1: 81 competências contíguas 202001-202609",
      nrow(q1) == 81 && all(diff(idx) == 1L) &&
        q1$competencia[1] == 202001 && tail(q1$competencia, 1) == 202609)
  .ck("Q1: saldo = adm - desl; totais adm 1.182.929, desl 1.122.467, saldo 60.462",
      all(q1$saldo_liq == q1$admissoes - q1$desligamentos) &&
        sum(q1$admissoes) == 1182929 && sum(q1$desligamentos) == 1122467 &&
        sum(q1$saldo_liq) == 60462)
  r1 <- q1[q1$competencia == 202001, ]
  .ck("Q1: jan/2020 = adm 9.038, desl 7.423, saldo 1.615",
      r1$admissoes == 9038 && r1$desligamentos == 7423 && r1$saldo_liq == 1615)
  nz <- q1$saldo_total != 0
  .ck("Q1: pct do saldo nacional = saldo/caixa nacional x 100 (±0,02)",
      all(abs(q1$pct_do_saldo_nacional[nz] -
              100 * q1$saldo_liq[nz] / q1$saldo_total[nz]) <= 0.021))
  q1$ano <- q1$competencia %/% 100L
  q1$mes <- q1$competencia %% 100L

  q2 <- .ler_q(ARQ_Q[["municipios"]])
  .ck("Q2: 20 linhas e saldo = adm - desl",
      nrow(q2) == 20 && all(q2$saldo_liq == q2$admissoes - q2$desligamentos))

  q3 <- .ler_q(ARQ_Q[["perfil"]])
  adm_q3 <- sum(q3$pessoas[q3$fluxo == "Admissao"])
  des_q3 <- sum(q3$pessoas[q3$fluxo == "Desligamento"])
  .ck("Q3: pessoas por fluxo = totais do Q1 (adm 1.182.929, desl 1.122.467)",
      adm_q3 == 1182929 && des_q3 == 1122467)
  r31 <- q3[q3$fluxo == "Admissao" & q3$sexo == "M" & q3$racacor == 3, ]
  .ck("Q3: admissões homens pardos = 425.764",
      r31$pessoas == 425764)

  q4 <- .ler_q(ARQ_Q[["sazonal"]])
  .ck("Q4: 12 meses-do-ano; n_meses = 7 em jan-set e 6 em out-dez",
      nrow(q4) == 12 &&
        all(q4$n_meses == ifelse(q4$mes_do_ano <= 9, 7, 6)))
  rec <- aggregate(saldo_liq ~ mes, data = q1[, c("mes", "saldo_liq")], FUN = mean)
  names(rec)[1] <- "mes_do_ano"
  m4 <- merge(q4, rec, by = "mes_do_ano")
  .ck("Q4: saldo médio mensal recomputado do Q1 (±0,05)",
      all(abs(m4$saldo_medio_mensal - m4$saldo_liq) <= 0.05))

  q5 <- .ler_q(ARQ_Q[["cbo"]])

  ## -- 2.6 Traduções (dicionário RAIS: municípios e CBO) ---------------------------

  source(ARQ_DICIONARIO)
  dic <- rais_dic_carregar()

  mun_trad <- rais_traduzir(sprintf("%06d", q2$municipio), "municipio", dic = dic)
  .ck("Q2: municípios != 999999 traduzidos (999999/uf 99 = Ignorado)",
      all(!is.na(mun_trad[q2$municipio != 999999])))
  q2$municipio_nome <- ifelse(q2$municipio == 999999, "Ignorado",
                              sub("^[^-]*-", "", mun_trad))
  q2$uf_sigla <- ifelse(q2$uf == 99, "Ignorado", .UFS$sigla[match(q2$uf, .UFS$cod)])
  q2$uf_nome <- ifelse(q2$uf == 99, "Ignorado", .UFS$nome[match(q2$uf, .UFS$cod)])

  q3$fluxo_nome <- .FLUXO_NOVO[as.character(q3$fluxo)]
  q3$sexo_nome <- .SEXO_NOVO[as.character(q3$sexo)]
  q3$raca_nome <- .RACA_NOVO[as.character(q3$racacor)]
  .ck("Q3: fluxo, sexo (M/F/ND) e raça (1-6,9 do Novo CAGED) mapeados sem lacunas",
      all(!is.na(q3$fluxo_nome)) && all(!is.na(q3$sexo_nome)) &&
        all(!is.na(q3$raca_nome)))
  tot_f <- tapply(q3$pessoas, q3$fluxo, sum)
  q3$pct_pessoas <- 100 * q3$pessoas / tot_f[as.character(q3$fluxo)]

  cbo_trad <- rais_traduzir(sprintf("%06d", q5$cbo), "cbo_2002", dic = dic)
  .ck("Q5: 15 CBOs traduzidos; total 1.931.143 movs; 622020 (volante) = 440.430",
      nrow(q5) == 15 && all(!is.na(cbo_trad)) &&
        sum(q5$movimentacoes) == 1931143 &&
        q5$movimentacoes[q5$cbo == 622020] == 440430)
  q5$cbo_nome <- cbo_trad
  q5$pct_movimentacoes <- 100 * q5$movimentacoes / sum(q5$movimentacoes)
  .ck("Q5: cobre ~83,7% das movimentações do Q1 (recorte restrito ao cultivo)",
      abs(sum(q5$movimentacoes) / sum(q1$admissoes + q1$desligamentos) -
          0.8373) < 0.001)

  saz <- merge(q4, merge(a15, a08, by = "mes"), by.x = "mes_do_ano", by.y = "mes")
  saz$mes_nome <- .MES_NOME[saz$mes_do_ano]
  saz <- saz[order(saz$mes_do_ano), ]
  names(saz)[names(saz) == "saldo_medio_mensal"] <- "saldo_medio_novo_2020_2026"
  .ck("sazonal: maio positivo e agosto negativo nas duas eras (pico/vale da colheita)",
      saz$saldo_medio_dardo_2015_2019[saz$mes_do_ano == 5] > 0 &&
        saz$saldo_medio_novo_2020_2026[saz$mes_do_ano == 5] > 0 &&
        saz$saldo_medio_dardo_2015_2019[saz$mes_do_ano == 8] < 0)

  ## -- 2.7 Saídas ------------------------------------------------------------------

  out_mensal <- mens[order(mens$competencia, mens$uf_cod, mens$subativ_k),
                     c("competencia", "ano", "uf_cod", "uf_sigla", "uf_nome",
                       "subatividade", "etapa", "cnae", "movimentacoes",
                       "admissoes", "desligamentos", "saldo", "massa_salarial",
                       "tempo_emprego")]
  out_anual <- an[, c("ano", "subatividade", "etapa", "cnae", "movimentacoes",
                      "admissoes", "desligamentos", "saldo", "massa_salarial",
                      "tempo_emprego", "salario_medio_por_mov",
                      "tempo_emprego_por_mov", "tempo_emprego_por_deslig",
                      "ano_parcial")]
  out_uf_anual <- uf_an[, c("ano", "uf_cod", "uf_sigla", "uf_nome",
                            "movimentacoes", "admissoes", "desligamentos",
                            "saldo", "massa_salarial", "tempo_emprego")]
  out_q1 <- q1[, c("competencia", "ano", "mes", "admissoes", "desligamentos",
                   "saldo_liq", "saldo_total", "pct_do_saldo_nacional")]
  out_q2 <- q2[, c("uf", "uf_sigla", "uf_nome", "municipio", "municipio_nome",
                   "ano", "admissoes", "desligamentos", "saldo_liq")]
  out_q3 <- q3[, c("fluxo", "fluxo_nome", "sexo", "sexo_nome", "racacor",
                   "raca_nome", "pessoas", "idade_media", "salario_medio",
                   "pct_pessoas")]
  out_saz <- saz[, c("mes_do_ano", "mes_nome", "n_meses",
                     "saldo_medio_novo_2020_2026",
                     "saldo_medio_dardo_2015_2019",
                     "saldo_medio_dardo_2008_2019")]
  out_q5 <- q5[, c("cbo", "cbo_nome", "movimentacoes", "saldo_liq",
                   "pct_movimentacoes")]

  .gravar(out_mensal, SAIDAS[["dardo_mensal"]])
  .gravar(out_anual, SAIDAS[["dardo_anual"]])
  .gravar(out_uf_anual, SAIDAS[["dardo_uf_anual"]])
  .gravar(out_q1, SAIDAS[["novo_mensal"]])
  .gravar(out_q2, SAIDAS[["novo_municipios"]])
  .gravar(out_q3, SAIDAS[["novo_perfil"]])
  .gravar(out_saz, SAIDAS[["novo_sazonal"]])
  .gravar(out_q5, SAIDAS[["novo_cbo"]])

  ## -- 2.8 Relatório -----------------------------------------------------------------

  cat("\n== Brasil, recorte total (6 subclasses) ==\n")
  print(tt[, c("ano", "movimentacoes", "admissoes", "desligamentos", "saldo",
               "massa_salarial", "tempo_emprego", "salario_medio_por_mov",
               "tempo_emprego_por_mov")], row.names = FALSE, digits = 9)

  cat("\nDestaques (Brasil, 2019): X/M e X/deslig por subatividade\n")
  a19 <- an[an$ano == 2019, ]
  print(a19[, c("etapa", "movimentacoes", "tempo_emprego_por_mov",
                "tempo_emprego_por_deslig")], row.names = FALSE, digits = 6)

  cat("\nCSVs gravados em ", DIR_SAIDA, "/:\n", sep = "")
  for (nm in names(SAIDAS)) cat("  - ", SAIDAS[[nm]], "\n", sep = "")
  cat("\nConcluído sem divergências.\n")
}

## Executa apenas quando chamado via Rscript (source() só carrega as
## definições; mesmo guarda de R/gerar_tabelas_graficos.R)
if (length(grep("^--file=", commandArgs())) > 0) {
  invisible(processa_cafecaged())
}
