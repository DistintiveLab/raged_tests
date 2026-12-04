###############################################################################
# gera_html_cafe_final.R (script descartável, fica em /tmp)
#
# Gera data/saidas/consulta_cafe_final.html a partir dos 7 CSVs gravados por
# R/consulta_rais_cafe_final.R (rodar antes). Todos os números vêm dos CSVs;
# divergências com a referência do post (32 valores de 2025), com o CSV da
# consulta original (rais_cadeia_cafe.csv) ou entre marginais/perfil-UF e
# detalhe abortam o script com stop().
#
# Rodar da raiz do repo:  Rscript /tmp/gera_html_cafe_final.R
###############################################################################

rd <- function(f) read.csv(file.path("data/saidas", f),
                           fileEncoding = "UTF-8", stringsAsFactors = FALSE)

d       <- rd("rais_cafe_final_cadeia.csv")
resumo  <- rd("rais_cafe_final_etapa.csv")
sazonal <- rd("rais_cafe_final_sazonal.csv")
marg    <- rd("rais_cafe_final_marginal.csv")
ufp     <- rd("rais_cafe_final_uf_perfil.csv")
cruz    <- rd("rais_cafe_final_cruzado.csv")
cbo     <- rd("rais_cafe_final_cbo.csv")
velho   <- read.csv("data/saidas/rais_cadeia_cafe.csv",
                    fileEncoding = "UTF-8", stringsAsFactors = FALSE)

d$cnae <- ifelse(d$era == "CNAE 1.0",
                 sprintf("%05d", as.integer(d$cnae)),
                 sprintf("%07d", as.integer(d$cnae)))
velho$cnae <- ifelse(velho$era == "CNAE 1.0",
                     sprintf("%05d", as.integer(velho$cnae)),
                     sprintf("%07d", as.integer(velho$cnae)))
sazonal$cnae <- sprintf("%07d", as.integer(sazonal$cnae))

ETAPAS <- c("Cultivo / colheita", "Apoio à agricultura", "Beneficiamento",
            "Produtos à base de café", "Comércio atacadista")
ETAPA_ABREV <- c("Cultivo", "Apoio", "Benefic.", "Prod. café", "Atacad.")
POST8 <- c("0134200", "0161003", "0163600", "1081301", "1081302",
           "1082100", "4621400", "4637101")
REMOVIDOS9 <- c("0142300", "2093200", "2829199", "2862300", "4611700",
                "4617600", "4665600", "4729699", "7739099")
RURAIS3 <- c("0134200", "0161003", "0163600")
RACA_ORDEM <- c("Indígena", "Branca", "Preta", "Amarela", "Parda",
                "Não identificada", "Ignorado")
GENERO_ORDEM <- c("Masculino", "Feminino", "Ignorado")
ESC_ORDEM <- c("Analfabeto", "Fundamental incompleto", "Fundamental completo",
               "Médio incompleto", "Médio completo", "Superior incompleto",
               "Superior completo", "Mestrado ou doutorado", "Ignorado")
ANO <- max(d$ano)
anos_serie <- sort(unique(d$ano))

# Referência dura do post/consulta original para 2025 (8 subclasses x 4
# medidas): conferência exata após o arredondamento a 2 casas.
REF25 <- data.frame(
  cnae = POST8,
  qtd_vinculos = c(172802L, 132611L, 32945L, 1326L, 20550L, 3779L,
                   14298L, 2145L),
  qtd_vinculos_ativos = c(85566L, 57503L, 16302L, 985L, 15135L, 3079L,
                          10579L, 1506L),
  remun_media_ano_nom = c(2058.03, 1947.87, 2400.72, 2490.55, 3346.25,
                          4426.22, 3608.89, 3379.12),
  remun_media_dezembro_nom = c(2577.41, 2702.07, 3278.27, 3062.75,
                               4108.59, 5677.04, 4495.66, 3961.46),
  stringsAsFactors = FALSE)

.ck <- function(cond, msg) if (!isTRUE(cond)) stop(msg, call. = FALSE)

## ---- formatacao pt-BR ---------------------------------------------------------

.esc <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}
.num <- function(x, dig = 0) {
  if (length(x) != 1 || is.na(x)) return("&mdash;")
  if (dig == 0)
    formatC(as.integer(round(x)), format = "d", big.mark = ".")
  else
    suppressWarnings(formatC(x, format = "f", digits = dig,
                             big.mark = ".", decimal.mark = ","))
}
.pc <- function(x, dig = 1) {
  if (length(x) != 1 || is.na(x)) return("&mdash;")
  sub("\\.", ",", sprintf(paste0("%.", dig, "f"), x))
}
tn <- function(x, dig = 0) paste0('<td class="num">', .num(x, dig), "</td>")
tt <- function(x) paste0("<td>", .esc(x), "</td>")
ta <- function(x) paste0('<td class="num">',
                        if (is.na(x)) "&mdash;" else as.integer(x), "</td>")
thn <- function(x) paste0('<th class="num">', .esc(x), "</th>")
tht <- function(x) paste0("<th>", .esc(x), "</th>")
tr <- function(...) paste0("<tr>", paste0(..., collapse = ""), "</tr>")
card <- function(v, k) paste0('<div class="card"><div class="v">', v,
                              '</div><div class="k">', k, "</div></div>")
tbl <- function(...) paste0(c('<div class="scroll"><table>', ...,
                              "</table></div>"), collapse = "")
p <- function(...) paste0(c("<p>", ..., "</p>"), collapse = "")
pnote <- function(...) paste0(c('<p class="note">', ..., "</p>"), collapse = "")

## ---- subsets e totais ---------------------------------------------------------

d25 <- d[d$ano == ANO, ]
r25 <- resumo[resumo$ano == ANO, ]
r25 <- r25[order(match(r25$etapa, ETAPAS)), ]
s25 <- sazonal[sazonal$ano == ANO, ]
s25 <- s25[order(s25$cnae), ]
c25 <- cruz[cruz$ano == ANO, ]
u25 <- marg[marg$ano == ANO & marg$dimensao == "UF", ]
u25 <- u25[order(-u25$qtd_vinculos), ]
ufp25 <- ufp[ufp$ano == ANO, ]

.pw <- function(soma, qtd) {
  q <- sum(qtd, na.rm = TRUE)
  if (q > 0) sum(soma, na.rm = TRUE) / q else NA_real_
}
.mg <- function(dim, cat, ano, col = "qtd_vinculos") {
  i <- marg$ano == ano & marg$dimensao == dim & marg$categoria == cat
  if (!any(i)) return(NA_real_)
  marg[[col]][i]
}
.mg_tot <- function(dim, ano, col = "qtd_vinculos")
  sum(marg[[col]][marg$ano == ano & marg$dimensao == dim], na.rm = TRUE)

tot25 <- sum(d25$qtd_vinculos)
a25 <- sum(d25$qtd_vinculos_ativos)
rem25 <- round(.pw(d25$remun_soma_ano_nom, d25$qtd_remun_ano), 2)
remdez25 <- round(.pw(d25$remun_soma_dezembro_nom, d25$qtd_remun_dezembro), 2)
tmp25 <- round(.pw(d25$tempo_emprego_soma, d25$qtd_tempo_emprego), 1)
tot02 <- sum(d$qtd_vinculos[d$ano == 2002])
cult02 <- sum(resumo$qtd_vinculos[resumo$ano == 2002 &
                                  resumo$etapa == "Cultivo / colheita"])
cult25 <- sum(resumo$qtd_vinculos[resumo$ano == ANO &
                                  resumo$etapa == "Cultivo / colheita"])
n_2_0 <- length(unique(d$cnae[d$era == "CNAE 2.0"]))
n_1_0 <- length(unique(d$cnae[d$era == "CNAE 1.0"]))
termo25 <- sum(s25$qtd_termo_rural)
rural25 <- sum(s25$qtd_vinculos)
janela25 <- sum(s25$qtd_janela_colheita)
tj25 <- sum(s25$qtd_termo_e_janela)

## ---- checagens (abortam o gerador) --------------------------------------------

v25 <- velho[velho$ano == 2025, ]
n_conf <- 0L; n_bad <- 0L
for (i in seq_len(nrow(REF25))) {
  ln <- d25[d25$cnae == REF25$cnae[i], ]
  lv <- v25[v25$cnae == REF25$cnae[i], ]
  for (v in c("qtd_vinculos", "qtd_vinculos_ativos")) {
    n_conf <- n_conf + 2L
    if (length(ln[[v]]) != 1 || ln[[v]] != REF25[[v]][i]) n_bad <- n_bad + 1L
    if (length(lv[[v]]) != 1 || lv[[v]] != REF25[[v]][i]) n_bad <- n_bad + 1L
  }
  for (v in c("remun_media_ano_nom", "remun_media_dezembro_nom")) {
    n_conf <- n_conf + 2L
    if (length(ln[[v]]) != 1 ||
        abs(ln[[v]] - REF25[[v]][i]) > 0.005) n_bad <- n_bad + 1L
    if (length(lv[[v]]) != 1 ||
        abs(lv[[v]] - REF25[[v]][i]) > 0.005) n_bad <- n_bad + 1L
  }
}
.ck(n_bad == 0L, sprintf("%s de %s conferências divergem da referência.",
                         n_bad, n_conf))
.ck(tot25 == 380456L, "Total 2025 não bate com a referência (380.456).")
.ck(a25 == 190655L, "Ativos 2025 não batem com a referência (190.655).")
.ck(tot02 == 657779L, "Total 2002 não bate com a referência (657.779).")
.ck(setequal(unique(r25$etapa), ETAPAS), "Etapas de 2025 incompletas.")
.ck(sum(r25$qtd_vinculos) == tot25, "Resumo por etapa não soma o total 2025.")
.ck(sum(s25$qtd_vinculos) == 338358L, "Sazonais 2025 não batem (338.358).")
.ck(sum(s25$qtd_termo_rural) == 55533L, "Termo rural 2025 não bate (55.533).")
.ck(setequal(s25$cnae, RURAIS3), "CNAEs rurais dos sazonais errados.")
.ck(identical(anos_serie, min(anos_serie):max(anos_serie)),
    "Lacuna na série de anos.")
.ck(min(anos_serie) == 2002 && max(anos_serie) == 2025,
    "Série fora do intervalo 2002-2025.")

# Consistência interna por ano: marginais, perfil por UF, cruzado e
# sazonais somam exatamente com o detalhe; o perfil-UF agrega no marginal.
for (aa in anos_serie) {
  tot_aa <- sum(d$qtd_vinculos[d$ano == aa])
  for (dd in unique(marg$dimensao[marg$ano == aa]))
    .ck(sum(marg$qtd_vinculos[marg$ano == aa & marg$dimensao == dd]) ==
          tot_aa, sprintf("Marginal %s %s diverge do detalhe.", dd, aa))
  for (dd in unique(ufp$dimensao[ufp$ano == aa])) {
    .ck(sum(ufp$qtd_vinculos[ufp$ano == aa & ufp$dimensao == dd]) ==
          tot_aa, sprintf("Perfil-UF %s %s diverge do detalhe.", dd, aa))
    for (uff in unique(ufp$uf_nome[ufp$ano == aa & ufp$dimensao == dd])) {
      s_u <- sum(ufp$qtd_vinculos[ufp$ano == aa & ufp$dimensao == dd &
                                    ufp$uf_nome == uff])
      .ck(s_u == sum(marg$qtd_vinculos[marg$ano == aa & marg$dimensao ==
                                          "UF" & marg$categoria == uff]),
          sprintf("UF %s %s: perfil-UF diverge do marginal.", uff, aa))
    }
  }
  if (aa >= 2006)
    .ck(sum(cruz$qtd_vinculos[cruz$ano == aa]) == tot_aa,
        sprintf("Cruzado %s diverge do detalhe.", aa))
  if (aa %in% sazonal$ano)
    .ck(sum(sazonal$qtd_vinculos[sazonal$ano == aa]) ==
          sum(d$qtd_vinculos[d$ano == aa & d$cnae %in% RURAIS3]),
        sprintf("Sazonais %s divergem do detalhe rural.", aa))
}
.ck(all(!is.na(d$cnae_nome)), "CNAE sem tradução no detalhe.")
.ck(all(!is.na(cbo$cbo_nome)), "CBO sem tradução.")
.ck(all(!is.na(ufp$categoria)) && all(!is.na(ufp$uf_nome)),
    "Categoria/UF sem rótulo no perfil-UF.")
.ck(all(!is.na(marg$categoria)), "Categoria sem rótulo nos marginais.")
.ck(all(!is.na(cruz$raca_nome)) && all(!is.na(cruz$escolaridade_nome)) &&
      all(!is.na(cruz$escolaridade_grupo)), "Rótulo faltando no cruzado.")

## ---- numeros do perfil e sazonais --------------------------------------------

mg_tot25 <- .mg_tot("Gênero", ANO)
masc25 <- .mg("Gênero", "Masculino", ANO)
fem25 <- .mg("Gênero", "Feminino", ANO)
fem_pct <- fem25 / mg_tot25 * 100
rem_m <- .mg("Gênero", "Masculino", ANO, "remun_media_dezembro_nom")
rem_f <- .mg("Gênero", "Feminino", ANO, "remun_media_dezembro_nom")
r_branca <- .mg("Raça/cor", "Branca", ANO)
r_parda <- .mg("Raça/cor", "Parda", ANO)
r_preta <- .mg("Raça/cor", "Preta", ANO)
raca_tot25 <- .mg_tot("Raça/cor", ANO)
e_analf <- .mg("Escolaridade (grupos)", "Analfabeto", ANO)
e_fundi <- .mg("Escolaridade (grupos)", "Fundamental incompleto", ANO)
e_fundc <- .mg("Escolaridade (grupos)", "Fundamental completo", ANO)
e_medc <- .mg("Escolaridade (grupos)", "Médio completo", ANO)
e_supc <- .mg("Escolaridade (grupos)", "Superior completo", ANO)
esc_tot25 <- .mg_tot("Escolaridade (grupos)", ANO)
sem_fund <- (e_analf + e_fundi) / esc_tot25 * 100
uf_mg <- .mg("UF", "Minas Gerais", ANO)
uf_sp <- .mg("UF", "São Paulo", ANO)
uf_es <- .mg("UF", "Espírito Santo", ANO)
uf_tot25 <- .mg_tot("UF", ANO)
concentr <- (uf_mg + uf_sp + uf_es) / uf_tot25 * 100

saz_anos <- sort(unique(sazonal$ano))
saz_serie <- data.frame(
  ano = saz_anos,
  v = sapply(saz_anos, function(a) sum(sazonal$qtd_vinculos[sazonal$ano == a])),
  t = sapply(saz_anos, function(a) sum(sazonal$qtd_termo_rural[sazonal$ano == a])),
  j = sapply(saz_anos, function(a) sum(sazonal$qtd_janela_colheita[sazonal$ano == a])),
  tj = sapply(saz_anos, function(a) sum(sazonal$qtd_termo_e_janela[sazonal$ano == a])))
termo06 <- saz_serie$t[saz_serie$ano == 2006]
rural06 <- saz_serie$v[saz_serie$ano == 2006]
janela06 <- saz_serie$j[saz_serie$ano == 2006]
s_cult <- s25[s25$cnae == "0134200", ]

# Série do perfil nacional: share de mulheres (todos os anos) e de
# pardos/brancos/pretos e escolaridade (2006+), para a tabela de evolução.
serie_fem <- sapply(anos_serie, function(a) {
  f <- .mg("Gênero", "Feminino", a)
  if (is.na(f)) NA_real_ else f / sum(d$qtd_vinculos[d$ano == a]) * 100
})
serie_tot <- sapply(anos_serie, function(a) sum(d$qtd_vinculos[d$ano == a]))
mg_fem06 <- serie_fem[anos_serie == 2006]

# Perfil por UF em ANO: base (uf, uf_nome, total via Gênero agregado),
# remuneração de dezembro do marginal de UF e shares por dimensão.
uf_base <- aggregate(qtd_vinculos ~ uf + uf_nome,
                     data = ufp25[ufp25$dimensao == "Gênero", ], FUN = sum)
uf_base <- uf_base[order(-uf_base$qtd_vinculos), ]
# Categoria ausente = zero vínculos naquela classe (linha não retornada pelo
# GROUPING SETS), não falta de informação: devolve 0 para o share sair 0,0%.
.ufq <- function(dim, cat, uff) {
  i <- ufp25$dimensao == dim & ufp25$categoria == cat & ufp25$uf == uff
  if (!any(i)) 0 else ufp25$qtd_vinculos[i][[1]]
}
.ufrem <- function(nome) {
  i <- u25$categoria == nome
  if (!any(i)) NA_real_ else u25$remun_media_dezembro_nom[i][[1]]
}
ufs_grandes <- uf_base$qtd_vinculos >= 5000
fem_uf <- vapply(uf_base$uf, function(u)
  100 * .ufq("Gênero", "Feminino", u) / uf_base$qtd_vinculos[
    uf_base$uf == u][[1]], numeric(1))
pard_uf <- vapply(uf_base$uf, function(u)
  100 * .ufq("Raça/cor", "Parda", u) /
    sum(ufp25$qtd_vinculos[ufp25$dimensao == "Raça/cor" & ufp25$uf == u]),
  numeric(1))
branc_uf <- vapply(uf_base$uf, function(u)
  100 * .ufq("Raça/cor", "Branca", u) /
    sum(ufp25$qtd_vinculos[ufp25$dimensao == "Raça/cor" & ufp25$uf == u]),
  numeric(1))
preta_uf <- vapply(uf_base$uf, function(u)
  100 * .ufq("Raça/cor", "Preta", u) /
    sum(ufp25$qtd_vinculos[ufp25$dimensao == "Raça/cor" & ufp25$uf == u]),
  numeric(1))
fi_uf <- vapply(uf_base$uf, function(u)
  100 * .ufq("Escolaridade (grupos)", "Fundamental incompleto", u) /
    sum(ufp25$qtd_vinculos[ufp25$dimensao == "Escolaridade (grupos)" &
                              ufp25$uf == u]), numeric(1))
mc_uf <- vapply(uf_base$uf, function(u)
  100 * .ufq("Escolaridade (grupos)", "Médio completo", u) /
    sum(ufp25$qtd_vinculos[ufp25$dimensao == "Escolaridade (grupos)" &
                              ufp25$uf == u]), numeric(1))
sc_uf <- vapply(uf_base$uf, function(u)
  100 * .ufq("Escolaridade (grupos)", "Superior completo", u) /
    sum(ufp25$qtd_vinculos[ufp25$dimensao == "Escolaridade (grupos)" &
                              ufp25$uf == u]), numeric(1))
ig <- which(ufs_grandes)
uf_fem_max <- uf_base[ig[which.max(fem_uf[ig])], ]
uf_fem_min <- uf_base[ig[which.min(fem_uf[ig])], ]
uf_pard_max <- uf_base[ig[which.max(pard_uf[ig])], ]
uf_pard_min <- uf_base[ig[which.min(pard_uf[ig])], ]
uf_fi_max <- uf_base[ig[which.max(fi_uf[ig])], ]
uf_sc_max <- uf_base[ig[which.max(sc_uf[ig])], ]

## ---- montagem das tabelas -----------------------------------------------------

tr_recorte <- vapply(POST8, function(cn) {
  ln <- d25[d25$cnae == cn, ]
  tr(tt(cn), tt(ln$cnae_nome[[1]]), tt(ln$etapa[[1]]),
     tn(ln$qtd_vinculos[[1]]), tn(ln$qtd_vinculos_ativos[[1]]),
     tn(ln$remun_media_ano_nom[[1]], 2))
}, character(1))
tr_recorte <- c(tr_recorte, tr(
  "<td>Total</td>", "<td>8 subclasses café-específicas</td>",
  "<td>5 etapas</td>", tn(tot25), tn(a25), tn(rem25, 2)))

tr_t1 <- vapply(seq_len(nrow(r25)), function(i) tr(
  tt(r25$etapa[i]), tn(r25$qtd_vinculos[i]), tn(r25$qtd_vinculos_ativos[i]),
  tn(r25$tempo_emprego_medio[i], 1), tn(r25$remun_media_ano_nom[i], 2),
  tn(r25$remun_media_dezembro_nom[i], 2)), character(1))
tr_t1 <- c(tr_t1, tr(
  "<td>Total cadeia</td>", tn(tot25), tn(a25), tn(tmp25, 1),
  tn(rem25, 2), tn(remdez25, 2)))

tr_serie <- character(0)
for (y in min(anos_serie):max(anos_serie)) {
  if (!(y %in% anos_serie)) {
    tr_serie <- c(tr_serie, paste0("<tr>", ta(y), tt("—"),
      paste(rep('<td class="num">&mdash;</td>', 6), collapse = ""), "</tr>"))
    next
  }
  era_y <- unique(resumo$era[resumo$ano == y])
  vals <- vapply(ETAPAS, function(e)
    sum(resumo$qtd_vinculos[resumo$ano == y & resumo$etapa == e]),
    numeric(1))
  tot_y <- sum(resumo$qtd_vinculos[resumo$ano == y])
  tr_serie <- c(tr_serie, paste0("<tr>", ta(y), tt(era_y),
    paste(vapply(vals, function(x) tn(x), character(1)), collapse = ""),
    tn(tot_y), "</tr>"))
}

tr_t3 <- vapply(seq_len(nrow(s25)), function(i) tr(
  tt(s25$cnae[i]), tt(s25$cnae_nome[i]),
  tn(s25$qtd_vinculos[i]), tn(s25$qtd_ativos[i]),
  tn(s25$qtd_termo_rural[i]), tn(s25$qtd_termo_rural[i] / s25$qtd_vinculos[i] * 100),
  tn(s25$qtd_janela_colheita[i]), tn(s25$qtd_termo_e_janela[i]),
  tn(s25$qtd_demais[i]), tn(s25$remun_media_ano_nom[i], 2),
  tn(s25$remun_media_ano_termo[i], 2)), character(1))
tr_t3 <- c(tr_t3, tr(
  "<td>Total rural</td>",
  "<td>Cultivo, preparação de terreno e pós-colheita</td>",
  tn(rural25), tn(sum(s25$qtd_ativos)), tn(termo25),
  tn(termo25 / rural25 * 100), tn(janela25), tn(tj25),
  tn(sum(s25$qtd_demais)),
  '<td class="num">&mdash;</td>', '<td class="num">&mdash;</td>'))

tr_t4 <- vapply(seq_len(nrow(saz_serie)), function(i) tr(
  ta(saz_serie$ano[i]), tn(saz_serie$v[i]), tn(saz_serie$t[i]),
  tn(saz_serie$t[i] / saz_serie$v[i] * 100), tn(saz_serie$j[i]),
  tn(saz_serie$j[i] / saz_serie$v[i] * 100), tn(saz_serie$tj[i])), character(1))

tr_t5 <- vapply(seq_len(nrow(u25)), function(i) tr(
  tt(u25$categoria[i]), tn(u25$qtd_vinculos[i]),
  tn(u25$qtd_vinculos[i] / uf_tot25 * 100),
  tn(u25$qtd_vinculos_ativos[i]),
  tn(u25$remun_media_dezembro_nom[i], 2)), character(1))
tr_t5 <- c(tr_t5, tr(
  "<td>Total</td>", tn(uf_tot25), tn(100),
  tn(.mg_tot("UF", ANO, "qtd_vinculos_ativos")),
  '<td class="num">&mdash;</td>'))

tr_marg <- function(dim, ordem) {
  tot <- .mg_tot(dim, ANO)
  tot_a <- .mg_tot(dim, ANO, "qtd_vinculos_ativos")
  rows <- Filter(nzchar, vapply(ordem, function(cat) {
    q <- .mg(dim, cat, ANO)
    if (length(q) != 1 || is.na(q) || q == 0) return("")
    tr(tt(cat), tn(q), tn(q / tot * 100),
       tn(.mg(dim, cat, ANO, "qtd_vinculos_ativos")),
       tn(.mg(dim, cat, ANO, "remun_media_dezembro_nom"), 2))
  }, character(1)))
  c(unlist(rows), tr("<td>Total</td>", tn(tot), tn(100), tn(tot_a),
                     '<td class="num">&mdash;</td>'))
}
tr_gen <- tr_marg("Gênero", GENERO_ORDEM)
tr_raca <- tr_marg("Raça/cor", RACA_ORDEM)
tr_esc <- tr_marg("Escolaridade (grupos)", ESC_ORDEM)

# Evolução nacional do perfil: uma linha por ano; 2002-2005 só gênero.
.pc_mg <- function(dim, cat, a, tot) {
  v <- .mg(dim, cat, a)
  if (length(v) != 1 || is.na(v) || v == 0) NA_real_ else v / tot * 100
}
tr_perfserie <- vapply(anos_serie, function(y) {
  tot_y <- sum(d$qtd_vinculos[d$ano == y])
  tem_raca <- "Raça/cor" %in% marg$dimensao[marg$ano == y]
  tem_esc <- "Escolaridade (grupos)" %in% marg$dimensao[marg$ano == y]
  cells <- c(
    .pc_mg("Gênero", "Feminino", y, tot_y),
    if (tem_raca) .pc_mg("Raça/cor", "Parda", y, tot_y) else NA_real_,
    if (tem_raca) .pc_mg("Raça/cor", "Branca", y, tot_y) else NA_real_,
    if (tem_raca) .pc_mg("Raça/cor", "Preta", y, tot_y) else NA_real_,
    if (tem_esc) .pc_mg("Escolaridade (grupos)", "Fundamental incompleto", y, tot_y) else NA_real_,
    if (tem_esc) .pc_mg("Escolaridade (grupos)", "Fundamental completo", y, tot_y) else NA_real_,
    if (tem_esc) .pc_mg("Escolaridade (grupos)", "Médio incompleto", y, tot_y) else NA_real_,
    if (tem_esc) .pc_mg("Escolaridade (grupos)", "Médio completo", y, tot_y) else NA_real_,
    if (tem_esc) .pc_mg("Escolaridade (grupos)", "Superior completo", y, tot_y) else NA_real_)
  paste0("<tr>", ta(y), tn(tot_y),
         paste(vapply(cells, function(x)
           paste0('<td class="num">', .pc(x), "</td>"), character(1)),
           collapse = ""), "</tr>")
}, character(1))

# Perfil por UF em ANO (wide): shares por dimensão + remun. de dezembro.
tr_ufperfil <- vapply(seq_len(nrow(uf_base)), function(i) {
  u <- uf_base$uf[[i]]
  tr(tt(uf_base$uf_nome[[i]]), tn(uf_base$qtd_vinculos[[i]]),
     paste0('<td class="num">', .pc(fem_uf[[i]]), "</td>"),
     paste0('<td class="num">', .pc(pard_uf[[i]]), "</td>"),
     paste0('<td class="num">', .pc(branc_uf[[i]]), "</td>"),
     paste0('<td class="num">', .pc(preta_uf[[i]]), "</td>"),
     paste0('<td class="num">', .pc(fi_uf[[i]]), "</td>"),
     paste0('<td class="num">', .pc(mc_uf[[i]]), "</td>"),
     paste0('<td class="num">', .pc(sc_uf[[i]]), "</td>"),
     tn(.ufrem(uf_base$uf_nome[[i]]), 2))
}, character(1))
tr_ufperfil <- c(tr_ufperfil, tr(
  "<td>Brasil</td>", tn(uf_tot25), paste0('<td class="num">', .pc(fem_pct), "</td>"),
  paste0('<td class="num">', .pc(r_parda / raca_tot25 * 100), "</td>"),
  paste0('<td class="num">', .pc(r_branca / raca_tot25 * 100), "</td>"),
  paste0('<td class="num">', .pc(r_preta / raca_tot25 * 100), "</td>"),
  paste0('<td class="num">', .pc(e_fundi / esc_tot25 * 100), "</td>"),
  paste0('<td class="num">', .pc(e_medc / esc_tot25 * 100), "</td>"),
  paste0('<td class="num">', .pc(e_supc / esc_tot25 * 100), "</td>"),
  tn(remdez25, 2)))

# Evolução do share de mulheres: MG, SP, ES e Brasil.
UFS_EVOL <- c("Minas Gerais", "Espírito Santo", "São Paulo")
tr_ufevo <- vapply(anos_serie, function(y) {
  cel <- vapply(c(UFS_EVOL, "Brasil"), function(nm) {
    if (nm == "Brasil") return(.pc(serie_fem[anos_serie == y]))
    tot_u <- .mg("UF", nm, y)
    if (is.na(tot_u) || tot_u == 0) return("&mdash;")
    f <- ufp$qtd_vinculos[ufp$ano == y & ufp$dimensao == "Gênero" &
                            ufp$categoria == "Feminino" & ufp$uf_nome == nm]
    if (!length(f)) return("&mdash;")
    .pc(100 * f / tot_u)
  }, character(1))
  paste0("<tr>", ta(y), paste0('<td class="num">', cel, "</td>",
                               collapse = ""), "</tr>")
}, character(1))

m_sr <- matrix(0, length(RACA_ORDEM), length(GENERO_ORDEM),
               dimnames = list(RACA_ORDEM, GENERO_ORDEM))
for (i in seq_len(nrow(c25)))
  m_sr[c25$raca_nome[i], c25$sexo_nome[i]] <-
    m_sr[c25$raca_nome[i], c25$sexo_nome[i]] + c25$qtd_vinculos[i]
tr_sr <- vapply(RACA_ORDEM, function(r) tr(
  tt(r), tn(m_sr[r, "Masculino"]), tn(m_sr[r, "Feminino"]),
  tn(m_sr[r, "Ignorado"]), tn(sum(m_sr[r, ]))), character(1))
tr_sr <- c(tr_sr, tr(
  "<td>Total</td>", tn(sum(m_sr[, "Masculino"])), tn(sum(m_sr[, "Feminino"])),
  tn(sum(m_sr[, "Ignorado"])), tn(sum(m_sr))))

tr_cbo <- vapply(seq_len(nrow(cbo)), function(i) tr(
  tn(i), tt(cbo$cbo[i]), tt(cbo$cbo_nome[i]),
  tn(cbo$qtd_vinculos[i])), character(1))

fem_share_b <- m_sr["Branca", "Feminino"] / sum(m_sr["Branca", ]) * 100
fem_share_pp <- (m_sr["Preta", "Feminino"] + m_sr["Parda", "Feminino"]) /
  (sum(m_sr["Preta", ]) + sum(m_sr["Parda", ])) * 100

## ---- estilo (copiado do consulta_cadeia_cafe.html) ----------------------------

style <- paste(
  ':root { --ink:#1c2733; --mut:#5b6b7b; --line:#dfe5ec; --bg:#f6f8fa;',
  '        --acc:#6f4e37; --border:#c9d3dd; }',
  '* { box-sizing: border-box; }',
  'body { margin:0; color:var(--ink); background:#fff;',
  '  font:16px/1.55 -apple-system,"Segoe UI",Roboto,Helvetica,Arial,sans-serif; }',
  '.wrap { max-width: 1000px; margin: 0 auto; padding: 0 20px 64px; }',
  'header.hero { background:linear-gradient(135deg,#2e2115,#6f4e37); color:#f5efe6;',
  '  padding:46px 20px 42px; }',
  'header.hero .inner { max-width:1000px; margin:0 auto; padding:0 20px; }',
  'header.hero p.kicker { margin:0 0 10px; font-size:12.5px; letter-spacing:.12em;',
  '  text-transform:uppercase; color:#d8c9b2; }',
  'header.hero h1 { margin:0 0 6px; font-size:30px; line-height:1.2; }',
  'header.hero p.sub { margin:0 0 14px; font-size:16.5px; color:#e8ddc9; }',
  'header.hero p.meta { margin:0; font-size:13px; color:#cdbba0; }',
  'header.hero a { color:#f0e3cd; }',
  'h2 { font-size:21px; margin:44px 0 10px; color:#31261c; }',
  'h2 .tag { display:inline-block; margin-left:8px; padding:1px 8px; border-radius:5px;',
  '  background:var(--bg); border:1px solid var(--line); font-size:12px;',
  '  color:var(--mut); vertical-align:middle; }',
  'h3 { font-size:16.5px; margin:26px 0 6px; color:#31261c; }',
  'p.note { color:var(--mut); font-size:13.5px; margin:8px 0 0; }',
  'code { background:var(--bg); padding:1px 5px; border-radius:4px; font-size:13.5px; }',
  'a { color:var(--acc); }',
  '.cards { display:grid; grid-template-columns:repeat(auto-fit,minmax(215px,1fr));',
  '  gap:14px; margin-top:16px; }',
  '.card { background:var(--bg); border:1px solid var(--line); border-radius:10px;',
  '  padding:14px 16px; }',
  '.card .v { font-size:23px; font-weight:700; color:var(--acc); }',
  '.card .v small { font-size:14px; font-weight:600; }',
  '.card .k { font-size:12.5px; color:var(--mut); margin-top:3px; }',
  '.scroll { overflow-x:auto; margin-top:14px; }',
  'table { border-collapse:collapse; width:100%; font-size:14.5px; }',
  'th, td { padding:7px 10px; border-bottom:1px solid var(--line); text-align:left; }',
  'thead th { background:var(--bg); border-bottom:2px solid var(--border);',
  '  font-size:13px; color:var(--mut); white-space:nowrap; }',
  'td.num, th.num { text-align:right; font-variant-numeric:tabular-nums; }',
  'tbody tr:hover { background:#fbf7f1; }',
  'tr.total td { font-weight:700; border-top:2px solid var(--border);',
  '  border-bottom:none; background:var(--bg); }',
  'tr.gap td { color:#9aa7b4; font-style:italic; }',
  'ul.ressalvas { padding-left:22px; }',
  'ul.ressalvas li { margin:7px 0; }',
  'footer { border-top:1px solid var(--line); margin-top:52px; padding-top:18px;',
  '  color:var(--mut); font-size:13.5px; }',
  sep = "\n")

## ---- cards --------------------------------------------------------------------

delta <- (tot25 / tot02 - 1) * 100
cards <- paste0(
  card(.num(tot25),
       sprintf(paste0("vínculos na cadeia café-específica em %s ",
                      "(2002: %s; %s%s%%)"),
               ANO, .num(tot02), if (delta >= 0) "+" else "", .pc(delta))),
  card(.num(a25), sprintf("vínculos ativos em 31/12/%s (%s%% do total do ano)",
                          ANO, .pc(a25 / tot25 * 100))),
  card(.num(cult25), sprintf("vínculos no cultivo/colheita (2002: %s)",
                             .num(cult02))),
  card(paste0("R$ ", .num(rem25, 2)),
       sprintf(paste0("remuneração média nominal do ano na cadeia ",
                      "(dezembro: R$ %s)"), .num(remdez25, 2))),
  card(.num(termo25),
       sprintf(paste0("vínculos de termo rural (tipo 70/75) nos 3 CNAEs ",
                      "rurais — %s%% dos %s vínculos rurais"),
               .pc(termo25 / rural25 * 100), .num(rural25))),
  card(paste0(.pc(concentr), "<small>%</small>"),
       sprintf("dos vínculos em MG, SP e ES (MG: %s; SP: %s; ES: %s)",
               .num(uf_mg), .num(uf_sp), .num(uf_es))),
  card(paste0(.pc(fem_pct), "<small>%</small>"),
       sprintf(paste0("vínculos de mulheres (remun. média de dezembro: ",
                      "R$ %s vs R$ %s dos homens)"),
               .num(rem_f, 2), .num(rem_m, 2))),
  card(paste0(.pc(sem_fund), "<small>%</small>"),
       sprintf(paste0("analfabetos ou com fundamental incompleto ",
                      "(médio completo: %s%%; superior completo: %s%%)"),
               .pc(e_medc / esc_tot25 * 100), .pc(e_supc / esc_tot25 * 100))))

## ---- secoes -------------------------------------------------------------------

sec <- function(id, titulo, tag, ...) {
  c(sprintf('<section id="%s">', id),
    sprintf("<h2>%s <span class=\"tag\">%s</span></h2>", .esc(titulo), .esc(tag)),
    ..., "</section>")
}
li <- function(...) paste0("<li>", paste0(..., collapse = ""), "</li>")

hoje <- format(Sys.Date(), "%d/%m/%Y")

head_html <- c(
  "<!DOCTYPE html>", '<html lang="pt-BR">', "<head>",
  '<meta charset="UTF-8">',
  '<meta name="viewport" content="width=device-width, initial-scale=1">',
  "<title>Emprego do café — recorte café-específico — RAIS 2002–2025</title>",
  "<style>", style, "</style>", "</head>")

hero <- c(
  '<header class="hero">', '<div class="inner">',
  "<p class=\"kicker\">Relatório de consulta · RAIS (MTE) · microdados via PostgreSQL</p>",
  "<h1>Cadeia do café no Brasil — recorte café-específico</h1>",
  sprintf("<p class=\"sub\">%s subclasses CNAE 2.0 e %s classes CNAE 1.0, sazonais da colheita e perfil nacional e por UF de gênero, raça/cor e escolaridade na série completa, %s–%s</p>",
          n_2_0, n_1_0, min(anos_serie), max(anos_serie)),
  sprintf(paste0("<p class=\"meta\">Versão final solicitada sobre a ",
                 "<a href=\"consulta_cafe_perfil.html\">consulta de 17 subclasses</a> ",
                 "e a <a href=\"consulta_cadeia_cafe.html\">consulta do post</a> ",
                 "&ldquo;Setor de café no Brasil (2002–2025)&rdquo; ",
                 "(Fora da Curva, 30/11/2026): sem intermediação e sem os 9 ",
                 "códigos genéricos &middot; gerado em %s por ",
                 "<code>R/consulta_rais_cafe_final.R</code></p>"), hoje),
  "</div>", "</header>")

sec_recorte <- sec(
  "recorte", "O recorte final", "método",
  p(sprintf(paste0("Conforme pedido, esta última versão mantém <strong>só as 8 ",
                   "subclasses café-específicas</strong> do post (as únicas cujo ",
                   "código CNAE é exclusivo do café) e <strong>descarta os 9 ",
                   "códigos genéricos</strong> que vinham de ",
                   "<code>data/cafe_cnaes.csv</code> por serem compartilhados ",
                   "com outros itens que não café. Na versão anterior (17 ",
                   "subclasses) esses 9 códigos somavam <strong>%s dos %s ",
                   "vínculos de %s (%s%%)</strong>; o maior deles, %s (comércio ",
                   "varejista de produtos alimentícios em geral), respondia ",
                   "sozinho por %s vínculos (%s%% do total de então). A ",
                   "intermediação de mão de obra (7810800/7820500) segue fora, ",
                   "como na versão anterior."),
           .num(584524), .num(964980), ANO, .pc(60.6),
           "4729699", .num(295431), .pc(30.6))),
  p(sprintf(paste0("O recorte tem agora <strong>%s subclasses CNAE 2.0 em 5 ",
                   "etapas</strong> (2006 em diante) e <strong>%s classes CNAE ",
                   "1.0</strong> (2002&ndash;2005), do post menos a ",
                   "intermediação. Com códigos exclusivos do café em todas as ",
                   "etapas, os totais deixam de ser limite superior: medem ",
                   "diretamente o emprego da cadeia do café."),
           n_2_0, n_1_0)),
  tbl("<thead><tr>",
      tht("CNAE"), tht("Descrição oficial (dicionário RAIS)"), tht("Etapa"),
      thn(sprintf("Vínculos %s", ANO)), thn("Ativos 31/12"),
      thn("Remun. média ano (R$)"),
      "</tr></thead>", "<tbody>", tr_recorte, "</tbody>"),
  pnote(paste0("Os 9 códigos removidos: 0142300 (criação combinada), 2093200 ",
               "(aditivos de uso industrial), 2829199 e 2862300 (máquinas p/ ",
               "indústrias em geral), 4611700 e 4617600 (representantes de ",
               "comércio em geral), 4665600 (com. atacad. de máquinas em ",
               "geral), 4729699 (mercado de bairro, produtos alimentícios em ",
               "geral) e 7739099 (aluguel de máquinas em geral).")))

sec_resultados <- sec(
  "resultados", "Principais resultados", sprintf("%s, vínculos do ano", ANO),
  paste0('<div class="cards">', cards, "</div>"),
  pnote(sprintf(paste0("Remunerações nominais (sem deflacionar) em reais; ",
                       "tempo empregado em meses. Na versão anterior (17 ",
                       "subclasses, com os genéricos) a mesma competência ",
                       "tinha %s vínculos: o recorte café-específico é %s%% ",
                       "daquele total."),
                .num(964980), .pc(tot25 / 964980 * 100))))

sec_t2025 <- sec(
  "t2025", sprintf("A cadeia em %s, por etapa", ANO), "Tabela 1",
  tbl("<thead><tr>",
      tht("Etapa"), thn("Vínculos"), thn("Ativos 31/12"),
      thn("Tempo empregado (meses)"), thn("Remun. média ano (R$)"),
      thn("Remun. média dez. (R$)"),
      "</tr></thead>", "<tbody>", tr_t1, "</tbody>"),
  pnote(paste0("&ldquo;Vínculos&rdquo; conta todos os vínculos do ano; ",
               "&ldquo;ativos&rdquo; restringe a ",
               "<code>vinculo_ativo_31_12 = 1</code> (de 2024 em diante, ",
               "exige também <code>ind_vinculo_abandonado = 0</code>). ",
               "Médias ponderadas exatas (soma/contagem dos vínculos com ",
               "valor informado).")))

sec_serie <- sec(
  "serie", sprintf("Série %s–%s por etapa", min(anos_serie), max(anos_serie)),
  "Tabela 2 · vínculos do ano",
  tbl("<thead><tr>",
      thn("Ano"), tht("Era"),
      vapply(ETAPA_ABREV, thn, character(1)), thn("Total"),
      "</tr></thead>", "<tbody>", tr_serie, "</tbody>"),
  pnote(paste0("CNAE 1.0 até 2005 e CNAE 2.0 de 2006 em diante: a mudança de ",
               "classificação cria uma quebra de série (as subclasses 2.0 ",
               "não têm tradução 1:1). Colunas abreviadas: ",
               "Cultivo/colheita, Apoio à agricultura, Beneficiamento, ",
               "Produtos à base de café, Comércio atacadista (de café em ",
               "grão ou torrado/moído).")))

sec_sazonais <- sec(
  "sazonais", "Sazonais da colheita nos CNAEs rurais", "Tabelas 3 e 4 · proxies",
  p(sprintf(paste0("A RAIS não tem campo &ldquo;contrato de safra&rdquo;, então ",
                   "os sazonais são separados por duas proxies, aplicadas aos ",
                   "3 CNAEs rurais do recorte final (0134200 cultivo, 0161003 ",
                   "preparação de terreno, 0163600 pós-colheita &mdash; 0142300 ",
                   "saiu por ser genérico): <strong>termo rural</strong> &mdash; ",
                   "vínculos com <code>tipo_vinculo</code> 70 ou 75 (CLT rural ",
                   "a termo, PJ e PF determinado, a forma típica do contrato de ",
                   "safra &mdash; &ldquo;safrista&rdquo;); e <strong>janela da ",
                   "colheita</strong> &mdash; admitidos entre maio e agosto e ",
                   "desligados ainda no mesmo ano (o miolo da safra do café). ",
                   "Em %s: %s vínculos de termo rural (%s%% dos %s rurais) e ",
                   "%s na janela da colheita (%s%%); a interseção (termo e ",
                   "janela) é de %s vínculos, e sobram %s como demais vínculos."),
           ANO, .num(termo25), .pc(termo25 / rural25 * 100), .num(rural25),
           .num(janela25), .pc(janela25 / rural25 * 100), .num(tj25),
           .num(rural25 - termo25))),
  p(sprintf(paste0("A remuneração marca a diferença: no cultivo (0134200), a ",
                   "média nominal do ano é R$ %s no conjunto e R$ %s nos ",
                   "vínculos de termo rural &mdash; os sazonais ganham menos ",
                   "por menos meses trabalhados (tempo empregado médio da ",
                   "etapa: %s meses)."),
           .num(s_cult$remun_media_ano_nom, 2), .num(s_cult$remun_media_ano_termo, 2),
           .num(r25$tempo_emprego_medio[r25$etapa == "Cultivo / colheita"], 1))),
  tbl("<thead><tr>",
      tht("CNAE"), tht("Descrição"), thn("Vínculos"), thn("Ativos"),
      thn("Termo 70/75"), thn("% termo"), thn("Janela maio–ago"),
      thn("Termo + janela"), thn("Demais"), thn("Remun. média ano (R$)"),
      thn("Remun. termo (R$)"),
      "</tr></thead>", "<tbody>", tr_t3, "</tbody>"),
  pnote(paste0("Médias de remuneração por CNAE não se somam (total &ldquo;—&rdquo;). ",
               "&ldquo;Demais&rdquo; = vínculos sem termo rural (70/75).")),
  tbl("<thead><tr>",
      thn("Ano"), thn("Vínculos rurais"), thn("Termo 70/75"), thn("% termo"),
      thn("Janela maio–ago"), thn("% janela"), thn("Termo + janela"),
      "</tr></thead>", "<tbody>", tr_t4, "</tbody>"),
  pnote(sprintf(paste0("Série %s–%s agregada nos 3 CNAEs rurais. O termo rural ",
                       "respondia por %s%% dos vínculos rurais em 2006 e por ",
                       "%s%% em %s; a janela da colheita, %s%% em 2006 e %s%% ",
                       "em %s. As duas proxies não coincidem: parte dos ",
                       "admitidos na janela é contratada por outros tipos de ",
                       "vínculo, e parte dos termos não é admitida na safra."),
                min(saz_anos), max(saz_anos), .pc(termo06 / rural06 * 100),
                .pc(termo25 / rural25 * 100), ANO,
                .pc(janela06 / rural06 * 100), .pc(janela25 / rural25 * 100), ANO)))

sec_perfil <- sec(
  "perfil", sprintf("Perfil nacional dos vínculos em %s", ANO),
  "Tabelas 5 a 8 · UF, gênero, raça/cor, escolaridade",
  p(sprintf(paste0("Perfil dos %s vínculos de %s nas 8 subclasses da cadeia, ",
                   "levantado por UF e nacionalmente (raça/cor e escolaridade ",
                   "existem na RAIS a partir de 2006). A remuneração ",
                   "referida é a média nominal de dezembro dos vínculos ",
                   "ativos com valor informado."),
           .num(tot25), ANO)),
  sprintf("<h3>UF</h3>"),
  p(sprintf(paste0("Minas Gerais concentra %s%% dos vínculos, São Paulo %s%% ",
                   "e Espírito Santo %s%% &mdash; juntas, %s%%. %s"),
           .pc(uf_mg / uf_tot25 * 100), .pc(uf_sp / uf_tot25 * 100),
           .pc(uf_es / uf_tot25 * 100), .pc(concentr),
           if (any(u25$categoria == "Ignorado" & u25$qtd_vinculos > 0))
             paste0("Município de trabalho ignorado: ", .num(.mg("UF", "Ignorado", ANO)), " vínculos.")
             else "Nenhum vínculo com município ignorado.")),
  tbl("<thead><tr>", tht("UF"), thn("Vínculos"), thn("%"), thn("Ativos 31/12"),
      thn("Remun. média dez. (R$)"), "</tr></thead>", "<tbody>", tr_t5,
      "</tbody>"),
  sprintf("<h3>Gênero</h3>"),
  p(sprintf(paste0("%s vínculos masculinos e %s femininos. Entre os ativos, a ",
                   "remuneração média de dezembro das mulheres (R$ %s) ",
                   "equivale a %s%% da dos homens (R$ %s)."),
           .num(masc25), .num(fem25), .num(rem_f, 2),
           .pc(rem_f / rem_m * 100), .num(rem_m, 2))),
  tbl("<thead><tr>", tht("Gênero"), thn("Vínculos"), thn("%"), thn("Ativos 31/12"),
      thn("Remun. média dez. (R$)"), "</tr></thead>", "<tbody>", tr_gen,
      "</tbody>"),
  sprintf("<h3>Raça/cor</h3>"),
  p(sprintf(paste0("Pardos (%s%%), brancos (%s%%) e pretos (%s%%) dominam o ",
                   "perfil; indígenas e amarelos somam %s vínculos. Os códigos ",
                   "da RAIS não são contíguos (1, 2, 4, 6, 8, 9, além de -1 ",
                   "ignorado)."),
           .pc(r_parda / raca_tot25 * 100), .pc(r_branca / raca_tot25 * 100),
           .pc(r_preta / raca_tot25 * 100),
           .num(.mg("Raça/cor", "Indígena", ANO) + .mg("Raça/cor", "Amarela", ANO)))),
  tbl("<thead><tr>", tht("Raça/cor"), thn("Vínculos"), thn("%"), thn("Ativos 31/12"),
      thn("Remun. média dez. (R$)"), "</tr></thead>", "<tbody>", tr_raca,
      "</tbody>"),
  sprintf("<h3>Escolaridade (grupos pedidos)</h3>"),
  p(sprintf(paste0("Analfabetos e vínculos com fundamental incompleto somam ",
                   "%s%%; médio completo é o maior grupo (%s%%); superior ",
                   "completo, %s%%. <strong>A RAIS não tem categoria ",
                   "&ldquo;ensino técnico&rdquo;</strong>: cursos técnicos de ",
                   "nível médio são informados como ensino médio completo ",
                   "(código 7), então esse grupo fica embutido no médio ",
                   "completo; mestrado e doutorado (códigos 10-11) aparecem ",
                   "em linha própria."),
           .pc(sem_fund), .pc(e_medc / esc_tot25 * 100),
           .pc(e_supc / esc_tot25 * 100))),
  tbl("<thead><tr>", tht("Escolaridade"), thn("Vínculos"), thn("%"),
      thn("Ativos 31/12"), thn("Remun. média dez. (R$)"), "</tr></thead>",
      "<tbody>", tr_esc, "</tbody>"),
  pnote(paste0("Rótulos oficiais da RAIS por código (1&ndash;11) estão no CSV ",
               "<code>rais_cafe_final_marginal.csv</code> (dimensão ",
               "&ldquo;Escolaridade (RAIS)&rdquo;) e no cruzado; aqui os 11 ",
               "códigos estão agrupados conforme os níveis pedidos.")))

sec_serie_perfil <- sec(
  "serie_perfil", "Evolução do perfil nacional, série completa",
  "Tabela 9 · participação no total de vínculos",
  p(sprintf(paste0("O perfil por ano, %s a %s &mdash; não apenas os anos-pivô. ",
                   "O share de mulheres passou de %s%% em 2006 para %s%% em ",
                   "%s; a participação de pardos, de %s%% para %s%%; e o ",
                   "médio completo, de %s%% para %s%%. Antes de 2006 a RAIS ",
                   "não tem raça/cor nem escolaridade: 2002&ndash;2005 ",
                   "entram só com gênero (e UF, no CSV do perfil)."),
           min(anos_serie), max(anos_serie), .pc(mg_fem06), .pc(fem_pct), ANO,
           .pc(100 * .mg("Raça/cor", "Parda", 2006) /
                 sum(d$qtd_vinculos[d$ano == 2006])),
           .pc(r_parda / raca_tot25 * 100),
           .pc(100 * .mg("Escolaridade (grupos)", "Médio completo", 2006) /
                 sum(d$qtd_vinculos[d$ano == 2006])),
           .pc(e_medc / esc_tot25 * 100))),
  tbl("<thead><tr>", thn("Ano"), thn("Vínculos"), thn("% mulheres"),
      thn("% pardos"), thn("% brancos"), thn("% pretos"),
      thn("% fund. incompl."), thn("% fund. compl."),
      thn("% médio incompl."), thn("% médio compl."),
      thn("% superior compl."),
      "</tr></thead>", "<tbody>", tr_perfserie, "</tbody>"),
  pnote(paste0("Participações sobre o total de vínculos do ano (inclui ",
               "ignorados). Células &ldquo;—&rdquo; = dimensão inexistente ",
               "no ano. A quebra de 2006 (CNAE 2.0 + início de raça/cor e ",
               "escolaridade) pede cautela nas comparações.")))

sec_uf_perfil <- sec(
  "uf_perfil", sprintf("Perfil por UF em %s", ANO),
  "Tabela 10 · gênero, raça/cor e escolaridade por UF",
  p(sprintf(paste0("O mesmo perfil da seção anterior, <strong>por UF</strong>: ",
                   "share de mulheres, composição de raça/cor e escolaridade ",
                   "e remuneração média de dezembro, nas %s UFs com vínculos ",
                   "na cadeia em %s (ordenadas pelo total de vínculos)."),
           nrow(uf_base), ANO)),
  p(sprintf(paste0("Entre as UFs com pelo menos 5 mil vínculos, %s tem o maior ",
                   "share de mulheres (%s%%) e %s o menor (%s%%); %s, o maior ",
                   "share de pardos (%s%%), contra %s em %s (%s%%). No extremo ",
                   "da escolaridade, %s lidera o fundamental incompleto ",
                   "(%s%%) e %s o superior completo (%s%%)."),
           uf_fem_max$uf_nome, .pc(fem_uf[uf_base$uf == uf_fem_max$uf]),
           uf_fem_min$uf_nome, .pc(fem_uf[uf_base$uf == uf_fem_min$uf]),
           uf_pard_max$uf_nome, .pc(pard_uf[uf_base$uf == uf_pard_max$uf]),
           uf_pard_min$uf_nome, uf_pard_min$uf_nome,
           .pc(pard_uf[uf_base$uf == uf_pard_min$uf]),
           uf_fi_max$uf_nome, .pc(fi_uf[uf_base$uf == uf_fi_max$uf]),
           uf_sc_max$uf_nome, .pc(sc_uf[uf_base$uf == uf_sc_max$uf]))),
  tbl("<thead><tr>", tht("UF"), thn("Vínculos"), thn("% mulheres"),
      thn("% pardos"), thn("% brancos"), thn("% pretos"),
      thn("% fund. incompl."), thn("% médio compl."),
      thn("% superior compl."), thn("Remun. média dez. (R$)"),
      "</tr></thead>", "<tbody>", tr_ufperfil, "</tbody>"),
  pnote(paste0("Shares por dimensão sobre o total de vínculos da UF no ano ",
               "(inclui ignorados); remuneração média de dezembro dos ativos ",
               "com valor informado. &ldquo;Ignorado&rdquo; = município de ",
               "trabalho ausente/ignorado (código 999). A linha Brasil usa ",
               "os marginais nacionais.")),
  sprintf("<h3>Evolução do share de mulheres: MG, ES, SP e Brasil</h3>"),
  tbl("<thead><tr>", thn("Ano"), thn("Minas Gerais"), thn("Espírito Santo"),
      thn("São Paulo"), thn("Brasil"), "</tr></thead>", "<tbody>", tr_ufevo,
      "</tbody>"),
  pnote(paste0("Série completa do share de vínculos de mulheres nas três ",
               "maiores UFs da cadeia e no Brasil; o detalhe por UF, raça ",
               "e escolaridade de todos os anos está no CSV ",
               "<code>rais_cafe_final_uf_perfil.csv</code>.")))

sec_cruzado <- sec(
  "cruzado", "Sexo × raça/cor", sprintf("%s · vínculos do ano", ANO),
  p(sprintf(paste0("Cruzamento das %s linhas do arquivo ",
                   "<code>rais_cafe_final_cruzado.csv</code> (sexo × raça × ",
                   "escolaridade, série 2006+), agregado em sexo × raça: %s."),
           nrow(c25), .num(sum(c25$qtd_vinculos)))),
  tbl("<thead><tr>", tht("Raça/cor"), thn("Masculino"), thn("Feminino"),
      thn("Ignorado"), thn("Total"), "</tr></thead>", "<tbody>", tr_sr,
      "</tbody>"),
  pnote(sprintf(paste0("Entre brancos, %s%% dos vínculos são de mulheres; entre ",
                       "pretos e pardos, %s%%. O cruzamento completo por ",
                       "escolaridade (códigos e rótulos oficiais, todos os ",
                       "anos) está no CSV citado."),
                .pc(fem_share_b), .pc(fem_share_pp))))

cafe_cbo_i <- grep("Cafe", cbo$cbo_nome)
cafe_cbo_txt <- if (length(cafe_cbo_i))
  paste(vapply(cafe_cbo_i, function(i)
    sprintf("%s (%sº; %s ativos)", .esc(cbo$cbo_nome[[i]]), i,
            .num(cbo$qtd_vinculos[[i]])), character(1)), collapse = "; ") else "nenhuma"

sec_cbo <- sec(
  "cbo", sprintf("Top 20 ocupações (CBO 2002) em %s", ANO),
  "Tabela 11 · vínculos ativos",
  p(sprintf(paste0("O topo das ocupações do recorte café-específico: a ",
                   "liderança é de %s, e a soma do top 20 (%s) equivale a ",
                   "%s%% dos %s ativos da cadeia."),
           .esc(tolower(cbo$cbo_nome[[1]])), .num(sum(cbo$qtd_vinculos)),
           .pc(sum(cbo$qtd_vinculos) / a25 * 100), .num(a25))),
  tbl("<thead><tr>", thn("#"), tht("CBO"), tht("Ocupação"), thn("Vínculos ativos"),
      "</tr></thead>", "<tbody>", tr_cbo, "</tbody>"),
  pnote(sprintf(paste0("Ocupações típicas do café no top 20: %s. Sem ",
                       "intermediação e sem os genéricos, o topo fica ainda ",
                       "mais rural e cafeeiro."),
                cafe_cbo_txt)))

sec_validacao <- sec(
  "validacao", "Validação e qualidade", "conferências",
  "<ul>",
  li(sprintf("<strong>%s valores conferidos</strong> contra a referência do post e contra o CSV da consulta original (<code>rais_cadeia_cafe.csv</code>): as 8 subclasses mantêm, em %s, exatamente os vínculos, ativos e remunerações já divulgados (%s subclasses × 4 medidas × 2 fontes, todas idênticas).",
             n_conf, ANO, length(POST8))),
  li(sprintf("<strong>Identidade %s</strong>: %s vínculos e %s ativos, a soma exata das 8 subclasses da referência; etapas somam com o detalhe (Cultivo %s; Apoio %s; Beneficiamento %s; Produtos à base %s; Atacadista %s).",
             ANO, .num(tot25), .num(a25),
             .num(sum(r25$qtd_vinculos[r25$etapa == "Cultivo / colheita"])),
             .num(sum(r25$qtd_vinculos[r25$etapa == "Apoio à agricultura"])),
             .num(sum(r25$qtd_vinculos[r25$etapa == "Beneficiamento"])),
             .num(sum(r25$qtd_vinculos[r25$etapa == "Produtos à base de café"])),
             .num(sum(r25$qtd_vinculos[r25$etapa == "Comércio atacadista"])))),
  li(sprintf("<strong>Identidade 2002</strong>: %s vínculos, igual à consulta do post sem intermediação.", .num(tot02))),
  li(sprintf("<strong>Sazonais %s</strong>: %s vínculos rurais (referência: 338.358) e %s de termo rural (referência: 55.533) nos 3 CNAEs rurais.", ANO, .num(rural25), .num(termo25))),
  li("<strong>Consistência interna por ano (todos, não só pivôs)</strong>: marginais (UF, gênero, raça/cor, escolaridade RAIS e grupos), perfil por UF (cada UF e dimensão), cruzado (2006+) e sazonais somam exatamente com o detalhe do ano; o perfil-UF agrega no marginal de UF. Divergência aborta com <code>stop()</code> em ambos os scripts."),
  li(sprintf("<strong>Estrutura</strong>: %s linhas no detalhe (%s anos, %s classes CNAE 1.0 + %s subclasses 2.0), %s no resumo, %s nos sazonais (2006+), %s nos marginais, %s no perfil por UF, %s no cruzado, %s no CBO.",
             nrow(d), length(anos_serie), n_1_0, n_2_0, nrow(resumo),
             nrow(sazonal), nrow(marg), nrow(ufp), nrow(cruz), nrow(cbo))),
  li("<strong>Tradução completa</strong>: nenhum rótulo <code>NA</code> em <code>cnae_nome</code>, <code>cbo_nome</code>, categorias dos marginais/perfil-UF ou cruzado; arquivos UTF-8, sem <code>row.names</code>."),
  "</ul>")

sec_ressalvas <- sec(
  "ressalvas", "Ressalvas metodológicas", "ler antes de comparar",
  '<ul class="ressalvas">',
  li("<strong>Recorte café-específico</strong>: as 8 subclasses têm código exclusivo do café, então os totais medem diretamente o emprego da cadeia — mas ficam <em>abaixo</em> da versão de 17 subclasses (964.980 vínculos em 2025), que era limite superior: parte dos 584.524 vínculos dos 9 genéricos também é café (mercados de bairro, máquinas, representação que vendem café entre outros itens). Qualquer comparação com o post ou com as versões anteriores deve começar pelas identidades da seção de validação."),
  li("<strong>Não comparável entre versões</strong>: além dos 9 genéricos, a intermediação (7810800/7820500) segue excluída desde a versão anterior."),
  li("<strong>Quebra de série em 2006</strong>: CNAE 2.0 substitui a 1.0; 2002&ndash;2005 cobrem as 7 classes 1.0 do post sem intermediação, sem correspondente 1.0 para etapas novas (só há 5 etapas no recorte final, todas com correspondente 1.0, mas as classes não são equivalentes às subclasses)."),
  li("<strong>Raça/cor e escolaridade só de 2006</strong>: nos anos anteriores (2002&ndash;2005) o perfil nacional e por UF traz apenas gênero e UF — as colunas não existem na RAIS da época."),
  li("<strong>Ensino técnico não existe na RAIS</strong>: cursos técnicos de nível médio são informados como ensino médio completo; mestrado/doutorado vieram agrupados à parte. Os grupos pedidos foram mapeados 1:1 no que a RAIS permite."),
  li("<strong>Sazonais são proxies</strong>: termo rural = <code>tipo_vinculo</code> 70/75 (CLT rural a termo, o contrato de safra); janela da colheita = admissão em maio–agosto com desligamento no mesmo ano. Nenhum campo da RAIS marca &ldquo;sazonal&rdquo;; as duas medidas se cruzam parcialmente e nenhuma delas separa perfeitamente colheita de outras safras/trabalhos."),
  li("<strong>Raça/cor</strong>: códigos não contíguos (1, 2, 4, 6, 8, 9) e -1 = ignorado; &ldquo;Não identificada&rdquo; (9) é categoria própria da RAIS."),
  li("<strong>Vínculos vs. ativos</strong>: uma pessoa pode aparecer mais de uma vez nos vínculos do ano; remunerações de dezembro referem-se aos ativos com valor informado."),
  li("<strong>Valores nominais</strong>, sem deflação (INPC); 2025 é preliminar."),
  "</ul>")

sec_arquivos <- sec(
  "arquivos", "Arquivos produzidos", "data/saidas/",
  tbl("<thead><tr>", tht("Arquivo"), tht("Conteúdo"), thn("Linhas"),
      "</tr></thead>", "<tbody>",
      tr(tt("rais_cafe_final_cadeia.csv"),
         tt("Detalhe ano × etapa × CNAE: vínculos, ativos, tempo empregado e remunerações nominais (série completa)"),
         tn(nrow(d))),
      tr(tt("rais_cafe_final_etapa.csv"),
         tt("Resumo ano × etapa com somas e médias ponderadas exatas"),
         tn(nrow(resumo))),
      tr(tt("rais_cafe_final_sazonal.csv"),
         tt("Sazonais por ano × CNAE rural (3 CNAEs): termo 70/75, janela maio–agosto, interseção e demais"),
         tn(nrow(sazonal))),
      tr(tt("rais_cafe_final_marginal.csv"),
         tt("Marginais nacionais por ano (série completa): UF, gênero, raça/cor, escolaridade RAIS e grupos"),
         tn(nrow(marg))),
      tr(tt("rais_cafe_final_uf_perfil.csv"),
         tt("Perfil por UF por ano (série completa): gênero, raça/cor e escolaridade (grupos) com remuneração de dezembro"),
         tn(nrow(ufp))),
      tr(tt("rais_cafe_final_cruzado.csv"),
         tt("Cruzado sexo × raça × escolaridade com códigos e rótulos oficiais (2006+)"),
         tn(nrow(cruz))),
      tr(tt("rais_cafe_final_cbo.csv"),
         tt(sprintf("Top 20 ocupações (CBO 2002) da cadeia em %s, vínculos ativos", ANO)),
         tn(nrow(cbo))),
      tr(tt("consulta_cafe_final.html"),
         tt("Este relatório (arquivo único, sem dependências externas)"),
         '<td class="num">&mdash;</td>'),
      "</tbody>"),
  pnote(paste0("Script-fonte: <code>R/consulta_rais_cafe_final.R</code>, que ",
               "reaproveita <code>R/consulta_rais.R</code>. Reprodução: ",
               "<code>Rscript R/consulta_rais_cafe_final.R</code> (da raiz ",
               "do repo, ~75–90 min, um seq scan por consulta) e ",
               "<code>Rscript /tmp/gera_html_cafe_final.R</code> para este ",
               "HTML.")))

footer <- c(
  "<footer>",
  paste0("Dados: RAIS/MTE, microdados anuais de vínculos via PostgreSQL ",
         "(contrato raisqlr; CNAE 2.0 a partir de 2006, CNAE 1.0 antes) ",
         "&middot; recorte base: <a href=\"https://foradacurva.distintive.com.br/blog/2026-11-30-emprego-setor-cafeeiro/\">post Fora da Curva</a> de 30/11/2026, só as 8 subclasses café-específicas &middot; valores nominais &middot; 2025 preliminar."),
  "</footer>")

html <- paste(c(
  head_html, "<body>", hero, '<main class="wrap">',
  sec_recorte, sec_resultados, sec_t2025, sec_serie, sec_sazonais,
  sec_perfil, sec_serie_perfil, sec_uf_perfil, sec_cruzado, sec_cbo,
  sec_validacao, sec_ressalvas, sec_arquivos, footer, "</main>", "</body>",
  "</html>"),
  collapse = "\n")

con <- file("data/saidas/consulta_cafe_final.html", open = "w",
            encoding = "UTF-8")
writeLines(enc2utf8(html), con)
close(con)
cat("OK: data/saidas/consulta_cafe_final.html (",
    format(nchar(html), big.mark = "."), " caracteres)\n", sep = "")
