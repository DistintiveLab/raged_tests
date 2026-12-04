###############################################################################
# gera_html_cafe_perfil.R (script descartavel, fica em /tmp)
#
# Gera data/saidas/consulta_cafe_perfil.html a partir dos 6 CSVs gravados por
# R/consulta_rais_cafe_perfil.R (rodar antes). Todos os numeros vem dos CSVs;
# divergencias com a consulta anterior (rais_cadeia_cafe.csv) ou entre marginais
# e detalhe abortam o script com stop().
#
# Rodar da raiz do repo:  Rscript /tmp/gera_html_cafe_perfil.R
###############################################################################

rd <- function(f) read.csv(file.path("data/saidas", f),
                           fileEncoding = "UTF-8", stringsAsFactors = FALSE)

d       <- rd("rais_cafe_perfil_cadeia.csv")
resumo  <- rd("rais_cafe_perfil_etapa.csv")
sazonal <- rd("rais_cafe_perfil_sazonal.csv")
marg    <- rd("rais_cafe_perfil.csv")
cruz    <- rd("rais_cafe_perfil_cruzado.csv")
cbo     <- rd("rais_cafe_perfil_cbo.csv")
d$cnae <- ifelse(d$era == "CNAE 1.0",
                 sprintf("%05d", as.integer(d$cnae)),
                 sprintf("%07d", as.integer(d$cnae)))
sazonal$cnae <- sprintf("%07d", as.integer(sazonal$cnae))
velho   <- read.csv("data/saidas/rais_cadeia_cafe.csv",
                    fileEncoding = "UTF-8", stringsAsFactors = FALSE)
velho$cnae <- ifelse(velho$era == "CNAE 1.0",
                     sprintf("%05d", as.integer(velho$cnae)),
                     sprintf("%07d", as.integer(velho$cnae)))

ETAPAS <- c("Cultivo / colheita", "Apoio à agricultura", "Beneficiamento",
            "Produtos à base de café", "Máquinas e equipamentos",
            "Comércio atacadista", "Representação comercial",
            "Comércio varejista", "Aluguel de máquinas de café")
ETAPA_ABREV <- c("Cultivo", "Apoio", "Benefic.", "Prod. café", "Máquinas",
                 "Atacad.", "Represent.", "Varejo", "Aluguel")
ETAPAS_NOVAS <- c("Máquinas e equipamentos", "Representação comercial",
                  "Comércio varejista", "Aluguel de máquinas de café")
INTERM <- c("7810800", "7820500")
INTERM_10 <- "74500"
POST8 <- c("0134200", "1081301", "1081302", "1082100", "0161003",
           "0163600", "4621400", "4637101")
NOVOS9 <- c("0142300", "2093200", "2829199", "2862300", "4611700",
            "4617600", "4665600", "4729699", "7739099")
RURAIS4 <- c("0134200", "0161003", "0163600", "0142300")
RACA_ORDEM <- c("Indígena", "Branca", "Preta", "Amarela", "Parda",
                "Não identificada", "Ignorado")
GENERO_ORDEM <- c("Masculino", "Feminino", "Ignorado")
ESC_ORDEM <- c("Analfabeto", "Fundamental incompleto", "Fundamental completo",
               "Médio incompleto", "Médio completo", "Superior incompleto",
               "Superior completo", "Mestrado ou doutorado", "Ignorado")
PIVOTS <- sort(intersect(c(2006, 2015, 2025), unique(d$ano)))
ANO <- max(d$ano)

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
tot06 <- sum(d$qtd_vinculos[d$ano == 2006])
tot15 <- sum(d$qtd_vinculos[d$ano == 2015])
cult02 <- sum(resumo$qtd_vinculos[resumo$ano == 2002 &
                                  resumo$etapa == "Cultivo / colheita"])
cult25 <- sum(resumo$qtd_vinculos[resumo$ano == ANO &
                                  resumo$etapa == "Cultivo / colheita"])
novos25 <- sum(d25$qtd_vinculos[d25$cnae %in% NOVOS9])
n2 <- length(unique(d$cnae[d$ano >= 2006]))
n1 <- length(unique(d$cnae[d$ano < 2006]))
anos_serie <- sort(unique(d$ano))

## ---- checagens (abortam o gerador) --------------------------------------------

v25 <- velho[velho$ano == 2025, ]
v02 <- velho[velho$ano == 2002, ]
tot25_old <- sum(v25$qtd_vinculos)
interm25_old <- sum(v25$qtd_vinculos[v25$cnae %in% INTERM])
interm02_old <- sum(v02$qtd_vinculos[v02$cnae %in% INTERM_10])
tot02_old <- sum(v02$qtd_vinculos)

n_conf <- 0L; n_bad <- 0L
for (cn in POST8) {
  for (v in c("qtd_vinculos", "qtd_vinculos_ativos",
              "remun_media_ano_nom", "remun_media_dezembro_nom")) {
    a <- d25[[v]][d25$cnae == cn]
    b <- v25[[v]][v25$cnae == cn]
    n_conf <- n_conf + 1L
    if (length(a) != 1 || length(b) != 1 || is.na(a) || is.na(b) || a != b)
      n_bad <- n_bad + 1L
  }
}
.ck(n_bad == 0L, sprintf("%s de %s conferencias divergem da consulta anterior.",
                         n_bad, n_conf))
.ck(tot25 == tot25_old - interm25_old + novos25,
    "Total 2025 nao reconcilia com a consulta anterior.")
.ck(tot02 == tot02_old - interm02_old,
    "Total 2002 nao reconcilia com a consulta anterior.")
for (aa in PIVOTS) {
  tot_aa <- sum(d$qtd_vinculos[d$ano == aa])
  for (dd in unique(marg$dimensao))
    .ck(.mg_tot(dd, aa) == tot_aa,
        sprintf("Marginal %s %s diverge do detalhe.", dd, aa))
  .ck(sum(cruz$qtd_vinculos[cruz$ano == aa]) == tot_aa,
      sprintf("Cruzado %s diverge do detalhe.", aa))
  .ck(sum(sazonal$qtd_vinculos[sazonal$ano == aa]) ==
        sum(d$qtd_vinculos[d$ano == aa & d$cnae %in% RURAIS4]),
      sprintf("Sazonais %s divergem do detalhe rural.", aa))
}
.ck(all(!is.na(d$cnae_nome)), "CNAE sem tradução no detalhe.")
.ck(all(!is.na(cbo$cbo_nome)), "CBO sem tradução.")
.ck(length(PIVOTS) == 3L, "Anos-pivô incompletos no marginais.")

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
e_medc <- .mg("Escolaridade (grupos)", "Médio completo", ANO)
e_supc <- .mg("Escolaridade (grupos)", "Superior completo", ANO)
esc_tot25 <- .mg_tot("Escolaridade (grupos)", ANO)
sem_fund <- (e_analf + e_fundi) / esc_tot25 * 100
uf_mg <- .mg("UF", "Minas Gerais", ANO)
uf_sp <- .mg("UF", "São Paulo", ANO)
uf_es <- .mg("UF", "Espírito Santo", ANO)
uf_tot25 <- .mg_tot("UF", ANO)
concentr <- (uf_mg + uf_sp + uf_es) / uf_tot25 * 100

termo25 <- sum(s25$qtd_termo_rural)
rural25 <- sum(s25$qtd_vinculos)
janela25 <- sum(s25$qtd_janela_colheita)
tj25 <- sum(s25$qtd_termo_e_janela)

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

## ---- CSV de indicacao dos CNAE novos ------------------------------------------

csv_cnaes <- read.csv("data/cafe_cnaes.csv", sep = ";", header = FALSE,
                      colClasses = "character", fileEncoding = "UTF-8",
                      stringsAsFactors = FALSE)
csv_codigos <- gsub("\\D", "", csv_cnaes[[1]])
ok_csv <- nzchar(csv_codigos)
csv_codigos <- csv_codigos[ok_csv]
csv_descs <- csv_cnaes[[2]][ok_csv]
uniq_csv <- unique(csv_codigos)
n_csv_uniq <- length(uniq_csv)
n_ja <- sum(uniq_csv %in% POST8)
indica <- function(codigo) {
  i <- csv_codigos == codigo
  descs <- csv_descs[i]
  descs <- descs[!is.na(descs) & nzchar(descs)]
  if (!length(descs)) return("&mdash;")
  r <- .esc(trimws(descs[[1]]))
  if (length(descs) > 1)
    r <- paste0(r, sprintf(" (+%s indicações)", length(descs) - 1L))
  r
}
nov_tab <- d25[d25$cnae %in% NOVOS9, ]
nov_tab <- nov_tab[order(match(nov_tab$etapa, ETAPAS), nov_tab$cnae), ]
nov_max <- nov_tab[which.max(nov_tab$qtd_vinculos), ]

## ---- montagem das tabelas -----------------------------------------------------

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
    tr_serie <- c(tr_serie, paste0("<tr>", tn(y), tt("—"),
      paste(rep('<td class="num">&mdash;</td>', 10), collapse = ""), "</tr>"))
    next
  }
  era_y <- unique(resumo$era[resumo$ano == y])
  vals <- vapply(ETAPAS, function(e) {
    if (y < 2006 && e %in% ETAPAS_NOVAS) return(NA_real_)
    sum(resumo$qtd_vinculos[resumo$ano == y & resumo$etapa == e])
  }, numeric(1))
  tot_y <- sum(resumo$qtd_vinculos[resumo$ano == y])
  tr_serie <- c(tr_serie, paste0("<tr>", tn(y), tt(era_y),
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
  "<td>Cultivo, preparação de terreno, pós-colheita e mudas</td>",
  tn(rural25), tn(sum(s25$qtd_ativos)), tn(termo25),
  tn(termo25 / rural25 * 100), tn(janela25), tn(tj25),
  tn(sum(s25$qtd_demais)),
  '<td class="num">&mdash;</td>', '<td class="num">&mdash;</td>'))

tr_t4 <- vapply(seq_len(nrow(saz_serie)), function(i) tr(
  tn(saz_serie$ano[i]), tn(saz_serie$v[i]), tn(saz_serie$t[i]),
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

ev_cats <- list(
  c("Gênero", "Feminino"), c("Raça/cor", "Parda"), c("Raça/cor", "Branca"),
  c("Raça/cor", "Preta"),
  c("Escolaridade (grupos)", "Fundamental incompleto"),
  c("Escolaridade (grupos)", "Fundamental completo"),
  c("Escolaridade (grupos)", "Médio completo"),
  c("Escolaridade (grupos)", "Superior completo"),
  c("UF", "Minas Gerais"), c("UF", "São Paulo"), c("UF", "Espírito Santo"))
tot_piv <- vapply(PIVOTS, function(a) sum(d$qtd_vinculos[d$ano == a]),
                  numeric(1))
tr_ev <- vapply(ev_cats, function(cc) {
  q <- vapply(PIVOTS, function(a) .mg(cc[[1]], cc[[2]], a), numeric(1))
  tr(tt(cc[[2]]),
     tn(q[[1]]), tn(q[[1]] / tot_piv[[1]] * 100),
     tn(q[[2]]), tn(q[[2]] / tot_piv[[2]] * 100),
     tn(q[[3]]), tn(q[[3]] / tot_piv[[3]] * 100))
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

tr_nov <- vapply(seq_len(nrow(nov_tab)), function(i) tr(
  tt(nov_tab$cnae[i]), tt(nov_tab$cnae_nome[i]),
  paste0("<td>", indica(nov_tab$cnae[i]), "</td>"),
  tt(nov_tab$etapa[i]), tn(nov_tab$qtd_vinculos[i])), character(1))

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
       sprintf(paste0("vínculos na cadeia sem intermediação em %s ",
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
       sprintf(paste0("vínculos de termo rural (tipo 70/75) nos CNAEs rurais ",
                      "— %s%% dos %s vínculos rurais"),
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
  "<title>Emprego do café sem intermediação — RAIS 2002–2025</title>",
  "<style>", style, "</style>", "</head>")

hero <- c(
  '<header class="hero">', '<div class="inner">',
  "<p class=\"kicker\">Relatório de consulta · RAIS (MTE) · microdados via PostgreSQL</p>",
  "<h1>Cadeia do café no Brasil — sem intermediação de mão de obra</h1>",
  sprintf("<p class=\"sub\">%s subclasses CNAE 2.0 e %s classes CNAE 1.0, sazonais da colheita e perfil por UF, gênero, raça/cor e escolaridade, %s–%s</p>",
          n2, n1, min(anos_serie), max(anos_serie)),
  sprintf(paste0("<p class=\"meta\">Versão do recorte da ",
                 "<a href=\"consulta_cadeia_cafe.html\">consulta do post</a> ",
                 "&ldquo;Setor de café no Brasil (2002–2025)&rdquo; ",
                 "(Fora da Curva, 30/11/2026) ajustada conforme solicitado: ",
                 "sem intermediação, com os CNAE de ",
                 "<code>data/cafe_cnaes.csv</code>, sazonais da colheita e ",
                 "perfil dos vínculos &middot; gerado em %s por ",
                 "<code>R/consulta_rais_cafe_perfil.R</code></p>"), hoje),
  "</div>", "</header>")

sec_recorte <- sec(
  "recorte", "O que mudou nesta versão", "método",
  p(sprintf(paste0("Esta versão responde aos quatro ajustes pedidos sobre ",
                   "a <a href=\"consulta_cadeia_cafe.html\">consulta anterior</a>: ",
                   "(1) a intermediação de mão de obra (subclasses 7810800 e ",
                   "7820500) foi <strong>excluída</strong> do recorte &mdash; ",
                   "eram %s vínculos em %s, %s%% da cadeia na versão anterior; ",
                   "(2) entraram as <strong>%s subclasses</strong> indicadas em ",
                   "<code>data/cafe_cnaes.csv</code> que ainda não constavam; ",
                   "(3) os vínculos <strong>sazonais da colheita</strong> são ",
                   "separados nos CNAEs rurais; (4) o <strong>perfil</strong> ",
                   "por UF, gênero, raça/cor e escolaridade foi levantado nos ",
                   "anos-pivô 2006, 2015 e %s."),
           .num(interm25_old), ANO, .pc(interm25_old / tot25_old * 100),
           length(NOVOS9), ANO)),
  p(sprintf(paste0("O arquivo <code>data/cafe_cnaes.csv</code> traz %s códigos ",
                   "únicos: %s já constavam do Quadro 1a do post e %s são ",
                   "novos (nenhum de intermediação). O recorte CNAE 2.0 passa ",
                   "a ter <strong>%s subclasses em 9 etapas</strong>; 2002, ",
                   "2004 e 2005 seguem nas %s classes CNAE 1.0 do post, sem ",
                   "correspondente 1.0 para os códigos novos."),
           n_csv_uniq, n_ja, length(NOVOS9), n2, n1)),
  tbl("<thead><tr>",
      tht("CNAE"), tht("Descrição oficial (dicionário RAIS)"),
      tht("Indicação em cafe_cnaes.csv"), tht("Etapa"), thn(sprintf("Vínculos %s", ANO)),
      "</tr></thead>", "<tbody>", tr_nov, "</tbody>"),
  pnote(sprintf(paste0("Caveat de genericidade: quase todas as subclasses novas ",
                       "são <strong>genéricas</strong>, compartilhadas com outras ",
                       "atividades além do café &mdash; a maior, %s (%s), soma ",
                       "%s vínculos, %s%% do total da cadeia. Os números da ",
                       "cadeia devem ser lidos como <em>limite superior</em> do ",
                       "emprego especificamente cafeeiro nas etapas onde os ",
                       "códigos novos dominam (máquinas, representação, ",
                       "varejo e aluguel)."),
                nov_max$cnae, .esc(nov_max$cnae_nome), .num(nov_max$qtd_vinculos),
                .pc(nov_max$qtd_vinculos / tot25 * 100))))

sec_resultados <- sec(
  "resultados", "Principais resultados", sprintf("%s, vínculos do ano", ANO),
  paste0('<div class="cards">', cards, "</div>"),
  pnote(sprintf(paste0("Remunerações nominais (sem deflacionar) em reais; tempo ",
                       "empregado em meses. Sem a intermediação, o retrato muda ",
                       "de figura: a cadeia mede %s vínculos (contra %s na ",
                       "versão anterior), o cultivo/colheita passa a ser a maior ",
                       "etapa e as %s subclasses novas somam %s vínculos (%s%% ",
                       "do total)."),
                .num(tot25), .num(tot25_old), length(NOVOS9), .num(novos25),
                .pc(novos25 / tot25 * 100))))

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
  pnote(paste0("2003 não existe no banco (linha tracejada). As 4 etapas novas ",
               "(máquinas, representação, varejo e aluguel) só existem no ",
               "recorte a partir de 2006 (CNAE 2.0); 2002&ndash;2005 ficam ",
               "apenas com as etapas com correspondente CNAE 1.0. Colunas ",
               "abreviadas: Cultivo/colheita, Apoio à agricultura, ",
               "Beneficiamento, Produtos à base de café, Máquinas e ",
               "equipamentos, Comércio atacadista, Representação comercial, ",
               "Comércio varejista, Aluguel de máquinas de café.")))

sec_sazonais <- sec(
  "sazonais", "Sazonais da colheita nos CNAEs rurais", "Tabelas 3 e 4 · proxies",
  p(sprintf(paste0("A RAIS não tem campo &ldquo;contrato de safra&rdquo;, então ",
                   "os sazonais são separados por duas proxies, aplicadas aos ",
                   "4 CNAEs rurais da cadeia (0134200 cultivo, 0161003 ",
                   "preparação de terreno, 0163600 pós-colheita, 0142300 ",
                   "mudas): <strong>termo rural</strong> &mdash; vínculos com ",
                   "<code>tipo_vinculo</code> 70 ou 75 (CLT rural a termo, ",
                   "PJ e PF determinado, a forma típica do contrato de safra ",
                   "&mdash; &ldquo;safrista&rdquo;); e <strong>janela da ",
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
  pnote(sprintf(paste0("Série %s–%s agregada nos 4 CNAEs rurais. O termo rural ",
                       "respondia por %s%% dos vínculos rurais em 2006 e por ",
                       "%s%% em %s; a janela da colheita, %s%% em 2006 e %s%% ",
                       "em %s. As duas proxies não coincidem: parte dos ",
                       "admitidos na janela é contratada por outros tipos de ",
                       "vínculo, e parte dos termos não é admitida na safra."),
                min(saz_anos), max(saz_anos), .pc(termo06 / rural06 * 100),
                .pc(termo25 / rural25 * 100), ANO,
                .pc(janela06 / rural06 * 100), .pc(janela25 / rural25 * 100), ANO)))

sec_perfil <- sec(
  "perfil", sprintf("Perfil dos vínculos em %s", ANO),
  "Tabelas 5 a 8 · UF, gênero, raça/cor, escolaridade",
  p(sprintf(paste0("Perfil dos %s vínculos de %s nas 17 subclasses da cadeia, ",
                   "nos anos-pivô 2006, 2015 e %s (raça/cor e escolaridade ",
                   "só existem na RAIS a partir de 2006). A remuneração ",
                   "referida é a média nominal de dezembro dos vínculos ",
                   "ativos com valor informado."),
           .num(tot25), ANO, ANO)),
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
               "<code>rais_cafe_perfil.csv</code> e no cruzado; aqui os 11 ",
               "códigos estão agrupados conforme os níveis pedidos.")))

sec_evolucao <- sec(
  "evolucao", "Evolução 2006 → 2015 → 2025", "Tabela 9 · participação",
  p(sprintf(paste0("Participação de cada categoria no total de vínculos do ano ",
                   "(%s: %s vínculos; 2015: %s; 2006: %s)."),
           ANO, .num(tot25), .num(tot15), .num(tot06))),
  tbl("<thead><tr>", tht("Categoria"),
      thn(PIVOTS[[1]]), thn("%"),
      thn(PIVOTS[[2]]), thn("%"),
      thn(PIVOTS[[3]]), thn("%"),
      "</tr></thead>", "<tbody>", tr_ev, "</tbody>"),
  pnote(paste0("As participações são sobre vínculos do ano, não sobre ativos; ",
               "a composição etária e educacional da cadeia muda também ",
               "porque o recorte ganha subclasses a partir de 2006.")))

sec_cruzado <- sec(
  "cruzado", "Sexo × raça/cor", sprintf("%s · vínculos do ano", ANO),
  p(sprintf(paste0("Cruzamento das %s linhas do arquivo ",
                   "<code>rais_cafe_perfil_cruzado.csv</code> (sexo × raça × ",
                   "escolaridade), agregado em sexo × raça: %s."),
           nrow(c25), .num(sum(c25$qtd_vinculos)))),
  tbl("<thead><tr>", tht("Raça/cor"), thn("Masculino"), thn("Feminino"),
      thn("Ignorado"), thn("Total"), "</tr></thead>", "<tbody>", tr_sr,
      "</tbody>"),
  pnote(sprintf(paste0("Entre brancos, %s%% dos vínculos são de mulheres; entre ",
                       "pretos e pardos, %s%%. O cruzamento completo por ",
                       "escolaridade está no CSV citado, com códigos e ",
                       "rótulos oficiais."),
                .pc(fem_share_b), .pc(fem_share_pp))))

cafe_cbo_i <- grep("Cafe", cbo$cbo_nome)
cafe_cbo_txt <- if (length(cafe_cbo_i))
  paste(vapply(cafe_cbo_i, function(i)
    sprintf("%s (%sº; %s ativos)", .esc(cbo$cbo_nome[[i]]), i,
            .num(cbo$qtd_vinculos[[i]])), character(1)), collapse = "; ") else "nenhuma"

sec_cbo <- sec(
  "cbo", sprintf("Top 20 ocupações (CBO 2002) em %s", ANO),
  "Tabela 10 · vínculos ativos",
  p(sprintf(paste0("Sem a intermediação, o topo das ocupações muda de figura: ",
                   "a liderança é de %s, e a soma do top 20 (%s) equivale a ",
                   "%s%% dos %s ativos da cadeia."),
           .esc(tolower(cbo$cbo_nome[[1]])), .num(sum(cbo$qtd_vinculos)),
           .pc(sum(cbo$qtd_vinculos) / a25 * 100), .num(a25))),
  tbl("<thead><tr>", thn("#"), tht("CBO"), tht("Ocupação"), thn("Vínculos ativos"),
      "</tr></thead>", "<tbody>", tr_cbo, "</tbody>"),
  pnote(sprintf(paste0("Ocupações típicas do café no top 20: %s. As ocupações ",
                       "genéricas das empreiteiras (faxineiro, almoxarife, ",
                       "alimentador de linha) saíram junto com a intermediação."),
                cafe_cbo_txt)))

sec_validacao <- sec(
  "validacao", "Validação e qualidade", "conferências",
  "<ul>",
  li(sprintf("<strong>%s valores conferidos</strong> contra a consulta anterior: as %s subclasses do post mantêm, em %s, os mesmos vínculos, ativos e remunerações de <code>rais_cadeia_cafe.csv</code> (%s valores × 4 medidas, todos idênticos).",
             n_conf, length(POST8), ANO, length(POST8))),
  li(sprintf("<strong>Identidade 2025</strong>: %s = %s (consulta anterior) &minus; %s (intermediação) + %s (subclasses novas).",
             .num(tot25), .num(tot25_old), .num(interm25_old), .num(novos25))),
  li(sprintf("<strong>Identidade 2002</strong>: %s = %s &minus; %s (só etapas do post, sem correspondente 1.0 para os novos códigos).",
             .num(tot02), .num(tot02_old), .num(interm02_old))),
  li("<strong>Consistência interna</strong>: marginais (UF, gênero, raça/cor, escolaridade), cruzado e sazonais somam exatamente com o detalhe por ano-pivô (o script aborta com <code>stop()</code> em divergência; re-conferido aqui na geração do HTML)."),
  li(sprintf("<strong>Estrutura</strong>: %s linhas no detalhe (%s anos: %s classes CNAE 1.0 em 2002/2004/2005 + %s subclasses 2.0 de 2006 em diante), %s no resumo por etapa, %s nos sazonais (2006+), %s nas marginais, %s no cruzado, %s no CBO.",
             nrow(d), length(anos_serie), n1, n2, nrow(resumo), nrow(sazonal),
             nrow(marg), nrow(cruz), nrow(cbo))),
  li("<strong>Tradução completa</strong>: nenhum rótulo <code>NA</code> em <code>cnae_nome</code> nem <code>cbo_nome</code>; arquivos UTF-8, sem <code>row.names</code>, contagens inteiras."),
  "</ul>")

sec_ressalvas <- sec(
  "ressalvas", "Ressalvas metodológicas", "ler antes de comparar",
  '<ul class="ressalvas">',
  li(sprintf("<strong>Subclasses novas são genéricas</strong>: quase todas compartilham o código com outras atividades (a maior, %s, tem %s vínculos em %s). Onde elas dominam (máquinas, representação, varejo, aluguel), os números são <em>limite superior</em> da parte do café; onde o café tem código próprio (cultivo, beneficiamento, torrefação, atacado de café), o recorte é específico.",
             nov_max$cnae, .num(nov_max$qtd_vinculos), ANO)),
  li("<strong>Não comparável com a consulta do post</strong>: esta versão exclui a intermediação (7810800/7820500) e acrescenta 9 subclasses; qualquer comparação com o post ou com <code>consulta_cadeia_cafe.html</code> deve começar pelas identidades da seção de validação."),
  li("<strong>Quebra de série em 2006</strong>: as subclasses novas só entram a partir de 2006 (CNAE 2.0); 2002, 2004 e 2005 cobrem apenas as 7 classes CNAE 1.0 do post sem intermediação."),
  li("<strong>Perfil só nos anos-pivô</strong> (2006/2015/2025): raça/cor e escolaridade só existem na RAIS de 2006 em diante. UF vem do código do município (município ignorado vira &ldquo;Ignorado&rdquo;)."),
  li("<strong>Ensino técnico não existe na RAIS</strong>: cursos técnicos de nível médio são informados como ensino médio completo; mestrado/doutorado vieram agrupados à parte. Os grupos pedidos foram mapeados 1:1 no que a RAIS permite."),
  li("<strong>Sazonais são proxies</strong>: termo rural = <code>tipo_vinculo</code> 70/75 (CLT rural a termo, o contrato de safra); janela da colheita = admissão em maio–agosto com desligamento no mesmo ano. Nenhum campo da RAIS marca &ldquo;sazonal&rdquo;; as duas medidas se cruzam parcialmente e nenhuma delas separa perfeitamente colheita de outras safras/trabalhos."),
  li("<strong>Raça/cor</strong>: códigos não contíguos (1, 2, 4, 6, 8, 9) e -1 = ignorado; &ldquo;Não identificada&rdquo; (9) é categoria própria da RAIS."),
  li("<strong>Vínculos vs. ativos</strong>: uma pessoa pode aparecer mais de uma vez nos vínculos do ano; remunerações de dezembro referem-se aos ativos com valor informado."),
  li("<strong>Valores nominais</strong>, sem deflação (INPC); 2025 é preliminar; 2003 não existe no banco."),
  "</ul>")

sec_arquivos <- sec(
  "arquivos", "Arquivos produzidos", "data/saidas/",
  tbl("<thead><tr>", tht("Arquivo"), tht("Conteúdo"), thn("Linhas"),
      "</tr></thead>", "<tbody>",
      tr(tt("rais_cafe_perfil_cadeia.csv"),
         tt("Detalhe ano × etapa × CNAE: vínculos, ativos, tempo empregado e remunerações nominais, com origem do código (post / cafe_cnaes.csv)"),
         tn(nrow(d))),
      tr(tt("rais_cafe_perfil_etapa.csv"),
         tt("Resumo ano × etapa com somas e médias ponderadas exatas"),
         tn(nrow(resumo))),
      tr(tt("rais_cafe_perfil_sazonal.csv"),
         tt("Sazonais por ano × CNAE rural: termo 70/75, janela maio–agosto, interseção e demais"),
         tn(nrow(sazonal))),
      tr(tt("rais_cafe_perfil.csv"),
         tt("Marginais do perfil (ano × dimensão × categoria): UF, gênero, raça/cor, escolaridade RAIS e grupos"),
         tn(nrow(marg))),
      tr(tt("rais_cafe_perfil_cruzado.csv"),
         tt("Cruzado sexo × raça × escolaridade com códigos e rótulos oficiais (2006/2015/2025)"),
         tn(nrow(cruz))),
      tr(tt("rais_cafe_perfil_cbo.csv"),
         tt(sprintf("Top 20 ocupações (CBO 2002) da cadeia em %s, vínculos ativos", ANO)),
         tn(nrow(cbo))),
      tr(tt("consulta_cafe_perfil.html"),
         tt("Este relatório (arquivo único, sem dependências externas)"),
         '<td class="num">&mdash;</td>'),
      "</tbody>"),
  pnote(paste0("Script-fonte: <code>R/consulta_rais_cafe_perfil.R</code>, que ",
               "reaproveita <code>R/consulta_rais.R</code>. Reprodução: ",
               "<code>Rscript R/consulta_rais_cafe_perfil.R</code> (da raiz ",
               "do repo, ~40–50 min, um seq scan por consulta) e ",
               "<code>Rscript /tmp/gera_html_cafe_perfil.R</code> para este ",
               "HTML.")))

footer <- c(
  "<footer>",
  paste0("Dados: RAIS/MTE, microdados anuais de vínculos via PostgreSQL ",
         "(contrato raisqlr; CNAE 2.0 a partir de 2006, CNAE 1.0 antes) ",
         "&middot; recorte base: <a href=\"https://foradacurva.distintive.com.br/blog/2026-11-30-emprego-setor-cafeeiro/\">post Fora da Curva</a> de 30/11/2026 + <code>data/cafe_cnaes.csv</code> &middot; valores nominais &middot; 2025 preliminar."),
  "</footer>")

html <- paste(c(
  head_html, "<body>", hero, '<main class="wrap">',
  sec_recorte, sec_resultados, sec_t2025, sec_serie, sec_sazonais,
  sec_perfil, sec_evolucao, sec_cruzado, sec_cbo, sec_validacao,
  sec_ressalvas, sec_arquivos, footer, "</main>", "</body>", "</html>"),
  collapse = "\n")

con <- file("data/saidas/consulta_cafe_perfil.html", open = "w",
            encoding = "UTF-8")
writeLines(enc2utf8(html), con)
close(con)
cat("OK: data/saidas/consulta_cafe_perfil.html (",
    format(nchar(html), big.mark = "."), " caracteres)\n", sep = "")
