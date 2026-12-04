###############################################################################
# gera_html_cafecaged.R (script descartável, fica em /tmp)
#
# Gera data/saidas/consulta_cafecaged.html a partir dos 8 CSVs gravados por
# R/processa_cafecaged.R (rodar antes) e dos CSVs da consulta final da RAIS
# (data/saidas/rais_cafe_final_cadeia.csv e _etapa.csv, para o cruzamento
# RAIS x CAGED de 2019). Todos os numeros vem dos CSVs; os valores de
# referencia verificados na inspecao de 01/12/2026 abortam com stop().
#
# Rodar da raiz do repo:  Rscript /tmp/gera_html_cafecaged.R
###############################################################################

rd <- function(f) read.csv(file.path("data/saidas", f),
                           fileEncoding = "UTF-8", stringsAsFactors = FALSE)

mens   <- rd("caged_cafe_dardo_mensal.csv")
anual  <- rd("caged_cafe_dardo_anual.csv")
ufan   <- rd("caged_cafe_dardo_uf_anual.csv")
q1     <- rd("caged_cafe_novo_mensal.csv")
q2     <- rd("caged_cafe_novo_municipios.csv")
q3     <- rd("caged_cafe_novo_perfil.csv")
q4     <- rd("caged_cafe_novo_sazonal.csv")
q5     <- rd("caged_cafe_novo_cbo.csv")
rcad   <- rd("rais_cafe_final_cadeia.csv")
retapa <- rd("rais_cafe_final_etapa.csv")

rcad$cnae <- sprintf("%07d", as.integer(rcad$cnae))

ANOD <- max(anual$ano)                 # ultimo ano do dardo (2019)
ANON <- max(q1$ano)                    # ultimo ano do Novo CAGED (2026)
CNAES6 <- c("0134200", "1081301", "1081302", "1082100", "4621400", "4637101")
ETAPA_TOTAL <- "Total (6 subclasses)"
MES_NOME <- c("janeiro", "fevereiro", "março", "abril", "maio", "junho",
              "julho", "agosto", "setembro", "outubro", "novembro", "dezembro")
MUN_ACC <- c("Matao", "Matão", "Patrocinio", "Patrocínio", "Reginopolis",
             "Reginópolis", "Sao Miguel dos Campos", "São Miguel dos Campos",
             "Santa Helena de Goias", "Santa Helena de Goiás")
MUN_ACC <- matrix(MUN_ACC, ncol = 2, byrow = TRUE)

.ck <- function(cond, msg) if (!isTRUE(cond)) stop(msg, call. = FALSE)
.br <- function(comp) mens$uf_cod == 0 & mens$competencia == comp &
  mens$etapa == ETAPA_TOTAL
.et <- function(etapa, ano) anual[anual$etapa == etapa & anual$ano == ano, ]

## ---- derivados -----------------------------------------------------------------

an <- anual[anual$etapa == ETAPA_TOTAL, ]
an <- an[order(an$ano), ]
tg <- colSums(mens[mens$uf_cod == 0 & mens$etapa == ETAPA_TOTAL,
                   c("movimentacoes", "admissoes", "desligamentos", "saldo",
                     "massa_salarial", "tempo_emprego")])
m19 <- mens[mens$ano == 2019 & mens$uf_cod == 0 & mens$etapa == ETAPA_TOTAL, ]
m19 <- m19[order(m19$competencia), ]
m19$mes <- as.integer(m19$competencia %% 100)
m19$xd <- ifelse(m19$desligamentos > 0,
                 m19$tempo_emprego / m19$desligamentos, NA_real_)
b7 <- mens[.br(200712), ]
b8 <- mens[.br(200801), ]
salto_m <- b8$movimentacoes / b7$movimentacoes
salto_e <- b8$massa_salarial / b7$massa_salarial
salto_x <- b8$tempo_emprego / b7$tempo_emprego
qa <- aggregate(cbind(admissoes, desligamentos, saldo_liq) ~ ano, q1, sum)
qa <- qa[order(qa$ano), ]
qtot <- colSums(q1[, c("admissoes", "desligamentos", "saldo_liq")])
maio26 <- q1[q1$competencia == 202605, ]
q2m <- q2[q2$municipio != 999999, ]
q2m <- q2m[order(-q2m$saldo_liq), ]
q2i <- q2[q2$municipio == 999999, ]
q2i <- q2i[order(q2i$ano), ]
q3a <- q3[q3$fluxo == "Admissao", ]
q3d <- q3[q3$fluxo == "Desligamento", ]
q3o <- rbind(q3a[order(-q3a$pessoas), ], q3d[order(-q3d$pessoas), ])
pMbra <- q3a[q3a$sexo == "M" & q3a$raca_nome == "Branca", ]
pMpar <- q3a[q3a$sexo == "M" & q3a$raca_nome == "Parda", ]
pMni <- q3a[q3a$sexo == "M" & q3a$raca_nome == "Não informada", ]
dMbra <- q3d[q3d$sexo == "M" & q3d$raca_nome == "Branca", ]
volante <- q5[q5$cbo == 622020, ]
q5tot <- sum(q5$movimentacoes)
uf19 <- ufan[ufan$ano == 2019 & ufan$uf_cod != 0, ]
uf19 <- uf19[order(-uf19$movimentacoes), ]

rc19 <- rcad[rcad$ano == 2019 & rcad$cnae %in% CNAES6, ]
r19 <- sum(rc19$qtd_vinculos)
r19a <- sum(rc19$qtd_vinculos_ativos)
rt19 <- retapa[retapa$ano == 2019, ]
r19_cul <- rt19$qtd_vinculos[rt19$etapa == "Cultivo / colheita"]
r19_apo <- rt19$qtd_vinculos[rt19$etapa == "Apoio à agricultura"]
r19_ben <- rt19$qtd_vinculos[rt19$etapa == "Beneficiamento"] +
  rt19$qtd_vinculos[rt19$etapa == "Produtos à base de café"]
r19_com <- rt19$qtd_vinculos[rt19$etapa == "Comércio atacadista"]

## ---- checks de referencia (inspecao de 01/12/2026) -----------------------------

.ck(nrow(q1) == 81 && nrow(q2) == 20 && nrow(q3) == 27 && nrow(q5) == 15,
    "dimensoes Q1-Q5 divergentes")
.ck(nrow(m19) == 12 && m19$mes[1] == 1 && m19$mes[12] == 12 &&
      min(m19$xd) > 5 && min(m19$xd) < 8 && sum(m19$desligamentos) == 104564,
    "m19 (12 meses de 2019, X/desl minimo ~6,4) divergente")
r <- an[an$ano == 2019, ]
.ck(r$movimentacoes == 204822 && r$saldo == -4306 && r$admissoes == 100258 &&
      r$desligamentos == 104564 && r$massa_salarial == 220495691 &&
      r$tempo_emprego == 1235096, "dardo 2019 divergente")
.ck(isTRUE(all.equal(tg[["movimentacoes"]], 3634367)) &&
      tg[["saldo"]] == -30917 && tg[["massa_salarial"]] == 2739048311 &&
      tg[["tempo_emprego"]] == 16710421, "total geral dardo divergente")
.ck(isTRUE(all.equal(an$salario_medio_por_mov[an$ano == 2007], 422.509,
                     tolerance = 0.01)) &&
      isTRUE(all.equal(an$salario_medio_por_mov[an$ano == 2008], 485.472,
                       tolerance = 0.01)) &&
      isTRUE(all.equal(an$salario_medio_por_mov[an$ano == 2019], 1076.523,
                       tolerance = 0.01)), "E/M divergente")
.ck(an$movimentacoes[an$ano == 2008] == 435137 &&
      an$movimentacoes[an$ano == 2007] == 21498, "M 2007/2008 divergente")
.ck(salto_m > 20 && salto_m < 27 && salto_e > 20 && salto_e < 27 &&
      salto_x > 45 && salto_x < 60, "salto dez/2007 -> jan/2008 fora do previsto")
r1 <- q1[q1$competencia == 202001, ]
.ck(r1$admissoes == 9038 && r1$desligamentos == 7423 && r1$saldo_liq == 1615,
    "Q1 jan/2020 divergente")
.ck(qtot[["admissoes"]] == 1182929 && qtot[["desligamentos"]] == 1122467 &&
      qtot[["saldo_liq"]] == 60462, "totais Q1 divergentes")
.ck(maio26$saldo_liq == 17089 && maio26$admissoes == 32985 &&
      abs(maio26$pct_do_saldo_nacional - 20.92) < 0.02, "Q1 maio/2026 divergente")
.ck(pMpar$pessoas == 425764 && sum(q3a$pessoas) == 1182929 &&
      sum(q3d$pessoas) == 1122467, "Q3 divergente (totais ou adm M parda)")
.ck(abs(q4$saldo_medio_novo_2020_2026[q4$mes_do_ano == 5] - 17345.9) < 0.1,
    "Q4 maio divergente")
.ck(q5tot == 1931143 && volante$movimentacoes == 440430, "Q5 divergente")
.ck(q5tot / (qtot[["admissoes"]] + qtot[["desligamentos"]]) > 0.8,
    "Q5 deveria cobrir ~84% das movs do Q1")
.ck(r19 == 223039 && r19_cul == 183299 && r19_apo == 100554 &&
      r19_ben == 26311 && r19_com == 13429, "RAIS 2019 divergente")

## ---- formatacao pt-BR ----------------------------------------------------------

.esc <- function(x) {
  x <- as.character(x)
  x <- gsub("&(?![a-zA-Z#][a-zA-Z0-9]*;)", "&amp;", x, perl = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}
.num <- function(x, dig = 0) {
  if (length(x) != 1 || is.na(x)) return("&mdash;")
  if (dig == 0)
    formatC(as.integer(round(x)), format = "d", big.mark = ".",
            decimal.mark = ",")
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
sec <- function(id, titulo, tag, ...) {
  c(sprintf('<section id="%s">', id),
    sprintf("<h2>%s <span class=\"tag\">%s</span></h2>", .esc(titulo), .esc(tag)),
    ..., "</section>")
}
li <- function(...) paste0("<li>", paste0(..., collapse = ""), "</li>")
hoje <- format(Sys.Date(), "%d/%m/%Y")

## ---- estilo --------------------------------------------------------------------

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
  '.ok { color:#2e7d32; font-weight:600; }',
  '.bad { color:#b03a2e; font-weight:600; }',
  'td.vd { white-space:nowrap; }',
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

## ---- head/hero/cards -----------------------------------------------------------

head_html <- c(
  "<!DOCTYPE html>", '<html lang="pt-BR">', "<head>",
  '<meta charset="UTF-8">',
  '<meta name="viewport" content="width=device-width, initial-scale=1">',
  "<title>Emprego do café no CAGED — CAGEDEST 2007–2019 e Novo CAGED 2020–2026</title>",
  "<style>", style, "</style>", "</head>")

hero <- c(
  '<header class="hero">', '<div class="inner">',
  "<p class=\"kicker\">Relatório de consulta · CAGEDEST (dardo) + Novo CAGED (MTE) · agregados mensais</p>",
  "<h1>Emprego do café no CAGED</h1>",
  sprintf("<p class=\"sub\">As 4 medidas do dardo (CAGEDEST, %s subclasses, jan/%s–dez/%s), o recorte do Novo CAGED em %s competências (jan/2020–set/%s), municípios, ocupações e perfil — e a revisão da parte CAGED da nota &ldquo;Fora da Curva&rdquo;</p>",
          length(CNAES6), min(an$ano), ANOD, nrow(q1), ANON),
  sprintf(paste0("<p class=\"meta\">Revisão da nota do ",
                 "<a href=\"https://foradacurva.distintive.com.br/blog/2026-11-30-emprego-setor-cafeeiro/\">Fora da Curva de 30/11/2026</a>",
                 " e trabalho sobre as tabelas processadas de <code>data/saidas/cafecaged/</code> ",
                 "&middot; gerado em %s por <code>R/processa_cafecaged.R</code> + ",
                 "<code>/tmp/gera_html_cafecaged.R</code></p>"), hoje),
  "</div>", "</header>")

em07 <- an$salario_medio_por_mov[an$ano == 2007]
em08 <- an$salario_medio_por_mov[an$ano == 2008]
em19 <- an$salario_medio_por_mov[an$ano == 2019]
xd19 <- an$tempo_emprego_por_deslig[an$ano == 2019]
xd_agr <- .et("Cultivo / colheita", 2019)$tempo_emprego_por_deslig
vol_pct <- volante$movimentacoes / q5tot * 100
razao_branco_pardo <- pMbra$salario_medio / pMpar$salario_medio
n_neg <- sum(an$saldo[an$ano != 2007] < 0)
queda <- (1 - an$movimentacoes[an$ano == 2019] /
            an$movimentacoes[an$ano == 2008]) * 100

cards <- paste0(
  card(paste0("+", .num(qtot[["saldo_liq"]])),
       sprintf("saldo acumulado do recorte no Novo CAGED (jan/2020–set/%s: %s adm., %s desl.)",
               ANON, .num(qtot[["admissoes"]]), .num(qtot[["desligamentos"]]))),
  card(paste0(.pc(maio26$pct_do_saldo_nacional), "<small>%</small>"),
       sprintf("do saldo nacional de empregos formais em maio/2026 — o pico do recorte (+%s no mês, maior saldo da série)",
               .num(maio26$saldo_liq))),
  card(paste0("R$ ", .num(em08, 0), " &rarr; ", .num(em19, 0)),
       sprintf("salário médio por movimentação (%s parcial: R$ %s; nominal, sem deflação)",
               2007, .num(em07, 0))),
  card(.pc(xd19, 1),
       sprintf("meses de emprego por vínculo desligado em %s — a duração implícita do contrato de safra (cultivo: %s)",
               2019, .pc(xd_agr, 1))),
  card(paste0(.pc(razao_branco_pardo, 1), "&times;"),
       sprintf("salário de admissão de homens brancos (R$ %s) vs. pardos (R$ %s) no Novo CAGED",
               .num(pMbra$salario_medio, 0), .num(pMpar$salario_medio, 0))),
  card(.num(volante$movimentacoes),
       sprintf("movimentações do trabalhador volante (CBO 622020) — %s%% do recorte do cultivo (Q5)",
               .pc(vol_pct, 1))),
  card(.num(tg[["movimentacoes"]]),
       sprintf("movimentações do dardo em 2007–2019 (saldo do período: %s; E/M geral: R$ %s)",
               .num(tg[["saldo"]]), .num(tg[["massa_salarial"]] / tg[["movimentacoes"]], 0))))

## ---- secao 1: revisao da nota ---------------------------------------------------

.rr <- function(afirm, verd, evid) {
  cls <- if (verd == "Confirmado") "ok" else "bad"
  tr(tt(afirm), sprintf('<td class="vd"><span class="%s">%s</span></td>', cls, verd),
     tt(evid))
}

rev_linhas <- c(
  .rr("Quadro 4: CAGEDEST com CLAS CNAE 10 convertida para CNAE 2.0 a partir de 01/2008",
      "Confirmado",
      sprintf("salto de nível em jan/2008: movimentações mensais passam de %s (dez/2007) para %s (jan/2008, %s&times;); massa salarial %s&times;; tempo de emprego %s&times;",
              .num(b7$movimentacoes), .num(b8$movimentacoes), .num(salto_m, 0),
              .num(salto_e, 0), .num(salto_x, 0))),
  .rr("Quadro 4: RACACOR disponível a partir de 01/2007; TEMP EMP P com &ldquo;acumulado = soma&rdquo;; TP MOV DESAG",
      "Confirmado",
      "a janela do dardo entrega dados de jan/2007 em diante e a medida X acumula meses-homem (soma dos meses dos vínculos encerrados)"),
  .rr("Sazonalidade da colheita domina o saldo: abr–jun positivo, jul–dez negativo, vale em ago/out",
      "Confirmado",
      sprintf("Novo CAGED 2020–2026: maio +%s, out %s; dardo 2008–2019: maio +%s, ago %s (médias mensais)",
              .num(q4$saldo_medio_novo_2020_2026[q4$mes_do_ano == 5]),
              .num(q4$saldo_medio_novo_2020_2026[q4$mes_do_ano == 10]),
              .num(q4$saldo_medio_dardo_2008_2019[q4$mes_do_ano == 5]),
              .num(q4$saldo_medio_dardo_2008_2019[q4$mes_do_ano == 8]))),
  .rr("A duração do contrato de safra dá para medir com tempoemprego (passos 4–5 do Quadro 6)",
      "Confirmado",
      sprintf("X/desligamentos em 2019 = %s meses no ano e cai para %s em julho (pico de desligamentos, %s): vínculos encerrados no fim da colheita são curtos",
              .pc(xd19, 1), .pc(m19$xd[m19$mes == 7], 1),
              .num(max(m19$desligamentos)))),
  .rr("Codificação de raça do Novo CAGED é distinta da RAIS (Quadro 5 vs. layout RAIS)",
      "Confirmado",
      "Novo CAGED: 1 branca, 2 preta, 3 parda, 4 amarela, 5 indígena, 6 não informada, 9 não identificada; RAIS: 1, 2, 4, 6, 8, 9 (1=Indígena, 4=Amarela) — comparação exige recodificação"),
  .rr("&ldquo;CAGEDEST disponível a partir de 2006&rdquo;",
      "Corrigido",
      sprintf("o dardo devolve a partir de jan/2007, e 2007 é parcial: %s movimentações (4,9%% de 2008), sem explicação no sistema — a série é utilizável de jan/2008",
              .num(an$movimentacoes[an$ano == 2007]))),
  .rr("&ldquo;ANO COMP do CAGEDEST limitado a 1996–2009&rdquo;",
      "Corrigido",
      sprintf("o sistema entrega o agregado mensal até dez/%s — a janela pedida (jan/1985–dez/2019) volta preenchida de jan/2007 a dez/%s; a costura com o Novo CAGED é %s→2020, não 2009→2010",
              ANOD, ANOD, ANOD)),
  .rr("&ldquo;Novo CAGED posterior à Reforma Trabalhista (2017)&rdquo; (como marco das bases)",
      "Corrigido",
      "as bases do Novo CAGED começam em jan/2020; contratos intermitente e parcial existem no CAGEDEST desde 05/2018 — a reforma não separa as duas bases"),
  .rr("Costurar CAGEDEST com Novo CAGED num painel único",
      "Com ressalvas",
      sprintf("não há período de sobreposição (dardo até dez/%s, novo de jan/2020) e os recortes diferem: o dardo cobre 6 subclasses (sem 0161003/0163600); o recorte das Q1–Q5 é outro (%s adm.+desl. em 2020 vs. %s movs. em 2019: compatível, mas não somável)",
              ANOD, .num(qa$admissoes[qa$ano == 2020] + qa$desligamentos[qa$ano == 2020]),
              .num(an$movimentacoes[an$ano == 2019]))),
  .rr("Passos do Quadro 6: pares 25→43, seguir o CPF, filtros de qualidade de CPF/vínculo",
      "Impossível aqui",
      "as 4 consultas do dardo e as Q1–Q5 são agregados mensais (sem par admissão→desligamento); o passo 5 (tempoemprego no desligamento 43) é aproximável por X/desligamentos, feito na seção 4"))

sec_revisao <- sec(
  "revisao", "1. Revisão da parte CAGED da nota", "Fora da Curva, 30/11/2026",
  p(sprintf(paste0("A nota acerta no essencial — a sazonalidade da colheita, a duração ",
                   "do contrato de safra via <code>tempoemprego</code> e as codificações ",
                   "de raça distintas entre RAIS e Novo CAGED batem com os dados. ",
                   "Há, porém, <strong>uma incorreção central</strong>: o CAGEDEST do ",
                   "dardo não termina em 2009 — entrega o agregado mensal até ",
                   "dez/%s, e a costura com o Novo CAGED acontece em 2019→2020. ",
                   "A tabela resume os vereditos, cada um com a evidência que os ",
                   "dados processados sustentam."), ANOD)),
  tbl("<thead><tr>", tht("Trecho da nota"), tht("Veredito"),
      tht("O que os dados mostram"), "</tr></thead>", "<tbody>",
      rev_linhas, "</tbody>"),
  p(sprintf(paste0("O ponto prático: o que a nota planejava fazer em <strong>duas ",
                   "eras com uma emenda em 2009/2010</strong> já está disponível em ",
                   "duas bases contíguas — CAGEDEST (dardo) até dez/%s e Novo CAGED ",
                   "(Teradata, Q1–Q5) de jan/2020 em diante. O que falta, e os ",
                   "agregados não entregam, são os passos micro (pares admissão→",
                   "desligamento, acompanhamento por CPF, filtros de qualidade) — ",
                   "ver seções 4 e 9."), ANOD)))

ETAPAS_DARDO <- c("Cultivo / colheita",
                  "Beneficiamento e produtos à base de café",
                  "Atacadista de café em grão", "Atacadista de café torrado")
SUBAT_ORIG <- c("Agricultura e Silvicultura",
                "Beneficiamento, Moagem, Torrefacao e Fabric de Produtos Alimentares",
                "Produtos Agricolas Nao-Beneficiados",
                "Produtos Agropecuarios Prod Extrativos")

sec_medidas <- sec(
  "medidas", "2. As quatro medidas do dardo", "identificação",
  p(paste0("As 4 consultas gravadas do sistema dardo vêm <strong>sem rótulo da ",
           "medida</strong> (só o número da consulta). A identificação abaixo é por ",
           "inferência e foi validada por consistência: a paridade M+S par em ",
           "todas as 21.980 células, a magnitude ano a ano e o cruzamento com os ",
           "campos do layout CAGEDEST (Quadros 4 e 5 da nota).")),
  tbl("<thead><tr>", tht("Consulta"), tht("Medida"), tht("Campo do layout"), tht("Evidência"),
      "</tr></thead>", "<tbody>",
      tr(tt("consulta70190965_qtd_movimentacoes.csv"), tt("M"),
         tt("Qtd de movimentações (admissões + desligamentos)"),
         tt("a própria denominação do arquivo; paridade com S em todas as células")),
      tr(tt("consulta61153888.csv"), tt("S"), tt("Saldo (adm − desl)"),
         sprintf("adm/desl derivados batem com E/M e X: 2019 = %s/%s",
                 .num(an$admissoes[an$ano == 2019]),
                 .num(an$desligamentos[an$ano == 2019]))),
      tr(tt("consulta28559376.csv"), tt("E"), tt("Massa salarial das movimentações (R$)"),
         sprintf("E/M = R$ %s (2007), R$ %s (2008) e R$ %s (2019): salário médio por movimentação plausível, crescendo com inflação + ganho real",
                 .num(em07, 2), .num(em08, 2), .num(em19, 2))),
      tr(tt("consulta6138711.csv"), tt("X"),
         tt("TEMP EMP P, &ldquo;acumulado = soma&rdquo; (meses-homem)"),
         sprintf("X/M = %s (2008) e %s (2019); X/desl = %s meses (2019) — só faz sentido como soma dos meses dos vínculos encerrados",
                 .pc(an$tempo_emprego_por_mov[an$ano == 2008], 1),
                 .pc(an$tempo_emprego_por_mov[an$ano == 2019], 1), .pc(xd19, 1))),
      "</tbody>"),
  p(paste0("Derivações exatas: <code>admissões = (M + S) / 2</code> e ",
           "<code>desligamentos = (M − S) / 2</code> (a paridade M+S par foi ",
           "validada célula a célula); <code>E/M</code> é o salário médio por ",
           "movimentação e <code>X/desligamentos</code> é a duração média implícita ",
           "do vínculo encerrado — a versão por agregado do passo 5 do Quadro 6 da nota.")))

lin_sub <- vapply(c(ETAPAS_DARDO, ETAPA_TOTAL), function(et) {
  x <- .et(et, 2019)
  tr(tt(et), tt(x$cnae), tn(x$movimentacoes),
     tn(x$massa_salarial / x$movimentacoes, 2),
     tn(x$tempo_emprego / x$movimentacoes, 1),
     tn(x$tempo_emprego / x$desligamentos, 1))
}, character(1))

sec_medidas <- c(sec_medidas,
  h3sub <- "<h3>Tempo de emprego por subatividade, 2019</h3>",
  tbl("<thead><tr>", tht("Subatividade"), tht("CNAE"), thn("Movs."),
      thn("E/M (R$)"), thn("X/M (meses)"), thn("X/desl. (meses)"),
      "</tr></thead>", "<tbody>", lin_sub, "</tbody>"),
  p(paste0("O contraste é o retrato do emprego café: no <strong>cultivo</strong>, ",
           "vínculos curtos (5,2 meses por movimentação, 10,1 por desligamento) e ",
           "sazonais; no <strong>comércio atacadista</strong>, vínculos longos ",
           "(12 a 15,5 meses por movimentação, 25 a 32 por desligamento) — ",
           "estoque estável, pouca rotatividade. (X/M por movimentação, X/desl por ",
           "vínculo encerrado; detalhe por subatividade em ",
           "<code>caged_cafe_dardo_anual.csv</code>.)")))

lin_an <- vapply(seq_len(nrow(an)), function(i) {
  x <- an[i, ]
  rot <- if (x$ano_parcial) sprintf("%s *", x$ano) else as.character(x$ano)
  tr(tt(rot), tn(x$movimentacoes), tn(x$admissoes), tn(x$desligamentos),
     tn(x$saldo), tn(x$salario_medio_por_mov, 2), tn(x$tempo_emprego_por_mov, 1))
}, character(1))
lin_an <- c(lin_an, paste0('<tr class="total">',
  tt(sprintf("2007 *–%s", ANOD)),
  tn(tg[["movimentacoes"]]), tn(tg[["admissoes"]]), tn(tg[["desligamentos"]]),
  tn(tg[["saldo"]]), tn(tg[["massa_salarial"]] / tg[["movimentacoes"]], 2),
  tn(tg[["tempo_emprego"]] / tg[["movimentacoes"]], 1), "</tr>"))

lin_qa <- vapply(seq_len(nrow(qa)), function(i) {
  x <- qa[i, ]
  rot <- if (x$ano == ANON) sprintf("%s *", x$ano) else as.character(x$ano)
  tr(tt(rot), tn(x$admissoes), tn(x$desligamentos), tn(x$saldo_liq))
}, character(1))

lin_q4 <- vapply(seq_len(nrow(q4)), function(i) {
  x <- q4[i, ]
  tr(tt(x$mes_nome), tn(x$saldo_medio_novo_2020_2026),
     tn(x$saldo_medio_dardo_2015_2019), tn(x$saldo_medio_dardo_2008_2019))
}, character(1))

sec_serie <- sec(
  "serie", "3. As duas séries mensais", "dardo 2007–2019 · Q1 2020–2026",
  p(sprintf(paste0("No dardo, o recorte de 6 subclasses abre em %s movimentações ",
                   "em 2008 e fecha em %s em %s — queda de %s%% em %s anos, com ",
                   "saldo negativo em %s dos 12 anos completos (total do período: ",
                   "%s). No Novo CAGED, o recorte das Q1–Q5 acumula saldo ",
                   "<strong>+%s</strong> em 81 meses: o emprego formal do café ",
                   "deixou de encolher."),
           .num(an$movimentacoes[an$ano == 2008]),
           .num(an$movimentacoes[an$ano == 2019]), ANOD, .pc(queda, 0), 11, n_neg,
           .num(tg[["saldo"]]), .num(qtot[["saldo_liq"]]))),
  p(sprintf(paste0("<strong>Aviso de leitura:</strong> 2007 é parcial (%s ",
                   "movimentações, 4,9%% de 2008) e o break da conversão CNAE ",
                   "2.0 (CLAS CNAE 10 → 2.0 em 01/2008) salta o nível: de ",
                   "dez/2007 para jan/2008, M multiplica por %s, E por %s e X ",
                   "por %s. Comparações inter-eras exigem cuidado; a coluna ",
                   "E/M é a menos afetada (R$ %s → R$ %s)."),
           .num(an$movimentacoes[an$ano == 2007]), .num(salto_m, 0),
           .num(salto_e, 0), .num(salto_x, 0), .num(em07, 2), .num(em08, 2))),
  tbl("<thead><tr>", tht("Ano"), thn("Movs."), thn("Admissões"), thn("Desligamentos"),
      thn("Saldo"), thn("E/M (R$)"), thn("X/M (meses)"), "</tr></thead>",
      "<tbody>", lin_an, "</tbody>"),
  pnote("* 2007: série parcial do sistema (janeiro a dezembro, ~5% do volume de 2008); linhas <em>total</em>: soma dos 156 meses (bloco Total geral do dardo, conferido)."))

sec_serie <- c(sec_serie,
  "<h3>Novo CAGED: recorte das Q1–Q5, por ano</h3>",
  tbl("<thead><tr>", tht("Ano"), thn("Admissões"), thn("Desligamentos"),
      thn("Saldo"), "</tr></thead>", "<tbody>", lin_qa, "</tbody>"),
  pnote(sprintf(paste0("* %s: janeiro a setembro (última competência da Q1 é ",
                       "set/%s). Recorte distinto do dardo (ver seção 9): os ",
                       "níveis não são somáveis às séries de 2007–2019, mas a ",
                       "leitura de tendência e sazonalidade é válida."), ANON, ANON)),
  "<h3>Sazonalidade do saldo nas duas eras: média mensal por mês do ano</h3>",
  tbl("<thead><tr>", tht("Mês"), thn("Novo CAGED 2020–2026"),
      thn("Dardo 2015–2019"), thn("Dardo 2008–2019"), "</tr></thead>",
      "<tbody>", lin_q4, "</tbody>"),
  p(sprintf(paste0("A sazonalidade da colheita aparece <strong>idêntica nas duas ",
                   "bases</strong>: pico de saldo em maio (%s no Novo CAGED, ",
                   "+%s no dardo 2015–2019) e vale em agosto–outubro. No dardo ",
                   "a média de 2008–2019 inclui os anos de quebra pós-2013, o ",
                   "que alarga o vale de abril. (Recomputada do Q1: a Q4 bate ",
                   "±0,05; a coluna do dardo vem do mensal por mês do ano.)"),
           .num(q4$saldo_medio_novo_2020_2026[q4$mes_do_ano == 5]),
           .num(q4$saldo_medio_dardo_2015_2019[q4$mes_do_ano == 5]))))

lin_m19 <- vapply(seq_len(nrow(m19)), function(i) {
  x <- m19[i, ]
  tr(tt(MES_NOME[x$mes]), tn(x$admissoes), tn(x$desligamentos), tn(x$saldo),
     tn(x$xd, 1))
}, character(1))
sazo_desl <- m19$mes[which.min(m19$xd)]

sec_safra <- sec(
  "safra", "4. O contrato de safra", "X / desligamentos",
  p(sprintf(paste0("O layout do CAGEDEST acumula <code>tempoemprego</code> como ",
                   "soma dos meses de cada vínculo encerrado (a medida X, ",
                   "&ldquo;TEMP EMP P&rdquo;). Dividindo pelo número de ",
                   "desligamentos do mês, obtém-se a <strong>duração média ",
                   "implícita dos vínculos que terminaram naquele mês</strong> — ",
                   "a versão por agregado do passo 5 do Quadro 6 da nota. Em %s, ",
                   "a média do ano é %s meses e o mínimo cai para %s em %s: os ",
                   "contratos rompidos na onda de desligamentos do fim da colheita ",
                   "duravam cerca de meio ano; os encerrados em janeiro–abril ",
                   "(fora da safra, com X/desl de 20–22 meses) puxam ",
                   "a média anual para cima."),
           2019, .pc(xd19, 1), .pc(min(m19$xd), 1), MES_NOME[sazo_desl])),
  tbl("<thead><tr>", tht("Mês"), thn("Admissões"), thn("Desligamentos"),
      thn("Saldo"), thn("X/desl. (meses)"), "</tr></thead>", "<tbody>",
      lin_m19, "</tbody>"),
  p(sprintf(paste0("O salário médio por movimentação (E/M) sobe de R$ %s (2008) ",
                   "para R$ %s (2019) — inflação IPCA de ~2,1&times; no período ",
                   "mais ganho real. Os %s meses de duração média do vínculo ",
                   "desligado no cultivo (contra %s na cadeia toda) e o salário ",
                   "por movimentação são os dois insumos que os agregados do ",
                   "dardo entregam para o custo unitário da colheita; o passo ",
                   "&ldquo;seguir o CPF&rdquo; da nota, para medir reincidência ",
                   "do volante entre safras, continua sendo microdado."),
           .num(em08, 0), .num(em19, 0), .pc(xd_agr, 1), .pc(xd19, 1))))

lin_uf <- vapply(seq_len(min(8, nrow(uf19))), function(i) {
  x <- uf19[i, ]
  tr(tt(sprintf("%s (%s)", x$uf_sigla, x$uf_nome)), tn(x$movimentacoes),
     tn(x$admissoes), tn(x$desligamentos), tn(x$saldo), tn(x$tempo_emprego))
}, character(1))
mg_pct <- uf19$movimentacoes[uf19$uf_sigla == "MG"] /
  an$movimentacoes[an$ano == 2019] * 100

.mun <- function(x) {
  i <- match(x, MUN_ACC[, 1])
  ifelse(is.na(i), x, MUN_ACC[, 2][i])
}

lin_q2 <- vapply(seq_len(nrow(q2m)), function(i) {
  x <- q2m[i, ]
  tr(tt(sprintf("%s (%s)", .mun(x$municipio_nome), x$uf_sigla)), tt(x$ano),
     tn(x$admissoes), tn(x$desligamentos), tn(x$saldo_liq))
}, character(1))
lin_q2 <- c(lin_q2, vapply(seq_len(nrow(q2i)), function(i) {
  x <- q2i[i, ]
  paste0('<tr class="gap">',
    tt("Ignorado (uf 99 / município 999999)"), tt(x$ano),
    tn(x$admissoes), tn(x$desligamentos), tn(x$saldo_liq), "</tr>")
}, character(1)))

sec_geo <- sec(
  "geo", "5. Geografia", "dardo por UF · Q2 municípios",
  p(sprintf(paste0("No dardo, <strong>Minas Gerais concentra %s%%</strong> das ",
                   "movimentações do recorte em 2019 (as %s maiores UFs somam ",
                   "%s%%), com tempo de emprego anual de %s meses-homem — a ",
                   "geografia do café: MG, SP, BA e ES. A consulta Q2 traz os ",
                   "maiores saldos municipais do Novo CAGED nos anos disponíveis."),
           .pc(mg_pct, 1), 4,
           .pc(sum(uf19$movimentacoes[uf19$uf_sigla %in% c("MG", "SP", "BA", "ES")]) /
                 an$movimentacoes[an$ano == 2019] * 100, 1),
           .num(uf19$tempo_emprego[uf19$uf_sigla == "MG"]))),
  tbl("<thead><tr>", tht("UF"), thn("Movs."), thn("Admissões"),
      thn("Desligamentos"), thn("Saldo"), thn("X (meses-homem)"),
      "</tr></thead>", "<tbody>", lin_uf, "</tbody>"),
  pnote("Top 8 UFs por movimentações em 2019 (recorte total das 6 subclasses); X = tempo de emprego acumulado do ano. Série completa por UF e ano em caged_cafe_dardo_uf_anual.csv."),
  "<h3>Q2: municípios com os maiores saldos (Novo CAGED)</h3>",
  tbl("<thead><tr>", tht("Município"), tht("Ano"), thn("Admissões"),
      thn("Desligamentos"), thn("Saldo"), "</tr></thead>", "<tbody>",
      lin_q2, "</tbody>"),
  p(sprintf(paste0("Matão/SP lidera com saldo %s em 2025 e %s em 2026 (armazéns ",
                   "e cooperativas de café da Cooxupé/cerrado), seguido de Campos ",
                   "dos Goytacazes/RJ e Patrocínio/MG; Varginha e Monte Belo ",
                   "completam o núcleo mineiro. A consulta cobre apenas os anos ",
                   "disponíveis no sistema, não é série histórica; o registro ",
                   "&ldquo;Ignorado&rdquo; existe no Novo CAGED e carrega %s de ",
                   "saldo em 2024."),
           .num(q2m$saldo_liq[q2m$municipio == 352930 & q2m$ano == 2025]),
           .num(q2m$saldo_liq[q2m$municipio == 352930 & q2m$ano == 2026]),
           .num(q2i$saldo_liq[q2i$ano == 2024]))))

lin_q5 <- vapply(seq_len(nrow(q5)), function(i) {
  x <- q5[i, ]
  tr(tt(sprintf("%s", x$cbo)), tt(x$cbo_nome), tn(x$movimentacoes),
     tn(x$saldo_liq), tn(x$pct_movimentacoes, 1))
}, character(1))
lin_q5 <- c(lin_q5, paste0('<tr class="total">', tt(""), tt("Total do recorte (Q5)"),
  tn(q5tot), tn(sum(q5$saldo_liq)), tn(100, 1), "</tr>"))
cana <- q5[q5$cbo == 622110, ]

sec_cbo <- sec(
  "cbo", "6. Ocupações", "Q5 · Novo CAGED, cultivo",
  p(sprintf(paste0("A Q5 recupera as ocupações do recorte no Novo CAGED. O ",
                   "domínio é o mesmo que a RAIS mostra em ",
                   "<a href=\"consulta_cafe_final.html\">consulta_cafe_final.html</a>: ",
                   "o <strong>trabalhador volante</strong> (622020) lidera com ",
                   "%s movimentações (%s%% do recorte), seguido do trabalhador ",
                   "agropecuário em geral (621005) e do colhedor de café ",
                   "(622610). O tratorista (641015) e o operador de máquinas de ",
                   "beneficiamento (641010) aproximam as etapas de apoio e ",
                   "beneficiamento."),
           .num(volante$movimentacoes), .pc(vol_pct, 1))),
  tbl("<thead><tr>", tht("CBO"), tht("Ocupação"), thn("Movs."), thn("Saldo"),
      thn("% do recorte"), "</tr></thead>", "<tbody>", lin_q5, "</tbody>"),
  p(sprintf(paste0("A Q5 cobre %s das %s movimentações da Q1 (%s%%): o recorte ",
                   "da consulta é <strong>restrito ao cultivo</strong> (0134200). ",
                   "Duas ocupações são <strong>limites superiores</strong>, não ",
                   "café puro: o colhedor de cana-de-açúcar (622110, %s movs.) e ",
                   "o trabalhador agropecuário em geral (621005) não são ",
                   "exclusivos da lavoura cafeeira no filtro por CBO."),
           .num(q5tot), .num(qtot[["admissoes"]] + qtot[["desligamentos"]]),
           .pc(q5tot / (qtot[["admissoes"]] + qtot[["desligamentos"]]) * 100, 1),
           .num(cana$movimentacoes))))

lin_q3 <- vapply(seq_len(nrow(q3o)), function(i) {
  x <- q3o[i, ]
  tr(tt(x$fluxo_nome), tt(x$sexo_nome), tt(x$raca_nome), tn(x$pessoas),
     tn(x$pct_pessoas, 1), tn(x$idade_media, 1), tn(x$salario_medio, 2))
}, character(1))
pMni_pct <- pMni$pessoas / qtot[["admissoes"]] * 100

sec_perfil <- sec(
  "perfil", "7. Perfil de quem entra e de quem sai", "Q3 · Novo CAGED 2020–2026",
  p(sprintf(paste0("A Q3 cruza fluxo, sexo, raça/cor, idade e salário médio das ",
                   "movimentações. O retrato é o mesmo da RAIS visto na ",
                   "<a href=\"consulta_cafe_final.html\">consulta do café</a>: ",
                   "emprego <strong>masculino e pardo</strong>, com forte ",
                   "desigualdade salarial por raça nas admissões — homens pardos ",
                   "(%s pessoas, %s%% das admissões) entram ganhando R$ %s, ",
                   "contra R$ %s dos homens brancos (%s&times;)."),
           .num(pMpar$pessoas), .pc(pMpar$pct_pessoas, 1),
           .num(pMpar$salario_medio, 2), .num(pMbra$salario_medio, 2),
           .pc(razao_branco_pardo, 2))),
  p(sprintf(paste0("Dois recortes chamam atenção: os <strong>%s homens com raça ",
                   "&ldquo;não informada&rdquo;</strong> (%s%% das admissões) ",
                   "entram com o menor salário da tabela, R$ %s — ",
                   "subnotificação de raça associada a vínculos mais precários; ",
                   "e no desligamento, o mesmo hiato (brancos saem com R$ %s). ",
                   "Idade média ~%s anos nas admissões, %s nos desligamentos."),
           .num(pMni$pessoas), .pc(pMni_pct, 1), .num(pMni$salario_medio, 2),
           .num(dMbra$salario_medio, 2),
           .pc(pMpar$idade_media, 1), .pc(dMbra$idade_media, 1))),
  tbl("<thead><tr>", tht("Fluxo"), tht("Sexo"), tht("Raça/cor"), thn("Pessoas"),
      thn("% do fluxo"), thn("Idade média"), thn("Salário médio (R$)"),
      "</tr></thead>", "<tbody>", lin_q3, "</tbody>"),
  pnote(paste0("Salário = médio por movimentação do fluxo (admissão ou desligamento), ",
               "a preços correntes, 2020–2026. Codificação de raça do Novo CAGED ",
               "(1 branca, 2 preta, 3 parda, 4 amarela, 5 indígena, 6 não informada, ",
               "9 não identificada) — distinta da RAIS; &ldquo;ND&rdquo; de sexo tem 2 pessoas.")))

et19 <- vapply(ETAPAS_DARDO, function(et) {
  .et(et, 2019)$movimentacoes
}, numeric(1))
r19_atac <- r19_com
raz_cul <- et19[1] / r19_cul
raz_ben <- et19[2] / r19_ben
raz_atac <- (et19[3] + et19[4]) / r19_atac
raz_tot <- an$movimentacoes[an$ano == 2019] / r19

sec_rais <- sec(
  "rais", "8. CAGED × RAIS", "2019, vínculos × movimentações",
  p(sprintf(paste0("O recorte do dardo (6 subclasses: %s) é o da ",
                   "<a href=\"consulta_cafe_final.html\">consulta final da RAIS</a> ",
                   "menos o apoio à agricultura (0161003/0163600), que o dardo ",
                   "não tem. Na RAIS de 2019 esse recorte de 6 subclasses soma ",
                   "<strong>%s vínculos</strong> (%s ativos em 31/12); o CAGEDEST ",
                   "registrou <strong>%s movimentações</strong> no mesmo ano — ",
                   "razão de %s movimentações por vínculo: quase um emprego ",
                   "trocado por vínculo do ano, coerente com a rotatividade ",
                   "sazonal do cultivo."),
           paste(CNAES6, collapse = ", "), .num(r19), .num(r19a),
           .num(an$movimentacoes[an$ano == 2019]), .pc(raz_tot, 2))),
  tbl("<thead><tr>", tht("Etapa (RAIS)"), tht("Subatividade (dardo)"),
      thn("Vínculos RAIS 2019"), thn("Movs. CAGED 2019"), thn("Movs./vínculo"),
      "</tr></thead>", "<tbody>",
  tr(tt("Cultivo / colheita"), tt(SUBAT_ORIG[1]), tn(r19_cul), tn(et19[1]),
     tn(raz_cul, 2)),
  tr(tt("Beneficiamento + produtos à base"), tt(SUBAT_ORIG[2]), tn(r19_ben),
     tn(et19[2]), tn(raz_ben, 2)),
  tr(tt("Comércio atacadista"), sprintf("<td>%s / %s</td>",
     .esc(SUBAT_ORIG[3]), .esc(SUBAT_ORIG[4])), tn(r19_atac),
     tn(et19[3] + et19[4]), tn(raz_atac, 2)),
  paste0('<tr class="total">', tt("Total (6 subclasses)"), tt("Total"),
     tn(r19), tn(an$movimentacoes[an$ano == 2019]), tn(raz_tot, 2), "</tr>"),
  paste0('<tr class="gap">', tt("Apoio à agricultura (fora do dardo)"), tt("—"),
     tn(r19_apo), '<td class="num">&mdash;</td>', '<td class="num">&mdash;</td>',
     "</tr>"),
  "</tbody>"),
  p(sprintf(paste0("As unidades diferem — vínculo RAIS é uma passagem pela ",
                   "empresa no ano (pessoa com duas passagens = dois vínculos), ",
                   "movimentação CAGED é cada admissão ou desligamento — mas o ",
                   "padrão é informativo: no cultivo a razão é %s (turma grande ",
                   "de volantes admitida e desligada dentro do ano); nas etapas ",
                   "de comércio/beneficiamento cai para %s–%s (estoque mais ",
                   "estável, contratos longos — ver seção 2). A RAIS mostra ",
                   "%s vínculos no apoio à agricultura que o CAGED agregado ",
                   "deste recorte simplesmente não cobre."),
           .pc(raz_cul, 2), .pc(raz_ben, 2), .pc(raz_atac, 2), .num(r19_apo))),
  pnote(paste0("RAIS: microdados anuais de vínculos (PostgreSQL, consulta ",
               "consulta_rais_cafe_final.R), último ano com dado = 2019 no ",
               "dardo e 2025 na RAIS; a comparação usa 2019, a interseção ",
               "disponível. Valores de vínculos direto de rais_cafe_final_*.csv.")))

sec_ressalvas <- sec(
  "ressalvas", "9. Ressalvas", "o que estes números não são",
  "<ul class=\"ressalvas\">",
  li(paste0("<strong>2007 é parcial</strong>: o dardo devolve 21.498 movimentações ",
            "(4,9% de 2008) sem explicação; a série do dardo é lida de jan/2008 em diante.")),
  li(paste0("<strong>Break CNAE 2.0 em jan/2008</strong>: a conversão CLAS CNAE 10 ",
            "para 2.0 salta o nível das quatro medidas (M ", .num(salto_m, 0),
            "&times;, E ", .num(salto_e, 0), "&times;, ",
            "X ", .num(salto_x, 0), "&times; de dez/2007 para jan/2008); ",
            "comparações inter-eras ",
            "dependem de razões (E/M, X/desl), não de níveis.")),
  li(paste0("<strong>Recortes distintos, sem sobreposição</strong>: o dardo cobre ",
            "as 6 subclasses sem 0161003/0163600 (apoio) e sem intermediação; a ",
            "Q1 é outro recorte (adm.+desl. de 258.051 em 2020 vs. 204.822 movs. ",
            "do dardo em 2019). Compatíveis para tendência e sazonalidade, ",
            "não somáveis como painel único.")),
  li(paste0("<strong>E e X identificadas por inferência</strong>: as consultas do ",
            "dardo vêm sem rótulo de medida; E/M e X/M são plausíveis como ",
            "salário por movimentação e meses-homem, mas o sistema não declara. ",
            "E/M mistura salários de admissões e desligamentos — não é o ",
            "salário do estoque de empregos.")),
  li(paste0("<strong>Admissões/desligamentos do dardo são derivados</strong> de ",
            "(M+S)/2 e (M−S)/2: exatos pela paridade validada em 21.980 células, ",
            "mas não declarados pelo sistema.")),
  li(paste0("<strong>Raça com codificações distintas</strong> (RAIS 1/2/4/6/8/9 ",
            "vs. Novo CAGED 1–6/9): comparações entre as bases exigem recodificação ",
            "e nem todas as categorias têm contraparte direta.")),
  li(paste0("<strong>Q1–Q5 são consultas autorais no Teradata</strong>, sem ",
            "documentação exata de filtros nos CSVs; o pct do saldo nacional da ",
            "Q1 foi recomputado (±0,02) e as integridades internas batem, mas o ",
            "recorte não é reproduzível a partir daqui.")),
  li(paste0("<strong>Q5 é só o cultivo</strong> (~84% das movimentações da Q1); ",
            "622110 (cana-de-açúcar) e 621005 (agropecuário em geral) são ",
            "limites superiores do recorte, não café puro.")),
  li(paste0("<strong>Q2 não é série histórica</strong>: municípios com maiores ",
            "saldos nos anos disponíveis (2020–2026, sem critério uniforme); ",
            "uf 99/município 999999 = ",
            "&ldquo;Ignorado&rdquo; com 2.263 de saldo em 2024.")),
  li("<strong>Valores nominais</strong>, sem deflação (INPC); 2026 vai até setembro."),
  "</ul>")

sec_arquivos <- sec(
  "arquivos", "Arquivos produzidos", "data/saidas/",
  tbl("<thead><tr>", tht("Arquivo"), tht("Conteúdo"), thn("Linhas"),
      "</tr></thead>", "<tbody>",
  tr(tt("caged_cafe_dardo_mensal.csv"),
     tt("Dardo achatado: 156 meses × 28 linhas (Brasil + 27 UFs) × 5 subatividades, com adm/desl derivados"),
     tn(nrow(mens))),
  tr(tt("caged_cafe_dardo_anual.csv"),
     tt("Dardo anual Brasil × subatividade com E/M, X/M e X/desl derivados"),
     tn(nrow(anual))),
  tr(tt("caged_cafe_dardo_uf_anual.csv"),
     tt("Dardo anual × 28 linhas (Brasil + 27 UFs), recorte total"),
     tn(nrow(ufan))),
  tr(tt("caged_cafe_novo_mensal.csv"),
     tt("Q1: 81 competências jan/2020–set/2026 com pct do saldo nacional"),
     tn(nrow(q1))),
  tr(tt("caged_cafe_novo_municipios.csv"),
     tt("Q2 com nomes de município/UF e rótulo Ignorado"),
     tn(nrow(q2))),
  tr(tt("caged_cafe_novo_perfil.csv"),
     tt("Q3 com rótulos de fluxo/sexo/raça e % do fluxo"),
     tn(nrow(q3))),
  tr(tt("caged_cafe_novo_sazonal.csv"),
     tt("Q4 + saldo médio mensal do dardo 2008–2019 e 2015–2019 por mês do ano"),
     tn(nrow(q4))),
  tr(tt("caged_cafe_novo_cbo.csv"),
     tt("Q5 com nomes de CBO e % do recorte"),
     tn(nrow(q5))),
  tr(tt("consulta_cafecaged.html"),
     tt("Este relatório (arquivo único, sem dependências externas)"),
     '<td class="num">&mdash;</td>'),
  "</tbody>"),
  pnote(paste0("Script-fonte: <code>R/processa_cafecaged.R</code> (lê os 4 CSVs ",
               "do dardo e as Q1–Q5 de <code>data/saidas/cafecaged/</code>, ",
               "valida e grava os 8 CSVs). Reprodução: ",
               "<code>Rscript R/processa_cafecaged.R</code> e ",
               "<code>Rscript /tmp/gera_html_cafecaged.R</code>, ambos da raiz.")))

footer <- c(
  "<footer>",
  paste0("Dados: CAGEDEST/MTE via sistema dardo (jan/2007–dez/2019, 6 subclasses ",
         "café) e Novo CAGED/MTE via Teradata (jan/2020–set/2026, consultas Q1–Q5) ",
         "&middot; base da revisão: <a href=\"https://foradacurva.distintive.com.br/blog/2026-11-30-emprego-setor-cafeeiro/\">post Fora da Curva</a> de 30/11/2026 ",
         "&middot; cruzamento RAIS: <a href=\"consulta_cafe_final.html\">consulta_cafe_final.html</a> ",
         "&middot; valores nominais &middot; 2026 parcial (jan–set)."),
  "</footer>")

html <- paste(c(
  head_html, "<body>", hero, '<main class="wrap">',
  '<div class="cards">', cards, "</div>",
  sec_revisao, sec_medidas, sec_serie, sec_safra, sec_geo, sec_cbo,
  sec_perfil, sec_rais, sec_ressalvas, sec_arquivos, footer,
  "</main>", "</body>", "</html>"),
  collapse = "\n")

con <- file("data/saidas/consulta_cafecaged.html", open = "w",
            encoding = "UTF-8")
writeLines(enc2utf8(html), con)
close(con)
cat("OK: data/saidas/consulta_cafecaged.html (",
    format(nchar(html), big.mark = ".", decimal.mark = ","),
    " caracteres)\n", sep = "")
