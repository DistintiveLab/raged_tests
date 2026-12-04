library(raisqlr)

teste_saviano <- 
  rais_consulta(
    2024,
    tabela="vinculo",
    cnae = c("4921","4922","4929","493"),
    ativos=TRUE,
    agrupar_por="cbo")


teste_saviano$cbo_nome <- 
  rais_traduzir(
    dominio = "cbo_2002_ocupacao",
    trunc(teste_saviano$cbo_ocupacao_2002/100))


vinculosbets <- rais_consulta(
  2025,
  tabela="vinculo",
  cnae = c("9200")
)
