library(seiapi)
library(tidyverse)

sei_mte <- "https://processoeletronico.trabalho.gov.br"

sei_configurar(sei_mte,Sys.getenv("SEI_ORGAO"))


sei_autenticar(usuario=Sys.getenv("SEI_USUARIO"),
               senha=Sys.getenv("SEI_SENHA"))

consulta_viagem <- sei_pesquisar("Paula Montagner Lima", siglaUnidadeGeradora="SE-SEET")



consulta_viagemf <- 
  data.table::rbindlist(
    lapply(consulta_viagem$data,as.data.frame),fill=TRUE
  )


consulta_viagemf <- 
  consulta_viagemf|>mutate(
  across(matches("id((DPT)|Us|(Serie)*Doc)|tamanho|tadoDoc"),as.numeric),
  across(matches("da*ta"),\(x) lubridate::dmy(x))
)


consulta_viagemf|>
  filter(dataGeracao>"2026-01-01" & siglaUnidadeGeradora=="SE-SEET")


docteste <- seiapi::sei_documento_baixar(11914805)


visualiza <- jsonlite::read_json(visualiza)


rvest::read_html(visualiza$data)



