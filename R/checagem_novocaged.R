library(sidra)
codigo_inpc<-1736

dirbase <- "data/rais_mensal/"




pastas_disponiveis <-
  list.dirs(dirbase,full.names = FALSE,recursive=FALSE)

ultima_disp <-202610

#3. Obtenção dos dados - Externos

serie_deflator <- sidra::sidra(codigo_inpc,variavel=2289)

serie_deflator <- 
  serie_deflator |> transmute(periodo,valor=as.numeric(valor))

serie_deflator <- 
  serie_deflator |>filter(periodo<=ultima_disp)

serie_deflator$multiplicador <- round(last(serie_deflator$valor)/
                                        serie_deflator$valor,7)
