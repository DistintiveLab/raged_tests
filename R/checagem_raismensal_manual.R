#Tabela 16


#0. Bibliotecas / Pacotes

library(tidyverse)
library(readxl)
library(sidrar)
library(bit64)


#1. Locais / parâmetros

#dirbase <- "C:/Users/rodrigo.s.borges/OneDrive - mtegovbr/Observatório Nacional do Mercado de Trabalho - Documents/Divulgação - RAIS Mensal/"
#tabela_titulo <- "TABELA 16 - REMUNERAÇÃO MÉDIA, MEDIANA E MASSA SALARIAL POR COMPETÊNCIA. SEM AJUSTE."

dirbase <- "data/rais_mensal/"




pastas_disponiveis <-
  list.dirs(dirbase,full.names = FALSE,recursive=FALSE)

ultima_disp <-max(pastas_disponiveis)

penultima_disp <-max(pastas_disponiveis[pastas_disponiveis!=ultima_disp])

nometab_massa_competencia <- "massa_salarial_competencia.xlsx"

nometab_remuneracao_competencia <- "massa_remuneracao_media_competencia.xlsx"


locr <- "/Remuneração/"

nome_planilha_fim <- "RAIS_Mensal_"

arq_plan <- paste0(dirbase,ultima_disp,"/Tabelas/", 
                   nome_planilha_fim,ultima_disp,".xlsx")




codigo_inpc<-1736


#2. Funções


busca_vinculos <- \(periodo) {
  arqbase <- paste0(dirbase,periodo,locr,nometab_massa_competencia)
  valores <- read_xlsx(arqbase,skip=2)
  janitor::clean_names(valores)
  
}


reflaciona <- \(serie_alvo,serie_deflator) {
  
  subserie_deflator<-serie_deflator|>
    filter(periodo >= min(serie_alvo$periodo) ,
           periodo <= max(serie_alvo$periodo))
  
  serie_alvo$multiplicador <- round(last(subserie_deflator$valor)/
    subserie_deflator$valor,7)
  
  serie_alvo$valor_original <- serie_alvo$valor
  serie_alvo$valor <- 
    serie_alvo$valor * serie_alvo$multiplicador

  serie_alvo  
}


data_dmy_numero_anomes <- \(x) {
  trunc(as.numeric(gsub("-","",as.character(x)))/100)
}


comparadois <- \(x,y) { round(x*100)==round(y*100) }


preparatabela <- \(nometabela,pula = 9,periodo = ultima_disp) {
  
  nm_periodo <- "Competência"
  if(periodo != ultima_disp){
    arq_plan <- gsub(ultima_disp,periodo,arq_plan)
  }
  print(readxl::excel_sheets(arq_plan))
  tabela <- readxl::read_excel(arq_plan,
                               sheet = nometabela,
                               skip = pula)
  
  if(!grepl(17,nometabela)){
  tabela <- tabela[-1,]
  }
  
  
  if(nm_periodo %in% names(tabela)){
  
    tabela <- tabela|>rename(periodo=nm_periodo)  
    tabela$periodo <- lubridate::dmy(paste0("01/",tabela$periodo),locale = "Portuguese_Brazil.utf8")
    tabela <- tabela|>mutate(across(periodo,data_dmy_numero_anomes))
    
  }
  
  tabela  
  
}
  


busca_grupos <- \(periodo,categoria="grupamento",pula=3) {
  arqbase <- paste0(dirbase,periodo,locr,"massa_salarial_",categoria,".xlsx")
  valores <- read_xlsx(arqbase,skip=pula)
  retira <- 2
  nomes_longos <- c("indicador","periodo")

  
  nomestab <- names(read_xlsx(arqbase,skip=pula-1,n_max = 2 ))
  
  nomestab <- as_tibble(nomestab) |>mutate(value=gsub("^\\.+\\d+$",NA,value))|> tidyr::fill(value,.direction = "down")
  
  nomestab <- nomestab$value
  
  if(categoria == "uf"){
    valores <- valores[,-1:-2]
    nomestab <- nomestab[-1:-2]
  }
  
  
  
  names(valores) <- paste0(names(valores),"_",nomestab)
  
  names(valores) <- gsub("^_","",names(valores))
  
  if(categoria %in% c("sexo","atipico")){
    retira <- 1 
    names(valores)[1] <- "periodo"
    nomes_longos <- c("indicador","sexo")
    if(categoria == "atipico"){
      nomes_longos[2] <- "tipicidade"  
    }
    
  }
  
  valores <- 
    valores|>
    pivot_longer(-(1:retira), names_sep = "_",names_to = nomes_longos)
  
  valores <- valores|>
    mutate(indicador=case_when(
      grepl("COUNT",indicador) ~ "Vínculos com Remuneração",
      grepl("Vl Remunera",indicador) ~ "Massa Salarial (R$)",
      T ~ "IGNORADO"
    ))
  
  valores$periodo <- as.numeric(valores$periodo)
  # valores <- 
  #   valores|>
  #   mutate(periodo= data_dmy_numero_anomes(lubridate::dmy(paste0("01/",periodo))))
  
  valores  
  
}


busca_rmedia <- \(periodo,categoria="grupamento") {
  arqbase <- paste0(dirbase,periodo,locr,"remuneracao_media_",categoria,".xlsx")
  valores <- read_xlsx(arqbase,skip=2)
  if(categoria == "raca_cor") {
    codrc <- data.frame(codigo_raca_cor=as.numeric(names(valores)[-1]),
                        raca_cor=as.character(valores[1,-1]))
    }
  
  
  if(categoria == "uf"){
    valores <- valores[,-1:-2]
  }
  
  if(categoria == "cnae"){
    valores <- valores[,-3:-4]
  }
  
  
  names(valores)[1:2] <- c(paste0("codigo_",categoria),categoria)
  valores <- valores[-1,]

  valores <- 
    valores|>
    pivot_longer(-(1:2), names_to = "periodo",values_to="value")|>mutate(indicador="Rem. Média (R$)")
  
  valores$periodo <- as.numeric(valores$periodo)
  
  if(!(categoria %in% c("uf","cnae"))) {
    valores <- valores|>mutate(across(1,as.numeric))
  }
  # valores <- 
  #   valores|>
  #   mutate(periodo= data_dmy_numero_anomes(lubridate::dmy(paste0("01/",periodo))))
  
  if(categoria == "raca_cor") {
    
    valores <- read_xlsx(arqbase,skip=3)[-1,]
    valores <- valores|>
      pivot_longer(-1,names_to="raca_cor",values_to="value")

    names(valores)[1] <- "periodo"
    
    valores <- valores|>left_join(codrc)
  }
  
  if(categoria == "atipico") {
    valores <- read_xlsx(arqbase,skip=2)[-1,]
    valores <- valores|>
      pivot_longer(-1,names_to="codigo_atipico",values_to="value")|>
      mutate(atipico=case_when(codigo_atipico == 0 ~ "Típico",T ~ "Não Típico"))
    
    names(valores)[1] <- "periodo"  
  }
  
  valores  
  
}


#3. Obtenção dos dados - Externos

serie_deflator<- sidrar::get_sidra(1736,variable = 2289,period="all")

serie_deflator <- 
  serie_deflator |> transmute(periodo=`Mês (Código)`,valor=Valor)

serie_deflator <- 
  serie_deflator |>filter(periodo<=ultima_disp)

serie_deflator$multiplicador <- round(last(serie_deflator$valor)/
                                    serie_deflator$valor,7)



#4. Trabalho com as planilhas


#4.1 Pega tabela de massa de remunerações
massa_vinculos <- busca_vinculos(ultima_disp)

names(massa_vinculos) <- c("periodo","vinculos","valor")


#4.2 Traz a preços do último mês da série (re/deflacionar)
valores_reflacionados <- reflaciona(massa_vinculos,serie_deflator) 


#4.3 Pega Tabela 16.1 para comparar valores da massa salarial

planilhafim <- readxl::read_excel(arq_plan,
                                  sheet = "Tabela 16.1",
                                  skip = 9)

#OBS Linha 10 está usada para fazer linha prateada, sem valores, remover,
# junto com remoção de linhas após
planilhafim <- planilhafim[complete.cases(planilhafim),]

#4.3.1 - salva nomes originais da planilha fim
nm_col_planfim <- names(planilhafim)

names(planilhafim) <- c(names(massa_vinculos),"remuneracao_media")

#4.3.2 - período para numérico ano-mes

planilhafim$periodo <- lubridate::dmy(paste0("01/",planilhafim$periodo),locale = "Portuguese_Brazil.utf8")

planilhafim <- planilhafim|>mutate(across(periodo,data_dmy_numero_anomes))



#4.4 Compara valores das duas planilhas e imprime deflatores
print(serie_deflator|>filter(periodo %in% planilhafim$periodo)|>mutate(multiplicador=last(valor)/valor))


comparacao <- 
  valores_reflacionados|>
  left_join(planilhafim,by = 'periodo')



comparacao$batevalor <- comparadois(comparacao$valor.x,comparacao$valor.y)

comparacao$batevinculos <- comparacao$vinculos.x==comparacao$vinculos.y


# todas_tabelas_rem <- list.files(path = paste0(dirbase,ultima_disp,locr),full.names = T)
# 
# 
# lapply(todas_tabelas_rem,readxl::excel_sheets)



#Tabela 16
tabela16 <- preparatabela("Tabela 16.1")

tabela16 <- tabela16[complete.cases(tabela16),]

names(tabela16) <- c(names(massa_vinculos),"remuneracao_media")

comparacao16 <- 
  valores_reflacionados|>
  left_join(tabela16,by = 'periodo')


comparacao16$batevalor <- comparadois(comparacao16$valor.x,comparacao16$valor.y)

comparacao16$batevinculos <- comparacao16$vinculos.x==comparacao16$vinculos.y

#comparacao16|>filter(!batevalor)|>transmute(periodo,dif_absoluta=valor.x-valor.y,dif_perc=100*dif_absoluta/valor.x)
# A tibble: 1 × 3
# periodo dif_absoluta  dif_perc
# <dbl>        <dbl>     <dbl>
#   1  202603    -0.000275 -1.12e-13








#Tabela 17.1



tabela17 <- preparatabela("Tabela 17.1",pula=10)

names(tabela17) <- gsub("\\.+\\d+","",names(tabela17))

nomestabela17 <- names(preparatabela("Tabela 17",pula=8))


nomestabela17 <- as_tibble(nomestabela17) |>mutate(value=gsub("^\\.+\\d+$",NA,value))|> tidyr::fill(value,.direction = "down")



nomestabela17 <- nomestabela17$value 

names(tabela17) <- paste0(names(tabela17),"_",nomestabela17)

names(tabela17) <- gsub("^_","",names(tabela17))

#Retira o rodapé
tabela17 <- tabela17[1:27,]

tabela17 <- 
  tabela17|>
  pivot_longer(-Grupamento, names_sep = "_",names_to = c("indicador","periodo"))


tabela17 <- 
  tabela17|>
  mutate(periodo= data_dmy_numero_anomes(lubridate::dmy(paste0("01/",periodo))))




grupamentos_tab17 <- data.frame(codigo_grupamento=
                                  c(1:2,LETTERS[2:7],12,LETTERS[8:9],7,
                                    LETTERS[10:14],8,
                                    LETTERS[15:17],
                                    10:9,
                                    LETTERS[18:19],"U",99),Grupamento=tabela17|>distinct(Grupamento))



tabela17 <- tabela17|>
  left_join(grupamentos_tab17)

##busca grupamento dataprev
massasalarial_grupamento <- busca_grupos(ultima_disp)

names(massasalarial_grupamento)[1:2] <- names(grupamentos_tab17)

massasalarial_cnae <- busca_grupos(categoria = "cnae_secao",ultima_disp)

names(massasalarial_cnae)[1:2] <- names(grupamentos_tab17)

massasalarial_cnae <- massasalarial_cnae|>
  mutate(codigo_grupamento=case_when(
    codigo_grupamento == 9 ~ 'X',
    T ~ codigo_grupamento
  ))


### ajusta tipo da coluna
massasalarial_grupamento$codigo_grupamento <- 
  as.character(massasalarial_grupamento$codigo_grupamento)

massasalarial_grupamento <- bind_rows(
  massasalarial_grupamento,massasalarial_cnae
)



remedia_grupamento <- 
  busca_rmedia(ultima_disp)

names(remedia_grupamento)[2] <- str_to_title(names(remedia_grupamento)[2])

##Tratamento cnae e grupamento - character
remedia_grupamento$codigo_grupamento <- as.character(remedia_grupamento$codigo_grupamento)

remedia_cnae <- 
  busca_rmedia(categoria = "cnae",ultima_disp)

names(remedia_cnae) <- names(remedia_grupamento)

remedia_cnae <- 
  remedia_cnae|>mutate(codigo_grupamento=case_when(
    codigo_grupamento == 9 ~ 'X',
    T ~ codigo_grupamento
  ))



remedia_grupamento <- bind_rows(
  remedia_grupamento,
  remedia_cnae
)

massasalarial_grupamento <- bind_rows(
  massasalarial_grupamento,
  remedia_grupamento
  
)


massasalarial_grupamento <- 
  massasalarial_grupamento |>
  left_join(serie_deflator|>mutate(across(periodo,as.numeric)))|>
  mutate(valor = case_when(
    grepl("R\\$",indicador) ~ value*multiplicador,
    T ~ value))



comparacaotab17 <- 
  massasalarial_grupamento|>
  left_join(tabela17|>select(-Grupamento),by=c("codigo_grupamento","periodo","indicador"))


comparacaotab17$batevalor <- comparadois(
  comparacaotab17$valor,
  comparacaotab17$value.y
)  


comparacaotab17|>filter(!batevalor)

comparacaotab17|>
  filter(!batevalor)|>
  transmute(periodo,Grupamento,indicador,
            dif_absoluta=valor-value.y,
            dif_perc=100*dif_absoluta/valor)


comparacaotab17|>
  filter(!batevalor)|>
  transmute(periodo,Grupamento,indicador,
            dif_absoluta=valor-value.y,
            dif_perc=100*dif_absoluta/valor)|>
  filter(abs(dif_perc)>0.1)


#Tabela 18.1

nmuf <- c("codigo_uf","uf")


tabela18 <- preparatabela("Tabela 18.1 ",pula=10)

names(tabela18) <- gsub("\\.+\\d+","",names(tabela18))

nomestabela18 <- names(preparatabela("Tabela 18.1 ",pula=8))


nomestabela18 <- as_tibble(nomestabela18) |>mutate(value=gsub("^\\.+\\d+$",NA,value))|> tidyr::fill(value,.direction = "down")



nomestabela18 <- nomestabela18$value 

names(tabela18) <- paste0(names(tabela18),"_",nomestabela18)

names(tabela18) <- gsub("^_","",names(tabela18))


tabela18 <- 
  tabela18|>
  pivot_longer(-1:-2, names_sep = "_",names_to = c("indicador","periodo"))


tabela18 <- 
  tabela18|>
  mutate(periodo= data_dmy_numero_anomes(lubridate::dmy(paste0("01/",periodo))))


names(tabela18)[1:2] <- nmuf
##busca grupamento dataprev
massasalarial_grupamento <- busca_grupos(categoria = "uf",ultima_disp)


names(massasalarial_grupamento)[1:2] <- nmuf



remedia_grupamento <- 
  busca_rmedia(categoria = "uf",ultima_disp)

names(remedia_grupamento)[1:2] <- c("codigo_uf","uf")


massasalarial_grupamento <- bind_rows(
  massasalarial_grupamento,
  remedia_grupamento
  
)




massasalarial_grupamento <- 
  massasalarial_grupamento |>
  left_join(serie_deflator|>mutate(across(periodo,as.numeric)))|>
  mutate(valor = case_when(
    grepl("R\\$",indicador) ~ value*multiplicador,
          T ~ value))


tabela18$uf <- 
  gsub(" \\d+$","",gsub("_"," ",toupper(janitor::make_clean_names(tabela18$uf))))


comparacaotab18 <- 
  massasalarial_grupamento|>select(-codigo_uf)|>
  left_join(tabela18,by=c("uf","indicador","periodo"))


comparacaotab18$batevalor <- comparadois(
  comparacaotab18$valor,
  comparacaotab18$value.y
)  

comparacaotab18$batevinc <- comparadois(
  comparacaotab18$value.x,
  comparacaotab18$value.y
)  


comparacaotab18|>filter(!batevalor & !batevinc)




#Tabela 19.1

nmcat <- c("codigo_categoria","categoria")


tabela19 <- preparatabela("Tabela 19.1",pula=10)

names(tabela19) <- gsub("\\.+\\d+","",names(tabela19))

nomestabela19 <- names(preparatabela("Tabela 19.1",pula=8))


nomestabela19 <- as_tibble(nomestabela19) |>mutate(value=gsub("^\\.+\\d+$",NA,value))|> tidyr::fill(value,.direction = "down")



nomestabela19 <- nomestabela19$value 

names(tabela19) <- paste0(names(tabela19),"_",nomestabela19)

names(tabela19) <- gsub("^_","",names(tabela19))


tabela19 <- 
  tabela19|>
  pivot_longer(-1:-2, names_sep = "_",names_to = c("indicador","periodo"))


tabela19 <- 
  tabela19|>
  mutate(periodo= data_dmy_numero_anomes(lubridate::dmy(paste0("01/",periodo))))

tabela19 <- tabela19|>select(-Grupo)


tabela19 <- tabela19|>
  separate_wider_delim(Categoria,
                       delim = " - ",too_many = "merge",too_few="align_end",names = nmcat)|>
  mutate(across(codigo_categoria,as.numeric))


##busca grupamento dataprev
massasalarial_grupamento <- busca_grupos(categoria = "categoria",ultima_disp)

massasalarial_grupamento <- massasalarial_grupamento|>
  filter(!is.na(periodo) )
  

names(massasalarial_grupamento)[1:2] <- nmcat

massasalarial_grupamento <- 
  massasalarial_grupamento|>filter(!is.na(codigo_categoria) & nchar(codigo_categoria)<6)

remedia_grupamento <- 
  busca_rmedia(categoria = "categoria",ultima_disp)

names(remedia_grupamento)[1:2] <- nmcat

remedia_grupamento$codigo_categoria <- as.character(remedia_grupamento$codigo_categoria)

massasalarial_grupamento <- bind_rows(
   massasalarial_grupamento,
   remedia_grupamento
   
 )




massasalarial_grupamento <- 
  massasalarial_grupamento |>
  left_join(serie_deflator|>mutate(across(periodo,as.numeric)))|>
  mutate(valor = 
           case_when(
           grepl("R\\$",indicador) ~ value*multiplicador,
           T ~ value))

tabela19 <- tabela19|>mutate(codigo_categoria=toupper(replace_na(as.character(codigo_categoria),"Total")))

comparacaotab19 <- 
  massasalarial_grupamento|>select(-categoria)|>
  left_join(tabela19,by=c("codigo_categoria","indicador","periodo"))


comparacaotab19$batevalor <- comparadois(
  comparacaotab19$valor,
  comparacaotab19$value.y
)  



comparacaotab19|>filter(!batevalor)

comparacaotab19|>
filter(!batevalor)|>
  transmute(periodo,categoria,indicador,
            dif_absoluta=valor-value.y,
            dif_perc=100*dif_absoluta/valor)|>
  filter(abs(dif_perc)>1 & periodo>202600)

# periodo codigo_categoria   valor value.y
# <dbl>            <dbl>   <dbl>   <dbl>
# 1  202601              101 4007,28 4007,06
# 2  202602              101 3875,56 3875,33
# 3  202603              101 3873,51 3872,10
# 4  202604              101 3895,20 3891,14
# 5  202605              101 3863,98 3856,77
# 6  202606              101 3863,43 3852,33
# 7  202601              102 2147,18 2156,00
# 8  202602              102 2069,96 2076,99
# 9  202603              102 2089,44 2099,01
#10  202604              102 2151,10 2150,98


##Só Total não bate

### Tabela 20

tabela20 <- readxl::read_excel("data/rais_mensal/202608/Tabelas/RAIS_Mensal_202608.xlsx",
                               sheet = "Tabela 20.1", skip = 9 )


compnm_tab <- tabela20[1,]
compnm_tab[1] <- ""

colunac <- data.frame(coluna=gsub("\\.*\\d+",NA,names(tabela20)))

colunac <- colunac|>tidyr::fill(coluna)

colunac <- colunac$coluna

nmtabcj <- paste0(colunac,"-",compnm_tab)

nmtabcj <- gsub("-$","",nmtabcj)


names(tabela20) <- nmtabcj







tabela20$Competência <- 
  data_dmy_numero_anomes(lubridate::dmy(paste0("1/",tabela20$Competência)))

tabela20 <- tabela20[!is.na(tabela20$Competência),]


tabela20 <- tabela20|>
  pivot_longer(-1,names_sep="-",names_to=c("sexo","indicador"))|>
  rename(periodo=Competência)


tabela20$value <- as.numeric(tabela20$value)
##busca grupamento dataprev
massasalarial_grupamento <- busca_grupos(categoria = "sexo",ultima_disp,pula=4)

massasalarial_grupamento$sexo <- str_to_title(massasalarial_grupamento$sexo)



remedia_grupamento <- read_xlsx("data/rais_mensal/202608/Remuneração/remuneracao_media_sexo_2026.xlsx",skip=3)[-1,]

names(remedia_grupamento)[1] <- "periodo"

remedia_grupamento <- 
  remedia_grupamento|>
  pivot_longer(-1,names_to="sexo",values_to="value")|>
  mutate(across(sexo,str_to_title),indicador="Rem. Média (R$)",
         across(periodo,as.numeric))




massasalarial_grupamento <- bind_rows(
  massasalarial_grupamento,
  remedia_grupamento
)

massasalarial_grupamento <- 
  massasalarial_grupamento |>
  left_join(serie_deflator|>mutate(across(periodo,as.numeric)))|>
  mutate(valor = case_when(
    grepl("R\\$",indicador) ~value*multiplicador,
    T ~ value))

comparacaotab20 <- massasalarial_grupamento|>
  left_join(tabela20,by=c("sexo","indicador","periodo"))



comparacaotab20$batevalor <- comparadois(
  comparacaotab20$valor,
  comparacaotab20$value.y
)  


comparacaotab20|>filter(!batevalor)

##Tabela 20 => ok apenas marginais massa salarial feminino

### Tabela 21

tabela21 <- readxl::read_excel("data/rais_mensal/202608/Tabelas/RAIS_Mensal_202608.xlsx",
                               sheet = "Tabela 21.1", skip = 9 )


compnm_tab <- tabela21[1,]
compnm_tab[1] <- ""

colunac <- data.frame(coluna=gsub("\\.*\\d+",NA,names(tabela21)))

colunac <- colunac|>tidyr::fill(coluna)

colunac <- colunac$coluna

nmtabcj <- paste0(colunac,"-",compnm_tab)

nmtabcj <- gsub("-$","",nmtabcj)


names(tabela21) <- nmtabcj







tabela21$Competência <- 
  data_dmy_numero_anomes(lubridate::dmy(paste0("1/",tabela21$Competência)))

tabela21 <- tabela21[!is.na(tabela21$Competência),]


tabela21 <- tabela21|>
  pivot_longer(-1,names_sep="-",names_to=c("etnia","indicador"))|>
  rename(periodo=Competência)


tabela21$value <- as.numeric(tabela21$value)


##busca grupamento dataprev

massasalarial_grupamento <- busca_grupos(categoria = "raca_cor",ultima_disp,pula=3)

names(massasalarial_grupamento)[1:2] <- c("codigo_etnia","etnia")

massasalarial_grupamento$etnia <- str_to_title(massasalarial_grupamento$etnia)


remedia_grupamento <- busca_rmedia(categoria="raca_cor",ultima_disp)

remedia_grupamento <- remedia_grupamento|>mutate(indicador="Rem. Média (R$)",periodo=as.numeric(periodo))|>
  select(codigo_raca_cor,raca_cor,indicador,periodo,value)


names(remedia_grupamento) <- names(massasalarial_grupamento)


massasalarial_grupamento <- bind_rows(
  massasalarial_grupamento,
  remedia_grupamento
)


massasalarial_grupamento <- 
  massasalarial_grupamento |>
  left_join(serie_deflator|>mutate(across(periodo,as.numeric)))|>
  mutate(valor = case_when(
    grepl("R\\$",indicador) ~value*multiplicador,
    T ~ value))


comparacaotab21 <- massasalarial_grupamento|>select(-codigo_etnia)|>
  left_join(tabela21,by=c("etnia","indicador","periodo"))


comparacaotab21$batevalor <- comparadois(
  comparacaotab21$valor,
  comparacaotab21$value.y
)  


comparacaotab21|>filter(!batevalor)

# Comparação ok
# A tibble: 1 × 8
# etnia  indicador           periodo       value.x         valor multiplicador       value.y batevalor
# <chr>  <chr>                 <dbl>         <dbl>         <dbl>         <dbl>         <dbl> <lgl>    
# 2 Branca Massa Salarial (R$)  202606 129132575724. 128706580270.         0.997 128706580270. FALSE    



### Tabela 22

tabela22 <- readxl::read_excel("data/rais_mensal/202608/Tabelas/RAIS_Mensal_202608.xlsx",
                               sheet = "Tabela 22.1", skip = 9 )


compnm_tab <- tabela22[1,]
compnm_tab[1] <- ""

colunac <- data.frame(coluna=gsub("\\.*\\d+",NA,names(tabela22)))

colunac <- colunac|>tidyr::fill(coluna)

colunac <- colunac$coluna

nmtabcj <- paste0(colunac,"-",compnm_tab)

nmtabcj <- gsub("-$","",nmtabcj)


names(tabela22) <- nmtabcj







tabela22$Competência <- 
  data_dmy_numero_anomes(lubridate::dmy(paste0("1/",tabela22$Competência)))

tabela22 <- tabela22[!is.na(tabela22$Competência),]


tabela22 <- tabela22|>
  pivot_longer(-1,names_sep="-",names_to=c("tipicidade","indicador"))|>
  rename(periodo=Competência)


tabela22$value <- as.numeric(tabela22$value)


##busca grupamento dataprev

massasalarial_grupamento <- busca_grupos(categoria = "atipico",ultima_disp,pula=3)

massasalarial_grupamento <- 
  massasalarial_grupamento|>
  mutate(tipicidade = case_when(
    tipicidade == 0 ~ "Típico",
    T ~ "Não Típico"
  ))
  

remedia_grupamento <- busca_rmedia(categoria="atipico",ultima_disp)

remedia_grupamento <- 
  remedia_grupamento|>rename(tipicidade=atipico)|>mutate(indicador="Rem. Média (R$)",
                                                         periodo=as.numeric(periodo))|>
  select(names(massasalarial_grupamento))
  
massasalarial_grupamento <- bind_rows(
  massasalarial_grupamento,
  remedia_grupamento
)



massasalarial_grupamento <- 
  massasalarial_grupamento |>
  left_join(serie_deflator|>mutate(across(periodo,as.numeric)))|>
  mutate(valor = case_when(
    grepl("R\\$",indicador) ~ value*multiplicador,
    T ~value))




comparacaotab22 <- massasalarial_grupamento|>
  left_join(tabela22,by=c("tipicidade","indicador","periodo"))

comparacaotab22$batevalor <- comparadois(
  comparacaotab22$valor,
  comparacaotab22$value.y
)  


comparacaotab22|>filter(!batevalor)






#Tabela16
tabela16 <- preparatabela("Tabela 16")

tabela16 <- tabela16[complete.cases(tabela16),]

names(tabela16) <- c("periodo","vinculos","massa","remuneracao_media")


multiplicadores_para_tabelas <- 
  serie_deflator|>filter(periodo %in% tabela16$periodo)


n_jajunho <- nrow(multiplicadores_para_tabelas)-2

multiplicadores_para_tabelas$mult_jun_ago <- 
  c(
    rep(multiplicadores_para_tabelas$multiplicador[n_jajunho],n_jajunho),
    multiplicadores_para_tabelas$multiplicador[(n_jajunho+1):nrow(multiplicadores_para_tabelas)])



tabela16$massa <- tabela16$massa/multiplicadores_para_tabelas$mult_jun_ago

tabela16$remuneracao_media <- tabela16$remuneracao_media/multiplicadores_para_tabelas$mult_jun_ago

tabela16anterior <- preparatabela("Tabela 16",periodo = 202606)

tabela16$massa-tabela16anterior$`Massa Salarial (R$)` >1

tabela16$remuneracao_media-tabela16anterior$`Remuneração Média (R$)` >1

#OK todas as diferenças menores que 1




#Tabela17
tabela17 <- preparatabela("Tabela 17",pula=10)

names(tabela17) <- gsub("\\.+\\d+","",names(tabela17))

nomestabela17 <- names(preparatabela("Tabela 17",pula=8))


nomestabela17 <- as_tibble(nomestabela17) |>mutate(value=gsub("^\\.+\\d+$",NA,value))|> tidyr::fill(value,.direction = "down")



nomestabela17 <- nomestabela17$value 

names(tabela17) <- paste0(names(tabela17),"_",nomestabela17)

names(tabela17) <- gsub("^_","",names(tabela17))

#Retira o rodapé
tabela17 <- tabela17[1:27,]
# 
tabela17 <- 
   tabela17|>
   pivot_longer(-Grupamento, names_sep = "_",names_to = c("indicador","periodo"))
# 
# 
 tabela17 <- 
   tabela17|>
   mutate(periodo= data_dmy_numero_anomes(lubridate::dmy(paste0("01/",periodo))))


tabela17 <- 
  tabela17|>pivot_wider(names_from=indicador,values_from=value)|>
  rename(vinculos=`Vínculos com Remuneração`,
         massa=`Massa Salarial (R$)`,
         remuneracao_media=`Rem. Média (R$)`)|>
  mutate(vinculos=case_when(is.na(vinculos)~Vínculos, T ~ vinculos))|>
  select(-Vínculos)



tabela17$massa <- tabela17$massa/(rep(multiplicadores_para_tabelas$mult_jun_ago,times=540/20))
tabela17$remuneracao_media <- tabela17$remuneracao_media/(rep(multiplicadores_para_tabelas$mult_jun_ago,times=540/20))

tabela17anterior <- preparatabela("Tabela 17",periodo = 202606,pula=10)


names(tabela17anterior) <- gsub("\\.+\\d+","",names(tabela17anterior))

nomestabela17anterior <- names(preparatabela("Tabela 17",periodo=202606,pula=9))


nomestabela17anterior <- as_tibble(nomestabela17anterior) |>mutate(value=gsub("^\\.+\\d+$",NA,value))|> tidyr::fill(value,.direction = "down")



nomestabela17anterior <- nomestabela17anterior$value 


nomestabela17anterior[is.na(nomestabela17anterior)] <- ""

names(tabela17anterior) <- paste0(names(tabela17anterior),"_",nomestabela17anterior)

names(tabela17anterior) <- gsub("^_","",names(tabela17anterior))



#Retira o rodapé
tabela17anterior <- tabela17anterior[1:27,]
# 
tabela17anterior <- 
  tabela17anterior|>
  pivot_longer(-Grupamento, names_sep = "_",names_to = c("indicador","periodo"))
# 
# 
tabela17anterior <- 
  tabela17anterior|>
  mutate(periodo= data_dmy_numero_anomes(lubridate::dmy(paste0("01/",periodo))))


tabela17anterior <- 
  tabela17anterior|>pivot_wider(names_from=indicador,values_from=value)|>
  rename(vinculos=`Vínculos com Remuneração`,
         massa=`Massa Salarial (R$)`,
         remuneracao_media=`Rem. Média (R$)`)|>
  mutate(vinculos=case_when(is.na(vinculos)~Vínculos, T ~ vinculos))|>
  select(-Vínculos)


##Bate por grupamento
bategrupamento <- \(grupamento="Agropecuária") {
  print(grupamento)
  print("massa")
  print(
  (tabela17|>filter(Grupamento==grupamento & periodo<202607))$massa-
    (tabela17anterior|>filter(Grupamento==grupamento))$massa <1000)
  print("Remuneração Média")
  print((tabela17|>filter(Grupamento==grupamento & periodo<202607))$remuneracao_media-
    (tabela17anterior|>filter(Grupamento==grupamento))$remuneracao_media <1)
}

resp <- lapply(unique(tabela17$Grupamento),bategrupamento)

#Tabela 17 precisa de revisão


# Indústrias extrativas - revisar remuneração média de 202605 e 202601
# 
# Indústrias de Transformação - revisar remuneração média 2026 todos meses
# 
# Eletricidade e Gás - revisar remuneração média 2026 fev-jun
# 
# Água, esgoto.... - revisar remuneração 202605 202606
# 
# Informação e Comunicação - revisar remuneração 202604, 202605,202606
# 
# Ativ. Financeiras...	- revisar remuneração 202601 a 202605
# 
# Ativ. Imobiliárias...	- revisar remuneração 202605
# 
# Ativ. Profissionais...	- revisar remuneração 202601 202603 202605 202606
# 
# Ativ. Administrativas..	- revisar remuneração 202605
# 
# Adm. Pública, Defesa...	- revisar remuneração 2026
# 
# Educação 	- revisar remuneração 202601 202603 a 202605
# 
# Saúde Humana e Ser...	- revisar remuneração 2026 todos meses
# 
# Artes, Cultura, Esp...	- revisar remuneração 202601 a 202605






#Tabela18
tabela18 <- preparatabela("Tabela 18",pula=10)

names(tabela18) <- gsub("\\.+\\d+","",names(tabela18))

nomestabela18 <- names(preparatabela("Tabela 18",pula=8))


nomestabela18 <- as_tibble(nomestabela18) |>mutate(value=gsub("^\\.+\\d+$",NA,value))|> tidyr::fill(value,.direction = "down")



nomestabela18 <- nomestabela18$value 

names(tabela18) <- paste0(names(tabela18),"_",nomestabela18)

names(tabela18) <- gsub("^_","",names(tabela18))

#Retira o rodapé
tabela18 <- tabela18[1:(nrow(tabela18)-3),]


#Ajusta códigos de UF Tabela 18
tabela18 <- tabela18|>
  mutate(`Unidade da Federação`= case_when(
    is.na(`Unidade da Federação`) ~ Código,
    T ~ `Unidade da Federação`))|>
  mutate(Código = case_when(
    nchar(Código)>2 ~ NA,
    T ~ Código
  ))|>fill(Código,.direction="up")

##Código de Regiões Truncar

regioes <-  c("Norte","Sul","Centro Oeste", "Sudeste","Nordeste")

tabela18 <- tabela18|>
  mutate(Código = case_when(
    `Unidade da Federação` %in% regioes ~ trunc(as.numeric(Código)/10),
    `Unidade da Federação`== "BRASIL" ~ 0,
    T ~ as.numeric(Código)
  ))

tabela18 <- 
  tabela18|>
  pivot_longer(-Código:-`Unidade da Federação`, names_sep = "_",names_to = c("indicador","periodo"))
# 
# 
tabela18 <- 
  tabela18|>
  mutate(periodo= data_dmy_numero_anomes(lubridate::dmy(paste0("01/",periodo))))


tabela18 <- 
  tabela18|>pivot_wider(names_from=indicador,values_from=value)|>
  rename(vinculos=`Vínculos com Remuneração`,
         massa=`Massa Salarial (R$)`,
         remuneracao_media=`Rem. Média (R$)`)
  


# 
tabela18$massa <- tabela18$massa/(rep(multiplicadores_para_tabelas$mult_jun_ago,times=680/20))
tabela18$remuneracao_media <- tabela18$remuneracao_media/(rep(multiplicadores_para_tabelas$mult_jun_ago,times=680/20))

tabela18anterior <- preparatabela("Tabela 18",periodo = 202606,pula=10)


names(tabela18anterior) <- gsub("\\.+\\d+","",names(tabela18anterior))

nomestabela18anterior <- names(preparatabela("Tabela 18",periodo=202606,pula=9))


nomestabela18anterior <- as_tibble(nomestabela18anterior) |>mutate(value=gsub("^\\.+\\d+$",NA,value))|> tidyr::fill(value,.direction = "down")



nomestabela18anterior <- nomestabela18anterior$value 


nomestabela18anterior[is.na(nomestabela18anterior)] <- ""

names(tabela18anterior) <- paste0(names(tabela18anterior),"_",nomestabela18anterior)

names(tabela18anterior) <- gsub("^_","",names(tabela18anterior))



#Retira o rodapé
tabela18anterior <- tabela18anterior[1:(nrow(tabela18anterior)-3),]


#Ajusta códigos de UF Tabela 18
tabela18anterior <- tabela18anterior|>
  mutate(`Unidade da Federação`= case_when(
    is.na(`Unidade da Federação`) ~ Código,
    T ~ `Unidade da Federação`))|>
  mutate(Código = case_when(
    nchar(Código)>2 ~ NA,
    T ~ Código
  ))|>fill(Código,.direction="up")

##Código de Regiões Truncar

regioes <-  c("Norte","Sul","Centro Oeste", "Sudeste","Nordeste")

tabela18anterior <- tabela18anterior|>
  mutate(Código = case_when(
    `Unidade da Federação` %in% regioes ~ trunc(as.numeric(Código)/10),
    `Unidade da Federação`== "BRASIL" ~ 0,
    T ~ as.numeric(Código)
  ))

# 
tabela18anterior <- 
  tabela18anterior|>
  pivot_longer(-Código:-`Unidade da Federação`, names_sep = "_",names_to = c("indicador","periodo"))
# 
# 
tabela18anterior <- 
  tabela18anterior|>
  mutate(periodo= data_dmy_numero_anomes(lubridate::dmy(paste0("01/",periodo))))


tabela18anterior <- 
  tabela18anterior|>pivot_wider(names_from=indicador,values_from=value)|>
  rename(vinculos=`Vínculos com Remuneração`,
         massa=`Massa Salarial (R$)`,
         remuneracao_media=`Rem. Média (R$)`)


##Bate por UF
bateuf <- \(uf="São Paulo") {
  print(uf)
  print("massa")
  print(
    (tabela18|>filter(`Unidade da Federação`==uf & periodo<202607))$massa-
      (tabela18anterior|>filter(`Unidade da Federação`==uf))$massa <1000)
  print("Remuneração Média")
  print((tabela18|>filter(`Unidade da Federação`==uf & periodo<202607))$remuneracao_media-
          (tabela18anterior|>filter(`Unidade da Federação`==uf))$remuneracao_media <1)
}

resp <- lapply(unique(tabela18$`Unidade da Federação`),bateuf)

#Tabela 18:

# 2025 nada bate
# 
# BRASIL  - revisar remuneração média 202602 202603 202606


#tabela19
tabela19 <- preparatabela("Tabela 19",pula=10)

names(tabela19) <- gsub("\\.+\\d+","",names(tabela19))

nomestabela19 <- names(preparatabela("Tabela 19",pula=8))


nomestabela19 <- as_tibble(nomestabela19) |>
  mutate(value=gsub("^\\.+\\d+$",NA,value))|> 
  tidyr::fill(value,.direction = "down")



nomestabela19 <- nomestabela19$value 

names(tabela19) <- paste0(names(tabela19),"_",nomestabela19)

names(tabela19) <- gsub("^_","",names(tabela19))

#Retira o rodapé
tabela19 <- tabela19[1:(nrow(tabela19)-3),]


#Ajusta Grupos Tabela 19
tabela19 <- tabela19|>
  fill(Grupo,.direction="down")


##Código de Regiões Truncar


tabela19 <- 
  tabela19|>
  pivot_longer(-Grupo:-Categoria, names_sep = "_",names_to = c("indicador","periodo"))
# 
# 
tabela19 <- 
  tabela19|>
  mutate(periodo= data_dmy_numero_anomes(lubridate::dmy(paste0("01/",periodo))))


tabela19 <- 
  tabela19|>pivot_wider(names_from=indicador,values_from=value)|>
  rename(vinculos=`Vínculos com Remuneração`,
         massa=`Massa Salarial (R$)`,
         remuneracao_media=`Rem. Média (R$)`)

#Ajusta totais
tabela19 <- tabela19|>
  mutate(Categoria = case_when(
    Categoria == "Total" ~ paste(Grupo,Categoria),
    T ~ Categoria
  ))


tabela19$massa <- tabela19$massa/(rep(multiplicadores_para_tabelas$mult_jun_ago,times=340/20))
tabela19$remuneracao_media <- tabela19$remuneracao_media/(rep(multiplicadores_para_tabelas$mult_jun_ago,times=340/20))

tabela19anterior <- preparatabela("Tabela 19",periodo = 202606,pula=10)


names(tabela19anterior) <- gsub("\\.+\\d+","",names(tabela19anterior))

nomestabela19anterior <- names(preparatabela("Tabela 19",periodo=202606,pula=9))


nomestabela19anterior <- as_tibble(nomestabela19anterior) |>mutate(value=gsub("^\\.+\\d+$",NA,value))|> tidyr::fill(value,.direction = "down")



nomestabela19anterior <- nomestabela19anterior$value 


nomestabela19anterior[is.na(nomestabela19anterior)] <- ""

names(tabela19anterior) <- paste0(names(tabela19anterior),"_",nomestabela19anterior)

names(tabela19anterior) <- gsub("^_","",names(tabela19anterior))



#Retira o rodapé
tabela19anterior <- tabela19anterior[1:(nrow(tabela19anterior)-3),]


#Ajusta Grupos
tabela19anterior <- tabela19anterior|>
  fill(Grupo,.direction="down")


# 
tabela19anterior <- 
  tabela19anterior|>
  pivot_longer(-Grupo:-Categoria, names_sep = "_",names_to = c("indicador","periodo"))
# 
# 
tabela19anterior <- 
  tabela19anterior|>
  mutate(periodo= data_dmy_numero_anomes(lubridate::dmy(paste0("01/",periodo))))


tabela19anterior <- 
  tabela19anterior|>pivot_wider(names_from=indicador,values_from=value)|>
  rename(vinculos=`Vínculos com Remuneração`,
         massa=`Massa Salarial (R$)`,
         remuneracao_media=`Rem. Média (R$)`)

## Ajusta total

tabela19anterior <- tabela19anterior|>
  mutate(Categoria = case_when(
    Categoria == "Total" ~ paste(Grupo,Categoria),
    T ~ Categoria
  ))

##Bate por categoria
batecategoria <- \(categoria) {
  print(categoria)
  print("massa")
  print(
    (tabela19|>filter(Categoria==categoria & periodo<202607))$massa-
      (tabela19anterior|>filter(Categoria==categoria))$massa <1000)
  print("Remuneração Média")
  print((tabela19|>filter(Categoria==categoria & periodo<202607))$remuneracao_media-
          (tabela19anterior|>filter(Categoria==categoria))$remuneracao_media <1)
}

resp <- lapply(unique(tabela19$Categoria),batecategoria)

#Tabela 19
#Militar - dez/2025 a jun/2026 em branco


#Tabela20
tabela20 <- preparatabela("Tabela 20")


tabela20 <- tabela20[complete.cases(tabela20),]

nomes_originais20 <- gsub("\\.+\\d+",NA,names(tabela20))


nomes_originais20 <- as_tibble(nomes_originais20) |>
  mutate(value=gsub("^\\.+\\d+$",NA,value))|> 
  tidyr::fill(value,.direction = "down")


nomes_originais20 <- nomes_originais20$value

nomestabela20 <- names(preparatabela("Tabela 20",pula=10))


nomestabela20 <- as_tibble(nomestabela20) |>
  mutate(value=gsub("\\.+\\d+$","",value))|> 
  tidyr::fill(value,.direction = "down")



nomestabela20 <- nomestabela20$value 

names(tabela20) <- paste0(nomes_originais20,"_",nomestabela20)

names(tabela20) <- gsub("_$","",names(tabela20))


tabela20 <- tabela20|>
  pivot_longer(-periodo,names_sep="_",names_to = c("sexo","indicador"),values_to="valor")|>
  pivot_wider(names_from=indicador,values_from=valor)


names(tabela20) <- c("periodo","sexo","vinculos","massa","remuneracao_media")

tabela20 <- tabela20|>
  arrange(sexo,periodo)|>mutate(across(-1:-2,as.numeric))

tabela20$massa <- tabela20$massa/rep(multiplicadores_para_tabelas$mult_jun_ago,2)

tabela20$remuneracao_media <- tabela20$remuneracao_media/rep(multiplicadores_para_tabelas$mult_jun_ago,2)

tabela20anterior <- preparatabela("Tabela 20",periodo = 202606)

tabela20anterior <- tabela20anterior[complete.cases(tabela20anterior),]

names(tabela20anterior) <- paste0(nomes_originais20,"_",nomestabela20)

names(tabela20anterior) <- gsub("_$","",names(tabela20anterior))


tabela20anterior <- tabela20anterior|>
  pivot_longer(-periodo,names_sep="_",names_to = c("sexo","indicador"),values_to="valor")|>
  pivot_wider(names_from=indicador,values_from=valor)


names(tabela20anterior) <- c("periodo","sexo","vinculos","massa","remuneracao_media")

tabela20anterior <- tabela20anterior|>
  arrange(sexo,periodo)|>mutate(across(-1:-2,as.numeric))


##Bate por sexo
batesexo <- \(sexo="Masculino") {
  print(sexo)
  print("massa")
  print(
    (tabela20|>filter(sexo==sexo & periodo<202607))$massa-
      (tabela20anterior|>filter(sexo==sexo))$massa <1000)
  print("Remuneração Média")
  print((tabela20|>filter(sexo==sexo & periodo<202607))$remuneracao_media-
          (tabela20anterior|>filter(sexo==sexo))$remuneracao_media <1)
}

resp <- lapply(unique(tabela20$sexo),batesexo)



#tabela21
tabela21 <- preparatabela("Tabela 21")


tabela21 <- tabela21[complete.cases(tabela21),]

nomes_originais21 <- gsub("\\.+\\d+",NA,names(tabela21))


nomes_originais21 <- as_tibble(nomes_originais21) |>
  mutate(value=gsub("^\\.+\\d+$",NA,value))|> 
  tidyr::fill(value,.direction = "down")


nomes_originais21 <- nomes_originais21$value

nomestabela21 <- names(preparatabela("Tabela 21",pula=10))


nomestabela21 <- as_tibble(nomestabela21) |>
  mutate(value=gsub("\\.+\\d+$","",value))|> 
  tidyr::fill(value,.direction = "down")



nomestabela21 <- nomestabela21$value 

names(tabela21) <- paste0(nomes_originais21,"_",nomestabela21)

names(tabela21) <- gsub("_$","",names(tabela21))


tabela21 <- tabela21|>
  pivot_longer(-periodo,names_sep="_",names_to = c("etnia","indicador"),values_to="valor")|>
  pivot_wider(names_from=indicador,values_from=valor)


names(tabela21) <- c("periodo","etnia","vinculos","massa","remuneracao_media")

tabela21 <- tabela21|>
  arrange(etnia,periodo)|>mutate(across(-1:-2,as.numeric))

tabela21$massa <- tabela21$massa/rep(multiplicadores_para_tabelas$mult_jun_ago,6)

tabela21$remuneracao_media <- tabela21$remuneracao_media/rep(multiplicadores_para_tabelas$mult_jun_ago,6)

tabela21anterior <- preparatabela("Tabela 21",periodo = 202606)

tabela21anterior <- tabela21anterior[complete.cases(tabela21anterior),]

names(tabela21anterior) <- paste0(nomes_originais21,"_",nomestabela21)

names(tabela21anterior) <- gsub("_$","",names(tabela21anterior))


tabela21anterior <- tabela21anterior|>
  pivot_longer(-periodo,names_sep="_",names_to = c("etnia","indicador"),values_to="valor")|>
  pivot_wider(names_from=indicador,values_from=valor)


names(tabela21anterior) <- c("periodo","etnia","vinculos","massa","remuneracao_media")

tabela21anterior <- tabela21anterior|>
  arrange(etnia,periodo)|>mutate(across(-1:-2,as.numeric))


##Bate por etnia
bateetnia <- \(etnia="Masculino") {
  print(etnia)
  print("massa")
  print(
    (tabela21|>filter(etnia==etnia & periodo<202607))$massa-
      (tabela21anterior|>filter(etnia==etnia))$massa <1000)
  print("Remuneração Média")
  print((tabela21|>filter(etnia==etnia & periodo<202607))$remuneracao_media-
          (tabela21anterior|>filter(etnia==etnia))$remuneracao_media <1)
}

resp <- lapply(unique(tabela21$etnia),bateetnia)


#tabela22
tabela22 <- preparatabela("Tabela 22")


tabela22 <- tabela22[complete.cases(tabela22),]

nomes_originais22 <- gsub("\\.+\\d+",NA,names(tabela22))


nomes_originais22 <- as_tibble(nomes_originais22) |>
  mutate(value=gsub("^\\.+\\d+$",NA,value))|> 
  tidyr::fill(value,.direction = "down")


nomes_originais22 <- nomes_originais22$value

nomestabela22 <- names(preparatabela("Tabela 22",pula=10))


nomestabela22 <- as_tibble(nomestabela22) |>
  mutate(value=gsub("\\.+\\d+$","",value))|> 
  tidyr::fill(value,.direction = "down")



nomestabela22 <- nomestabela22$value 

names(tabela22) <- paste0(nomes_originais22,"_",nomestabela22)

names(tabela22) <- gsub("_$","",names(tabela22))


tabela22 <- tabela22|>
  pivot_longer(-periodo,names_sep="_",names_to = c("tipcidade","indicador"),values_to="valor")|>
  pivot_wider(names_from=indicador,values_from=valor)


names(tabela22) <- c("periodo","tipcidade","vinculos","massa","remuneracao_media")

tabela22 <- tabela22|>
  arrange(tipcidade,periodo)|>mutate(across(-1:-2,as.numeric))

tabela22$massa <- tabela22$massa/rep(multiplicadores_para_tabelas$mult_jun_ago,2)

tabela22$remuneracao_media <- tabela22$remuneracao_media/rep(multiplicadores_para_tabelas$mult_jun_ago,2)

tabela22anterior <- preparatabela("Tabela 22",periodo = 202606)

tabela22anterior <- tabela22anterior[complete.cases(tabela22anterior),]

names(tabela22anterior) <- paste0(nomes_originais22,"_",nomestabela22)

names(tabela22anterior) <- gsub("_$","",names(tabela22anterior))


tabela22anterior <- tabela22anterior|>
  pivot_longer(-periodo,names_sep="_",names_to = c("tipcidade","indicador"),values_to="valor")|>
  pivot_wider(names_from=indicador,values_from=valor)


names(tabela22anterior) <- c("periodo","tipcidade","vinculos","massa","remuneracao_media")

tabela22anterior <- tabela22anterior|>
  arrange(tipcidade,periodo)|>mutate(across(-1:-2,as.numeric))


##Bate por tipcidade
batetipcidade <- \(tipcidade="Masculino") {
  print(tipcidade)
  print("massa")
  print(
    (tabela22|>filter(tipcidade==tipcidade & periodo<202607))$massa-
      (tabela22anterior|>filter(tipcidade==tipcidade))$massa <1000)
  print("Remuneração Média")
  print((tabela22|>filter(tipcidade==tipcidade & periodo<202607))$remuneracao_media-
          (tabela22anterior|>filter(tipcidade==tipcidade))$remuneracao_media <1)
}

resp <- lapply(unique(tabela22$tipcidade),batetipcidade)
