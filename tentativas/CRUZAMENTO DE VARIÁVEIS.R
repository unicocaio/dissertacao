#tentativa de encontrar separar as variáveis de interesse
#r versão 4.4.2


#limpar a base do R
rm(list=ls(all=TRUE))

#descrição do pacote da PNADc
packageDescription("PNADcIBGE")

#pacotes suplementares:convey, SIPDIBGE, srvyr

#Instalar pacotes suplementares
install.packages("convey")
install.packages("SIPDIBGE")
install.packages("srvyr")

#Carregar pacotes
library(convey)
library(SIPDIBGE)
library(srvyr)
library(PNADcIBGE)
library(survey)

#Para visualização de valores brutos
aviso <- getOption("warn")
options(warn=1)
options(scipen = 999)
options(warn=aviso)
rm (aviso)


#carregar dados vou separar minhas variáveis
variaveis_example <- c("UF","V2007", "V20081","V20082","V2010","V4009","V4014","V4019","V4022","V4025","V4026","V4027","V4029","V4030","V4035","V4036","V4040","V4097","VD3004","VD3005","VD4001","VD4002","VD4003","VD4007","VD4008","VD4009","VD4010","VD4014","VD4020","VD4031","VD4035","VD5004","VD5005")
dados_pnad <- get_pnadc(year = 2023, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = variaveis_example)

#ver as primeiras linhas
View(dados_pnad$variables)

#Pessoas de 14 anos ou mais de idade, ocupadas na semana de referência ou que anteriormente já foram ocupadas
svytotal(x=~V4022, design=dados_pnad, na.rm=TRUE) 


#Cruzar variáveis
totais_cruzados <- svyby (
  ~VD4002,# PESSOAS OCUPADAS OU DESOCUPADAS
  ~V2007, #SEXO
  design = dados_pnad,
  svytotal, 
  na.rm = TRUE
)

#Cruzar mais variáveis
totais_cruzados <- svyby (
  formula = ~cbind (VD4002,# PESSOAS OCUPADAS OU DESOCUPADAS
                    V4097, #SINDICATOS
                    VD4010, #SETOR
                    V4022), #LOCAL DO TRABALHO
  by = ~V2007,
  design = dados_pnad,
  FUN = svytotal,
  na.rm = TRUE
)
