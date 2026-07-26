#tentativa de encontrar a varáivel de sindicatos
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
variaveis_example <- c("UF","V4097")
dados_pnad <- get_pnadc(year = 2023, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = variaveis_example)

#ver as primeiras linhas
head(dados_pnad$variables)

#filtrar pessoas que eram ou já foram filiadas ao sindicatos o número de pessoas sindicalizadas
sind <- subset(dados_pnad$variables, V4097 == "Sim", na.rm=TRUE)

#Pessoas de 14 anos ou mais de idade, ocupadas na semana de referência ou que anteriormente já foram ocupadas
svytotal(x=~V4097, design=dados_pnad, na.rm=TRUE) 


