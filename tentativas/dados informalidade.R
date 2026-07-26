#caio tito
#encontrar número sobre informalidade no brasil 2023
#r. 4.5.0


#limpar a base do R
rm(list=ls(all=TRUE))

#Para visualização de valores brutos
aviso <- getOption("warn")
options(warn=1)
options(scipen = 999)
options(warn=aviso)
rm (aviso)

options(scipen = 999)


#Carregar pacotes, pacotes já foram anteriormente instalados
library(PNADcIBGE)
library(convey)
library(SIPDIBGE)
library(srvyr)
library(grid)
library(Matrix)
library(survival)
library(survey)
library(ggplot2)


#criar objeto com as variáveis de interesse
vars <- c("UF", "V2007", "V2010", "V4010", "V4012", "V4019", "VD4009")


#criar plano amostral
dados_pnad <- get_pnadc(year = 2023, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = vars)

class(dados_pnad)
#[1] "svyrep.design"


#calcular o total de pessoas em cada modalidade - tentiva de encontrar o total de empregador e contra propria
totalmodalidade <- svytotal(x=~V4012, design=dados_pnad, na.rm=TRUE)
totalmodalidade

#total de empregadores e conta propria com e sem cnpj
totalinfocnpj <- svytotal(~V4019, design = dados_empregador_cp, na.rm = TRUE)
totalinfocnpj


#filtrar: Empregado no setor privado sem carteira de trabalho assinada; Trabalhador doméstico sem carteira de trabalho assinada; Trabalhador familiar auxiliar
filtroinfo <- subset(dados_pnad, VD4009 %in% c("Empregado no setor privado sem carteira de trabalho assinada", "Trabalhador doméstico sem carteira de trabalho assinada", "Trabalhador familiar auxiliar"))

#calcular totais informal trabalho
totalinfortrab <- svytotal(~VD4009, design = filtroinfo, na.rm = TRUE)
totalinfortrab

#total de pessoas ocupadas
totalocup <- svytotal(~VD4002, design = dados_pnad, na.rm = T)

totalcnpj

################  2019 #########################################
#baixar dados de 2019
dados_pnad2019 <- get_pnadc(year = 2019, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = vars)

#calcular o total de pessoas em cada modalidade - tentiva de encontrar o total de empregador e contra propria
totalmodalidade2019 <- svytotal(x=~V4012, design=dados_pnad2019, na.rm=TRUE)
totalmodalidade2019


#criar subset apenas com empregador e conta própria
filtroemprecp <- subset()
