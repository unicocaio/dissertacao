#caio tito
#quem trabalha mais um trabalhador no eniso superior ou sem estudos, um comparativo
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
vars <- c("UF", "V2007", "V2010", "V4010", "V4012", "V4019", "V4022", "VD3004", "VD4002", "VD4014", "VD4009", "VD4010", "VD4011")

#####################2023####################
#criar plano amostral
dados2023 <- get_pnadc(year = 2023, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = vars)

class(dados2023)
#[1] "svyrep.design"


#ESTIMANDO
freqHorasInst <- svyby(formula=~VD4014, by=~VD3004, design=dados2023, FUN=svymean, na.rm=TRUE)
freqHorasInst #deu certo



#ESTIMAR HORAS E POSIÇÃO OCUPADA
freqHorasCargo <- svyby(formula=~VD4014, by=~VD4009, design=dados2023, FUN=svymean, na.rm=TRUE)
freqHorasCargo #deu certo

head(freqHorasCargo)



