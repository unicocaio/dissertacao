#proporção de idade no mercado de trabalho 
#souzcaio151
#r 4.5.1
# 24.03.2026

#limpar a base do R
rm(list=ls(all=TRUE))

#Para visualização de valores brutos
aviso <- getOption("warn")
options(warn=1)
options(scipen = 999)
options(warn=aviso)
rm (aviso)

options(scipen = 999)


#Carregar pacotes (ps. pacotes já foram anteriormente instalados)
library(PNADcIBGE)
library(convey)
library(SIPDIBGE)
library(srvyr)
library(grid)
library(Matrix)
library(survival)
library(survey)
library(ggplot2)
library(ggthemes)
library(geobr)
library(dplyr)
library(scales)


#criar objeto com as variáveis de interesse
var2024 <- c("UF", "V2007", "V2010", "VD2006","VD4002")

#criar plano amostral
dados2024 <- get_pnadc(year = 2024, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = var2024)

class(dados2024)
#[1] "svyrep.design"

#fechar a amostra para uf
amostra_uf <- subset(dados2024, 
                     UF == "Rio Grande do Sul" &
                     VD4002 == "Pessoas ocupadas")

# proporção de idade em pessoas ocupadas
prop_idade_2024 <- svymean(x=~ VD2006, design = amostra_uf, na.rm = TRUE)




