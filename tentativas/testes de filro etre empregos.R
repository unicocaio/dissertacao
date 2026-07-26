#caio tito
#teste da diferança sobre variáveis de forma de emprego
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
var2023 <- c("UF", "V2007", "V2010", "V4010", "V4012", "VD4007", "VD4009")


#criar plano amostral
dados_pnad <- get_pnadc(year = 2023, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = var2023)

class(dados_pnad)
#[1] "svyrep.design"

#total de pessoas em cada emprego de cada variável para compreender a diferença entre V e VD
#variável V2012 - sem fitros do IBGE retornará entre algumas indicações
totalEmpr <- svytotal(x=~V4012, design=dados_pnad, na.rm=TRUE)
totalEmpr

#variável VD4009 - com o filtro do IBGE
totalEmprIBGE <- svytotal(x=~VD4009, design=dados_pnad, na.rm=TRUE)
totalEmprIBGE

#variável VD4007 - com filtro do IBGE (baixo)
totalEmprIBGE_baixo <- svytotal(x=~VD4007, design=dados_pnad, na.rm=TRUE)
totalEmprIBGE_baixo



#####################
#teste para encontrar uma forma de filtrar variáveis

#filtrar a partir do subset
dados_pardos <- subset(dados_pnad, V2010 == "Parda")

#confirmar a classe
class(dados_pardos)

#gerar pelo survey os dados gerais
svytotal(~V2007, design = dados_pardos, na.rm = TRUE)

#confirmar a partir de outra formula se chegou nos mesmo resultados
totalsexoEraca <- svytotal(x=~interaction(V2007,V2010), design=dados_pnad, na.rm=TRUE)
totalsexoEraca

#filtrar apenas trabalhadores domésticos
dados_domesticos <- subset(dados_pnad, V4012 == "Trabalhador doméstico")

#gerar o total de raças dentro de trabalhadores domésticos
totais_raca <- svytotal(~V2010, dados_domesticos, na.rm = TRUE)
totais_raca #deu certo
