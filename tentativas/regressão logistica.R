#Contruir uma regressão
#r versão 4.4.2


#limpar a base do R
rm(list=ls(all=TRUE))

#Para visualização de valores brutos
aviso <- getOption("warn")
options(warn=1)
options(scipen = 999)
options(warn=aviso)
rm (aviso)

#Carregar pacotes, pacotes já foram anteriormente instalados
library(convey)
library(SIPDIBGE)
library(srvyr)
library(PNADcIBGE)
library(survey)


#carregar dados vou separar minhas variáveis
variaveis_example <- c("UF","V2007", "V20081","V20082","V2010","V4009","V4014","V4019","V4022","V4025","V4026","V4027","V4029","V4030","V4035","V4036","V4040","V4097","VD3004","VD3005","VD4001","VD4002","VD4003","VD4007","VD4008","VD4009","VD4010","VD4014","VD4020","VD4031","VD4035","VD5004","VD5005")
dados2023 <- get_pnadc(year = 2023, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = variaveis_example)

#confirmar classificação do design amostral
class(dados2023)

#regressão logística - probabilidade de ser sindicalizado com base no sexo
sindlog <- svyglm(
  V4097 == "Sim" ~ V2007 + V2010, 
  design = dados2023,
  family = quasibinomial()
)

#visualizar os dados de desvio padrão e dalores p
summary(sindlog)

#coeficiente
exp(coef(sindlog))

#diagnostico do modelo
predict(sindlog, type = "response")
