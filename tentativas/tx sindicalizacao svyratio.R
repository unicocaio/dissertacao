#Contruir primeira tabela com as informações totais e proporcionais de 2023 sobre caracterísitcas adicionais do mercado de trabalho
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
dados_pnad <- get_pnadc(year = 2023, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = variaveis_example)


#filtrar entre pessoas sindicalizadas as ocupadas
dados_filtrados_design <- subset(dados_pnad, VD4002 == "Pessoas ocupadas" & V4097 == "Sim")

#total de pessoas sindicalizadas
total_sindizalidas <- svytotal(~VD4002, design = dados_filtrados_design)
print(total_sindizalidas)

#proporção de pessoas sindizalizadas
txsind <- svyratio (
  ~V4097 == "Sim",
  ~VD4002 == "Pessoas Ocupadas",
  design = dados_pnad, na.rm=TRUE
)
#não retornar com os dados 

