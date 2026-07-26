# tx de sindicalização - 2024 brasil e rs
# souzcaio151
# r 4.5.1
# 28.04.2026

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
library(ggthemes)
library(geobr)
library(dplyr)

#criar objeto com as variáveis de interesse
var2025 <- c("UF", "V2007", "V2009", "V2010", "V4009", "V4014", "V4019",  "V4022", "V4025", "V4026", "V4027", "V4029", "V4040", "V4097", "VD3004", "VD3005", "VD4001", "VD4002", "VD4003", "VD4007","VD4008", "VD4009", "VD4010", "VD4014", "VD4020", "VD4035")


#criar plano amostral
dados2025 <- get_pnadc(year = 2025, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = var2025)
#não tem a V4097 (sindicatos)

class(dados2025)
#[1] "svyrep.design"


#================= Taxa de sindicalização - Brasil =====================
txsind_brasil_2025 <- svyratio(numerator=~(V4097=="Sim"), denominator=~(VD4002=="Pessoas ocupadas"), design=dados2024, na.rm=TRUE)
txsind_brasil_2025
# 0.09048524


#================ Amostra para o RS ===================================
#fechar a amostra para uf
amostra_uf <- subset(dados2024, 
                     UF == "Rio Grande do Sul"    # uf
)


#============= Taxa de Sindicalização - RS ============================
txsind_rs_2024 <- svyratio(numerator=~(V4097=="Sim"), denominator=~(VD4002=="Pessoas ocupadas"), design = amostra_uf, na.rm=TRUE)
txsind_rs_2024
#  0.1276576

#============== Taxa de Sindicalização - Setores ==========
#tx de sindicalização por setor (uf) com filtro no RS
tx_sind_SETORES_2024 <- svyby(
  formula = ~I(V4097 == "Sim"),
  by = ~VD4010,
  denominator = ~I(VD4002 == "Pessoas ocupadas"),
  design = amostra_uf, #filtro do RS  
  FUN = svyratio,
  na.rm = TRUE
)

tx_sind_SETORES_2024 #deu certo
