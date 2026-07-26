# tx de sindicalização - 2022 brasil e rs
# souzcaio151
# r 4.5.1
# 06.08.2025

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
var2022 <- c("UF", "V2007", "V2009", "V2010", "V4009", "V4014", "V4019",  "V4022", "V4025", "V4026", "V4027", "V4029", "V4040", "V4097", "VD3004", "VD3005", "VD4001", "VD4002", "VD4003", "VD4007","VD4008", "VD4009", "VD4010", "VD4014", "VD4020", "VD4035")


#criar plano amostral
dados2022 <- get_pnadc(year = 2022, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = var2022)

class(dados2022)
#[1] "svyrep.design"

#================= Taxa de sindicalização - Brasil =====================
txsind_brasil_2022 <- svyratio(numerator=~(V4097=="Sim"), denominator=~(VD4002=="Pessoas ocupadas"), design=dados2022, na.rm=TRUE)
txsind_brasil_2022
# 0.09334483


#================ Amostra para o RS ===================================
#fechar a amostra para uf
amostra_uf <- subset(dados2022, 
                     UF == "Rio Grande do Sul"    # uf
)


#============= Taxa de Sindicalização - RS ============================
txsind_rs_2022 <- svyratio(numerator=~(V4097=="Sim"), denominator=~(VD4002=="Pessoas ocupadas"), design = amostra_uf, na.rm=TRUE)
txsind_rs_2022
# 0.1369216

#============== Taxa de Sindicalização - Setores ==========
#tx de sindicalização por setor (uf) com filtro no RS
tx_sind_SETORES_2022 <- svyby(
  formula = ~I(V4097 == "Sim"),
  by = ~VD4010,
  denominator = ~I(VD4002 == "Pessoas ocupadas"),
  design = amostra_uf, #filtro do RS  
  FUN = svyratio,
  na.rm = TRUE
)

tx_sind_SETORES_2022 #deu certo



#criar um df do resultado de rx dos setores
df_resultado <- as.data.frame(tx_sind_SETORES_2022)

#alterar nomes das colunas
colnames(df_resultado)[colnames(df_resultado) == 'I(V4097 == "Sim")/I(VD4002 == "Pessoas ocupadas")'] <- "tx_sind_2022"
colnames(df_resultado)[colnames(df_resultado) == "VD4010"] <- "vars"

#criar linha a tx do brasil
nova_linha <- data.frame(vars = "Brasil", tx_sind_2022 = 0.09334483)

#adicionar linha da tx brasil
df_resultado <- bind_rows(df_resultado, nova_linha)

#criar linha tx do rs
nova_linha <- data.frame(vars = "RS", tx_sind_2022 = 0.1369216)
df_resultado <- bind_rows(df_resultado, nova_linha)

#alterar o nome do df
txsind_2022 <- df_resultado


#gerar um arquivo .csv
write.csv(txsind_2022, "txsind_2022.csv", row.names = FALSE)
