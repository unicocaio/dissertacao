# tx de sindicalização - 2023 brasil e rs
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
var2023 <- c("UF", "V2007", "V2009", "V2010", "V4009", "V4014", "V4019",  "V4022", "V4025", "V4026", "V4027", "V4029", "V4040", "V4097", "VD3004", "VD3005", "VD4001", "VD4002", "VD4003", "VD4007","VD4008", "VD4009", "VD4010", "VD4014", "VD4020", "VD4035")


#criar plano amostral
dados2023 <- get_pnadc(year = 2023, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = var2023)

class(dados2023)
#[1] "svyrep.design"

#Taxa de sindicalização
txsind_brasil_2023 <- svyratio(numerator=~(V4097=="Sim"), denominator=~(VD4002=="Pessoas ocupadas"), design=dados2023, na.rm=TRUE)
txsind_brasil_2023
# 0.08503096

#fechar a amostra para uf
amostra_uf <- subset(dados2023, 
    UF == "Rio Grande do Sul"    # Pessoa ocupada
)

txsind_rs_2023 <- svyratio(numerator=~(V4097=="Sim"), denominator=~(VD4002=="Pessoas ocupadas"), design = amostra_uf, na.rm=TRUE)
txsind_rs_2023
# 0.1262528

setores <- c("Agricultura, pecuária, produção florestal, pesca e aquicultura", "Indústria geral", "Construção", "Comércio, reparação de veículos automotores e motocicletas", "Transporte, armazenagem e correio", "Alojamento e alimentação", "Informação, comunicação e atividades financeiras, imobiliárias, profissionais e administrativas", "Administração pública, defesa e seguridade social", "Educação, saúde humana e serviços sociais", "Outros Serviços Serviços domésticos", "Atividades mal definidas")

#amostra para setores
amostra_agricultura <- subset(dados2023,
                          VD4010 == "Agricultura, pecuária, produção florestal, pesca e aquicultura" &  UF == "Rio Grande do Sul"
)

txsind_agricultura_2023 <- svyratio(numerator=~(V4097=="Sim"), denominator=~(VD4002=="Pessoas ocupadas"), design = amostra_agricultura, na.rm=TRUE)
txsind_agricultura_2023




#tx de sindicalização por setor (uf) com filtro no RS
tx_sind_SETORES_2023 <- svyby(
  formula = ~I(V4097 == "Sim"),
  by = ~VD4010,
  denominator = ~I(VD4002 == "Pessoas ocupadas"),
  design = amostra_uf, #filtro do RS
  FUN = svyratio,
  na.rm = TRUE
)

tx_sind_SETORES_2023 #deu certo

#criar um df do resultado de rx dos setores
df_resultado <- as.data.frame(tx_sind_SETORES_2023)

#alterar nomes das colunas
colnames(df_resultado)[colnames(df_resultado) == 'I(V4097 == "Sim")/I(VD4002 == "Pessoas ocupadas")'] <- "tx_sind_2023"
colnames(df_resultado)[colnames(df_resultado) == "VD4010"] <- "vars"

#criar linha a tx do brasil
nova_linha <- data.frame(vars = "Brasil", tx_sind_2023 = 0.08503096)

#adicionar linha da tx brasil
df_resultado <- bind_rows(df_resultado, nova_linha)

#criar linha tx do rs
nova_linha <- data.frame(vars = "RS", tx_sind_2023 = 0.1262528)
df_resultado <- bind_rows(df_resultado, nova_linha)

#alterar o nome do df
txsind_2023 <- df_resultado


#gerar um arquivo .csv
write.csv(txsind_2023, "txsind_2023.csv", row.names = FALSE)
