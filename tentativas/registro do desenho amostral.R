#novos projetos com variáveis para melhor o desenho
#r versão> 4.4.2


#limpar a base do R
rm(list=ls(all=TRUE))

#Para visualização de valores brutos
aviso <- getOption("warn")
options(warn=1)
options(scipen = 999)
options(warn=aviso)
rm (aviso)

#subir o dicionário das variáveis
meudicio <- read.csv(file = "dicionario_variaveis2023.csv", stringsAsFactors = FALSE)

############################################################
#Carregar pacotes, pacotes já foram anteriormente instalados
library(PNADcIBGE)
library(convey)
library(SIPDIBGE)
library(srvyr)
library(grid)
library(Matrix)
library(survival)
library(survey)

###########################################
#criar objeto com as variáveis de interesse
var2023 <- c("UF", "V2007", "V2009", "V2010", "V4009", "V4014", "V4019",  "V4022", "V4025", "V4026", "V4027", "V4029", "V4040", "V4097", "VD3004", "VD3005", "VD4001", "VD4002", "VD4003", "VD4007","VD4008", "VD4009", "VD4010", "VD4014", "VD4020", "VD4035")

#criar plano amostral
dados_pnad <- get_pnadc(year = 2023, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = var2023)

class(dados_pnad)
#[1] "svyrep.design"


############################################
#taxa de desocupação
txdesocup <- svyratio(numerator=~(VD4002=="Pessoas desocupadas"), denominator=~(VD4001=="Pessoas na força de trabalho"), design=dados_pnad, na.rm=TRUE)
txdesocup

#regressão linear multivariada
modeloLin <- svyglm(formula=VD4020~VD3004+V2010+V2009, design=dados_pnad)
summary(object=modeloLin)


#regressão logísitica (corrigir ainda)
modeloLog <- svyglm(formula=V3007~V2007+V2010+V2009, design=dados_pnad, family="binomial")


#estimação de dominio: nível de instrução de homens, pardos maiores de 30 anos.
nivelinstrHP30 <- svymean(x=~VD3004, design=subset(dados_pnad, V2007=="Homem" & V2010=="Parda" & V2009>30), na.rm=TRUE)
nivelinstrHP30

#estimação de dominio: nível de instrução de homens, brancos, maiores de 30 anos.
nivelinstrHB30 <- svymean(x=~VD3004, design=subset(dados_pnad, V2007=="Homem" & V2010=="Branca" & V2009>30), na.rm=TRUE)
nivelinstrHB30

#########################################
#calcular o total de pessoas em seus locais de trabalho
localtrab <- svytotal(~V4022, design = dados_pnad, na.rm=T)
localtrab

#filtrar apenas por CLT e o seu local de trbalho
cltlocaltrab <- svytotal(~(V4029 == "Sim") + V4022, design = dados_pnad, na.rm=T)
cltlocaltrab

########################################
#total de sindicalizados por setor
sindsetor <- svytotal (~(V4097 == "Sim")+ VD4010, design = dados_pnad, na.rm=T)
sindsetor