#teste de extração de variáveis na PNADc
#r versão 4.4.1


#limpar a base do R
rm(list=ls(all=TRUE))

#descrição do pacote da PNADc
packageDescription("PNADcIBGE")

#pacotes suplementares:convey, SIPDIBGE, srvyr

#Instalar pacotes suplementares
install.packages("convey")
install.packages("SIPDIBGE")
install.packages("srvyr")

#Carregar pacotes
library(convey)
library(SIPDIBGE)
library(srvyr)
library(PNADcIBGE)
library(survey)

#Para visualização de valores brutos
aviso <- getOption("warn")
options(warn=1)
options(scipen = 999)
options(warn=aviso)
rm (aviso)


#carregar dados vou separar minhas variáveis
variaveis_example <- c("UF", "V2001", "V2005", "V2007", "V2009", "V2010", "V3007", "VD3004", "VD4001", "VD4002", "VD4020", "VD4035")
dados_pnad <- get_pnadc(year = 2019, quarter = 2, labels= TRUE, deflator=TRUE, design=TRUE, vars = variaveis_example)

#obter o total e a médiaa da renda mensal efetiva para a amostra da base de coleta
sum(x = dados_pnad$VD4020, na.rm=TRUE) #total
mean(x = dados_pnad$VD4020, na.rm=TRUE) #média

#obter o total e a proporção de sexo para a amostra de coleta 
table(dados_pnad$V2007)
prop.table(table(dados_pnad$V2007))

---------------------------------------------
#utilizando o pacote survey
library(survey) 
gc()

#obtendo a soma e média
svytotal(x=~VD4020, design=dados_pnad, na.rm=TRUE)
svymean(x=~VD4020, design=dados_pnad, na.rm=TRUE)

#Obtendo o total e a proporção de sexo para a base com a incorporação do desenho amostral
svytotal(x=~V2007, design=dados_pnad, na.rm=TRUE)
svymean(x=~V2007, design=dados_pnad, na.rm=TRUE)

#obtendo proporção de pessoas ocupadas e desocupadas
svymean (x=~VD4002, design=dados_pnad, na.rm=TRUE)

#obtendo a taxa de desocupação das pessoas na força de trabalho
txdesocup <- svyratio(
  ~VD4002=="Pessoas desocupadas", 
  ~VD4001=="Pessoas na força de trabalho", 
  design=dados_pnad, na.rm=TRUE)

#obtendo o indice de coeficiente de variação da taxa obtida anteriormente
cv(object=txdesocup)
rm(txdesocup)


#obtedo a mediana e os quartis da renda mensal efetiva
svyquantile(x=~VD4020, design=dados_pnad, quantiles=c(0.25, 0.5, 0.75), ci=FALSE, na.rm=TRUE)

#Obtendo a média da renda mensal efetiva deflacionada



