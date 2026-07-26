#---
#title: "Relatório de Regressão - Instrução e Rendimento"
#author: Caio Tito (@unicocaio)
#Versão do R: 4.4.2
#---

#limpar a base do R
rm(list=ls(all=TRUE))

#Para visualização de valores brutos
aviso <- getOption("warn")
options(warn=1)
options(scipen = 999)
options(warn=aviso)
rm (aviso)

#Carregar pacotes
library(PNADcIBGE)
library(convey)
library(srvyr)
library(grid)
library(Matrix)
library(survival)
library(survey)
library(ggplot2)
library(rmarkdown)


#criar objeto com as variáveis de interesse
var2023 <- c("UF", "V2007", "V2009", "V2010", "V4029", "VD3004", "VD4001", "VD4002", "VD4007","VD4009", "VD4020")

#criar plano amostral
dados_pnad <- get_pnadc(year = 2023, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = var2023)

#confirmar a configuração do plano amostral, o retorno tem que ser #[1] "svyrep.design"
class(dados_pnad)

#Rendimento médio por nível de instrução
rend_mendio <- svyby(
  ~VD4020, #variável de rendimento efetivo
  ~VD3004, #variável de instrução
  design = dados_pnad,
  FUN = svymean,
  na.rm=T
)

#gráfico de colunas horizontais 
ggplot(as.data.frame(rend_medio), aes(x=VD4020, y=VD3004))+
  geom_col(fill = "steelblue")+
  labs(title = "Rendimento Médio por Faixa de Instrução",
       x= "Rendimento Médio (R$)",
       y= "Nível de Instrução"
  )

#regressão linear nível de escolaridade sobre o recebimento efetivo
modeloLin <- svyglm(formula=VD4020~VD3004, design=dados_pnad)
summary(object=modeloLin)


