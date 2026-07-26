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

options(scipen = 999)


#subir o dicionário das variáveis
meudicio <- read.csv(file = "dicionario_variaveis2023.csv", stringsAsFactors = FALSE)

############################################################
#Instalar pacotes
install.packages("convey")
install.packages("srvyr")
install.packages("grid")
install.packages("Matrix")
install.packages("survival")
install.packages("survey")
install.packages("ggplot2")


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

###########################################
#DICIONÁRIO
# UF	Unidade da Federação
#V2007	Sexo
#V2009	Idade do morador na data de referência
#V2010	Cor ou raça
#V4009	Quantos trabalhos ... tinha na semana de ... a ... (semana de referência ?
#V4014	Esse trabalho era na área:
#V4019	Esse negócio/empresa era registrado no Cadastro Nacional da Pessoa Jurídica - CNPJ?
#V4022	Então onde ... exercia normalmente esse trabalho ?
#V4025	Nesse trabalho, ... era contratado(a) como empregado temporário ?
#V4026	Na semana de ... a ... (semana de referência), ... era contratado(a) somente por pessoa responsável pelo negócio/empresa em que trabalhava ?
#V4027	Na semana de ... a ... (semana de referência) era contratado(a) somente por intermediário (empresa empreiteira, empreiteiro, "gato", etc.) ?
#V4029	Nesse trabalho, ... tinha carteira de trabalho assinada ?
#V4040	Até o dia ... (último dia da semana de referência) fazia quanto tempo que ... estava nesse trabalho ?
#V4097	Sindicato
#VD3004	Nível de instrução mais elevado alcançado (pessoas de 5 anos ou mais de idade) padronizado para o Ensino fundamental com duração de 9 anos
#VD3005	Anos de estudo (pessoas de 5 anos ou mais de idade) padronizado para o Ensino fundamental com duração de 9 anos
#VD4001	Condição em relação à força de trabalho na semana de referência para pessoas de 14 anos ou mais de idade
#VD4002	Pessoa ocupada ou não
#VD4003	Força de trabalho potencial para pessoas de 14 anos ou mais de idade
#VD4007	Posição na ocupação no trabalho principal da semana de referência para pessoas de 14 anos ou mais de idade
#VD4008	Posição na ocupação no trabalho principal da semana de referência para pessoas de 14 anos ou mais de idade (com subcategorias de empregados)
#VD4009	Posição na ocupação e categoria do emprego do trabalho principal da semana de referência para pessoas de 14 anos ou mais de idade
#VD4010	Grupamentos de atividade principal do empreendimento do trabalho principal da semana de referência para pessoas de 14 anos ou mais de idade
#VD4014	Faixa das horas efetivamente trabalhadas na semana de referência em todos os trabalhos  para pessoas de 14 anos ou mais de idade
#VD4020	Rendimento mensal efetivo de todos os trabalhos para pessoas de 14 anos ou mais de idade (apenas para pessoas que receberam em dinheiro, produtos ou mercadorias em qualquer trabalho)
#VD4035	Horas efetivamente trabalhadas na semana de referência em todos os trabalhos para pessoas de 14 anos ou mais de idade



#criar objeto com as variáveis de interesse
var2023 <- c("UF", "V2007", "V2009", "V2010", "V4009", "V4014", "V4019",  "V4022", "V4025", "V4026", "V4027", "V4029", "V4040", "V4097", "VD3004", "VD3005", "VD4001", "VD4002", "VD4003", "VD4007","VD4008", "VD4009", "VD4010", "VD4014", "VD4020", "VD4035")

#criar plano amostral
dados_pnad <- get_pnadc(year = 2023, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = var2023)

class(dados_pnad)
#[1] "svyrep.design"


############################################
#fazer separação de rendimento efetivo e nível da instrução
rend_mendio <- svyby(
  ~VD4020, 
  ~VD3004,
  design = dados_pnad,
  FUN = svymean,
  na.rm=T
)
rend_mendio


#rendimento total por nível de instrução
rend_total <- svyby(
  ~VD4020, 
  ~VD3004,
  design = dados_pnad,
  FUN = svytotal,
  na.rm=T
)
rend_total

#GRAFICO DE VERTICAIS
ggplot(as.data.frame(rend_mendio), aes(x=VD4020, y=VD3004))+
  geom_col(fill = "steelblue")+
  labs(title = "Rendimento Médio por Faixa de Instrução",
    x= "Rendimento Médio (R$)",
    y= "Nível de Instrução"
  )

#base de dados filtrada em pessoas ocupadas e seu nível de instrução


#regressão linear nível de escolaridade sobre o recebimento efetivo
modeloLin <- svyglm(formula=VD4020~VD3004, design=dados_pnad)
summary(object=modeloLin)

#regressão linear nível de escolaridade sobre a sindicalização
modeloLin_sind <- svyglm(formula=VD4020~V4097, design=dados_pnad)
summary(object=modeloLin_sind)


#Taxa de sindicalização
txsind <- svyratio(numerator=~(V4097=="Sim"), denominator=~(VD4002=="Pessoas ocupadas"), design=dados_pnad, na.rm=TRUE)
txsind


#total de trabalhadores e de ocupação
totalracatrab <- svytotal(x=~V2010+VD4008, design=dados_pnad, na.rm=TRUE)
totalracatrab


#total de interação entre raça e ocupação
total_interacao <- svytotal(~interaction(V2010, VD4008), design = dados_pnad, na.rm = TRUE)
total_interacao

#transformando em DF
df_interacao <- as.data.frame(total_interacao)
df_interacao$grupo <- rownames(df_interacao)
rownames(df_interacao) <- NULL

#abrindo pacote
library(tidyr)

#confirmando no df os nomes do grupo
df_interacao_sep <- separate(df_interacao, grupo, into = c("raca", "ocupacao"), sep = "\\.")

#realizando proporcionalidade de raças e interação
df_prop <- df_interacao_sep %>%
  group_by(raca) %>%
  mutate(proporcao = total / sum(total)) %>%
  ungroup()

#abrindo pacote
library(ggplot2)

#gerando grafico de porporcionalidade
ggplot(df_prop, aes(x = ocupacao, y = proporcao, fill = raca)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(title = "Distribuição de posições ocupadas por raça",
       y = "Proporção dentro da raça",
       x = "Posição na ocupação")
