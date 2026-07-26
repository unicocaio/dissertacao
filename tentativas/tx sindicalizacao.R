#tx de sindicalização
#souzcaio151
#r 4.5.0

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
txsind <- svyratio(numerator=~(V4097=="Sim"), denominator=~(VD4002=="Pessoas ocupadas"), design=dados2023, na.rm=TRUE)
txsind


# Calcular a taxa de sindicalização por setor (VD4010)
#total de pessoas sindicalizadas no setor, filtrada por pessoas ocupadas
totaissetores <- svytotal(x=~VD4010, design=subset(dados2023, V4097=="Sim" & VD4002=="Pessoas ocupadas" ), na.rm=TRUE)
totaissetores

#total de pessoas ocupadas em cada setor
totalsetor <- svytotal(x=~VD4010, design=subset(dados2023, VD4002=="Pessoas ocupadas" ), na.rm=TRUE)
totalsetor

###########################################
#Rendimento médio por nível de instrução
rend_mendio <- svyby(
  ~VD4020, #variável de rendimento efetivo
  ~VD3004, #variável de instrução
  design = dados2023,
  FUN = svymean,
  na.rm=T
)

rend_mendio



#gráfico de colunas horizontais 
ggplot(as.data.frame(rend_mendio), aes(x=VD4020, y=VD3004))+
  geom_col(fill = "steelblue")+
  theme_economist() +
  labs(title = "Rendimento Médio por Faixa de Instrução",
       subtitle = "Dados da PNAD Contínua Anual",
       caption = "Fonte dos dados: SIDRA/IBGE.",
       color = "Estado",
       x= "Rendimento Médio (R$)",
       y= "Nível de Instrução"
  )

###############
#regressão linear nível de escolaridade sobre o recebimento efetivo
modeloLin <- svyglm(formula=VD4020~VD3004, design=dados2023)
summary(object=modeloLin)

modeloLin



######################
# Normalizando nomes para evitar erro na junção
renda_media_estado <- renda_media_estado %>%
  mutate(UF = stri_trans_general(UF, "Latin-ASCII") |> tolower() |> trimws())

mapa_estados <- mapa_estados %>%
  mutate(name_state = stri_trans_general(name_state, "Latin-ASCII") |> tolower() |> trimws())

# Junção
mapa_dados <- left_join(mapa_estados, renda_media_estado, by = c("name_state" = "UF"))



library(ggplot2)

# Criar o mapa
ggplot(mapa_dados) +
  geom_sf(aes(fill = VD4020)) +
  scale_fill_viridis_c(option = "plasma", name = "Renda Média (R$)") +
  labs(title = "Renda Média de Trabalhadores Sem Carteira Assinada no Setor Privado por Estado",
       subtitle = "Fonte: PNAD Contínua - IBGE") +
  theme_minimal()


####################
#tentativa tx de sindicalização por estado (uf)
tx_sind_uf <- svyby(
  formula = ~I(V4097 == "Sim"),
  by = ~UF,  # ou a variável que representa estado (verifique nome correto: UF, UF, etc.)
  denominator = ~I(VD4002 == "Pessoas ocupadas"),
  design = dados2023,
  FUN = svyratio,
  na.rm = TRUE
)

# Ajustar nome da coluna
tx_sind_uf <- tx_sind_uf %>%
  rename(taxa_sindical = `I(V4097 == "Sim")/I(VD4002 == "Pessoas ocupadas")`) #deu certo

#carregar mapa do brasil
mapa_ufs <- read_state(code_state = "all", year = 2020)

#juntar mapas e informações
mapa_com_dados <- left_join(mapa_ufs, tx_sind_uf, by = c("name_state" = "UF"))

ggplot(mapa_com_dados) +
  geom_sf(aes(fill = taxa_sindical), color = "white") +
  scale_fill_viridis_c(option = "C", labels = scales::percent_format(accuracy = 0.1)) +
  labs(title = "Taxa de sindicalização por estado (PNADc)",
       subtitle = "Dados da PNAD Contínua Anual",
       fill = "Taxa de sindicalização") +
  theme_economist()
#alguns nomes de estados estão incorretos, preciso corrigir

library(stringi)
library(dplyr)

tx_sind_uf <- tx_sind_uf %>%
  mutate(UF = stri_trans_general(as.character(UF), "Latin-ASCII"))

mapa_ufs <- mapa_ufs %>%
  mutate(name_state = stri_trans_general(as.character(name_state), "Latin-ASCII"))

mapa_com_dados <- left_join(mapa_ufs, tx_sind_uf, by = c("name_state" = "UF"))

ggplot(mapa_com_dados) +
  geom_sf(aes(fill = taxa_sindical), color = "white") +
  scale_fill_viridis_c(option = "C", labels = scales::percent_format(accuracy = 0.1)) +
  labs(title = "Taxa de sindicalização por estado (PNADc)",
       subtitle = "Dados da PNAD Contínua Anual",
       fill = "Taxa de sindicalização") +
  theme_economist() #alguns estados com nomes extensos não carregaram, novamente correção dos nomes



#deixar todas as letrar minisculas
library(stringr)

tx_sind_uf <- tx_sind_uf %>%
  mutate(UF = str_to_lower(str_trim(UF)))

mapa_ufs <- mapa_ufs %>%
  mutate(name_state = str_to_lower(str_trim(name_state)))

#atualizar
mapa_com_dados <- left_join(mapa_ufs, tx_sind_uf, by = c("name_state" = "UF"))

#carregar mapa
mapa_v1 <- ggplot(mapa_com_dados) +
  geom_sf(aes(fill = taxa_sindical), color = "white") +
  scale_fill_viridis_c(option = "C", labels = scales::percent_format(accuracy = 0.1)) +
  labs(title = "Taxa de sindicalização por estado (PNADc)",
       subtitle = "Dados da PNAD Contínua Anual",
       fill = "Taxa de sindicalização") +
  theme_economist()#deu certo

#mapa corrigido
mapa_v2 <- ggplot(mapa_com_dados) +
  geom_sf(aes(fill = taxa_sindical), color = "white") +
  scale_fill_viridis_c(
    option = "D",
    labels = scales::label_percent(accuracy = 0.1, decimal.mark = ","),
    name = "Taxa de sindicalização"
  ) +
  labs(
    title = "Taxa de sindicalização por estado",
    subtitle = "População ocupada - PNAD Contínua Anual (IBGE)",
    fill = "Sindicalização (%)"
  ) +
  theme_economist() +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10),
    legend.key.width = unit(2, "cm"),
    legend.key.height = unit(0.4, "cm")
  ) +
  guides(fill = guide_colorbar(title.position = "top"))


mapa_v2

#salvar
fs::dir_create("graficos/")
ggsave( 
  filename = "graficos/grafico_customizado.png", 
  plot = mapa_v2, 
  width = 7, 
  height = 5, 
  dpi = 300 #qualidade, quanto maior melhor - porém mais espaço ocupado
)

################
FREQUÊNCIA DE SEXO EM CARGOS
freqCargoSexo <- svyby(formula=~V2007, by=~VD4011, design=dados2023, FUN=svymean, na.rm=TRUE)
freqCargosexo


#FREQUÊNCIA DE RAÇA
freqCargoRaca <- svyby(formula=~V2010, by=~VD4011, design=dados2023, FUN=svymean, na.rm=TRUE)
freqCargoRaca


#FREQUÊNCIA DE RAÇA
freqRacaCargo <- svyby(formula=~VD4011, by=~V2010, design=dados2023, FUN=svymean, na.rm=TRUE)
freqRacaCargo

