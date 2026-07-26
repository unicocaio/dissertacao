#caio tito
#salário de um trabalhador na formalidade e um sem estar formal
#r. 4.5.0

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

#criar objeto com as variáveis de interesse
var2023 <- c("UF", "V2007", "V2010", "V2007", "V4010", "V4012", "VD4002", "VD4007", "VD4009", "VD4020")

#criar plano amostral
dados2023 <- get_pnadc(year = 2023, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = var2023)

############Calcular médias#############

# Média de rendimento por posição na ocupação
svyby(~VD4020, ~V4012, dados2023, svymean, na.rm = TRUE)


# Média de rendimento por posição na ocupação
remuneracao_media <- svyby(~VD4020, ~VD4009, dados2023, svymean, na.rm = TRUE)
remuneracao_media

#gerando um data frame
renda_por_posicao_df <- as.data.frame(remuneracao_media)


######tentativa de apresentar renda média de trabalhadores sem e com carteira assinada pelo mapa do brasil

# Filtrar os dados para trabalhadores sem carteira assinada no setor privado
dados_filtrados <- subset(dados2023, VD4009 == "Empregado no setor privado sem carteira de trabalho assinada")

# Calcular a média de rendimento por estado
renda_media_estado <- svyby(~VD4020, ~UF, dados_filtrados, svymean, na.rm = TRUE)
renda_media_estado

library(geobr)
library(dplyr)

# Carregar o mapa dos estados
mapa_estados <- read_state(year = 2020)

# Verificar os nomes dos estados para correspondência
unique(mapa_estados$name_state)

# Supondo que renda_media_estado$UF contém os nomes dos estados correspondentes a mapa_estados$name_state
mapa_dados <- mapa_estados %>%
  left_join(renda_media_estado, by = c("name_state" = "UF"))

# Pacote necessário
library(stringi)

# Remover acentos dos nomes dos estados nas duas bases
renda_media_estado$UF <- stri_trans_general(renda_media_estado$UF, "Latin-ASCII")
mapa_estados$name_state <- stri_trans_general(mapa_estados$name_state, "Latin-ASCII")

# Agora o join deve funcionar corretamente
mapa_dados <- left_join(mapa_estados, renda_media_estado, by = c("name_state" = "UF"))

library(dplyr)
library(stringi)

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



