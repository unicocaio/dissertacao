# tx de desocupação - 2025 brasil e estados
# souzcaio151
# r 4.5.1
# 10.08.2025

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
vars2025 <- c("UF", "V2007", "V2009", "V2010", "V4012", "V4009", "V4014", "V4019",  "V4022", "V4025", "V4026", "V4027", "V4029", "V4040", "V4097", "VD3004", "VD3005", "VD4001", "VD4002", "VD4003", "VD4007","VD4008", "VD4009", "VD4010", "VD4014", "VD4020", "VD4035")


#criar plano amostral
dados2025 <- get_pnadc(year = 2025, quarter=1, labels= TRUE, deflator=TRUE, design=TRUE, vars = vars2025)


#taxa de desocupação BR
txdesocup <- svyratio(numerator=~(VD4002=="Pessoas desocupadas"), denominator=~(VD4001=="Pessoas na força de trabalho"), design=dados2025, na.rm=TRUE) #deu certo

txdesocup #deu certo


#tx de desocupação por UF
txdesocup_uf <- svyby(
  formula = ~I(VD4002=="Pessoas desocupadas"),
  by = ~UF,
  denominator = ~I(VD4001=="Pessoas na força de trabalho"),
  design = dados2025,
  FUN = svyratio,
  na.rm = TRUE
)

dados_dftxdesocup_uf <- as.data.frame(txdesocup_uf)


#======= FAZER MAPA

# Ajustar nome da coluna
txdesocup_uf <- txdesocup_uf %>%
  rename(taxa_informalidade = `I(VD4009 == "Empregado no setor privado sem carteira de trabalho assinada")/I(VD4002 == "Pessoas ocupadas")`) #deu certo

#carregar mapa do brasil
mapa_ufs <- read_state(code_state = "all", year = 2020)

#juntar mapas e informações
mapa_com_dados <- left_join(mapa_ufs, txdesocup_uf, by = c("name_state" = "UF"))

#deixar todas as letrar minisculas
library(stringr)

txdesocup_uf <- txdesocup_uf %>%
  mutate(UF = str_to_lower(str_trim(UF)))

mapa_ufs <- mapa_ufs %>%
  mutate(name_state = str_to_lower(str_trim(name_state)))

#atualizar
mapa_com_dados <- left_join(mapa_ufs, txdesocup_uf, by = c("name_state" = "UF"))

#carregar mapa
mapa_v1 <- ggplot(mapa_com_dados) +
  geom_sf(aes(fill = taxa_informalidade), color = "white") +
  scale_fill_viridis_c(option = "C", labels = scales::percent_format(accuracy = 0.1)) +
  labs(title = "Taxa de sindicalização por estado (PNADc)",
       subtitle = "Dados da PNAD Contínua Anual",
       fill = "Taxa de sindicalização") +
  theme_economist()#deu certo


#mapa corrigido
mapa_v2 <- ggplot(mapa_com_dados) +
  geom_sf(aes(fill = taxa_informalidade), color = "white") +
  scale_fill_viridis_c(
    option = "D",
    labels = scales::label_percent(accuracy = 0.1, decimal.mark = ","),
    name = "Taxa de Informalidade"
  ) +
  labs(
    title = "Taxa de informalidade por estado",
    subtitle = "Empregado no setor privado sem carteira de trabalho assinada - PNAD Contínua Anual (IBGE - 1º Trimestre/2025)",
    fill = "Taxa de Informalidade (%)"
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


# Encontrar estado(s) com maior e menor taxa
max_estado <- mapa_com_dados %>% filter(taxa_informalidade == max(taxa_informalidade, na.rm = TRUE))
min_estado <- mapa_com_dados %>% filter(taxa_informalidade == min(taxa_informalidade, na.rm = TRUE))

# Calcular média da taxa (ignorando NA)
media_taxa <- mean(mapa_com_dados$taxa_informalidade, na.rm = TRUE)


#salvar
ggsave( 
  filename = "graficos/txinformal_2025.png", 
  plot = mapa_v2, 
  width = 7, 
  height = 5, 
  dpi = 450 #qualidade, quanto maior melhor - porém mais espaço ocupado
)