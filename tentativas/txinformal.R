# tx de informalidade e rendimento - 2025 brasil e estados
# souzcaio151@gmail.com
# r 4.5.1
# 12.08.2025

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


#=================== TEM QUE EXTRAIR
df <- dados2025$variables
class(df) #confirmar se a classe do objeto retornou "[1] 'data.frame'"



#================== Filtrar dentro da variável V4012 E V4019 os PJs sem CNPJ
filtro_pjs <- df %>%
  filter(V4012 %in% c("Empregador", "Conta própria") & V4019 == "Não")


filtro_clt_sempj <- df %>%
  filter(VD4009 %in% c(
    "Empregado no setor privado sem carteira de trabalho assinada",
    "Trabalhador doméstico sem carteira de trabalho assinada",
    "Trabalhador familiar auxiliar"
  ))

table(df$VD4002, useNA = "ifany")

table(filtro_clt_sempj$VD4009, useNA = "ifany")


#===================

txinformal_clt <- svyratio(numerator=~(VD4009=="Empregado no setor privado sem carteira de trabalho assinada"), denominator=~(V4012=="Empregado do setor privado"), design=dados2025, na.rm=TRUE)


txinf_ufclt <- svyby(
  formula = ~I(VD4009=="Empregado no setor privado sem carteira de trabalho assinada"),
  by = ~UF,  # ou a variável que representa estado (verifique nome correto: UF, UF, etc.)
  denominator = ~I(V4012=="Empregado do setor privado"),
  design = dados2025,
  FUN = svyratio,
  na.rm = TRUE
)
txinf_ufclt
# Ajustar nome da coluna
txinf_ufclt <- txinf_ufclt %>%
  rename(taxa_informalidade = `I(VD4009 == "Empregado no setor privado sem carteira de trabalho assinada")/I(V4012 == "Empregado do setor privado")`) #deu certo

#carregar mapa do brasil
mapa_ufs <- read_state(code_state = "all", year = 2020)

#juntar mapas e informações
mapa_com_dados <- left_join(mapa_ufs, txinf_ufclt, by = c("name_state" = "UF"))

#deixar todas as letrar minisculas
library(stringi)

txinf_ufclt <- txinf_ufclt %>%
  mutate(UF = stri_trans_general(str_to_lower(str_trim(UF)), "Latin-ASCII"))

mapa_ufs <- mapa_ufs %>%
  mutate(name_state = stri_trans_general(str_to_lower(str_trim(name_state)), "Latin-ASCII"))

# atualizar
mapa_com_dados <- left_join(mapa_ufs, txinf_ufclt, by = c("name_state" = "UF"))

#carregar mapa
mapa_v1 <- ggplot(mapa_com_dados) +
  geom_sf(aes(fill = taxa_informalidade), color = "white") +
  scale_fill_viridis_c(option = "C", labels = scales::percent_format(accuracy = 0.1)) +
  labs(title = "Taxa de sindicalização por estado (PNADc)",
       subtitle = "Dados da PNAD Contínua Anual",
       fill = "Taxa de sindicalização") +
  theme_economist()#deu certo
mapa_v1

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
    subtitle = "Empregado no setor privado sem carteira de trabalho assinada",
    fill = "Taxa de Informalidade (%)",
    caption = "Fonte: PNAD Contínua/IBGE (1º Trimestre/2025)"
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
round(media_taxa, digits = 4)

#salvar
ggsave( 
  filename = "graficos/txinformal_2025_empregoclt.png", 
  plot = mapa_v2, 
  width = 7, 
  height = 5, 
  dpi = 500 #qualidade, quanto maior melhor - porém mais espaço ocupado
)


#============ RENDIMENTO COM CARTEIRA DE TRABALHO
filtro_rendcomclt <- subset(dados2025,
                        VD4009 == "Empregado no setor privado com carteira de trabalho assinada", na.rm = TRUE)

renda_uf_carteira <- svyby(
  ~VD4020, 
  ~UF, 
  design = filtro_rendcomclt, 
  svymean, 
  na.rm = TRUE
)

renda_uf_carteira

# Ajustar nome da coluna
renda_uf_carteira <- renda_uf_carteira %>%
  rename(rendimento_medio = "VD4020") #deu certo

#carregar mapa do brasil
mapa_ufs <- read_state(code_state = "all", year = 2020)

#juntar mapas e informações
mapa_dados <- left_join(mapa_ufs, renda_uf_carteira, by = c("name_state" = "UF"))

#deixar todas as letrar minisculas
library(stringi)

renda_uf_carteira <- renda_uf_carteira %>%
  mutate(UF = stri_trans_general(str_to_lower(str_trim(UF)), "Latin-ASCII"))

mapa_ufs <- mapa_ufs %>%
  mutate(name_state = stri_trans_general(str_to_lower(str_trim(name_state)), "Latin-ASCII"))

# atualizar
mapa_dados <- left_join(mapa_ufs, renda_uf_carteira, by = c("name_state" = "UF"))

#carregar mapa
mapa_v1 <- ggplot(mapa_dados) +
  geom_sf(aes(fill = rendimento_medio), color = "white") +
  scale_fill_viridis_c(option = "C", labels = scales::percent_format(accuracy = 0.1)) +
  labs(title = "Rendimento Médio por estado (PNADc)",
       subtitle = "Dados da PNAD Contínua Anual",
       fill = "Rendimento Médio") +
  theme_economist()#deu certo
mapa_v1

#mapa corrigido
mapa_v2_rendclt <- ggplot(mapa_dados) +
  geom_sf(aes(fill = rendimento_medio), color = "white") +
  scale_fill_viridis_c(
    option = "D",
    labels = scales::label_number(
      accuracy = 1,
      big.mark = ".",
      decimal.mark = ",",
      prefix = "R$ "
    ),
    name = "Rendimento Médio"
  ) +
  labs(
    title = "Rendimento Médio por estado",
    subtitle = "Empregado no setor privado com carteira de trabalho assinada",
    fill = "Rendimento Médio (R$)",
    caption = "Fonte: PNAD Contínua/IBGE (1º Trimestre/2025)"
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


mapa_v2_rendclt

#salvar
ggsave( 
  filename = "graficos/rendmedio_2025_empregoclt.png", 
  plot = mapa_v2_rendclt, 
  width = 7, 
  height = 5, 
  dpi = 500 #qualidade, quanto maior melhor - porém mais espaço ocupado
)


#============ RENDIMENTO SEM CARTEIRA DE TRABALHO
filtro_rendsemclt <- subset(dados2025,
                            VD4009 == "Empregado no setor privado sem carteira de trabalho assinada", na.rm = TRUE)

rendasemclt <- svyby(
  ~VD4020, 
  ~UF, 
  design = filtro_rendsemclt, 
  svymean, 
  na.rm = TRUE
)

rendasemclt

# Ajustar nome da coluna
rendasemclt <- rendasemclt %>%
  rename(rendimento_medio = "VD4020") #deu certo

#carregar mapa do brasil
mapa_ufs <- read_state(code_state = "all", year = 2020)

#juntar mapas e informações
mapadados <- left_join(mapa_ufs, rendasemclt, by = c("name_state" = "UF"))

#deixar todas as letrar minisculas
library(stringr)

rendasemclt <- rendasemclt %>%
  mutate(UF = stri_trans_general(str_to_lower(str_trim(UF)), "Latin-ASCII"))

mapa_ufs <- mapa_ufs %>%
  mutate(name_state = stri_trans_general(str_to_lower(str_trim(name_state)), "Latin-ASCII"))

# atualizar
mapadados <- left_join(mapa_ufs, rendasemclt, by = c("name_state" = "UF"))

#carregar mapa
mapa_v1_semclt <- ggplot(mapadados) +
  geom_sf(aes(fill = rendimento_medio), color = "white") +
  scale_fill_viridis_c(option = "C", labels = scales::percent_format(accuracy = 0.1)) +
  labs(title = "Rendimento Médio por estado (PNADc)",
       subtitle = "Dados da PNAD Contínua Anual",
       fill = "Rendimento Médio") +
  theme_economist()#deu certo
mapa_v1_semclt

#mapa corrigido
mapa_v2_rendsemclt <- ggplot(mapadados) +
  geom_sf(aes(fill = rendimento_medio), color = "white") +
  scale_fill_viridis_c(
    option = "D",
    labels = scales::label_number(
      accuracy = 1,
      big.mark = ".",
      decimal.mark = ",",
      prefix = "R$ "
    ),
    name = "Rendimento Médio"
  ) +
  labs(
    title = "Rendimento Médio por estado",
    subtitle = "Empregado no setor privado sem carteira de trabalho assinada",
    fill = "Rendimento Médio (R$)",
    caption = "Fonte: PNAD Contínua/IBGE (1º Trimestre/2025)"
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


mapa_v2_rendsemclt

#salvar
ggsave( 
  filename = "graficos/rendmedio_2025_empregosemclt.png", 
  plot = mapa_v2_rendsemclt, 
  width = 7, 
  height = 5, 
  dpi = 500 #qualidade, quanto maior melhor - porém mais espaço ocupado
)



