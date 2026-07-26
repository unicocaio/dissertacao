# tx de sindicalização - 2012 a 2023 brasil e rs e plot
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
library(readr)
library(dplyr)
library(purrr)
library(rlang)
library(patchwork)
library(ggplot2)
library(ipeaplot) #cores ipea: Blue','Green','Orange','Pink','Green-Blue','Green-Blue-White','Red-Blue','Red-Blue-White','Orange-Blue','Orange-Blue-White', 'Viridis','Inferno','Magma','Plasma','Cividis'

library(abjData)
library(geobr)


#juntar todos os dados de 2012-2023
dados_2012 <- read_csv("txsind_2012.csv") %>% mutate(ano = 2012)
dados_2013 <- read_csv("txsind_2013.csv") %>% mutate(ano = 2013)
dados_2014 <- read_csv("txsind_2014.csv") %>% mutate(ano = 2014)
dados_2015 <- read_csv("txsind_2015.csv") %>% mutate(ano = 2015)
dados_2016 <- read_csv("txsind_2016.csv") %>% mutate(ano = 2016)
dados_2017 <- read_csv("txsind_2017.csv") %>% mutate(ano = 2017)
dados_2018 <- read_csv("txsind_2018.csv") %>% mutate(ano = 2018)
dados_2019 <- read_csv("txsind_2019.csv") %>% mutate(ano = 2019)
dados_2022 <- read_csv("txsind_2022.csv") %>% mutate(ano = 2022)
dados_2023 <- read_csv("txsind_2023.csv") %>% mutate(ano = 2023)

# Junta tudo em um só
dados_completos <- bind_rows(
  dados_2012, dados_2013, dados_2014, dados_2015, dados_2016,
  dados_2017, dados_2018, dados_2019, dados_2022, dados_2023
)

#================= CORRIGIR COLUNA DE TX SIND ==================  
# Lista dos anos dos arquivos
anos <- c(2012:2019, 2022, 2023)

# Leitura e combinação automática dos arquivos
dados_completos <- map_dfr(anos, function(ano) {

# Lê o arquivo
df <- read_csv(paste0("txsind_", ano, ".csv"))
  
# Identifica a coluna com a taxa sindical do ano
nome_coluna_antiga <- names(df)[grepl(paste0(ano), names(df))]
  
# Renomeia a coluna para tx_sind e adiciona o ano
df_renomeado <- df %>%
    rename(tx_sind = !!sym(nome_coluna_antiga)) %>%
    mutate(ano = ano)
  
  return(df_renomeado)
})

#=================== APAGAR UMA COLUNA ==========================
dados_completos$`se.I(V4097 == "Sim")/I(VD4002 == "Pessoas ocupadas")` <- NULL



#gerar um arquivo .csv
write.csv(dados_completos, "dados_completos.csv", row.names = FALSE)



#============== GERAR PLOT
ggplot() +
  geom_col(data = dados_barras, # Barras Brasil e RS
           aes(x = ano, y = tx_sind, fill = vars),
           position = position_dodge(width = 0.8),
           width = 0.7,
           alpha = 0.8) +
  scale_fill_ipea(palette = "Green") +
  geom_line(data = dados_linhas, # Linhas para setores
            aes(x = ano, y = tx_sind, color = vars, group = vars),
            size = 1) +
  geom_point(data = dados_linhas,
             aes(x = ano, y = tx_sind, color = vars, group = vars),
             size = 2) +
  scale_color_ipea(palette = "Orange-Blue") +
  labs(title = "Taxa de sindicalização: Brasil e RS (barras) e setores (linhas)", # Eixos e legendas
       x = "Ano",
       y = "Taxa de sindicalização",
       fill = "Local",
       color = "Setor") +
  coord_cartesian(ylim = c(0, 0.45)) +
  theme_ipea() + # Tema do IPEA
  theme( # Ajuste de legendas e tema
    legend.position = "right",
    axis.text.x = element_text(size = 8),
    axis.title.x = element_text(size = 10))
  

