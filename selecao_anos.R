# Seleção dos anos para estatística descritiva
# souzcaio151
# r 4.5.1
# 16.05.2026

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
library(dplyr)
library(knitr)
library(kableExtra)

# ============================================================
# TABELA 1 — Taxa de sindicalização nos anos selecionados
# Para encontrar a tx de sindicalização é necessário antes rodas os 11 anos da amostra
# ============================================================

# Passo 1 — Inserir os dados da planilha
dados_taxa <- data.frame(
  ano     = c(2012, 2013, 2014, 2015, 2016, 2017, 
              2018, 2019, 2022, 2023, 2024),
  tx_sind = c(23.73, 24.75, 22.87, 23.18, 20.78, 19.69,
              16.94, 14.55, 14.96, 14.22, 13.88)
)

# Passo 2 — Filtrar apenas os quatro anos selecionados
tabela1 <- dados_taxa %>%
  filter(ano %in% c(2013, 2018, 2022, 2024)) %>%
  mutate(
    # Variação em pp em relação a 2013 (pico)
    delta_pp = tx_sind - tx_sind[ano == 2013],
    
    # Critério de seleção do ano
    criterio = case_when(
      ano == 2013 ~ "Maior taxa observada",
      ano == 2018 ~ "Maior queda anual",
      ano == 2022 ~ "Única recuperação observada",
      ano == 2024 ~ "Menor taxa observada"
    ),
    
    # Formatação
    tx_fmt    = paste0(format(tx_sind, nsmall = 2), "%"),
    delta_fmt = ifelse(
      delta_pp == 0, "—",
      paste0(ifelse(delta_pp > 0, "+", ""), 
             format(round(delta_pp, 2), nsmall = 2), "pp")
    )
  )

# Passo 3 — Visualizar
cat("=== TABELA 1 — Taxa de sindicalização nos anos selecionados ===\n")
cat("Universo: trabalhadores celetistas do RS\n")
cat("Δ = variação em pontos percentuais em relação a 2013 (pico da série)\n\n")

tabela1 %>%
  select(ano, criterio, tx_fmt, delta_fmt) %>%
  rename(
    "Ano"          = ano,
    "Critério"     = criterio,
    "Taxa (%)"     = tx_fmt,
    "Δ vs 2013"    = delta_fmt
  ) %>%
  print()

# Passo 4 — Tabela formatada com kableExtra
tabela1 %>%
  select(ano, criterio, tx_fmt, delta_fmt) %>%
  rename(
    "Ano"       = ano,
    "Critério de seleção" = criterio,
    "Taxa de sindicalização" = tx_fmt,
    "Δ vs 2013 (pp)" = delta_fmt
  ) %>%
  kbl(
    caption  = "Tabela 1 — Taxa de filiação sindical no RS — anos selecionados",
    align    = c("c", "l", "c", "c"),
    booktabs = TRUE
  ) %>%
  kable_styling(
    bootstrap_options = c("striped", "hover", "condensed"),
    full_width        = TRUE,
    font_size         = 12
  ) %>%
  row_spec(1, bold = TRUE, color = "#0F6E56") %>%  # pico em verde
  row_spec(4, bold = TRUE, color = "#993C1D") %>%  # vale em vermelho
  footnote(
    general = paste0(
      "Fonte: PNAD Contínua — microdados. ",
      "Universo: trabalhadores celetistas do RS. ",
      "Anos selecionados por critério empírico: pico, maior queda, ",
      "única recuperação e menor taxa observada."
    ),
    general_title = "Nota: Os dados foram manipulados pelo sotware R"
  )

# Passo 5 — Exportar CSV
write.csv2(
  tabela1 %>% select(ano, criterio, tx_fmt, delta_fmt),
  "tabela1_taxa_sind_selecionados.csv",
  row.names    = FALSE,
  fileEncoding = "UTF-8"
)