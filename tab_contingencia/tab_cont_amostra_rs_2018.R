# tabela de contingencia AMOSTRA e FILIADOS - 2018 Rio Grande do Sul
# unicocaio
# r 4.5.1 // atualizado com o r 4.6.1
# 14.07.2026 // atualizado em: 26.07.2026

#limpar a base do R
rm(list=ls(all=TRUE))

#Para visualização de valores brutos
aviso <- getOption("warn")
options(warn=1)
options(scipen = 999)
options(warn=aviso)
rm (aviso)

#regular visualização de valores
options(scipen = 999)


# Instalar pacotes caso não estejam instalados
pacotes <- c("PNADcIBGE","convey","srvyr", "grid","Matrix", "survival", "survey", "ggplot2","ggthemes", "geobr",  "dplyr",  "car")

pacotes_faltantes <- pacotes[!pacotes %in% installed.packages()[, "Package"]]

if (length(pacotes_faltantes) > 0) {
  install.packages(pacotes_faltantes)
}

# Carregar todos os pacotes
library(PNADcIBGE)
library(convey)
library(srvyr)
library(grid)
library(Matrix)
library(survival)
library(survey)
library(ggplot2)
library(ggthemes)
library(geobr)
library(dplyr)
library(car)

#criar objeto com as variáveis de interesse
var2018 <- c("UF", "V4097", "VD4002" , "VD4009" ,"V2007", "V2010", "VD2006", "VD3004", "V4040",  "VD4020", "VD4010", "V4022", "V4018")

#criar plano amostral
dados2018 <- get_pnadc(year = 2018, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = var2018)

class(dados2018)
#[1] "svyrep.design"


#=========================== Amostra ===============
desenho_rs20182018 <- subset(dados2018,
                             UF == "Rio Grande do Sul" & #filtrar o estado de interesse
                               VD4002 == "Pessoas ocupadas" & # pessoas ocupadas 
                               VD4009 %in% c(
                                 "Empregado no setor privado com carteira de trabalho assinada",
                                 "Trabalhador doméstico com carteira de trabalho assinada",
                                 "Empregado no setor público com carteira de trabalho assinada" #grupo celetista
                               )
)

#Nro. Obs = 5150

#======================== VI: RAÇA ============
desenho_rs2018$variables$raca <- factor(
  case_when(
    desenho_rs2018$variables$V2010 == "Branca"                    ~ "Branco",
    desenho_rs2018$variables$V2010 %in% c("Preta", "Parda")       ~ "Negro",
    desenho_rs2018$variables$V2010 %in% c("Amarela", "Indígena", 
                                          "Ignorado")             ~ NA_character_
  ),
  levels = c("Branco", "Negro") # Branco como categoria de referência
)

#Excluir da amostra Amarelos, Indígenas e Ignorados
desenho_rs2018 <- subset(desenho_rs2018, !is.na(raca))

# Verificar
svytable(~raca, design = desenho_rs2018)

#Nro. Obs =. 5137

#======================== VI: Idade ============
desenho_rs2018$variables$idade <- factor(
  case_when(
    desenho_rs2018$variables$VD2006 %in% c("14 a 19 anos",
                                           "20 a 24 anos")             ~ "14 a 24 anos",
    desenho_rs2018$variables$VD2006 %in% c("25 a 29 anos",
                                           "30 a 34 anos")             ~ "25 a 34 anos",
    desenho_rs2018$variables$VD2006 %in% c("35 a 39 anos",
                                           "40 a 44 anos")             ~ "35 a 44 anos",
    desenho_rs2018$variables$VD2006 %in% c("45 a 49 anos",
                                           "50 a 54 anos")             ~ "45 a 54 anos",
    desenho_rs2018$variables$VD2006 %in% c("55 a 59 anos",
                                           "60 a 64 anos")             ~ "55 a 64 anos",
    desenho_rs2018$variables$VD2006 %in% c("65 a 69 anos", "70 a 74 anos",
                                           "75 a 79 anos",
                                           "80 anos ou mais")          ~ "65 anos ou mais"
  ),
  levels = c("14 a 24 anos", "25 a 34 anos", "35 a 44 anos",
             "45 a 54 anos", "55 a 64 anos", "65 anos ou mais")
)

#Verificar
svytable(~idade, design = desenho_rs2018)

#Nro. Obs = 5137

#======================== VI: Escolaridade ============
desenho_rs2018$variables$escolaridade <- factor(
  case_when(
    desenho_rs2018$variables$VD3004 %in% c("Sem instrução e menos de 1 ano de estudo",
                                           "Fundamental incompleto ou equivalente")    ~ "Sem instrução",
    desenho_rs2018$variables$VD3004 %in% c("Fundamental completo ou equivalente",
                                           "Médio incompleto ou equivalente")          ~ "Fundamental",
    desenho_rs2018$variables$VD3004 %in% c("Médio completo ou equivalente",
                                           "Superior incompleto ou equivalente")       ~ "Médio",
    desenho_rs2018$variables$VD3004 == "Superior completo"                             ~ "Superior"
  ),
  levels = c("Sem instrução", "Fundamental", "Médio", "Superior")
)

# Verificar
svytable(~escolaridade, design = desenho_rs2018)

#Nro. Obs = 5137

#======================== VI: Tamanho da empresa ============
desenho_rs2018$variables$tamanho_empresa <- factor(
  case_when(
    desenho_rs2018$variables$V4018 %in% c("1 a 5 pessoas",
                                          "6 a 10 pessoas")    ~ "Pequena",
    desenho_rs2018$variables$V4018 == "11 a 50 pessoas"        ~ "Média",
    desenho_rs2018$variables$V4018 == "51 ou mais pessoas"     ~ "Grande"
  ),
  levels = c("Pequena", "Média", "Grande")
)

# Nro Obs final = 5137

# ============================================================
# TABELA DE CARACTERIZAÇÃO DA AMOSTRA
# ============================================================
# Função auxiliar para extrair N ponderado e % de uma variável
tabela_freq <- function(variavel, rotulo, design) {
  freq <- svytable(as.formula(paste0("~", variavel)), design = design) # Frequência ponderada
  prop <- prop.table(freq) * 100 # Proporção ponderada
  df <- data.frame( # Montar data.frame
    Grupo     = rotulo,
    Categoria = names(freq),
    N_pond    = as.numeric(freq),
    Perc      = as.numeric(prop)
  )
  return(df)
}

# ============================================================
# GERAR TABELA PARA CADA VARIÁVEL
# ============================================================
tab_sexo <- tabela_freq("V2007", "Sexo", desenho_rs2018)
tab_raca <- tabela_freq("raca", "Raça", desenho_rs2018)
tab_idade <- tabela_freq("idade", "Faixa etária", desenho_rs2018)
tab_escolaridade <- tabela_freq("escolaridade", "Escolaridade", desenho_rs2018)
tab_anos <- tabela_freq("V4040", "Anos no trabalho", desenho_rs2018)
tab_tamanho <- tabela_freq("tamanho_empresa", "Tamanho da empresa", desenho_rs2018)
tab_setor <- tabela_freq("VD4010", "Setor econômico", desenho_rs2018)

# ============================================================
# VARIÁVEL DEPENDENTE — FILIAÇÃO SINDICAL
# ============================================================
tab_sind <- tabela_freq("V4097", "Filiação sindical", desenho_rs2018)

# ============================================================
# EMPILHAR TODAS AS TABELAS
# ============================================================
tab_final2018 <- bind_rows(
  tab_sind,
  tab_sexo,
  tab_raca,
  tab_idade,
  tab_escolaridade,
  tab_anos,
  tab_tamanho,
  tab_setor
)

# Formatar os números
tab_final2018 <- tab_final2018 %>%
  mutate(
    N_pond = format(round(N_pond, 0), big.mark = ".", decimal.mark = ","),
    Perc   = paste0(round(Perc, 1), "%")
  )

# ============================================================
# VISUALIZAR
# ============================================================
print(tab_final2018)

# ============================================================
# EXPORTAR PARA CSV (para usar no Word ou Excel)
# ============================================================
write.csv2(
  tab_final2018,
  "tab_contingencia/tabela_caracterizacao_amostra_2018.csv",
  row.names    = FALSE,
  fileEncoding = "UTF-8"
)

# ============================================================
# TABELA DE CONTINGÊNCIA — FILIADOS AO SINDICATO
# Filtra apenas os filiados (V4097 == "Sim")
# % fecha em 100% dentro de cada variável
# N ponderado = número estimado de filiados em cada categoria
# ============================================================
desenho_filiados <- subset(desenho_rs2018, V4097 == "Sim") # Passo 1 — Filtrar apenas filiados
tabela_filiados <- function(variavel, rotulo, design) { # Passo 2 — Função para gerar N ponderado e % dentro da categoria
  freq <- svytable( # Frequência ponderada dos filiados por categoria
    as.formula(paste0("~", variavel)), 
    design = design
  )
  prop <- prop.table(freq) * 100 # Proporção dentro da variável — fecha em 100%
  data.frame(
    Grupo     = rotulo,
    Categoria = names(freq),
    N_pond    = round(as.numeric(freq), 0),
    Perc      = round(as.numeric(prop), 1)
  )
}

# Passo 3 — Gerar para cada variável
tab_fil_sexo       <- tabela_filiados("V2007",          "Sexo",               desenho_filiados)
tab_fil_raca       <- tabela_filiados("raca",            "Raça",               desenho_filiados)
tab_fil_idade      <- tabela_filiados("idade",     "Faixa etária",       desenho_filiados)
tab_fil_escol      <- tabela_filiados("escolaridade",    "Escolaridade",       desenho_filiados)
tab_fil_anos       <- tabela_filiados("V4040",           "Anos no trabalho",   desenho_filiados)
tab_fil_tamanho    <- tabela_filiados("tamanho_empresa", "Tamanho da empresa", desenho_filiados)
tab_fil_setor      <- tabela_filiados("VD4010",           "Setor econômico",    desenho_filiados)

# Passo 4 — Empilhar
tab_fil2018 <- bind_rows(
  tab_fil_sexo,
  tab_fil_raca,
  tab_fil_idade,
  tab_fil_escol,
  tab_fil_anos,
  tab_fil_tamanho,
  tab_fil_setor
)

# Passo 5 — Formatar
tab_fil2018 <- tab_fil2018 %>%
  mutate(
    N_pond = format(N_pond, big.mark = ".", decimal.mark = ","),
    Perc   = paste0(Perc, "%")
  )

# Passo 6 — Visualizar
cat("=== TABELA DE CONTINGÊNCIA — FILIADOS AO SINDICATO ===\n")
cat("N ponderado = número estimado de filiados em cada categoria\n")
cat("% = proporção dentro de cada variável — fecha em 100%\n")
cat("Interpretação: 'dos filiados, X% são [categoria]'\n\n")
print(tab_fil2018)

# Passo 7 — Exportar
write.csv2(
  tab_fil2018,
  "csv_cont_filiados/tabela_contingencia_filiados2018.csv",
  row.names    = FALSE,
  fileEncoding = "UTF-8"
)

# ============================================================
# FUNÇÃO — Taxa de sindicalização por categoria
# % = proporção de sindicalizados dentro de cada categoria
# "Dos X, quantos % são sindicalizados?"
# ============================================================

tabela_tx_sind <- function(variavel, rotulo, design) {
  
  # Tabela cruzada: variavel x V4097
  cross <- svytable(
    as.formula(paste0("~", variavel, " + V4097")),
    design = design
  )
  
  # Proporção por linha — fecha em 100% dentro de cada categoria
  prop <- prop.table(cross, margin = 1) * 100
  
  # Montar data.frame — apenas a coluna "Sim" (filiados)
  df <- data.frame(
    Grupo     = rotulo,
    Categoria = rownames(prop),
    N_pond    = as.numeric(rowSums(cross)),    # N total da categoria
    Perc      = as.numeric(prop[, "Sim"])      # % de sindicalizados
  )
  return(df)
}

# ============================================================
# APLICAR PARA CADA VARIÁVEL
# ============================================================

tabela3_2018 <- bind_rows(
  tabela_tx_sind("V2007",           "Sexo",               desenho_rs2018),
  tabela_tx_sind("raca",            "Raça",               desenho_rs2018),
  tabela_tx_sind("idade",     "Faixa etária",       desenho_rs2018),
  tabela_tx_sind("escolaridade",    "Escolaridade",       desenho_rs2018),
  tabela_tx_sind("V4040",           "Anos no trabalho",   desenho_rs2018),
  tabela_tx_sind("tamanho_empresa", "Tamanho da empresa", desenho_rs2018),
  tabela_tx_sind("VD4010",           "Setor econômico",    desenho_rs2018)
) %>%
  filter(N_pond > 0) %>%
  mutate(
    N_pond_fmt = format(round(N_pond, 0), big.mark = ".", decimal.mark = ","),
    Perc_fmt   = paste0(round(Perc, 1), "%")
  )

# ============================================================
# VISUALIZAR
# ============================================================
cat("=== TABELA 3 — Taxa de sindicalização por categoria — 2018 ===\n")
cat("N pond. = total ponderado da categoria (filiados + não filiados)\n")
cat("% = proporção de sindicalizados dentro de cada categoria\n\n")

tabela3_2018 %>%
  select(Grupo, Categoria, N_pond_fmt, Perc_fmt) %>%
  rename(
    "Variável"        = Grupo,
    "Categoria"       = Categoria,
    "N total (pond.)" = N_pond_fmt,
    "Taxa sind. (%)"  = Perc_fmt
  ) %>%
  
  print(n = Inf)

# ============================================================
# EXPORTAR
# ============================================================
write.csv2(
  tabela3_2018 %>%
    select(Grupo, Categoria, N_pond_fmt, Perc_fmt),
  "csv_txsind/tabela3_tx_sind_2018.csv",
  row.names    = FALSE,
  fileEncoding = "UTF-8"
)

