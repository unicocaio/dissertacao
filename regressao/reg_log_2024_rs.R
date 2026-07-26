# modelo de regressão logistica - 2024 Rio Grande do Sul
# souzcaio151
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
var2024 <- c("UF", "V4097", "VD4002" , "VD4009" ,"V2007", "V2010", "VD2006", "VD3004", "V4040",  "VD4020", "VD4010", "V4022", "V4018")

#criar plano amostral
dados2024 <- get_pnadc(year = 2024, interview = 1, labels= TRUE, deflator=TRUE, design=TRUE, vars = var2024)

#confirmar a classe do objeto
class(dados2024)
#o retorno: [1] "svyrep.design"


#=========================== Amostra ===============
desenho_rs_2024 <- subset(dados2024,
                          UF == "Rio Grande do Sul" & #filtrar o estado de interesse
                            VD4002 == "Pessoas ocupadas" & # pessoas ocupadas 
                            VD4009 %in% c(
                              "Empregado no setor privado com carteira de trabalho assinada",
                              "Trabalhador doméstico com carteira de trabalho assinada",
                              "Empregado no setor público com carteira de trabalho assinada" #grupo celetista
                            )
)

#Nro. Obs = 4117

#======================== VI: RAÇA ============
desenho_rs_2024$variables$raca <- factor(
  case_when(
    desenho_rs_2024$variables$V2010 == "Branca"                    ~ "Branco",
    desenho_rs_2024$variables$V2010 %in% c("Preta", "Parda")       ~ "Negro",
    desenho_rs_2024$variables$V2010 %in% c("Amarela", "Indígena", 
                                           "Ignorado")             ~ NA_character_
  ),
  levels = c("Branco", "Negro") # Branco como categoria de referência
)

#Excluir da amostra Amarelos, Indígenas e Ignorados
desenho_rs_2024 <- subset(desenho_rs_2024, !is.na(raca))

# Verificar
svytable(~raca, design = desenho_rs_2024)

#Nro. Obs = 4099

#======================== VI: Idade ============
desenho_rs_2024$variables$idade <- factor(
  case_when(
    desenho_rs_2024$variables$VD2006 %in% c("14 a 19 anos",
                                            "20 a 24 anos")             ~ "14 a 24 anos",
    desenho_rs_2024$variables$VD2006 %in% c("25 a 29 anos",
                                            "30 a 34 anos")             ~ "25 a 34 anos",
    desenho_rs_2024$variables$VD2006 %in% c("35 a 39 anos",
                                            "40 a 44 anos")             ~ "35 a 44 anos",
    desenho_rs_2024$variables$VD2006 %in% c("45 a 49 anos",
                                            "50 a 54 anos")             ~ "45 a 54 anos",
    desenho_rs_2024$variables$VD2006 %in% c("55 a 59 anos",
                                            "60 a 64 anos")             ~ "55 a 64 anos",
    desenho_rs_2024$variables$VD2006 %in% c("65 a 69 anos", "70 a 74 anos",
                                            "75 a 79 anos",
                                            "80 anos ou mais")          ~ "65 anos ou mais"
  ),
  levels = c("14 a 24 anos", "25 a 34 anos", "35 a 44 anos",
             "45 a 54 anos", "55 a 64 anos", "65 anos ou mais")
)

#Verificar
svytable(~idade, design = desenho_rs_2024)

#Nro. Obs = 4099

#======================== VI: Escolaridade ============
desenho_rs_2024$variables$escolaridade <- factor(
  case_when(
    desenho_rs_2024$variables$VD3004 %in% c("Sem instrução e menos de 1 ano de estudo",
                                            "Fundamental incompleto ou equivalente")    ~ "Sem instrução",
    desenho_rs_2024$variables$VD3004 %in% c("Fundamental completo ou equivalente",
                                            "Médio incompleto ou equivalente")          ~ "Fundamental",
    desenho_rs_2024$variables$VD3004 %in% c("Médio completo ou equivalente",
                                            "Superior incompleto ou equivalente")       ~ "Médio",
    desenho_rs_2024$variables$VD3004 == "Superior completo"                             ~ "Superior"
  ),
  levels = c("Sem instrução", "Fundamental", "Médio", "Superior")
)

# Verificar
svytable(~escolaridade, design = desenho_rs_2024)

#Nro. Obs = 4099

#======================== VI: Remuneração ============
# Excluir zeros e aplicar log
desenho_rs_2024 <- subset(desenho_rs_2024, VD4020 > 0)

#Nro. Obs = 4064

# Criar variável log da remuneração
desenho_rs_2024$variables$log_remuneracao <- log(desenho_rs_2024$variables$VD4020)

# Verificar
summary(desenho_rs_2024$variables$log_remuneracao)
#o retorno é em LOG e não em R$

#======================== VI: Tamanho da empresa ============
desenho_rs_2024$variables$tamanho_empresa <- factor(
  case_when(
    desenho_rs_2024$variables$V4018 %in% c("1 a 5 pessoas",
                                           "6 a 10 pessoas")    ~ "Pequena",
    desenho_rs_2024$variables$V4018 == "11 a 50 pessoas"        ~ "Média",
    desenho_rs_2024$variables$V4018 == "51 ou mais pessoas"     ~ "Grande"
  ),
  levels = c("Pequena", "Média", "Grande")
)

#Nro. Obs = 5064

#======================== VI: Local do trabalho [NÃO REALIZAR O TESTE] ============ 
# Passo 1 — Recodificar V4022 excluindo "Outro local" e "Não aplicável"
#desenho_rs_2024$variables$local_trabalho <- factor(
#case_when(
# desenho_rs_2024$variables$V4022 %in% c(
#  "Em estabelecimento de outro négocio/empresa",
# "Em local designado pelo empregador, cliente ou freguês",
#"Em domicílio de empregador, patrão, sócio ou freguês")        ~ "Dentro da empresa",
#  desenho_rs_2024$variables$V4022 %in% c(
#   "No domicílio de residência, em local exclusivo para o desempenho da atividade",
#  "No domicílio de residência, sem local exclusivo para o desempenho da atividade",
# "Em veículo automotor (táxi, ônibus, caminhão, automóvel, embarcação, etc.)",
#  "Em via ou área pública (rua, rio, manguezal, mata pública, praça, praia etc.)") ~ "Fora da empresa",
#desenho_rs_2024$variables$V4022 == "Em outro local, especifique"      ~ NA_character_,
#is.na(desenho_rs_2024$variables$V4022)                                ~ NA_character_
),
#levels = c("Dentro da empresa", "Fora da empresa")
)

# Passo 2 — Excluir NAs via subset
#desenho_rs_2024 <- subset(desenho_rs_2024, !is.na(local_trabalho))

#Nro. Obs = 650 uma perda de 4444 obs

# Passo 3 — Verificar
#svytable(~local_trabalho, design = desenho_rs_2024)
#nrow(desenho_rs_2024$variables)

#Nro. Obs final = 4064

# ============================================================
# REGRESSÃO LOGÍSTICA — COM CATEGORIAS DE REFERÊNCIA AJUSTADAS
# ============================================================

# Passo 1 — Variável dependente: "Não" como referência
desenho_rs_2024$variables$V4097 <- relevel(
  desenho_rs_2024$variables$V4097, ref = "Não"
)

# Passo 2 — Ajustar categorias de referência das independentes

# Faixa etária — 25 a 34 anos como referência
desenho_rs_2024$variables$idade <- relevel(
  desenho_rs_2024$variables$idade, ref = "25 a 34 anos"
)

# Escolaridade — Médio como referência
desenho_rs_2024$variables$escolaridade <- relevel(
  desenho_rs_2024$variables$escolaridade, ref = "Médio"
)

# Anos no trabalho — 1 mês a menos de 1 ano como referência
desenho_rs_2024$variables$V4040 <- relevel(
  desenho_rs_2024$variables$V4040, ref = "De 1 mês a menos de 1 ano"
)

# Setor econômico — Indústria geral como referência
desenho_rs_2024$variables$VD4010 <- relevel(
  desenho_rs_2024$variables$VD4010, ref = "Indústria geral"
)

# Confirmar referências
cat("=== CATEGORIAS DE REFERÊNCIA ===\n")
cat("V4097:", levels(desenho_rs_2024$variables$V4097)[1], "\n")
cat("Idade:", levels(desenho_rs_2024$variables$idade)[1], "\n")
cat("Escolaridade:", levels(desenho_rs_2024$variables$escolaridade)[1], "\n")
cat("Anos trabalho:", levels(desenho_rs_2024$variables$V4040)[1], "\n")
cat("Setor:", levels(desenho_rs_2024$variables$VD4010)[1], "\n")

# ============================================================
# MODELO COMPLETO
# ============================================================
modelo_2024 <- svyglm(
  V4097 ~ V2007 + raca + idade + escolaridade +
    V4040 + log_remuneracao + VD4010 + tamanho_empresa,
  design = desenho_rs_2024,
  family = quasibinomial(link = "logit")
)

#visualizar
summary(modelo_2024)

# Odds ratios e intervalos de confiança
exp(cbind(OR = coef(modelo_2024), confint(modelo_2024)))

# VIF
vif(modelo_2024)


# Testar linearidade da log_remuneracao com o logito
# Incluir termo quadrático e verificar significância
modelo_linearidade_2024 <- svyglm(
  V4097 ~ V2007 + raca + idade + escolaridade +
    V4040 + log_remuneracao + I(log_remuneracao^2) +
    VD4010 + tamanho_empresa,
  design = desenho_rs_2024,
  family = quasibinomial(link = "logit")
)

#Testes
# Extrair resíduos de Pearson
residuos_2024 <- residuals(modelo_2024, type = "pearson")

# Verificar quantos estão fora de ±3
sum(abs(residuos_2024) > 3, na.rm = TRUE)

# Proporção em relação ao total
mean(abs(residuos_2024) > 3, na.rm = TRUE) * 100


