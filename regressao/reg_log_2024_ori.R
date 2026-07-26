# tabela de contingencia e modelo de regressão logísitica - 2024 brasil e rs
# souzcaio151
# r 4.5.1
# 01.05.2026

#limpar a base do R
rm(list=ls(all=TRUE))

#Para visualização de valores brutos
aviso <- getOption("warn")
options(warn=1)
options(scipen = 999)
options(warn=aviso)
rm (aviso)

options(scipen = 999)

install.packages("car")

#Carregar pacotes, pacotes já foram anteriormente instalados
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

class(dados2024)
#[1] "svyrep.design"


#=========================== Amostra ===============
desenho_rs <- subset(dados2024,
                     UF == "Rio Grande do Sul" & #filtrar o estado de interesse
                       VD4002 == "Pessoas ocupadas" & # pessoas ocupadas 
                       VD4009 %in% c(
                         "Empregado no setor privado com carteira de trabalho assinada",
                         "Trabalhador doméstico com carteira de trabalho assinada",
                         "Empregado no setor público com carteira de trabalho assinada" #grupo celetista
                       )
)


#======================== VI: RAÇA ============
desenho_rs$variables$raca <- factor(
  case_when(
    desenho_rs$variables$V2010 == "Branca"                    ~ "Branco",
    desenho_rs$variables$V2010 %in% c("Preta", "Parda")       ~ "Negro",
    desenho_rs$variables$V2010 %in% c("Amarela", "Indígena", 
                                      "Ignorado")             ~ NA_character_
  ),
  levels = c("Branco", "Negro") # Branco como categoria de referência
)

#Excluir da amostra Amarelos, Indígenas e Ignorados
desenho_rs <- subset(desenho_rs, !is.na(raca))

# Verificar
svytable(~raca, design = desenho_rs)

#======================== VI: Idade ============
desenho_rs$variables$idade <- factor(
  case_when(
    desenho_rs$variables$VD2006 %in% c("14 a 19 anos",
                                       "20 a 24 anos")             ~ "14 a 24 anos",
    desenho_rs$variables$VD2006 %in% c("25 a 29 anos",
                                       "30 a 34 anos")             ~ "25 a 34 anos",
    desenho_rs$variables$VD2006 %in% c("35 a 39 anos",
                                       "40 a 44 anos")             ~ "35 a 44 anos",
    desenho_rs$variables$VD2006 %in% c("45 a 49 anos",
                                       "50 a 54 anos")             ~ "45 a 54 anos",
    desenho_rs$variables$VD2006 %in% c("55 a 59 anos",
                                       "60 a 64 anos")             ~ "55 a 64 anos",
    desenho_rs$variables$VD2006 %in% c("65 a 69 anos", "70 a 74 anos",
                                       "75 a 79 anos",
                                       "80 anos ou mais")          ~ "65 anos ou mais"
  ),
  levels = c("14 a 24 anos", "25 a 34 anos", "35 a 44 anos",
             "45 a 54 anos", "55 a 64 anos", "65 anos ou mais")
)

#Verificar
svytable(~idade, design = desenho_rs)


#======================== VI: Escolaridade ============
desenho_rs$variables$escolaridade <- factor(
  case_when(
    desenho_rs$variables$VD3004 %in% c("Sem instrução e menos de 1 ano de estudo",
                                       "Fundamental incompleto ou equivalente")    ~ "Sem instrução",
    desenho_rs$variables$VD3004 %in% c("Fundamental completo ou equivalente",
                                       "Médio incompleto ou equivalente")          ~ "Fundamental",
    desenho_rs$variables$VD3004 %in% c("Médio completo ou equivalente",
                                       "Superior incompleto ou equivalente")       ~ "Médio",
    desenho_rs$variables$VD3004 == "Superior completo"                             ~ "Superior"
  ),
  levels = c("Sem instrução", "Fundamental", "Médio", "Superior")
)

# Verificar
svytable(~escolaridade, design = desenho_rs)


#======================== VI: Remuneração ============
# Excluir zeros e aplicar log
desenho_rs <- subset(desenho_rs, VD4020 > 0)

# Criar variável log da remuneração
desenho_rs$variables$log_remuneracao <- log(desenho_rs$variables$VD4020)

# Verificar
summary(desenho_rs$variables$log_remuneracao)


#======================== VI: Tamanho da empresa ============
desenho_rs$variables$tamanho_empresa <- factor(
  case_when(
    desenho_rs$variables$V4018 %in% c("1 a 5 pessoas",
                                      "6 a 10 pessoas")    ~ "Pequena",
    desenho_rs$variables$V4018 == "11 a 50 pessoas"        ~ "Média",
    desenho_rs$variables$V4018 == "51 ou mais pessoas"     ~ "Grande"
  ),
  levels = c("Pequena", "Média", "Grande")
)

saveRDS(desenho_rs, "desenho_rs_checkpoint.rds")

#======================== VI: Local do trabalho ============ Variável com muitas NA 3k
# Passo 1 — Recodificar V4022 excluindo "Outro local" e "Não aplicável"
desenho_rs$variables$local_trabalho <- factor(
  case_when(
    desenho_rs$variables$V4022 %in% c(
      "Em estabelecimento de outro négocio/empresa",
      "Em local designado pelo empregador, cliente ou freguês",
      "Em domicílio de empregador, patrão, sócio ou freguês")        ~ "Dentro da empresa",
    desenho_rs$variables$V4022 %in% c(
      "No domicílio de residência, em local exclusivo para o desempenho da atividade",
      "No domicílio de residência, sem local exclusivo para o desempenho da atividade",
      "Em veículo automotor (táxi, ônibus, caminhão, automóvel, embarcação, etc.)",
      "Em via ou área pública (rua, rio, manguezal, mata pública, praça, praia etc.)") ~ "Fora da empresa",
    desenho_rs$variables$V4022 == "Em outro local, especifique"      ~ NA_character_,
    is.na(desenho_rs$variables$V4022)                                ~ NA_character_
  ),
  levels = c("Dentro da empresa", "Fora da empresa")
)

# Passo 2 — Excluir NAs via subset
desenho_rs <- subset(desenho_rs, !is.na(local_trabalho))

# Passo 3 — Verificar
svytable(~local_trabalho, design = desenho_rs)
nrow(desenho_rs$variables)

# um N de 4064

#============================== SETOR =============================================







#==================== TABELAS DE CONTINGENCIA ======= a verificar
# Tabelas de contingência ponderadas — cada variável x filiação sindical (proporcional)

# Sexo
prop.table(svytable(~V2007 + V4097, design = desenho_rs), margin = 1) * 100

# Raça
prop.table(svytable(~raca + V4097, design = desenho_rs), margin = 1) * 100

#==Interação (Sexo e Raça)==
prop.table(svytable(~raca + V2007 + V4097, design = desenho_rs), margin = c(1,2)) * 100

# Idade
prop.table(svytable(~idade + V4097, design = desenho_rs), margin = 1) * 100

# Escolaridade
prop.table(svytable(~escolaridade + V4097, design = desenho_rs), margin = 1) * 100

# Anos no trabalho
prop.table(svytable(~V4040 + V4097, design = desenho_rs), margin = 1) * 100

# Tamanho da empresa
prop.table(svytable(~tamanho_empresa + V4097, design = desenho_rs), margin = 1) * 100

# Setor econômico
prop.table(svytable(~VD4010 + V4097, design = desenho_rs), margin = 1) * 100


#===== Taxa de sindicalização por setores RS
tx_sind_SETORES_2024 <- svyby(
  formula = ~I(V4097 == "Sim"),
  by = ~VD4010,
  denominator = ~I(VD4002 == "Pessoas ocupadas"),
  design = desenho_rs, #filtro do RS  
  FUN = svyratio,
  na.rm = TRUE
)


# regressão logística
# Recodificar V4097 com "Não" como referência
desenho_rs$variables$V4097 <- relevel(
  desenho_rs$variables$V4097,
  ref = "Não"
)

# Confirmar
levels(desenho_rs$variables$V4097)

# Rodar o modelo
modelo_2024 <- svyglm(
  V4097 ~ V2007 + raca + idade + escolaridade + 
    V4040 + log_remuneracao + VD4010 + tamanho_empresa,
  design = desenho_rs,
  family = quasibinomial(link = "logit")
) #apenas 2 variáveis apresentaram significancia: remuneração e o tamanho da empresa (média e grande)

# Resultados
summary(modelo_2024)

# Odds ratios e intervalos de confiança
exp(cbind(OR = coef(modelo_2024), 
          confint(modelo_2024)))

# Calcular VIF para o modelo atual
vif(modelo_2024)



# Modelo reduzido — mantendo apenas variáveis teoricamente relevantes
# e removendo as claramente não significativas
modelo_reduzido <- svyglm(
  V4097 ~ log_remuneracao + tamanho_empresa,
  design = desenho_rs,
  family = quasibinomial(link = "logit")
)

# Comparar ajuste entre modelo completo e reduzido
summary(modelo_reduzido)

# Comparar AIC
AIC(modelo_2024, modelo_reduzido)

# Odds ratios do modelo reduzido
exp(cbind(OR = coef(modelo_reduzido), confint(modelo_reduzido)))

