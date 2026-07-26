# Raça/Cor: Disparidades de salários e ocupação entre sexo e raça 
# souzacaio151@gmail.com
# r 4.5.1
# 19.08.2025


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
library(tidyverse)


#criar objeto com as variáveis de interesse
vars <- c("UF", "V2007", "V2009" ,"V2010", "VD3004", "VD4002", "VD4009", "VD4011", "VD4020")

# Dicionário
# Sexo: V2007
# Raça/cor: V2010
# Idade: V2009
# Ocupação: VD4002
# Posição de Ocupação: VD4009
# Grupo Ocupacional: VD4011
# Rendimento efetivo: VD4020
# Escolaridade: VD3004

#========================= 2025 ===================
#criar plano amostral
dados2025 <- get_pnadc(year = 2025, quarter=1, labels= TRUE, deflator=TRUE, design=TRUE, vars = vars)


#======================= Criar subset para o rs e apenas funcionários Celestistas no setor privado
# essse é o filtro: subset(dados2025, UF == "Rio Grande do Sul", VD4009 == "Empregado no setor privado com carteira de trabalho assinada")


#====================== Estimando média 
mediarenda <- svymean(x=~VD4020, design=subset(dados2025, VD4009 == "Empregado no setor privado com carteira de trabalho assinada"), na.rm=TRUE)
mediarenda

#salarial entre homens e mulheres com interaão de raça
mediasexoEraca <- svyby(
  formula = ~VD4020,                     # Variável de renda
  by = ~interaction(V2007, V2010),       # Interação dinâmica
  design = subset(dados2025, VD4009 == "Empregado no setor privado com carteira de trabalho assinada"),                   # Design da PNAD com filtro para celetista no terceiro setor
  FUN = svymean,                         # Calcular média
  na.rm = TRUE
)

# Resultado:
print(mediasexoEraca) # nesse grupo de interesse eu não filtrei apenas branco, pretos e pardos, deixei todas as interações

# Frequencia de raça e sexo em cargos 
freqCargoRaca <- svyby(
  formula=~interaction(V2007, V2010), 
  by=~VD4011, 
  design= subset(dados2025, VD4009 == "Empregado no setor privado com carteira de trabalho assinada"), 
  FUN=svymean, 
  na.rm=TRUE)

freqCargoRaca

# Média de rendimento entre Diretores e Gerentes com a interação de raça e sexo 
rendCargoRaca <- svyby(
  formula = ~VD4020, #rendimento
  by = ~interaction(V2007, V2010), #sexo.raça
  design= subset(dados2025, VD4009 == "Empregado no setor privado com carteira de trabalho assinada" & VD4011 == "Diretores e gerentes"), #diretores dentor do terceiro setor
  FUN=svymean, #media
  na.rm=TRUE)

# Média de rendimento entre Diretores e Gerentes com a interação de raça e sexo por UF
rendCargoRacaUF <- svyby(
  formula = ~VD4020, #rendimento
  by = ~interaction(UF, V2007, V2010), #sexo.raça
  design= subset(dados2025, VD4009 == "Empregado no setor privado com carteira de trabalho assinada" & VD4011 == "Diretores e gerentes"), #diretores dentor do terceiro setor
  FUN=svymean, #media
  na.rm=TRUE)
# Quantidade de NAs que comprometem a análise - Não recomendada sem ajuste

MediaCargoRacaUF_teste <- svyby(
  formula = ~VD4020, #rendimento
  by = ~interaction(UF, V2007, V2010), #sexo.raça
  design= subset(dados2025, VD4009 == "Empregado no setor privado com carteira de trabalho assinada"),
  FUN=svymean, #media
  na.rm=TRUE)
# Quantidade de NAs que comprometem a análise - Não recomendada sem ajuste

#=================== PLOT
#media de rendimento entre sexo e raça para celetistas
library(ggplot2)
library(ggthemes)  # Para theme_economist()
library(viridis)   # Para scale_fill_viridis_d()

# Criar o gráfico base
plotmediasexoEraca <- ggplot(mediasexoEraca, aes(
  x = reorder(`interaction(V2007, V2010)`, -VD4020),  # Ordena do maior para menor salário
  y = VD4020,
  fill = VD4020  # Preenchimento baseado na renda (para gradiente)
)) +
  geom_col(width = 0.7) +
  geom_errorbar(
    aes(ymin = VD4020 - 1.96 * se, ymax = VD4020 + 1.96 * se),
    width = 0.2,
    color = "black",  # Linhas do erro mais visíveis
    linewidth = 0.5
  ) +
  labs(
    title = "DIFERENÇAS SALARIAIS POR GÊNERO E RAÇA",
    subtitle = "Salários médios de celetistas no Brasil (com intervalos de confiança de 95%)",
    x = " Interação entre Raça e Sexo",
    y = "Rendimento Médio Efetivo",
    caption = "Fonte: PNAD Contínua/IBGE (1º Trimestre/2025)"
  ) +
  scale_y_continuous(
    labels = scales::dollar_format(prefix = "R$ ", big.mark = ".", decimal.mark = ","),
    expand = expansion(mult = c(0, 0.1))  # Espaço no topo para os valores
  ) +
  scale_fill_viridis_c(
    option = "D",  # Escala 'magma' (alto contraste)
    direction = -1,  # Cores mais escuras = salários mais altos
    guide = "none"   # Remove a legenda de fill
  ) +
  theme_economist(base_size = 12) +  # Estilo do The Economist
  theme(
    aspect.ratio = 3/4,  # proporção 4:3)
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10),
    plot.title = element_text(face = "bold", hjust = 0.5, size = 14),
    plot.subtitle = element_text(hjust = 0.5, color = "gray50"),
    panel.grid.major.x = element_blank(),  # Remove linhas de grade verticais
    plot.background = element_rect(fill = "#FFF5E0"),  # Fundo amarelado
    axis.ticks = element_blank()
  )

# Adicionar rótulos de valor
plotmediasexoEraca + geom_text(
  aes(label = paste0("R$ ", format(round(VD4020, 0), big.mark = ".", decimal.mark = ",")),
      vjust = -0.5,
      size = 3,
      color = "black",
      fontface = "bold"
  )


#=========== PROPORCIONALIDADE ENTRE CARGOS
library(ggplot2)
library(ggthemes)
library(dplyr)
library(scales)
library(tidyr)
library(dplyr)

# remover o SE 
dados_clean <- freqCargoRaca %>%
  select(VD4011, starts_with("interaction"))

# Verificar resultado
head(dados_clean)

# Supondo que seu data.frame se chame 'freqCargoRaca'
dados_long <- dados_clean %>%
  pivot_longer(
    cols = -VD4011,  # Mantém a coluna VD4011 fixa
    names_to = "grupo",
    values_to = "proporcao"
  ) %>%
  mutate(
    grupo = gsub("interaction\\(V2007, V2010\\)", "", grupo)  # Limpa o nome dos grupos
  )

# aglutiinar grupos de preta e parda em negra
dados_negra <- dados_long %>%
  mutate(
    grupo_simplificado = case_when(
      grupo %in% c("Homem.Preta", "Homem.Parda") ~ "Homem.Negra",
      grupo %in% c("Mulher.Preta", "Mulher.Parda") ~ "Mulher.Negra",
      TRUE ~ grupo
    )
  ) %>%
  group_by(VD4011, grupo_simplificado) %>%
  summarise(proporcao = sum(proporcao), .groups = 'drop') %>%
  mutate(grupo_simplificado = factor(grupo_simplificado,
                                     levels = c("Homem.Branca", "Mulher.Branca",
                                                "Homem.Negra", "Mulher.Negra",
                                                "Homem.Amarela", "Mulher.Amarela",
                                                "Homem.Indígena", "Mulher.Indígena",
                                                "Homem.Ignorado", "Mulher.Ignorado")))

# remover grupos de 0%
dados_filtrados <- dados_negra %>%
  filter(proporcao > 0.0001)  # Filtra valores maiores que 0.0001 (praticamente 0%)

dados_tentativa <- dados_filtrados %>%
  group_by(grupo_simplificado) %>%
  filter(max(proporcao) > 0.05) %>%  # Grupos com pelo menos 5% em algum cargo
  ungroup()

# Corrigindo o nome dos cargos
dados_significativos <- dados_tentativa %>%
  mutate(
    Cargo = case_when(
      VD4011 == "Diretores e gerentes" ~ "Diretores/Gerentes",
      VD4011 == "Profissionais das ciências e intelectuais" ~ "Profissionais Intelectuais",
      VD4011 == "Técnicos e profissionais de nível médio" ~ "Técnicos/Nível Médio",
      VD4011 == "Trabalhadores de apoio administrativo" ~ "Apoio Administrativo",
      VD4011 == "Trabalhadores dos serviços, vendedores dos comércios e mercados" ~ "Serviços/Vendas",
      VD4011 == "Trabalhadores qualificados da agropecuária, florestais, da caça e da pesca" ~ "Agropecuária/Florestal",
      VD4011 == "Trabalhadores qualificados, operários e artesões da construção, das artes mecânicas e outros ofícios" ~ "Trabalhadores em Manufaturas", 
      TRUE ~ as.character(VD4011)
    )
  ) %>%
  mutate(Cargo = factor(Cargo, levels = rev(unique(Cargo))))  # Ordenar corretamente

# Gráfico HORIZONTAL
propor_plot <- ggplot(dados_significativos, aes(x = proporcao, y = Cargo, fill = grupo_simplificado)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6, alpha = 0.9) +
  geom_text(aes(label = scales::percent(proporcao, accuracy = 0.1)),
            position = position_dodge(width = 0.7),
            hjust = -0.1, size = 2.9, fontface = "bold", color = "black") +
  scale_x_continuous(labels = scales::percent_format(),
                     expand = expansion(mult = c(0, 0.2))) +
  scale_fill_viridis_d(
    option = "D",
    direction = -1,
    begin = 0.1,
    end = 0.9,
    name = "Gênero e Raça"
  ) +
  labs(title = "PROPORCIONALIDADE NOS CARGOS POR GÊNERO E RAÇA",
       subtitle = "Trabalhadores Celetistas no setor privado",
       x = "Proporção (%)",
       y = "Cargos",
       caption = "Fonte: PNAD Contínua/IBGE (1º Trimestre/2025)
       Foram removidos dados que não performaram igual ou maior que 5% dentro do cargo
       Foram aglomerados Preta e Parda como Negra") +
  theme_economist(base_size = 12) +
  theme(
    axis.text.y = element_text(
      size = 10, 
      face = "bold", 
      color = "black",
      hjust = 1,
      margin = margin(r = 10)
    ),
    axis.title.y = element_text(size = 11, face = "bold", margin = margin(t = 10)),
    axis.text.x = element_text(size = 9),
    axis.title.x = element_text(size = 11, face = "bold", margin = margin(t = 10)),
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5,
                              margin = margin(b = 10)),
    plot.subtitle = element_text(size = 12, hjust = 0.5, color = "gray50",
                                 margin = margin(b = 15)),
    plot.caption = element_text(size = 9, color = "gray60", hjust = 1),
    legend.position = "bottom",
    legend.title = element_text(face = "bold", size = 11, hjust = 0.5),
    legend.text = element_text(size = 9),
    panel.grid.major.y = element_blank(),
    plot.background = element_rect(fill = "#FFF5E0", color = NA),
    panel.background = element_rect(fill = "#FFF5E0"),
    plot.margin = margin(20, 40, 20, 20)  # Margem direita maior para textos
  ) +
  coord_cartesian(clip = "off")  # Permite textos fora da área do gráfico



library(ggthemes)
library(viridis)
library(dplyr)

# Filtrar apenas diretores e gerentes
dados_diretores <- dados_significativos %>%
  filter(VD4011 == "Diretores e gerentes") %>%
  mutate(grupo_simplificado = factor(grupo_simplificado))

# Ordenar por proporção (do maior para o menor)
dados_diretores <- dados_diretores %>%
  arrange(desc(proporcao)) %>%
  mutate(grupo_simplificado = factor(grupo_simplificado, levels = unique(grupo_simplificado)))

# Gráfico de barras VERTICAL para diretores
grafico_diretores <- ggplot(dados_diretores, aes(x = grupo_simplificado, y = proporcao, fill = grupo_simplificado)) +
  geom_col(width = 0.7, alpha = 0.9) +
  geom_text(aes(label = scales::percent(proporcao, accuracy = 0.1)),
            vjust = -0.5, size = 5, fontface = "bold", color = "black") +
  scale_y_continuous(labels = scales::percent_format(),
                     expand = expansion(mult = c(0, 0.2)),
                     limits = c(0, max(dados_diretores$proporcao) * 1.15)) +
  scale_fill_viridis_d(
    option = "D",
    direction = -1,
    name = "Gênero e Raça"
  ) +
  labs(title = "DISTRIBUIÇÃO EM CARGOS DE DIREÇÃO",
       subtitle = "Distribuição por gênero e raça entre diretores e gerentes no setor privado",
       x = "",
       y = "Proporção (%)",
       caption = "Fonte: PNAD Contínua/IBGE (1º Trimestre/2025)
       Foram removidos dados que não performaram igual ou maior que 5% dentro do cargo
       Foram aglomerados Preta e Parda como Negra") +
  theme_economist(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 12, face = "bold"),
    axis.text.y = element_text(size = 11),
    axis.title.y = element_text(size = 13, face = "bold", margin = margin(r = 15)),
    plot.title = element_text(face = "bold", size = 22, hjust = 0.5, margin = margin(b = 15)),
    plot.subtitle = element_text(size = 16, hjust = 0.5, color = "gray50", margin = margin(b = 20)),
    plot.caption = element_text(size = 11, color = "gray60"),
    legend.position = "none",  # Remove legenda redundante
    panel.grid.major.x = element_blank(),
    plot.background = element_rect(fill = "#FFF5E0", color = NA),
    panel.background = element_rect(fill = "#FFF5E0"),
    plot.margin = margin(40, 40, 40, 40)
  )

# Visualizar
print(grafico_diretores)
