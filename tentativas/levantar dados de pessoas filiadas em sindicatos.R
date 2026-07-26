#Dados da PNADcIBGE
#realizar uma matriz
#v. 4.4.1

#matriz tem as seguintes informações: ano,UF, sexo, código do municipio e filiação ao sindicato.

#carregar pacotes
library(PNADcIBGE)
library(survey)
library(convey)
library(magrittr)




# Baixar dados da PNAD Contínua (primeiro 1º trimestre de 2020)
dados_pnad <- get_pnadc(year = 2020, quarter = 1, vars = c("VD4020", "V20097"))

# Filtrar apenas a Região Sul (RS)
dados_rs <- dados_pnad %>% filter(UF == 43)

# Selecionar as variáveis necessárias e criar a matriz
matriz_rs <- dados_rs %>%
  filter(VD4002 == 1) %>%  # Apenas pessoas ocupadas
  select(UF, V2009, V2007, V1023, VD4019)

# Verificar a matriz
head(matriz_rs)


#A matriz matriz_rs terá as seguintes colunas:

#UF: Unidade Federativa (RS).
#V2009: Sexo (1 = Masculino, 2 = Feminino).
#V2007: Idade.
#V1023: Código do município (cidade).
#VD4019: Filiação ao sindicato (1 = Filiado, 2 = Não filiado).