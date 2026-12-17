# Dissertação — Sindicalização no Rio Grande do Sul (PNAD Contínua, 2012–2024)

Repositório de scripts em R desenvolvidos para a dissertação de mestrado sobre a dinâmica da sindicalização entre trabalhadores celetistas no Rio Grande do Sul, com base nos microdados da **PNAD Contínua anual (1ª visita)** do IBGE.

## Fonte dos dados e recorte analítico

- **Fonte:** Pesquisa Nacional por Amostra de Domicílios Contínua (PNAD Contínua anual, 1ª visita), acessada diretamente via pacote `PNADcIBGE` (`interview = 1`, com desenho amostral complexo `svyrep.design`). Os microdados brutos não são armazenados no repositório.
- **Unidade geográfica:** Rio Grande do Sul (`UF == "Rio Grande do Sul"`).
- **Universo:** pessoas ocupadas (`VD4002`) com vínculo formal celetista (`VD4009`: empregado no setor privado com carteira, trabalhador doméstico com carteira e empregado no setor público com carteira).
- **Período:** 2012–2019 e 2022–2024 (2020 e 2021 omitidos devido à ausência de coleta comparável do módulo de filiação sindical `V4097` na 1ª visita).

## Estrutura do repositório

```text
dissertacao/
├── dissertacao.Rproj
├── selecao_anos.R          # Seleção dos anos para estatística descritiva (2013, 2018, 2022 e 2024)
├── tab_contingencia/       # Scripts anuais de tabelas de contingência para o RS (2012–2019 e 2022–2024)
├── regressao/              # Modelos de regressão logística para o RS (2013 e 2024)
│   ├── reg_log_2013_ori.R
│   ├── reg_log_2013_rs.R
│   ├── reg_log_2024_ori.R
│   └── reg_log_2024_rs.R
├── csv_cont_filiados/      # Saídas em CSV de contingência dos filiados
├── csv_txsind/             # Saídas em CSV de taxas de sindicalização
└── tentativas/             # Scripts exploratórios, gráficos e testes intermediários da pesquisa
```

## Principais scripts

- **`selecao_anos.R`**: resume os critérios de seleção dos quatro anos analisados na estatística descritiva (`2013`, `2018`, `2022` e `2024`) a partir da série observada entre 2012 e 2024.
- **`tab_contingencia/tab_cont_amostra_rs_<ano>.R`**: estima as distribuições amostrais ponderadas e taxas de sindicalização para cada ano da série (`2012–2019` e `2022–2024`).
- **`regressao/reg_log_2013_rs.R` e `regressao/reg_log_2024_rs.R`** *(além das versões `*_ori.R`)*: estimam modelos de regressão logística ponderados pelo plano amostral (`survey`) para 2013 e 2024, considerando sexo (`V2007`), cor/raça (`V2010`), faixa etária (`VD2006`), escolaridade (`VD3004`), tempo no trabalho (`V4040`), rendimento (`VD4020`), setor econômico (`VD4010`), local de trabalho (`V4022`) e porte da empresa (`V4018`).
- **`tentativas/`**: reúne rascunhos, cruzamentos exploratórios, gráficos (`.png`) e tabelas auxiliares (`.csv`) produzidos ao longo da investigação.

## Pré-requisitos e execução

- **R:** `4.5.1` ou `4.6.1`.
- **Principais pacotes utilizados:**

```r
install.packages(c(
  "PNADcIBGE", "survey", "srvyr", "convey", "dplyr", "car",
  "ggplot2", "ggthemes", "geobr", "Matrix", "survival",
  "knitr", "kableExtra"
))
```

Para executar, abra o arquivo `dissertacao.Rproj` no RStudio e rode os scripts em `tab_contingencia/`, `selecao_anos.R` e `regressao/` conforme a etapa desejada *(observação: os scripts de `tab_contingencia/` e `regressao/` fazem download online dos microdados do IBGE)*.
