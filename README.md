# 🇧🇷 Análise do Mercado de Trabalho Brasileiro (nov/23)

> **Repositório oficial da análise de conjuntura do Mercado de Trabalho, com foco em dados da PNAD Contínua e indicadores macroeconômicos.**

[![R](https://img.shields.io/badge/Made_with-R-blue?style=for-the-badge&logo=R)](https://www.r-project.org/)
[![Data Source](https://img.shields.io/badge/Data-IBGE%20%26%20BCB-orange?style=for-the-badge)](https://www.ibge.gov.br/)
[![Status](https://img.shields.io/badge/Status-Active-success?style=for-the-badge)]()

## 📄 Sobre o Projeto

Este projeto realiza uma análise quantitativa profunda da dinâmica do mercado de trabalho no Brasil. O código automatiza a extração de dados públicos (API do SIDRA e Banco Central), realiza tratamentos estatísticos (como ajuste sazonal) e gera visualizações para monitoramento de conjuntura.

O trabalho serviu de base para o relatório **"Análise do Mercado de Trabalho"** da disciplina *Macroeconomia Aplicada* que foi ministrada pelo André Valério, cobrindo o período de nov-23 com ênfase na recuperação pós-pandemia e na relação entre desemprego e variáveis macroeconômicas (inflação e juros).

## 📊 Principais Indicadores Analisados

O script `analise-mercado-trabalho.R` aborda as seguintes dimensões:

* **Desemprego:** Taxa de desocupação (Nível e Variação YoY) e população desocupada.
* **Ajuste Sazonal:** Decomposição de séries temporais para análise de tendência (via `dynlm` e `mFilter`).
* **Participação e Ocupação:** Taxa de participação na força de trabalho e categorização dos ocupados (Formal, Informal, Conta Própria, etc.).
* **Renda:** Comparativo entre **Renda Nominal** e **Renda Real**, evidenciando a perda/ganho de poder de compra.
* **Horas Trabalhadas:** Análise de horas habituais por gênero, faixa etária e nível de instrução.
* **Subutilização:** Monitoramento da taxa de subocupação por insuficiência de horas.
* **Macroeconomia:**
    * **Curva de Phillips:** Correlação entre Desemprego e Inflação (IPCA).
    * **Política Monetária:** Relação entre Desemprego e Taxa Selic.
    * **Atividade:** Índice de Atividade Econômica do Banco Central (IBC-Br).

## 🛠 Tecnologias e Pacotes

A análise foi desenvolvida inteiramente em **R**, utilizando uma abordagem moderna de *Tidyverse* para manipulação de dados e APIs oficiais para garantir reprodutibilidade.

### Pacotes Principais
* `sidrar`: Coleta direta da PNAD Contínua (IBGE).
* `rbcb`: Coleta de séries do Banco Central (Selic, IBC-Br, Expectativas).
* `tidyverse` (`ggplot2`, `dplyr`): Manipulação e visualização de dados.
* `dynlm` & `mFilter`: Modelagem de séries temporais e filtros de sazonalidade.
* `zoo` & `lubridate`: Tratamento de datas e trimestres móveis.

## 🚀 Como Executar

1.  **Clone o repositório:**
    ```bash
    git clone [https://github.com/seu-usuario/Labor-Macro-BR.git](https://github.com/seu-usuario/Labor-Macro-BR.git)
    ```

2.  **Abra o projeto no RStudio.**

3.  **Instale as dependências:**
   O script possui uma verificação automática, mas você pode adiantar rodando:
    ```r
    pacotes <- c("tidyverse", "sidrar", "rbcb", "ipeadatar", "mFilter", "dynlm", "zoo")
    install.packages(pacotes)
    ```

4.  **Execute o Script:**
    Rode o arquivo `analise-mercado-trabalho.R`. Ele fará o download das séries mais recentes automaticamente e gerará os gráficos na sua área de plotagem.

## 📈 Exemplo de Visualização

O código gera gráficos comparativos como este (exemplo conceitual da relação Renda Nominal vs Real):

```r
# Trecho do código para plotagem de Renda
ggplot(renda_df, aes(x = time)) +
  geom_line(aes(y = renda_nom, colour = 'Renda Nominal')) +
  geom_line(aes(y = renda_real, colour = 'Renda Real')) +
  labs(title = 'Renda Nominal vs Real (PNADC)', y = 'R$')
```
---
Este projeto é de cunho acadêmico e educacional, desenvolvido no âmbito da disciplina Macroeconomia Aplicada.
