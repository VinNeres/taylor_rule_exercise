# Estimação da Regra de Taylor para o Brasil

![R Version](https://img.shields.io/badge/R-4.5.1%2B-blue)
![Tidyverse](https://img.shields.io/badge/Tidyverse-2.0.0-brightgreen)
![Status](https://img.shields.io/badge/Status-Em%20Desenvolvimento-orange)

## 1. Visão Geral

Este repositório contém o código e a metodologia para estimar uma função de reação da política monetária, Regra de Taylor, para o Banco Central do Brasil. O objetivo é entender como o Comitê de Política Monetária - Copom ajusta a taxa de juros Selic em resposta aos desvios das expectativas de inflação em relação à meta e às flutuações da atividade econômica.

O projeto é dividido em duas fases principais:
1.  **Preparação de Dados:** Coleta, tratamento e construção das variáveis macroeconômicas necessárias a partir de fontes públicas, principalmente da API do BCB.
2.  **Estimação Econométrica:** Estimação dos parâmetros da Regra de Taylor utilizando Mínimos Quadrados Ordinários como baseline e Mínimos Quadrados em Dois Estágios para tratar a endogeneidade.

## 2. A Especificação do Modelo

A Regra de Taylor a ser estimada é uma versão moderna, inercial e forward-looking, que inclui uma resposta ao hiato do produto. A especificação é dada pela seguinte equação:

$$
i_t = \theta_1 i_{t-1} + \theta_2 i_{t-2} + (1 - \theta_1 - \theta_2) \left [ \overline{rr}_t^{taylor} + \pi_t^{meta} + \theta_3 (\pi_{t, t+4|t}^e - \pi_t^{meta}) + \theta_4 h_t \right] + \varepsilon_t^i
$$

Onde:
-   **$i_t$**: A meta para a taxa Selic nominal no período $t$.
-   **$i_{t-1}, i_{t-2}$**: A meta da Selic nos dois períodos anteriores, capturando a **inércia** ou suavização da política monetária.
-   **$\overline{rr}_t^{taylor}$**: A taxa de juros real neutra de equilíbrio, variante no tempo.
-   **$\pi_t^{meta}$**: A meta de inflação para o ano-calendário $t$.
-   **$\pi_{t, t+4|t}^e$**: A expectativa de inflação (IPCA) para 12 meses (4 trimestres) à frente, formada no período $t$.
-   **$h_t$**: O hiato do produto, medido como o desvio percentual do PIB em relação ao seu potencial.
-   **$\theta_1, \theta_2$**: Coeficientes de inércia da política monetária.
-   **$\theta_3$**: Coeficiente de resposta ao desvio das expectativas de inflação da meta. O **Princípio de Taylor** requer que $\theta_3 > 1$.
-   **$\theta_4$**: Coeficiente de resposta ao hiato do produto. Espera-se que $\theta_4 > 0$.
-   **$\varepsilon_t^i$**: O choque de política monetária.

## 3. Construção das Variáveis

O script `taylor_rule.R` foca na coleta e construção das variáveis-chave, até o momento:

*   **Expectativas de Inflação ($\pi^e_{t,t+4|t}$):**
    *   Fonte: Sistema de Expectativas de Mercado (Focus) do BCB.
    *   Método: Utiliza a função `rbcb::get_twelve_months_inflation_expectations()`. É coletada a mediana das expectativas de IPCA para 12 meses à frente. Os dados são agrupados mensalmente, utilizando a última observação de cada mês.

*   **Expectativas da Selic para 12 meses:**
    *   Fonte: Sistema de Expectativas de Mercado (Focus) do BCB.
    *   Método: O script utiliza a API do BCB para baixar as expectativas da Selic para as futuras reuniões do Copom. Um complexo tratamento de datas é realizado para identificar a expectativa para a reunião que ocorrerá em aproximadamente 12 meses. Esta série é um insumo crucial para o cálculo da taxa de juros real neutra.

*   **Taxa de Juros Real Neutra ($\overline{rr}_t^{trend}$):**
    *   Esta variável não é diretamente observável. A abordagem utilizada aqui é uma proxy comum na literatura:
        1.  Calcula-se a **taxa de juros real esperada ex-ante**: `(Expectativa Selic 12m) - (Expectativa IPCA 12m)`.
        2.  Aplica-se um **Filtro de Hodrick-Prescott (HP)** sobre esta série para extrair sua tendência de longo prazo. Esta tendência é utilizada como a nossa proxy para $\overline{rr}_t^{taylor}$.

*   **Meta de Inflação ($\pi_t^{meta}$):**
    *   Fonte: Resoluções do Conselho Monetário Nacional (CMN).
    *   Método: As metas anuais são inseridas manualmente em um `tibble`, e a série é expandida para uma frequência mensal para permitir a junção com os demais dados.

## 4. Próximos Passos

O estado atual do projeto foca na preparação dos dados. Os próximos passos para completar a análise são:

-   [ ] **Adicionar Séries Faltantes:** Incluir a série histórica da **Selic Meta** e do **PIB Real** dessazonalizado.
-   [ ] **Calcular o Hiato do Produto:** Estimar o PIB potencial utilizando o Filtro HP sobre o log do PIB Real para calcular a variável $h_t$.
-   [ ] **Estruturar o Banco de Dados Final:** Unir todas as séries em um único `data frame` ou `tsibble` e criar as variáveis defasadas e transformadas necessárias para a regressão.
-   [ ] **Estimação Econométrica:**
    -   Estimar o modelo via **OLS** como um benchmark inicial.
    -   Estimar o modelo via **2SLS**, utilizando defasagens das variáveis como instrumentos para as variáveis endógenas ($\pi^e_{t,t+4|t}$ e $h_t$).
-   [ ] **Análise e Visualização:** Interpretar os coeficientes estimados e criar gráficos para visualizar os resultados e a aderência do modelo aos dados.

---
**Licença:** MIT