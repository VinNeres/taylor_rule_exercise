# Estimação da Função de Reação do Banco Central do Brasil

![R Version](https://img.shields.io/badge/R-4.3.0%2B-blue)
![Tidyverse](https://img.shields.io/badge/Tidyverse-2.0.0-brightgreen)
![Status](https://img.shields.io/badge/Status-Análise%20Exploratória%20Completa-yellow)

## 1. Visão Geral

Este repositório contém uma análise econométrica da função de reação da política monetária do Banco Central do Brasil (BCB). O objetivo principal é estimar uma Regra de Taylor estendida para entender como o Comitê de Política Monetária (Copom) ajusta a taxa de juros Selic em resposta a desvios da inflação em relação à meta, flutuações da atividade econômica e desalinhamentos da taxa de câmbio.

A análise utiliza dados mensais e avança além da estimação tradicional por Mínimos Quadrados Ordinários (OLS), incorporando a **Regressão Quantílica** para investigar possíveis não-linearidades e assimetrias na resposta do BCB em diferentes cenários econômicos.

## 2. Especificação do Modelo Estrutural

A base da análise é uma Regra de Taylor moderna, inercial (com dinâmica de segunda ordem), e *forward-looking*. A especificação completa investigada é:

$$
i_t = \theta_1 i_{t-1} + \theta_2 i_{t-2} + (1 - \theta_1 - \theta_2) \left [ \overline{rr}_t^{trend} + \pi_t^{meta} + \theta_3 (\pi_{t}^e - \pi_t^{meta}) + \theta_4 h_{t-1} + \theta_5 z_{t-12} \right] + \delta D_t^{covid} + \varepsilon_t^i
$$

Onde as variáveis-chave são:
-   **$i_t$**: Taxa Selic meta.
-   **Inércia ($\theta_1, \theta_2$):** Coeficientes que capturam o gradualismo da política monetária.
-   **$\overline{rr}_t^{trend}$**: Taxa de juros real neutra, estimada como a tendência de longo prazo (Filtro HP) da taxa de juros real esperada *ex-ante*.
-   **$\pi_t^{meta}$**: Meta de inflação oficial.
-   **Gap de Inflação ($\pi_{t}^e - \pi_t^{meta}$):** Desvio da expectativa de inflação para 12 meses (Focus) em relação à meta. $\theta_3$ é o coeficiente de resposta.
-   **Hiato do Produto ($h_{t-1}$):** Desvio cíclico do IBC-Br (ex-agro) de sua tendência (Filtro HP), utilizado com um lag para refletir defasagens de informação. $\theta_4$ é o coeficiente de resposta.
-   **Gap do Câmbio ($z_{t-12}$):** Desvio cíclico do log da taxa de câmbio nominal (R$/US$) de sua tendência (Filtro HP), com lag de 12 meses para capturar a reação a desalinhamentos persistentes. $\theta_5$ é o coeficiente de resposta.
-   **$D_t^{covid}$**: Dummy para o período da pandemia (Mar/2020 a Dez/2021) para controlar por este choque estrutural.

## 3. Metodologia e Principais Insights

O projeto evolui em complexidade, gerando uma narrativa clara sobre o comportamento do BCB.

### 3.1. Análise Exploratória via OLS

Foram estimados três modelos OLS aninhados, adicionando progressivamente o hiato do produto e o gap do câmbio. A especificação mais completa (Modelo 3) provou ser estatisticamente superior, melhorando o ajuste e as propriedades dos resíduos (resolvendo a heterocedasticidade e atenuando a autocorrelação).

*   **Principal Achado (OLS):** A função de reação média do BCB é robustamente descrita por um **"trilema"**, respondendo de forma significante à inflação, ao hiato e ao câmbio.
    *   **Resposta à Inflação ($\hat{\theta}_3 \approx 3.6$):** Forte aderência ao Princípio de Taylor.
    *   **Resposta ao Hiato ($\hat{\theta}_4 \approx 0.8$):** Evidência de um mandato dual.
    *   **Resposta ao Câmbio ($\hat{\theta}_5 \approx 0.16$):** Relevância de desalinhamentos cambiais persistentes.

### 3.2. Análise de Não-Linearidade via Regressão Quantílica

Para investigar se a resposta do BCB é constante em diferentes regimes, foram estimadas regressões quantílicas para os quantis 0.25 (cenários de afrouxamento), 0.50 (cenário mediano) e 0.75 (cenários de aperto).

*   **Principal Insight (Regressão Quantílica):** A análise revela uma **função de reação fortemente não-linear e assimétrica**, um comportamento de **"ativismo nos extremos"**.

| Parâmetro | P25 (Afrouxamento/Recessão) | P50 (Mediana/Normalidade) | P75 (Aperto/Choque Inflacionário) |
| :--- | :---: | :---: | :---: |
| **Resp. Inflação ($\hat{\theta}_3$)** | 3.81 (Forte) | 2.85 (Moderada) | **6.64 (Extremamente Forte)** |
| **Resp. Hiato ($\hat{\theta}_4$)** | 0.89 (Forte) | 0.36 (Fraca/Não-Significante) | **1.06 (Muito Forte)** |

Esta tabela demonstra que:
1.  **Em tempos normais (mediana),** o BCB foca primariamente na inflação de forma moderada, com pouca atenção à atividade econômica.
2.  **Diante de grandes choques (extremos),** o BCB se torna muito mais intervencionista, reagindo com mais força tanto à inflação quanto ao hiato. A reação a choques inflacionários é particularmente agressiva, evidenciando uma postura de **"falcão assimétrico"** (Asymmetric Hawk).

## 4. Estrutura do Código

O script `taylor_rule.R` está organizado da seguinte forma:
1.  **Coleta de Dados:** Utiliza a API do BCB (`rbcb`) para baixar todas as séries primárias (Selic, expectativas, IBC-Br, câmbio, meta).
2.  **Construção das Variáveis:** Trata as séries, calcula as variáveis de gap (via Filtro HP) e as defasagens necessárias.
3.  **Estimação dos Modelos:**
    *   Implementa as três especificações aninhadas via OLS (`lm()`).
    *   Realiza diagnósticos completos nos resíduos (testes de Breusch-Pagan, Breusch-Godfrey, Shapiro-Wilk).
    *   Aplica a correção de erros padrão HAC (Newey-West) para inferência robusta.
    *   Implementa os modelos de Regressão Quantílica (`quantreg::rq()`).
4.  **Cálculo dos Parâmetros Estruturais:** Extrai os coeficientes das regressões e calcula os parâmetros estruturais ($\theta$s) para cada modelo e quantil.

## 5. Próximos Passos

A análise exploratória via OLS e Regressão Quantílica forneceu uma base rica e hipóteses bem definidas. Os próximos passos para aprofundar a pesquisa são:

-   [ ] **Estimação por Variáveis Instrumentais (2SLS/GMM):** Reestimar o modelo completo (`ols_model3`) utilizando 2SLS (`ivreg()`) e GMM para corrigir o viés de endogeneidade inerente às variáveis de inflação, hiato e câmbio. O principal desafio será a seleção de instrumentos fortes e válidos.
-   [ ] **Análise de Quebra Estrutural:** Testar formalmente a estabilidade dos parâmetros ao longo do tempo (ex: pré e pós-crise de 2015).
-   [ ] **Visualização dos Resultados:** Criar gráficos para comparar os coeficientes entre os quantis e visualizar a aderência dos modelos aos dados.

---