# Estimação da Função de Reação do Banco Central do Brasil

![R Version](https://img.shields.io/badge/R-4.5.1-blue)
![Tidyverse](https://img.shields.io/badge/Tidyverse-2.0.0-brightgreen)
![Status](https://img.shields.io/badge/Status-Análise%20Concluída-darkgreen)

## 1. Visão Geral

Este repositório contém uma análise econométrica abrangente da função de reação da política monetária do Banco Central do Brasil (BCB). O objetivo é estimar uma Regra de Taylor estendida para compreender como o Comitê de Política Monetária (Copom) ajusta a taxa de juros Selic em resposta aos desvios da inflação, flutuações da atividade econômica e desalinhamentos da taxa de câmbio.

A análise utiliza dados mensais e emprega uma abordagem metodológica em três estágios:
1.  **Mínimos Quadrados Ordinários (OLS):** Como baseline para explorar a estrutura do modelo e testar especificações.
2.  **Regressão Quantílica:** Para investigar não-linearidades e assimetrias na resposta do BCB em diferentes regimes econômicos.
3.  **Método Generalizado dos Momentos (GMM):** Para obter estimativas consistentes e robustas, corrigindo o viés de endogeneidade inerente ao modelo.

## 2. Especificação do Modelo Estrutural

A base da análise é uma Regra de Taylor moderna, inercial (com dinâmica de segunda ordem), e *forward-looking*. A especificação final investigada é:

$$
i_t = \theta_1 i_{t-1} + \theta_2 i_{t-2} + (1 - \theta_1 - \theta_2) \left [ \overline{rr}_t^{trend} + \pi_t^{meta} + \theta_3 (\pi_{t}^e - \pi_t^{meta}) + \theta_4 h_{t-1} + \theta_5 z_{t-5} \right] + \varepsilon_t^i
$$
*(Nota: Uma dummy para a pandemia foi testada e se mostrou não-significante nos modelos mais completos, sendo omitida da especificação final para parcimônia.)*

As variáveis-chave são:
-   **$i_t$**: Taxa Selic meta.
-   **Inércia ($\theta_1, \theta_2$):** Coeficientes que capturam o gradualismo da política monetária.
-   **$\overline{rr}_t^{trend}$**: Taxa de juros real neutra, estimada como a tendência (Filtro HP) da taxa de juros real esperada *ex-ante*.
-   **Gap de Inflação ($\pi_{t}^e - \pi_t^{meta}$):** Desvio da expectativa de inflação para 12 meses (Focus). $\theta_3$ é o coeficiente de resposta.
-   **Hiato do Produto ($h_{t-1}$):** Desvio cíclico do IBC-Br (ex-agro), com um lag. $\theta_4$ é o coeficiente de resposta.
-   **Gap do Câmbio ($z_{t-5}$):** Desvio cíclico do log do câmbio nominal (R$/US$), com lag de 5 meses para capturar a reação a desalinhamentos persistentes. $\theta_5$ é o coeficiente de resposta.

## 3. Metodologia e Principais Resultados

### 3.1. Análise Exploratória (OLS e Regressão Quantílica)

A análise inicial via OLS demonstrou que a especificação mais completa, incluindo inflação, hiato e câmbio, era estatisticamente superior. A investigação subsequente com **Regressão Quantílica** revelou um dos principais achados do estudo:

*   **Não-Linearidade e Assimetria:** A função de reação do BCB não é linear. O Banco Central exibe um comportamento de **"ativismo nos extremos"**, reagindo de forma muito mais agressiva à inflação e ao hiato durante grandes choques (quantis 0.25 e 0.75) do que em períodos de normalidade (mediana, quantil 0.50). A resposta a choques inflacionários é particularmente forte, caracterizando uma postura de **"falcão assimétrico"**.

### 3.2. Estimação Robusta (GMM)

Para corrigir o viés de endogeneidade, o modelo completo foi reestimado via GMM, utilizando defasagens das variáveis como instrumentos. Os testes de diagnóstico confirmaram a validade da especificação:
*   **Teste de Sargan:** p-valor = 0.140 (Não rejeita a validade dos instrumentos).
*   **Teste de Instrumentos Fracos:** Fortemente rejeitado.

Os resultados do GMM fornecem nossas estimativas finais e mais confiáveis para a **regra de política monetária *média***:

| Parâmetro Estrutural | Estimativa (GMM) | Interpretação |
| :--- | :---: | :--- |
| **Resp. Inflação ($\hat{\theta}_3$)** | **3.24** | Forte aderência ao Princípio de Taylor, garantindo a estabilidade de preços. |
| **Resp. Hiato ($\hat{\theta}_4$)** | **1.04** | Evidência robusta de um mandato dual, com um peso para a atividade econômica ainda maior que o da regra original de Taylor. |
| **Resp. Câmbio ($\hat{\theta}_5$)** | **0.17** | Reação significativa a desalinhamentos cambiais, refletindo a importância do câmbio como canal de transmissão em uma economia aberta. |

O fato de os resultados do GMM serem numericamente próximos aos do OLS (confirmado pelo teste de Wu-Hausman) confere uma camada adicional de robustez aos achados.

## 4. Estrutura do Código

O script `taylor_rule.R` executa a análise completa:
1.  **Coleta de Dados:** Utiliza a API do BCB (`rbcb`) para baixar as séries primárias.
2.  **Construção das Variáveis:** Calcula as variáveis de gap (via Filtro HP), defasagens e a dummy da COVID.
3.  **Estimação dos Modelos:**
    *   Implementa as especificações aninhadas via OLS (`lm()`).
    *   Realiza diagnósticos completos nos resíduos (Breusch-Pagan, Breusch-Godfrey).
    *   Implementa os modelos de Regressão Quantílica (`quantreg::rq()`).
    *   Implementa os modelos GMM/2SLS (`gmm::gmm()` e `ivreg::ivreg()`) com os respectivos testes de especificação.
4.  **Cálculo dos Parâmetros Estruturais:** Extrai os coeficientes de cada modelo e calcula os parâmetros de interesse ($\theta$s).

## 5. Conclusão

A análise econométrica multifacetada revela uma função de reação complexa para o Banco Central do Brasil. Em média, o BCB gerencia um "trilema" entre inflação, atividade e câmbio, com respostas fortes a todos os três. Além disso, a política monetária não é linear, tornando-se significativamente mais ativista em períodos de estresse econômico. Os resultados são robustos a diferentes métodos de estimação e especificações de teste.

---