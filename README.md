# Não-Linearidades na Função de Reação do Banco Central do Brasil: Uma Análise via GMM Quantílico

Este repositório contém o código e os dados para reproduzir os resultados do working paper "Não-Linearidades na Função de Reação do Banco Central do Brasil: Uma Análise via GMM Quantílico". O estudo investiga se o Banco Central do Brasil (BCB) reage de forma assimétrica a diferentes cenários macroeconômicos.

## Visão Geral do Projeto

Modelos tradicionais, como a Regra de Taylor, assumem que a resposta da política monetária é linear e constante. Este projeto desafia essa premissa, investigando se a função de reação do BCB se altera entre regimes de aperto, normalidade e afrouxamento monetário.

A principal contribuição é a aplicação do **GMM Quantílico (QGMM)**, metodologia proposta por Firpo et al. (2022), para estimar uma Regra de Taylor estendida. Este método permite obter estimativas consistentes de coeficientes quantílicos mesmo na presença de endogeneidade, um problema inerente aos modelos de política monetária.

## Principais Achados

Os resultados, baseados em dados mensais de 2006 a 2025, revelam uma função de reação **estado-dependente e não-linear**:

1.  **"Falcão Assimétrico" em Cenários de Aperto (Quantil 0.75):**
    *   Quando os juros já estão em patamares elevados, o BCB adota uma postura de "falcão", priorizando **quase exclusivamente o controle inflacionário**. A resposta ao hiato do produto e ao câmbio perde significância estatística.

2.  **Ativismo Amplo em Cenários de Afrouxamento (Quantil 0.25):**
    *   Em contextos de juros baixos e atividade fraca, o BCB demonstra seu comportamento mais reativo. A sensibilidade ao **hiato do produto** é quase cinco vezes maior que a média, indicando forte aversão a recessões. A resposta à inflação e ao câmbio também se intensifica.

3.  **Gradualismo Estrutural:**
    *   A **inércia** da política monetária (suavização) permanece elevada e estável em todos os quantis, confirmando que o gradualismo é uma característica estrutural da condução da Selic, e não contingente ao regime.

Em síntese, o BCB não opera com uma regra linear, mas com uma função de reação que se adapta ao estado da economia, alternando entre ativismo amplo e foco unidimensional na inflação.

## Metodologia em Resumo

A análise empírica se baseia na estimação de uma Regra de Taylor estendida, inercial e *forward-looking*:

$$
(i_t - i_t^{LR}) = \theta_1 (i_{t-1} - i_t^{LR}) + \theta_2 (i_{t-2} - i_t^{LR}) + \gamma_\pi (\pi_{t}^e - \pi_t^{meta}) + \gamma_y h_{t-1} + \gamma_z z_{t-5} + \varepsilon_t^i
$$

Onde $(i_t - i_t^{LR})$ é o desvio da Selic em relação à sua âncora de longo prazo, e os regressores são os desvios da inflação, hiato do produto e gap cambial.

#### Estimadores Utilizados:
-   **OLS e GMM:** Para estabelecer uma linha de base da resposta média condicional.
-   **Regressão Quantílica (RQ):** Para uma análise preliminar das não-linearidades (sem correção de endogeneidade).
-   **GMM Quantílico (QGMM):** O estimador central, que combina a flexibilidade da RQ com a consistência do GMM, usando defasagens das variáveis como instrumentos. A validade dos instrumentos é confirmada pelo Teste J de Hansen.

## Citação

Se você utilizar o código ou os resultados deste projeto, por favor, cite o working paper:

> Conceição, V. N. (2024). "Não-Linearidades na Função de Reação do Banco Central do Brasil: Uma Análise via GMM Quantílico". *Working Paper*.

## Contato

Vinícius Neres da Conceição:
- [E-mail](vneres.dc@hotmail.com);
- [Linkedin](www.linkedin.com/in/vinícius-neres-1601);
- [Github](https://github.com/VinNeres)