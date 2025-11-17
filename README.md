# Uma Análise da Função de Reação Não-Linear do Banco Central do Brasil

![R Version](https://img.shields.io/badge/R-4.4.1-blue)
![Tidyverse](https://img.shields.io/badge/Tidyverse-2.0.0-brightgreen)
![Status](https://img.shields.io/badge/Status-Análise%20Concluída-darkgreen)

## 1. Visão Geral e Motivação

Este repositório apresenta uma análise econométrica detalhada da função de reação da política monetária do Banco Central do Brasil (BCB). O objetivo central é estimar uma **Regra de Taylor estendida** para quantificar como o Comitê de Política Monetária (Copom) ajusta a Taxa Selic em resposta a desvios da inflação, flutuações da atividade econômica e desalinhamentos da taxa de câmbio.

A principal contribuição deste trabalho é a aplicação de uma metodologia de fronteira, o **GMM Quantílico (QGMM)**, para investigar se a "regra" da política monetária é constante ou se ela se altera em diferentes regimes econômicos — como períodos de normalidade versus cenários de estresse inflacionário ou recessivo.

## 2. Metodologia

A análise emprega uma abordagem progressiva em quatro estágios para garantir a robustez dos resultados:

1.  **OLS (Mínimos Quadrados Ordinários):** Como *baseline* para explorar a estrutura do modelo e a significância das variáveis.
2.  **Regressão Quantílica (QR):** Para obter a primeira evidência de não-linearidades, estimando a regra em diferentes quantis da distribuição de juros.
3.  **GMM (Método Generalizado dos Momentos):** Para obter estimativas consistentes da resposta **média**, corrigindo o viés de endogeneidade através de variáveis instrumentais.
4.  **GMM Quantílico (QGMM):** A metodologia principal, que unifica a QR e o GMM para estimar a **função de reação não-linear de forma consistente**, livre do viés de endogeneidade.

A validade da especificação GMM/QGMM é rigorosamente testada através do **Teste J de Hansen**, que confirma a exogeneidade do conjunto de instrumentos em todas as especificações.

## 3. Especificação do Modelo

A análise se baseia em uma Regra de Taylor moderna, inercial (*forward-looking*), inspirada nos modelos de pequeno porte do próprio BCB.

### 3.1. Forma Estrutural

$$
i_t = \theta_1 i_{t-1} + \theta_2 i_{t-2} + (1 - \theta_1 - \theta_2) \left [ \overline{rr}_t^{trend} + \pi_t^{meta} + \theta_3 (\pi_{t}^e - \pi_t^{meta}) + \theta_4 h_{t-1} + \theta_5 z_{t-5} \right] + \varepsilon_t^i
$$

### 3.2. Forma Estimável

O modelo é estimado em termos de desvios da taxa de juros de sua âncora de longo prazo ($i_t^{LR} = \overline{rr}_t^{trend} + \pi_t^{meta}$), o que impõe as restrições teóricas do modelo e melhora as propriedades estatísticas das séries.

$$
\begin{align*}
(i_t - i_t^{LR}) &= \theta_1 (i_{t-1} - i_t^{LR}) + \theta_2 (i_{t-2} - i_t^{LR}) \\
&+ \gamma_\pi (\pi_{t}^e - \pi_t^{meta}) + \gamma_y h_{t-1} + \gamma_z z_{t-5} + \varepsilon_t^i
\end{align*}
$$

Os parâmetros estruturais ($\theta_3, \theta_4, \theta_5$) são recuperados algebricamente após a estimação dos coeficientes de curto prazo ($\gamma$s).

## 4. Dados e Análise Descritiva

-   **Frequência e Período:** Dados mensais de jan/2006 a dez/2023.
-   **Fontes:** API do Banco Central do Brasil (BCB), Sistema Focus e Conselho Monetário Nacional (CMN).
-   **Análise Preliminar:** Testes de raiz unitária (ERS DF-GLS) validam a estacionariedade das variáveis em "gap" utilizadas na regressão. Análise de quebra estrutural (Teste de Chow) na série da Selic aponta para uma mudança de regime em meados de 2017, motivando a investigação de não-linearidades.

## 5. Principais Resultados

### 5.1. A Resposta Média (GMM)

A estimação via GMM, que corrige a endogeneidade, revela uma função de reação média robusta. A Tabela abaixo resume os resultados para a especificação mais completa (Modelo 3).

| Parâmetro Estrutural | Estimativa (GMM) | Interpretação |
|:---|:---:|:---|
| **Resp. Inflação ($\hat{\theta}_3$)** | **3.240*** | Forte aderência ao Princípio de Taylor. |
| **Resp. Hiato ($\hat{\theta}_4$)** | **1.041*** | Evidência de um mandato dual robusto. |
| **Resp. Câmbio ($\hat{\theta}_5$)** | **0.165** | Reação significativa a desalinhamentos cambiais. |
| **Inércia Total ($\hat{\theta}_1+\hat{\theta}_2$)** | **0.953*** | Altíssimo grau de gradualismo na política monetária. |
*Nota: Significância: `*** p<0.01`.*

### 5.2. A Resposta Não-Linear (QGMM) - O Principal Achado

A análise via QGMM revela que a resposta média esconde uma heterogeneidade crucial. O comportamento do BCB muda drasticamente dependendo do cenário econômico. A tabela a seguir resume os parâmetros estruturais para o Modelo 3 em diferentes quantis.

| Parâmetro Estrutural | GMM (Média) | QGMM (P25 - Afrouxamento) | QGMM (P50 - Mediana) | QGMM (P75 - Aperto) |
|:---|:---:|:---:|:---:|:---:|
| **Resp. Inflação ($\theta_3$)** | 3.240*** | **4.546*** | 2.214** | **3.844*** |
| **Resp. Hiato ($\theta_4$)** | 1.041*** | **2.019*** | 0.891** | 0.431 |
| **Resp. Câmbio ($\theta_5$)** | 0.165** | 0.420*** | 0.175** | 0.046 |

**Interpretação:**
1.  **"Ativismo nos Extremos":** O BCB é significativamente mais reativo em períodos de estresse (P25 e P75) do que em tempos de normalidade (P50).
2.  **"Falcão Assimétrico":** A reação a choques inflacionários (P75) é extremamente forte, com foco quase exclusivo na inflação. A resposta ao hiato e ao câmbio perde força nesse cenário.
3.  **Preocupação com Recessão:** Em cenários de afrouxamento (P25), a reação a **todos** os fatores se intensifica, especialmente ao hiato do produto, demonstrando uma forte aversão a recessões.

## 6. Conclusões

A análise econométrica multifacetada revela uma função de reação complexa e sofisticada para o Banco Central do Brasil. Os resultados, robustos a diferentes métodos de estimação e validados por testes de especificação, apontam para três conclusões principais:

1.  **Regra do Trilema:** Em média, o BCB gerencia simultaneamente os desvios da inflação, da atividade econômica e do câmbio.
2.  **Gradualismo Elevado:** A política monetária é caracterizada por uma alta inércia em todos os cenários.
3.  **Não-Linearidade Assimétrica:** A intensidade da resposta do BCB não é constante. Ela se torna significativamente mais ativista em períodos de estresse econômico, com uma postura de **"falcão assimétrico"** em choques inflacionários e uma forte aversão a recessões em choques desinflacionários.

---