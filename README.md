# Nonlinearities in the Reaction Function of the Central Bank of Brazil: A Quantile GMM Analysis

This repository contains the code and data to reproduce the results of the paper *"Nonlinearities in the Reaction Function of the Central Bank of Brazil: A Quantile GMM Analysis"*. The study asks whether the Central Bank of Brazil (BCB) reacts uniformly across different states of the economy, or whether its reaction function shifts between easing, normal, and tightening monetary scenarios.

The final version of the paper is available at [`paper/working_paper_qgmm_enUS_formatted.pdf`](paper/working_paper_qgmm_enUS_formatted.pdf).

## Overview

Conventional Taylor rules assume a linear, constant monetary policy response. This paper estimates an extended, inertial, and forward-looking Taylor rule for Brazil with **single-equation Quantile GMM (QGMM)**, which combines the flexibility of quantile regression with the consistency of GMM under endogeneity. The method builds on the instrumental moment conditions of Chernozhukov and Hansen (2006), within the framework of Firpo et al. (2022). To the best of the author's knowledge, it is the first application of single-equation QGMM to a central bank reaction function.

The rule is estimated at quantiles **τ ∈ {0.25, 0.50, 0.75}** of the conditional distribution of the policy rate, interpreted as **easing, normal, and tightening** regimes, using monthly data from **January 2006 to August 2025** (236 observations).

## Main Findings

1. **Conditional mean (OLS/GMM):** The BCB complies with the Taylor Principle, with an inflation response (θ₃) between 3.2 and 3.6. It is highly gradualist, with inertia (θ₁ + θ₂) ≈ 0.95. In the fuller specifications it also responds significantly to the output gap (θ₄ up to 1.04) and to the exchange rate gap (θ₅ = 0.165 in GMM M3).

2. **Easing regime (τ = 0.25): broad-based activism.** The inflation response is the largest in the distribution (θ₃ = 5.523, *p* < 0.05, QGMM M3). The output gap (3.138) and exchange rate (0.589) responses are economically large but imprecisely estimated in the full model. The intermediate model (QGMM M2) captures a significant output gap response (θ₄ = 0.708, *p* < 0.10).

3. **Tightening regime (τ = 0.75): the "asymmetric hawk."** Policy becomes nearly unidimensional. The inflation response stays strong (θ₃ = 3.903, *p* < 0.01), while the output gap (0.342) and the exchange rate (0.040) lose statistical significance. The pattern is robust across Models 1–3.

4. **Normal regime (τ = 0.50):** Autoregressive persistence dominates the identification of the response parameters (θ₃ = 1.429, not significant in QGMM M3). This reflects a local identification limitation, not an absence of reaction. In more parsimonious specifications the inflation response remains significant.

5. **Structural gradualism:** Interest rate inertia stays high and stable (0.948–0.977) across all quantiles and models. Copom's gradualism is therefore a structural feature of Selic management, not a contingent one.

**Baseline results: QGMM, Model 3 (structural parameters)**

| Parameter | P25 | P50 | P75 |
|---|---|---|---|
| θ₃ (Inflation) | 5.523** (2.350) | 1.429 (1.167) | 3.903*** (0.889) |
| θ₄ (Output gap) | 3.138 (2.013) | 1.739 (1.131) | 0.342 (0.452) |
| θ₅ (Exchange rate) | 0.589 (0.392) | 0.296 (0.207) | 0.040 (0.089) |
| Inertia (θ₁ + θ₂) | 0.977*** (0.013) | 0.970*** (0.014) | 0.952*** (0.015) |

<sub>\* *p* < 0.10; \*\* *p* < 0.05; \*\*\* *p* < 0.01. Delta-method standard errors in parentheses. Hansen's J-test does not reject instrument exogeneity at 5% in any GMM or QGMM specification.</sub>

In short, the BCB does not follow a linear Taylor rule. Its rule is conditioned on the macroeconomic regime: it alternates between broad activism in downturns and a strict focus on inflation during tightening phases, while consistently preserving a high degree of gradualism.

## Methodology

### Specification

The structural form follows the framework of the BCB's small-scale semistructural models:

$$
i_t = \theta_1 i_{t-1} + \theta_2 i_{t-2} + (1 - \theta_1 - \theta_2)\left[ rr_t^{trend} + \pi_t^{target} + \theta_3 (\pi_t^e - \pi_t^{target}) + \theta_4 h_{t-1} + \theta_5 z_{t-5} \right] + \varepsilon_t^i
$$

Estimation uses the form centered on the long-run anchor $i_t^{LR} = rr_t^{trend} + \pi_t^{target}$:

$$
(i_t - i_t^{LR}) = \theta_1 (i_{t-1} - i_t^{LR}) + \theta_2 (i_{t-2} - i_t^{LR}) + \gamma_\pi (\pi_t^e - \pi_t^{target}) + \gamma_y h_{t-1} + \gamma_z z_{t-5} + \varepsilon_t^i
$$

with $\gamma_k = (1 - \theta_1 - \theta_2)\,\theta_k$. The structural parameters θ₃, θ₄, and θ₅ (long-run responses) are recovered after estimation.

The equation is estimated in three nested specifications:

- **M1:** inflation gap only;
- **M2:** adds the output gap;
- **M3:** adds the exchange rate gap (baseline).

### Estimators

| Estimator | Role |
|---|---|
| OLS | Initial benchmark (inconsistent under endogeneity) |
| GMM | Consistent conditional mean |
| Quantile Regression (QR) | Preliminary evidence of nonlinearity (no endogeneity correction) |
| **Quantile GMM (QGMM)** | **Central estimator: consistent quantile estimates under endogeneity** |

QGMM solves, for each quantile τ, the moment condition

$$
E\left[ Z_t \left( \tau - \mathbb{1}\left( (i_t - i_t^{LR}) - X_t'\beta_\tau \le 0 \right) \right) \right] = 0
$$

using the instrument set (lags of the model's own variables)

$$
Z_t = \{1,\ i_{t-1},\ i_{t-2},\ (\pi_{t-1}^e - \pi_{t-1}^{target}),\ (\pi_{t-2}^e - \pi_{t-2}^{target}),\ h_{t-2},\ h_{t-3},\ z_{t-6},\ z_{t-7}\}
$$

The optimal weighting matrix is estimated in two steps (Newey and McFadden, 1994), with a Bartlett kernel and the Andrews (1991) bandwidth. Optimization uses Nelder–Mead. Instrument validity is assessed with Hansen's J-test for every model and quantile.

## Data

All series are from the BCB Time Series Management System (SGS), retrieved with the [`rbcb`](https://github.com/wilsonfreitas/rbcb) package:

| Variable | Definition | Source |
|---|---|---|
| Policy rate ($i_t$) | Selic target, % p.a. | SGS 432 |
| Inflation expectations ($\pi_t^e$) | Focus survey median, 12 months ahead | SGS 4515 |
| Inflation target ($\pi_t^{target}$) | % p.a. | SGS 13521 |
| Output gap ($h_{t-1}$) | HP cycle of log IBC-Br excluding agriculture | SGS 29608 |
| Exchange rate gap ($z_{t-5}$) | HP cycle of the log nominal BRL/USD rate, lagged five periods | SGS 1 |
| Neutral real rate ($rr_t^{trend}$) | HP trend of the ex-ante real rate ($i_t - \pi_t^e$) | Constructed |

## Repository Structure

```
├── data/
│   ├── dados_reg_adj.xlsx           # Estimation dataset used in the paper (first 236 obs.)
│   └── dados_reg_att_*.xlsx         # Later data updates (not used in the paper)
├── scripts/
│   ├── gmm_qr_functions.R           # Single-equation QGMM implementation (gmm_qr())
│   ├── taylor_gmm_qr.R              # Data download/construction and OLS, QR, GMM, QGMM estimation
│   ├── inferencia_nao_quantil.R     # Structural parameters for OLS/GMM (delta method)
│   ├── inferencia_quantil.R         # Structural parameters for QR/QGMM (delta method)
│   ├── inferencia_bootstrap_*.R     # Bootstrap inference (robustness)
│   ├── testes_tabelas_plots.R       # Unit root (ERS) and Chow tests, figures
│   └── taylor_tables.R              # Summary tables
├── paper/                           # Paper source (Quarto/LaTeX), bibliography and final PDF
└── paper_presentation/              # Presentation slides
```

> Code comments and some variable names are in Portuguese.

## Reproducing the Results

Requirements: R (≥ 4.1) and the packages `tidyverse`, `lubridate`, `tsibble`, `rbcb`, `ivreg`, `sandwich`, `lmtest`, `quantreg`, `gmm`, `car`, `urca`, `strucchange`, `knitr`, `kableExtra`, `patchwork`, `readxl` and `writexl`.

The scripts are meant to run **sequentially in the same R session** from the repository root, because later scripts use objects created by earlier ones:

1. `scripts/taylor_gmm_qr.R`: downloads and builds the series, then estimates all OLS, QR, GMM, and QGMM models. Estimation uses the frozen dataset `data/dados_reg_adj.xlsx` so that the paper's sample can be reproduced exactly.
2. `scripts/inferencia_nao_quantil.R`: structural parameters for the conditional mean models (Table 4).
3. `scripts/inferencia_quantil.R`: structural parameters for QR and QGMM (Tables 5 and 6).
4. `scripts/testes_tabelas_plots.R`: unit root and structural break tests, and figures (Table 1, Figure 1).

## Citation

If you use this code or these results, please cite:

> Conceição, V. N. (2026). "Nonlinearities in the Reaction Function of the Central Bank of Brazil: A Quantile GMM Analysis". *Brazilian Review of Econometrics*.

## Contact

Vinícius Neres da Conceição
- [E-mail](mailto:vneres.dc@hotmail.com)
- [LinkedIn](https://www.linkedin.com/in/vinícius-neres-1601)
- [GitHub](https://github.com/VinNeres)
