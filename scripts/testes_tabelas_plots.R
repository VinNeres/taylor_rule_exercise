# teste_raiz_unitaria ----------------------------------------------------
library(urca)
library(knitr)
library(dplyr)

vars_to_test <- dados_reg_adj %>%
  dplyr::select(
    `Juros (Selic)` = selic,
    `Log Atividade (ln_ibc_ex_agro)` = ln_ibc_ex_agro,
    `Log Câmbio (ln_usdbrl)` = usdbrl, # Assumindo que você tem log(usdbrl) no df
    `Gap de Inflação (inf_gap)` = inf_gap,
    `Hiato do Produto (hiato_ex_agro)` = hiato_ex_agro,
    `Gap do Câmbio (usdbrl_gap)` = usdbrl_gap
  ) %>%
  # Adiciona o log do câmbio se não estiver presente
  mutate(`Log Câmbio (ln_usdbrl)` = if("Log Câmbio (ln_usdbrl)" %in% names(.)) `Log Câmbio (ln_usdbrl)` else log(usdbrl))

run_ers_test <- function(series, model = "trend", lag = 4) {
  test_result <- ur.ers(series, type = "DF-GLS", model = model, lag.max = lag)
  
  # Extrai a estatística de teste e os valores críticos
  test_stat <- test_result@teststat[1]
  crit_vals <- test_result@cval[1, ] # Valores críticos para 1%, 5%, 10%
  
  # Determina a significância
  sig <- case_when(
    test_stat < crit_vals[1] ~ "***",
    test_stat < crit_vals[2] ~ "**",
    test_stat < crit_vals[3] ~ "*",
    TRUE ~ ""
  )
  
  return(
    list(
      `Estatística` = round(test_stat, 3),
      `VC (1%)` = crit_vals[1],
      `VC (5%)` = crit_vals[2],
      `Conclusão` = ifelse(sig != "", paste0("Rejeita H0 ", sig), "Não Rejeita H0")
    )
  )
}

stationarity_results <- bind_rows(
  bind_cols(tibble(Variável = "Juros (Selic)"), run_ers_test(vars_to_test$`Juros (Selic)`, model = "trend")),
  bind_cols(tibble(Variável = "Log Atividade"), run_ers_test(vars_to_test$`Log Atividade (ln_ibc_ex_agro)`, model = "trend")),
  bind_cols(tibble(Variável = "Log Câmbio"), run_ers_test(vars_to_test$`Log Câmbio (ln_usdbrl)`, model = "trend")),
  bind_cols(tibble(Variável = "Gap de Inflação"), run_ers_test(vars_to_test$`Gap de Inflação (inf_gap)`, model = "constant")),
  bind_cols(tibble(Variável = "Hiato do Produto"), run_ers_test(vars_to_test$`Hiato do Produto (hiato_ex_agro)`, model = "constant")),
  bind_cols(tibble(Variável = "Gap do Câmbio"), run_ers_test(vars_to_test$`Gap do Câmbio (usdbrl_gap)`, model = "constant"))
)

cat("\n\n--- Tabela: Testes de Raiz Unitária (ERS DF-GLS) ---\n")
kable(stationarity_results, format = "pipe", 
      caption = "Testes de Estacionariedade. H0: A série possui raiz unitária.")
################################################################################

# quebra_estrutural ------------------------------------------------------
library(strucchange)

fs <- Fstats(selic ~ 1, data = dados_reg_adj)

breakpoint_date <- dados_reg_adj$date_ref[breakpoints(fs)$breakpoints]

plot_quebra_selic <- ggplot(dados_reg_adj, aes(x = as.Date(paste0(date_ref, "-01")), y = selic)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_vline(xintercept = as.Date(paste0(breakpoint_date, "-01")), 
             linetype = "dashed", color = "red", linewidth = 1.2) +
  geom_text(aes(x = as.Date(paste0(breakpoint_date, "-01")), y = max(selic) * 0.9, 
                label = paste("Quebra Estrutural\n", breakpoint_date)), 
            hjust = -0.1, color = "red", size = 4) +
  labs(
    title = "Análise de Quebra Estrutural na Taxa Selic",
    subtitle = "Data da quebra mais provável detectada pelo teste de Chow",
    x = "Ano",
    y = "Taxa Selic (%)"
  ) +
  theme_minimal(base_size = 14)

print(plot_quebra_selic)
################################################################################

# graficos ----------------------------------------------------------------
library(ggplot2)
library(tidyr)
library(patchwork)

plot_selic_inf <- dados_reg_adj %>%
  dplyr::select(date_ref, `Selic Meta` = selic, `Expectativa IPCA (12m)` = ipca_exp_12m, `Meta IPCA` = meta_ipca) %>%
  pivot_longer(-date_ref, names_to = "Variavel", values_to = "Valor") %>%
  ggplot(aes(x = as.Date(paste0(date_ref, "-01")), y = Valor, color = Variavel, linetype = Variavel)) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = c("Selic Meta" = "black", "Expectativa IPCA (12m)" = "firebrick", "Meta IPCA" = "steelblue")) +
  scale_linetype_manual(values = c("Selic Meta" = "solid", "Expectativa IPCA (12m)" = "dashed", "Meta IPCA" = "dotted")) +
  labs(title = "Política Monetária e Inflação", x = "Ano", y = "Taxa (%)", color = "", linetype = "") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "top")

plot_hiato <- ggplot(dados_reg_adj, aes(x = as.Date(paste0(date_ref, "-01")))) +
  geom_line(aes(y = hiato_ex_agro, color = "Hiato do Produto"), linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  scale_color_manual(values = c("Hiato do Produto" = "forestgreen")) +
  labs(title = "Hiato do Produto (IBC-Br ex-agro)", x = "Ano", y = "Desvio % da Tendência", color = "") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none")

plot_cambio <- dados_reg_adj %>%
  mutate(usdbrl_trend_exp = exp(usdbrl_trend)) %>% # Converte a tendência de log para nível
  dplyr::select(date_ref, `Câmbio (R$/US$)` = usdbrl, `Tendência (Filtro HP)` = usdbrl_trend_exp) %>%
  pivot_longer(-date_ref, names_to = "Variavel", values_to = "Valor") %>%
  ggplot(aes(x = as.Date(paste0(date_ref, "-01")), y = Valor, color = Variavel)) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = c("Câmbio (R$/US$)" = "darkorchid", "Tendência (Filtro HP)" = "orange")) +
  labs(title = "Taxa de Câmbio e sua Tendência de Longo Prazo", x = "Ano", y = "R$ / US$", color = "") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "top")
  
final_plot <- (plot_selic_inf) / (plot_hiato + plot_cambio) +
  plot_annotation(
    title = 'Visão Geral das Variáveis Macroeconômicas',
    caption = 'Fonte: BCB. Elaboração própria.'
  )

print(final_plot)
################################################################################

# teste_j ----------------------------------------------------------------
# Pacotes necessários
library(knitr)
library(dplyr)
library(gmm) # Para summary.gmm

# ==============================================================================
# TABELA DE DIAGNÓSTICO: TESTE DE SOBREIDENTIFICAÇÃO (J-TEST)
# ==============================================================================

# --- 1. Função para extrair o J-Test de diferentes tipos de modelo ---

# Extrai do summary.gmm
extract_j_test_gmm <- function(model, df) {
  s <- summary(model)
  j_test <- s$stest
  
  # A saída do summary.gmm já é uma matriz com estatística e p-valor
  statistic <- j_test$test[1, 1]
  p_value <- j_test$test[1, 2]
  df <- as.numeric(gsub("[^0-9]", "", j_test$ntest)) # Extrai o DF do nome da linha
  
  return(
    list(
      `J-Statistic` = statistic,
      `DF` = df,
      `P-Value` = p_value
    )
  )
}

# Extrai do seu summary.gmm_qr
extract_j_test_qgmm <- function(model) {
  s <- summary(model)
  j_test <- s$j_test
  
  if (is.null(j_test)) return(list(`J-Statistic` = NA, DF = NA, `P-Value` = NA))
  
  return(
    list(
      `J-Statistic` = j_test$statistic,
      `DF` = j_test$df,
      `P-Value` = j_test$p.value
    )
  )
}


# --- 2. Coletar os resultados dos testes para todos os modelos ---

# Lista para armazenar os resultados
j_test_results <- list()

# -- Modelos GMM --
j_test_results[["GMM M1"]] <- extract_j_test_gmm(gmm_model1)
j_test_results[["GMM M2"]] <- extract_j_test_gmm(gmm_model2)
j_test_results[["GMM M3"]] <- extract_j_test_gmm(gmm_model3)

# -- Modelos QGMM --
# (Assumindo que os objetos qgmm_modelX_XX foram criados)
# Modelo 1
j_test_results[["QGMM M1 (P25)"]] <- extract_j_test_qgmm(gmm_qr_m125)
j_test_results[["QGMM M1 (P50)"]] <- extract_j_test_qgmm(gmm_qr_m150)
j_test_results[["QGMM M1 (P75)"]] <- extract_j_test_qgmm(gmm_qr_m175)

# Modelo 2
j_test_results[["QGMM M2 (P25)"]] <- extract_j_test_qgmm(gmm_qr_m225)
j_test_results[["QGMM M2 (P50)"]] <- extract_j_test_qgmm(gmm_qr_m250)
j_test_results[["QGMM M2 (P75)"]] <- extract_j_test_qgmm(gmm_qr_m275)

# Modelo 3
j_test_results[["QGMM M3 (P25)"]] <- extract_j_test_qgmm(gmm_qr_m325)
j_test_results[["QGMM M3 (P50)"]] <- extract_j_test_qgmm(gmm_qr_m350)
j_test_results[["QGMM M3 (P75)"]] <- extract_j_test_qgmm(gmm_qr_m375)


# --- 3. Montar e apresentar a tabela final ---

# Transforma a lista de resultados em um dataframe
j_test_df <- do.call(rbind, lapply(j_test_results, as.data.frame))
j_test_df <- j_test_df %>%
  tibble::rownames_to_column("Modelo") %>%
  # Formata o p-valor para melhor leitura
  mutate(`P.Value` = format.pval(`P.Value`, digits = 3, eps = 0.001))

cat("\n\n--- Tabela de Diagnóstico: Teste de Sobreidentificação de Hansen (J-Test) ---\n")
kable(j_test_df, format = "pipe", 
      caption = "Teste de Validade dos Instrumentos. H0: Todos os instrumentos são exógenos.")
################################################################################