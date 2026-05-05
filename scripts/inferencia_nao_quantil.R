# ==============================================================================
# INFERÊNCIA PARA PARÂMETROS ESTRUTURAIS (VERSÃO ADAPTADA)
# ==============================================================================
# Pacotes necessários
if (!require(car)) install.packages("car")
if (!require(sandwich)) install.packages("sandwich")
if (!require(gmm)) install.packages("gmm")
if (!require(knitr)) install.packages("knitr")

library(car)
library(sandwich)
library(gmm)
library(knitr)
library(dplyr)

# ==============================================================================
# PARTE 1: FUNÇÃO PARA CALCULAR PARÂMETROS ESTRUTURAIS (MODIFICADA)
# ==============================================================================

# A função original é ótima, mas precisa de uma pequena adaptação para o nome da variável de câmbio
# que você usou ('usdbrl_gap_lag12' ou 'usdbrl_gap_lag5', etc.)
compute_structural_params <- function(model, vcov_matrix) {
  
  # Extrair coeficientes
  coefs <- coef(model)
  
  # Inicializar resultados
  results <- list()
  
  # --- θ₃: Resposta à Inflação ---
  if ("inf_gap" %in% names(coefs)) {
    formula_theta3 <- "inf_gap / (1 - juros_gap_lag1 - juros_gap_lag2)"
    delta_theta3 <- deltaMethod(model, formula_theta3, vcov. = vcov_matrix)
    results$theta3 <- list(
      estimate = delta_theta3$Estimate,
      se = delta_theta3$SE,
      p_value = 2 * pnorm(-abs(delta_theta3$Estimate / delta_theta3$SE))
    )
  }
  
  # --- θ₄: Resposta ao Hiato ---
  if ("hiato_ex_agro_lag1" %in% names(coefs)) {
    formula_theta4 <- "hiato_ex_agro_lag1 / (1 - juros_gap_lag1 - juros_gap_lag2)"
    delta_theta4 <- deltaMethod(model, formula_theta4, vcov. = vcov_matrix)
    results$theta4 <- list(
      estimate = delta_theta4$Estimate,
      se = delta_theta4$SE,
      p_value = 2 * pnorm(-abs(delta_theta4$Estimate / delta_theta4$SE))
    )
  }
  
  # --- θ₅: Resposta ao Câmbio ---
  # MODIFICAÇÃO: Detecta qualquer variável que comece com "usdbrl_gap"
  cambio_var_name <- names(coefs)[startsWith(names(coefs), "usdbrl_gap")]
  if (length(cambio_var_name) > 0) {
    formula_theta5 <- paste(cambio_var_name, "/ (1 - juros_gap_lag1 - juros_gap_lag2)")
    delta_theta5 <- deltaMethod(model, formula_theta5, vcov. = vcov_matrix)
    results$theta5 <- list(
      estimate = delta_theta5$Estimate,
      se = delta_theta5$SE,
      p_value = 2 * pnorm(-abs(delta_theta5$Estimate / delta_theta5$SE))
    )
  }
  
  # --- Inércia Total: (θ₁ + θ₂) ---
  formula_inertia <- "juros_gap_lag1 + juros_gap_lag2"
  delta_inertia <- deltaMethod(model, formula_inertia, vcov. = vcov_matrix)
  results$inertia <- list(
    estimate = delta_inertia$Estimate,
    se = delta_inertia$SE,
    p_value = 2 * pnorm(-abs(delta_inertia$Estimate / delta_inertia$SE))
  )
  
  return(results)
}

# ==============================================================================
# PARTE 2: APLICAR A FUNÇÃO A TODOS OS SEUS MODELOS
# ==============================================================================

# Criar listas dos modelos e suas matrizes de covariância correspondentes
models_list <- list(
  OLS_M1 = ols_model1,
  GMM_M1 = gmm_model1,
  OLS_M2 = ols_model2,
  GMM_M2 = gmm_model2,
  OLS_M3 = ols_model3,
  GMM_M3 = gmm_model3
)

vcov_list <- list(
  OLS_M1 = NeweyWest(ols_model1),
  GMM_M1 = vcov(gmm_model1),
  OLS_M2 = NeweyWest(ols_model2),
  GMM_M2 = vcov(gmm_model2),
  OLS_M3 = NeweyWest(ols_model3),
  GMM_M3 = vcov(gmm_model3)
)

# Aplicar a função a cada par de modelo/vcov
all_structural_results <- mapply(
  compute_structural_params,
  models_list,
  vcov_list,
  SIMPLIFY = FALSE
)

# ==============================================================================
# PARTE 3: CRIAR A TABELA CONSOLIDADA FINAL
# ==============================================================================

# Estrutura da tabela
table_df <- data.frame(
  Parametro = c(
    "Resp. Inflação (θ₃)",
    "", # Linha para o erro padrão
    "Resp. Hiato (θ₄)",
    "",
    "Resp. Câmbio (θ₅)",
    "",
    "Inércia Total (θ₁+θ₂)",
    ""
  )
)

# Preenche a tabela iterativamente
for (model_name in names(all_structural_results)) {
  res <- all_structural_results[[model_name]]
  
  # Função auxiliar para formatar com asteriscos
  format_with_stars <- function(param_results) {
    if (is.null(param_results)) return("—")
    
    stars <- case_when(
      param_results$p_value < 0.01 ~ "***",
      param_results$p_value < 0.05 ~ "**",
      param_results$p_value < 0.10 ~ "*",
      TRUE ~ ""
    )
    sprintf("%.3f%s", param_results$estimate, stars)
  }
  
  # Função auxiliar para formatar o erro padrão
  format_se <- function(param_results) {
    if (is.null(param_results)) return("")
    sprintf("(%.3f)", param_results$se)
  }
  
  table_df[[model_name]] <- c(
    # θ₃
    format_with_stars(res$theta3),
    format_se(res$theta3),
    # θ₄
    format_with_stars(res$theta4),
    format_se(res$theta4),
    # θ₅
    format_with_stars(res$theta5),
    format_se(res$theta5),
    # Inércia
    format_with_stars(res$inertia),
    format_se(res$inertia)
  )
}

# Renomear colunas para a apresentação final
colnames(table_df) <- c("Parâmetro", "OLS M1", "GMM M1", "OLS M2", "GMM M2", "OLS M3", "GMM M3")

# --- Apresentação Final ---
cat("\n\n--- Tabela Final: Resumo Consolidado dos Parâmetros Estruturais (com significância) ---\n")
kable(table_df, format = "pipe", caption = "Tabela Final: Parâmetros Estruturais (OLS vs. GMM)")

cat("\nNotas: Erros-padrão robustos entre parênteses. Significância estatística: *** p<0.01, ** p<0.05, * p<0.10.\n")
cat("Os resultados OLS usam erros-padrão HAC (Newey-West). Os resultados GMM usam erros-padrão robustos do estimador de dois passos.\n")
