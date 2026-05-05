# ==============================================================================
# INFERÊNCIA — PARÂMETROS ESTRUTURAIS QUANTÍLICOS
# Delta method para todos os modelos: RQ e QGMM × M1, M2, M3 × P25, P50, P75
# ==============================================================================

library(car)
library(quantreg)
library(knitr)
library(kableExtra)
library(dplyr)

# ==============================================================================
# PARTE 1 — DELTA METHOD PARA UM MODELO E UM QUANTIL
# ==============================================================================

# Aplica deltaMethod aos parâmetros estruturais dado um vetor de coeficientes
# e uma matriz de covariância (qualquer fonte: rq summary ou gmm_qr)

get_structural_inference <- function(coefs, vcov_mat) {
  
  theta1 <- coefs["juros_gap_lag1"]
  theta2 <- coefs["juros_gap_lag2"]
  denom  <- 1 - theta1 - theta2
  
  if (is.na(denom) || abs(denom) < 1e-6) {
    return(list(theta3 = NULL, theta4 = NULL, theta5 = NULL, inercia = NULL))
  }
  
  results <- list()
  
  # θ₃ — Inflação
  if ("inf_gap" %in% names(coefs)) {
    dm <- deltaMethod(coefs, "inf_gap / (1 - juros_gap_lag1 - juros_gap_lag2)",
                      vcov. = vcov_mat)
    results$theta3 <- list(
      estimate = dm$Estimate,
      se       = dm$SE,
      p_value  = 2 * pnorm(-abs(dm$Estimate / dm$SE))
    )
  }
  
  # θ₄ — hiato_ex_agro
  if ("hiato_ex_agro_lag1" %in% names(coefs)) {
    dm <- deltaMethod(coefs, "hiato_ex_agro_lag1 / (1 - juros_gap_lag1 - juros_gap_lag2)",
                      vcov. = vcov_mat)
    results$theta4 <- list(
      estimate = dm$Estimate,
      se       = dm$SE,
      p_value  = 2 * pnorm(-abs(dm$Estimate / dm$SE))
    )
  }
  
  # θ₅ — Câmbio
  cambio_var <- names(coefs)[startsWith(names(coefs), "usdbrl_gap_lag")]
  if (length(cambio_var) > 0) {
    formula_str <- paste0(cambio_var, " / (1 - juros_gap_lag1 - juros_gap_lag2)")
    dm <- deltaMethod(coefs, formula_str, vcov. = vcov_mat)
    results$theta5 <- list(
      estimate = dm$Estimate,
      se       = dm$SE,
      p_value  = 2 * pnorm(-abs(dm$Estimate / dm$SE))
    )
  }
  
  # Inércia — θ₁ + θ₂ (transformação linear, deltaMethod trivial mas consistente)
  dm <- deltaMethod(coefs, "juros_gap_lag1 + juros_gap_lag2", vcov. = vcov_mat)
  results$inercia <- list(
    estimate = dm$Estimate,
    se       = dm$SE,
    p_value  = 2 * pnorm(-abs(dm$Estimate / dm$SE))
  )
  
  results
}

# ==============================================================================
# PARTE 2 — EXTRAÇÃO DE COEFS E VCOV POR TIPO DE MODELO
# ==============================================================================

# Para RQ: extrai coefs e vcov do summary com se = "nid"
get_rq_inference <- function(rq_model, tau, se_method = "nid") {
  s <- summary(rq_model, se = se_method, covariance = TRUE)
  
  # summary.rq retorna lista quando tau é vetor
  if (is.list(s) && !is.null(names(s[[1]]))) {
    idx <- which(sapply(s, function(x) x$tau) == tau)
    s   <- s[[idx]]
  }
  
  coefs    <- s$coefficients[, "Value"]
  vcov_mat <- s$cov
  
  get_structural_inference(coefs, vcov_mat)
}

# Para QGMM: extrai coefs e vcov do objeto gmm_qr
get_qgmm_inference <- function(gmm_qr_fit) {
  get_structural_inference(gmm_qr_fit$coefficients, gmm_qr_fit$vcov)
}

# ==============================================================================
# PARTE 3 — EXECUÇÃO PARA TODOS OS MODELOS E QUANTIS
# ==============================================================================

taus <- c(0.25, 0.50, 0.75)

cat("=== DELTA METHOD — RQ ===\n")

rq_results <- list()
for (tau_val in taus) {
  tau_key <- paste0("tau_", tau_val)
  cat(sprintf("  RQ M1 | tau = %.2f\n", tau_val))
  rq_results[["RQ M1"]][[tau_key]] <- get_rq_inference(qr_model1, tau_val)
  cat(sprintf("  RQ M2 | tau = %.2f\n", tau_val))
  rq_results[["RQ M2"]][[tau_key]] <- get_rq_inference(qr_model2, tau_val)
  cat(sprintf("  RQ M3 | tau = %.2f\n", tau_val))
  rq_results[["RQ M3"]][[tau_key]] <- get_rq_inference(qr_model3, tau_val)
}

cat("\n=== DELTA METHOD — QGMM ===\n")

# Objetos QGMM individuais por modelo e quantil
# (gerados no script principal como gmm_qr_mXXX)
qgmm_fits <- list(
  "QGMM M1" = list(tau_0.25 = gmm_qr_m125, tau_0.5 = gmm_qr_m150, tau_0.75 = gmm_qr_m175),
  "QGMM M2" = list(tau_0.25 = gmm_qr_m225, tau_0.5 = gmm_qr_m250, tau_0.75 = gmm_qr_m275),
  "QGMM M3" = list(tau_0.25 = gmm_qr_m325, tau_0.5 = gmm_qr_m350, tau_0.75 = gmm_qr_m375)
)

qgmm_results <- list()
for (model_name in names(qgmm_fits)) {
  for (tau_val in taus) {
    tau_key  <- paste0("tau_", tau_val)
    fit_key  <- paste0("tau_", tau_val)
    cat(sprintf("  %s | tau = %.2f\n", model_name, tau_val))
    qgmm_results[[model_name]][[tau_key]] <- get_qgmm_inference(qgmm_fits[[model_name]][[fit_key]])
  }
}

all_results <- c(rq_results, qgmm_results)
saveRDS(all_results, "deltamethod_results.rds")
cat("\nResultados salvos em deltamethod_results.rds\n")

# ==============================================================================
# PARTE 4 — CONSTRUÇÃO DAS TABELAS 4a (RQ) e 4b (QGMM)
# ==============================================================================

stars <- function(p) {
  if (is.na(p) || is.null(p)) return("")
  if (p < 0.01) return("***")
  if (p < 0.05) return("**")
  if (p < 0.10) return("*")
  return("")
}

fmt_est <- function(res) {
  if (is.null(res) || is.na(res$estimate)) return("—")
  sprintf("%.3f%s", res$estimate, stars(res$p_value))
}

fmt_se <- function(res) {
  if (is.null(res) || is.na(res$se)) return("")
  sprintf("(%.3f)", res$se)
}

build_table <- function(results_list, model_names) {
  params     <- c("theta3", "theta4", "theta5", "inercia")
  param_lbls <- c(
    "$\\theta_3$ (Inflação)",
    "$\\theta_4$ (hiato_ex_agro)",
    "$\\theta_5$ (Câmbio)",
    "Inércia ($\\theta_1+\\theta_2$)"
  )
  tau_keys  <- c("tau_0.25", "tau_0.5", "tau_0.75")
  tau_lbls  <- c("P25", "P50", "P75")
  
  rows <- list()
  for (i in seq_along(params)) {
    est_row <- c(Parâmetro = param_lbls[i])
    se_row  <- c(Parâmetro = "")
    
    for (mn in model_names) {
      for (j in seq_along(tau_keys)) {
        col <- paste(mn, tau_lbls[j])
        res <- all_results[[mn]][[tau_keys[j]]][[params[i]]]
        est_row[col] <- fmt_est(res)
        se_row[col]  <- fmt_se(res)
      }
    }
    rows <- c(rows, list(est_row), list(se_row))
  }
  
  do.call(rbind, lapply(rows, function(r) {
    as.data.frame(t(r), stringsAsFactors = FALSE)
  }))
}

tab_rq   <- build_table(all_results, c("RQ M1",   "RQ M2",   "RQ M3"))
tab_qgmm <- build_table(all_results, c("QGMM M1", "QGMM M2", "QGMM M3"))

cat("\n\n=== TABELA 4a — RQ ===\n")
knitr::kable(tab_rq, format = "pipe")

cat("\n\n=== TABELA 4b — QGMM ===\n")
knitr::kable(tab_qgmm, format = "pipe")

cat("\n\nNota: * p<0,10; ** p<0,05; *** p<0,01.",
    "\nErros-padrão delta method entre parênteses.",
    "\nParâmetros estruturais recuperados via θ_k = γ_k / (1 − θ_1 − θ_2).",
    "\nRQ: matriz de covariância via sparsity function (se = 'nid').",
    "\nQGMM: matriz de covariância assintótica do estimador de dois passos.\n")
