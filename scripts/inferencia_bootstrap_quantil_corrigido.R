# ==============================================================================
# INFERÊNCIA BOOTSTRAP — PARÂMETROS ESTRUTURAIS QUANTÍLICOS
# Versão final: bootstrap por pares (xy) para todos os modelos
# Calcula θ estruturais em cada replicação — sem nenhum número hardcoded
# ==============================================================================

library(quantreg)
library(knitr)
library(dplyr)

# ==============================================================================
# PARTE 1 — CALCULA PARÂMETROS ESTRUTURAIS A PARTIR DOS COEFICIENTES REDUZIDOS
# ==============================================================================

compute_structural <- function(coefs) {
  theta1 <- coefs["juros_gap_lag1"]
  theta2 <- coefs["juros_gap_lag2"]
  denom  <- 1 - theta1 - theta2
  if (is.na(denom) || abs(denom) < 1e-6) return(rep(NA_real_, 4))
  c(
    theta3  = if ("inf_gap"            %in% names(coefs)) unname(coefs["inf_gap"]            / denom) else NA_real_,
    theta4  = if ("hiato_ex_agro_lag1" %in% names(coefs)) unname(coefs["hiato_ex_agro_lag1"] / denom) else NA_real_,
    theta5  = if (any(startsWith(names(coefs), "usdbrl_gap_lag")))
                unname(coefs[startsWith(names(coefs), "usdbrl_gap_lag")] / denom)
              else NA_real_,
    inercia = unname(theta1 + theta2)
  )
}

# ==============================================================================
# PARTE 2 — BOOTSTRAP POR PARES NOS PARÂMETROS ESTRUTURAIS
# Bootstrap por pares (reamostagem de linhas iid): mais estável que blocos
# para modelos parcimoniosos com alta autocorrelação nas amostras reamostradas.
# Funciona para RQ e QGMM.
# ==============================================================================

bootstrap_structural <- function(formula,
                                  instruments = NULL,
                                  data,
                                  taus,
                                  R = 2000) {
  
  model_type <- ifelse(is.null(instruments), "RQ", "QGMM")
  n          <- nrow(data)
  results_by_tau <- list()
  
  for (tau_val in taus) {
    cat(sprintf("\n--- Bootstrap %s | tau = %.2f | R = %d ---\n",
                model_type, tau_val, R))
    
    # Estimativa pontual na amostra completa
    fit_orig <- tryCatch({
      if (model_type == "RQ") {
        rq(formula, data = data, tau = tau_val, method = "fn")
      } else {
        gmm_qr(formula, instruments, data = data, tau = tau_val)
      }
    }, error = function(e) NULL)
    
    if (is.null(fit_orig)) {
      warning(sprintf("Falha na estimação original: %s tau=%.2f", model_type, tau_val))
      results_by_tau[[paste0("tau_", tau_val)]] <- NULL
      next
    }
    if (model_type == "QGMM" && fit_orig$convergence_step2 != 0) {
      warning(sprintf("QGMM não convergiu: tau=%.2f", tau_val))
      results_by_tau[[paste0("tau_", tau_val)]] <- NULL
      next
    }
    
    coef_orig   <- if (model_type == "RQ") coef(fit_orig) else fit_orig$coefficients
    struct_orig <- compute_structural(coef_orig)
    
    if (all(is.na(struct_orig))) {
      warning(sprintf("Solução degenerada: %s tau=%.2f", model_type, tau_val))
      results_by_tau[[paste0("tau_", tau_val)]] <- NULL
      next
    }
    
    # Bootstrap por pares
    boot_mat <- matrix(NA_real_, nrow = R, ncol = 4,
                       dimnames = list(NULL, c("theta3","theta4","theta5","inercia")))
    
    for (b in seq_len(R)) {
      idx    <- sample.int(n, size = n, replace = TRUE)
      data_b <- data[idx, ]
      
      fit_b <- tryCatch({
        if (model_type == "RQ") {
          rq(formula, data = data_b, tau = tau_val, method = "fn")
        } else {
          gmm_qr(formula, instruments, data = data_b, tau = tau_val)
        }
      }, error = function(e) NULL)
      
      if (is.null(fit_b)) next
      if (model_type == "QGMM" && fit_b$convergence_step2 != 0) next
      
      coef_b <- if (model_type == "RQ") coef(fit_b) else fit_b$coefficients
      boot_mat[b, ] <- compute_structural(coef_b)
    }
    
    pct_valid <- mean(rowSums(!is.na(boot_mat)) == 4) * 100
    cat(sprintf("  Replicações válidas: %.0f%% (%d/%d)\n",
                pct_valid, round(pct_valid * R / 100), R))
    
    if (pct_valid < 50)
      warning(sprintf("Menos de 50%% válidas: %s tau=%.2f", model_type, tau_val))
    
    # Inferência: SE e p-valor bilateral percentil-t por parâmetro
    tau_results <- list()
    for (param in c("theta3","theta4","theta5","inercia")) {
      est <- struct_orig[param]
      if (is.na(est)) {
        tau_results[[param]] <- list(estimate = NA_real_, se = NA_real_, p_value = NA_real_)
        next
      }
      boot_reps <- na.omit(boot_mat[, param])
      se_b      <- sd(boot_reps)
      t_stat    <- est / se_b
      boot_t    <- (boot_reps - est) / se_b
      p_val     <- mean(abs(boot_t) >= abs(t_stat))
      tau_results[[param]] <- list(estimate = est, se = se_b, p_value = p_val)
    }
    results_by_tau[[paste0("tau_", tau_val)]] <- tau_results
  }
  results_by_tau
}

# ==============================================================================
# PARTE 3 — EXECUÇÃO
# ==============================================================================

formula_m1     <- juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap
instruments_m1 <- ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap_lag1 + inf_gap_lag2

formula_m2     <- juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap + hiato_ex_agro_lag1
instruments_m2 <- ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap_lag1 + inf_gap_lag2 +
                     hiato_ex_agro_lag2 + hiato_ex_agro_lag3

formula_m3     <- juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap +
                    hiato_ex_agro_lag1 + usdbrl_gap_lag5
instruments_m3 <- ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap_lag1 + inf_gap_lag2 +
                     hiato_ex_agro_lag2 + hiato_ex_agro_lag3 + usdbrl_gap_lag6 + usdbrl_gap_lag7

taus   <- c(0.25, 0.50, 0.75)
R_boot <- 2000  # use 200 para teste, 2000 para resultados finais

cat("=== RQ ===\n")
rq_m1 <- bootstrap_structural(formula_m1, NULL, dados_reg_adj, taus, R_boot)
rq_m2 <- bootstrap_structural(formula_m2, NULL, dados_reg_adj, taus, R_boot)
rq_m3 <- bootstrap_structural(formula_m3, NULL, dados_reg_adj, taus, R_boot)

cat("\n=== QGMM ===\n")
qg_m1 <- bootstrap_structural(formula_m1, instruments_m1, dados_reg_adj, taus, R_boot)
qg_m2 <- bootstrap_structural(formula_m2, instruments_m2, dados_reg_adj, taus, R_boot)
qg_m3 <- bootstrap_structural(formula_m3, instruments_m3, dados_reg_adj, taus, R_boot)

all_results <- list(
  "RQ M1"   = rq_m1,  "RQ M2"   = rq_m2,  "RQ M3"   = rq_m3,
  "QGMM M1" = qg_m1,  "QGMM M2" = qg_m2,  "QGMM M3" = qg_m3
)

saveRDS(all_results, "bootstrap_results.rds")
cat("\nResultados salvos em bootstrap_results.rds\n")

# ==============================================================================
# PARTE 4 — TABELAS 4a (RQ) e 4b (QGMM) prontas para o .qmd
# Cole cada bloco no chunk correspondente do seu arquivo .qmd
# ==============================================================================

stars <- function(p) {
  if (is.na(p))    return("")
  if (p < 0.01)    return("***")
  if (p < 0.05)    return("**")
  if (p < 0.10)    return("*")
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

# Constrói um bloco de linhas para um conjunto de modelos (RQ ou QGMM)
build_block <- function(results_list, model_names) {
  params     <- c("theta3","theta4","theta5","inercia")
  param_lbls <- c("$\\theta_3$ (Inflação)", "$\\theta_4$ (Hiato)",
                  "$\\theta_5$ (Câmbio)", "Inércia ($\\theta_1+\\theta_2$)")
  tau_names  <- c("tau_0.25","tau_0.5","tau_0.75")
  
  rows <- list()
  for (i in seq_along(params)) {
    param <- params[i]
    est_row <- c(Parâmetro = param_lbls[i])
    se_row  <- c(Parâmetro = "")
    for (mn in model_names) {
      res_m <- results_list[[mn]]
      for (tn in tau_names) {
        col <- paste0(mn, " ", sub("tau_0\\.", "P", tn) |> (\(x) gsub("\\.", "", x))())
        col <- paste0(mn, " P", as.numeric(sub("tau_","",tn))*100)
        res <- if (!is.null(res_m) && !is.null(res_m[[tn]])) res_m[[tn]][[param]] else NULL
        est_row[col] <- fmt_est(res)
        se_row[col]  <- fmt_se(res)
      }
    }
    rows <- c(rows, list(est_row), list(se_row))
  }
  do.call(rbind, lapply(rows, function(r) as.data.frame(t(r), stringsAsFactors = FALSE)))
}

# Tabela 4a — RQ
tab_rq <- build_block(all_results, c("RQ M1","RQ M2","RQ M3"))
cat("\n\n=== TABELA 4a — RQ ===\n")
knitr::kable(tab_rq, format = "pipe")

# Tabela 4b — QGMM
tab_qg <- build_block(all_results, c("QGMM M1","QGMM M2","QGMM M3"))
cat("\n\n=== TABELA 4b — QGMM ===\n")
knitr::kable(tab_qg, format = "pipe")

cat("\n\nNota: * p<0,10; ** p<0,05; *** p<0,01.",
    "\nErros-padrão bootstrap por pares entre parênteses (R =", R_boot, ").",
    "\nParâmetros estruturais recuperados via θ_k = γ_k / (1 − θ_1 − θ_2).\n")
