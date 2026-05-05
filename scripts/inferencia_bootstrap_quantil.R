# ==============================================================================
# SCRIPT COMPLETO PARA INFERÊNCIA BOOTSTRAP EM MODELOS QUANTÍLICOS
# ==============================================================================

# --- 0. Pacotes Necessários ---
if (!require(boot)) install.packages("boot")
if (!require(knitr)) install.packages("knitr")
if (!require(dplyr)) install.packages("dplyr")
if (!require(quantreg)) install.packages("quantreg")

library(boot)
library(knitr)
library(dplyr)
library(quantreg)

# ==============================================================================
# PARTE 1: FUNÇÕES AUXILIARES
# ==============================================================================

#' Calcula os parâmetros estruturais a partir de um vetor de coeficientes
#' @param coefs Vetor nomeado de coeficientes da regressão
#' @return Vetor nomeado de parâmetros estruturais
compute_structural_params_from_coefs <- function(coefs) {
  if (any(is.na(coefs))) return(NA) # Retorna NA se os coeficientes forem NA
  
  theta1 <- coefs["juros_gap_lag1"]
  theta2 <- coefs["juros_gap_lag2"]
  
  # Checagem de estabilidade para evitar divisão por zero ou valores extremos
  denominator <- 1 - theta1 - theta2
  if (abs(denominator) < 1e-6) return(NA)
  
  params <- c(
    "Inércia Total (θ₁+θ₂)" = theta1 + theta2
  )
  
  if ("inf_gap" %in% names(coefs)) {
    params["Resp. Inflação (θ₃)"] <- coefs["inf_gap"] / denominator
  }
  if ("hiato_ex_agro_lag1" %in% names(coefs)) {
    params["Resp. Hiato (θ₄)"] <- coefs["hiato_ex_agro_lag1"] / denominator
  }
  # Generaliza para qualquer lag da variável de câmbio
  cambio_var <- names(coefs)[startsWith(names(coefs), "usdbrl_gap_lag")]
  if (length(cambio_var) > 0) {
    params["Resp. Câmbio (θ₅)"] <- coefs[cambio_var] / denominator
  }
  
  return(params)
}

#' Formata os resultados finais em uma tabela consolidada
#' @param all_results Lista aninhada com os resultados do bootstrap
#' @return Dataframe formatado para kable
create_final_quantile_table <- function(all_results) {
  
  # --- PASSO 1: Transformar a lista aninhada em um dataframe longo e limpo ---
  
  # Usamos um loop explícito para garantir a estrutura correta
  df_list <- list()
  for (model_name in names(all_results)) {
    for (tau_name in names(all_results[[model_name]])) {
      for (param_name in names(all_results[[model_name]][[tau_name]])) {
        
        # Constrói uma linha do dataframe
        df_list[[length(df_list) + 1]] <- tibble(
          Modelo = model_name,
          Quantil_str = tau_name,
          Parametro = param_name,
          estimate = all_results[[model_name]][[tau_name]][[param_name]]$estimate,
          se = all_results[[model_name]][[tau_name]][[param_name]]$se,
          p_value = all_results[[model_name]][[tau_name]][[param_name]]$p_value
        )
      }
    }
  }
  # Combina todas as linhas em um único dataframe
  long_df <- bind_rows(df_list)

  # --- PASSO 2: Formatar e Pivotar o dataframe ---
  
  # Define a ordem correta dos parâmetros para a apresentação final
  param_order <- c("Resp. Inflação (θ₃)", "Resp. Hiato (θ₄)", "Resp. Câmbio (θ₅)", "Inércia Total (θ₁+θ₂)")
  
  # Formata o dataframe longo para incluir a coluna de apresentação
  formatted_df <- long_df %>%
    mutate(
      Quantil = paste0("P", as.numeric(gsub("tau_", "", Quantil_str)) * 100),
      
      # Cria a string da estimativa (com asteriscos) e do erro padrão
      est_string = sprintf("%.3f%s", 
                           estimate, 
                           case_when(
                             p_value < 0.01 ~ "***",
                             p_value < 0.05 ~ "**",
                             p_value < 0.10 ~ "*",
                             TRUE ~ ""
                           )
      ),
      se_string = sprintf("(%.3f)", se)
    ) %>%
    dplyr::select(Parametro, Quantil, Modelo, est_string, se_string)
  
  # Pivota para um formato semi-largo (uma linha para estimativa, uma para SE)
  semi_wide_df <- formatted_df %>%
    pivot_longer(
      cols = c(est_string, se_string),
      names_to = "type",
      values_to = "value"
    )

  # Pivota para o formato largo final
  final_table <- semi_wide_df %>%
    pivot_wider(
      names_from = c(Modelo, Quantil), 
      values_from = value
    ) %>%
    arrange(factor(Parametro, levels = param_order), type) %>%
    # Reordena as colunas para a apresentação final
    dplyr::select(Parametro, type, 
           starts_with("RQ_M1"), starts_with("QGMM_M1"),
           starts_with("RQ_M2"), starts_with("QGMM_M2"),
           starts_with("RQ_M3"), starts_with("QGMM_M3"),
           everything() # Inclui quaisquer colunas restantes
    )

  # Limpa as linhas duplicadas de "Parâmetro" e remove a coluna 'type'
  final_table <- final_table %>%
    mutate(Parametro = ifelse(type == "se_string", "", Parametro)) %>%
    dplyr::select(-type)
    
  return(final_table)
}


# ==============================================================================
# PARTE 2: FUNÇÃO DE BOOTSTRAP UNIFICADA
# ==============================================================================

#' Executa bootstrap para parâmetros estruturais de modelos quantílicos (rq ou gmm_qr)
#'
#' @param formula Fórmula do modelo
#' @param instruments Fórmula dos instrumentos (NULL para rq)
#' @param data Dados
#' @param taus Vetor de quantis
#' @param R Número de replicações
#' @return Lista aninhada com resultados de inferência
bootstrap_structural <- function(formula, instruments = NULL, data, taus, R = 1000) {
  
  # Determina se é um modelo RQ ou QGMM
  model_type <- ifelse(is.null(instruments), "RQ", "QGMM")
  
  # Função de estimação que será "bootstrapeada"
  # Esta função interna retorna um vetor de parâmetros estruturais
  boot_statistic_fn <- function(data, indices, tau_val) {
    data_boot <- data[indices, ]
    
    tryCatch({
      # Estima o modelo na amostra bootstrap
      if (model_type == "RQ") {
        fit_boot <- rq(formula, data = data_boot, tau = tau_val)
        coefs_boot <- coef(fit_boot)
      } else { # QGMM
        fit_boot <- gmm_qr(formula, instruments, data = data_boot, tau = tau_val, 
                           max_iter_optim = 5000) # Menos iterações para velocidade
        
        # Se QGMM não convergir, retorna NA
        if (fit_boot$convergence_step2 != 0) return(NA)
        coefs_boot <- fit_boot$coefficients
      }
      
      # Calcula e retorna os parâmetros estruturais
      compute_structural_params_from_coefs(coefs_boot)
      
    }, error = function(e) return(NA)) # Retorna NA em caso de qualquer erro
  }
  
  # Loop principal sobre cada quantil
  results_by_tau <- list()
  for (tau_val in taus) {
    cat(sprintf("\n--- Bootstrapping %s para tau = %.2f (R = %d) ---\n", model_type, tau_val, R))
    
    # Estimativa pontual original (fora do bootstrap)
    if (model_type == "RQ") {
      fit_original <- rq(formula, data = data, tau = tau_val)
      coefs_original <- coef(fit_original)
    } else { # QGMM
      fit_original <- gmm_qr(formula, instruments, data = data, tau = tau_val)
      coefs_original <- fit_original$coefficients
    }
    structural_original <- compute_structural_params_from_coefs(coefs_original)

    # Executa o bootstrap
    boot_results <- boot(data = data, statistic = boot_statistic_fn, R = R, tau_val = tau_val)
    
    # Processa os resultados do bootstrap
    tau_results <- list()
    for (i in seq_along(structural_original)) {
      param_name <- names(structural_original)[i]
      
      boot_reps <- na.omit(boot_results$t[, i])
      if (length(boot_reps) < 0.1 * R) {
        warning(sprintf("Muitas falhas no bootstrap para %s (tau=%.2f): %d/%d válidas", 
                        param_name, tau_val, length(boot_reps), R))
      }
      
      p_value <- 2 * min(mean(boot_reps <= 0), mean(boot_reps > 0))

      tau_results[[param_name]] <- list(
        estimate = structural_original[i],
        se = sd(boot_reps),
        p_value = p_value
      )
    }
    results_by_tau[[paste0("tau_", tau_val)]] <- tau_results
  }
  
  return(results_by_tau)
}

# ==============================================================================
# PARTE 3: EXECUÇÃO E APRESENTAÇÃO DOS RESULTADOS
# ==============================================================================

# --- 0. Definições Iniciais ---
# (Assumindo que `dados_reg_adj` e sua função `gmm_qr` existem)

# Definir fórmulas e instrumentos
formula_m1 <- juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap
instruments_m1 <- ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap_lag1 + inf_gap_lag2

formula_m2 <- juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap + hiato_ex_agro_lag1
instruments_m2 <- ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap_lag1 + inf_gap_lag2 + hiato_ex_agro_lag2 + hiato_ex_agro_lag3

formula_m3 <- juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap + hiato_ex_agro_lag1 + usdbrl_gap_lag5
instruments_m3 <- ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap_lag1 + inf_gap_lag2 + hiato_ex_agro_lag2 + hiato_ex_agro_lag3 + usdbrl_gap_lag6 + usdbrl_gap_lag7

# Quantis de interesse
taus <- c(0.25, 0.50, 0.75)
# Número de replicações Bootstrap (use um valor menor para testes, ex: 100, e maior para resultados finais, ex: 1000+)
R_boot <- 2000 

# --- 1. Estimação e Bootstrap para Regressão Quantílica (RQ) ---
cat("\n\n=============== ESTIMANDO MODELOS RQ COM BOOTSTRAP ===============\n")
rq_m1_results <- bootstrap_structural(formula_m1, NULL, dados_reg_adj, taus, R = R_boot)
rq_m2_results <- bootstrap_structural(formula_m2, NULL, dados_reg_adj, taus, R = R_boot)
rq_m3_results <- bootstrap_structural(formula_m3, NULL, dados_reg_adj, taus, R = R_boot)

# --- 2. Estimação e Bootstrap para GMM Quantílico (QGMM) ---
cat("\n\n============== ESTIMANDO MODELOS QGMM COM BOOTSTRAP ==============\n")
qgmm_m1_results <- bootstrap_structural(formula_m1, instruments_m1, dados_reg_adj, taus, R = R_boot)
qgmm_m2_results <- bootstrap_structural(formula_m2, instruments_m2, dados_reg_adj, taus, R = R_boot)
qgmm_m3_results <- bootstrap_structural(formula_m3, instruments_m3, dados_reg_adj, taus, R = R_boot)

# --- 3. Montagem das Tabelas Finais ---
all_rq_results <- list(RQ_M1 = rq_m1_results, RQ_M2 = rq_m2_results, RQ_M3 = rq_m3_results)
all_qgmm_results <- list(QGMM_M1 = qgmm_m1_results, QGMM_M2 = qgmm_m2_results, QGMM_M3 = qgmm_m3_results)

# Junta todos os resultados
final_quantile_results <- c(all_rq_results, all_qgmm_results)

# Cria e imprime a tabela final
final_quantile_table <- create_final_quantile_table(final_quantile_results)

cat("\n\n" , rep("=", 80), "\n", sep = "")
cat("TABELA FINAL: PARÂMETROS ESTRUTURAIS - MODELOS QUANTÍLICOS\n")
cat(rep("=", 80), "\n\n", sep = "")
kable(final_quantile_table, format = "pipe", caption = "Parâmetros Estruturais - Efeito Quantílico (QR vs. QGMM)")
cat("\nNotas: Erros-padrão Bootstrap entre parênteses. Significância estatística: *** p<0.01, ** p<0.05, * p<0.10.\n")