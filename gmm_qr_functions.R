gmm_qr <- function(
  formula,
  instruments = NULL,
  data,
  tau,
  W = NULL,
  initial_beta = NULL,
  two_step = TRUE,
  max_iter_optim = 10000, # Aumentado para dar mais chance ao Nelder-Mead
  optimizer = "Nelder-Mead" # <<< MUDANÇA CRÍTICA: Default alterado
) {
  # --- 0. Dependências e Avisos Iniciais ---
  require(quantreg)
  require(MASS)

  if (optimizer == "BFGS") {
    warning(
      "BFGS é um otimizador baseado em gradiente e pode ter dificuldades com a função objetivo não-suave do QGMM. 'Nelder-Mead' é a opção recomendada e padrão."
    )
  }

  # --- 1. Preparação dos Dados ---
  mf <- model.frame(formula, data = data, na.action = na.pass)
  y_full <- model.response(mf)
  X_full <- model.matrix(formula, data = mf)
  if (!is.null(instruments)) {
    if (!inherits(instruments, "formula")) {
      stop("'instruments' must be a formula")
    }
    Z_full <- model.matrix(instruments, data = data, na.action = na.pass)
  } else {
    Z_full <- X_full
  }
  complete_obs_idx <- which(complete.cases(y_full, X_full, Z_full))
  y <- y_full[complete_obs_idx]
  X <- X_full[complete_obs_idx, , drop = FALSE]
  Z <- Z_full[complete_obs_idx, , drop = FALSE]
  y <- as.vector(y)
  n <- length(y)
  k_X <- ncol(X)
  k_Z <- ncol(Z)
  if (k_Z < k_X) {
    stop("Modelo sub-identificado.")
  }

  # --- 2. Valores Iniciais e Funções Internas ---
  if (is.null(initial_beta)) {
    initial_beta <- suppressWarnings(quantreg::rq.fit.br(
      X,
      y,
      tau = tau
    ))$coefficients
  }
  if (length(initial_beta) != k_X) {
    stop("Comprimento de initial_beta incompatível.")
  }

  individual_moments <- function(beta, y, X, Z) {
    u <- y - X %*% beta
    psi <- tau - (u < 0)
    Z * matrix(psi, nrow = n, ncol = k_Z, byrow = FALSE)
  }

  gmm_objective <- function(beta, y, X, Z, W) {
    g_mat <- individual_moments(beta, y, X, Z)
    g_bar <- colMeans(g_mat, na.rm = TRUE)
    as.numeric(t(g_bar) %*% W %*% g_bar)
  }

  # --- 3. Estimação Passo 1 ---
  if (is.null(W)) {
    W1 <- diag(k_Z)
  } else {
    W1 <- W
    two_step <- FALSE
  }

  opt_result1 <- optim(
    par = initial_beta,
    fn = gmm_objective,
    y = y,
    X = X,
    Z = Z,
    W = W1,
    method = optimizer,
    control = list(maxit = max_iter_optim)
  )

  # AVISO DE CONVERGÊNCIA
  if (opt_result1$convergence != 0) {
    warning(
      "Passo 1: O otimizador pode não ter convergido. Código de convergência: ",
      opt_result1$convergence
    )
  }

  beta1 <- opt_result1$par
  names(beta1) <- colnames(X)

  if (!two_step) {
    # Retorno para o caso de um passo
    # ... (código existente)
    return(result)
  }

  # --- 4. Estimação Passo 2 ---
  g_hat <- individual_moments(beta1, y, X, Z)
  S_hat <- crossprod(g_hat) / n # Isso já é o estimador robusto

  # VERIFICAÇÃO DE ESTABILIDADE NUMÉRICA PARA S_hat
  cond_num_S <- kappa(S_hat)
  if (cond_num_S > 1e10) {
    warning(
      "S_hat é quase singular (número de condição alto: ",
      format(cond_num_S, scientific = TRUE),
      "). Isso pode indicar instrumentos fracos ou multicolinearidade. Resultados podem ser instáveis."
    )
  }

  W2 <- tryCatch(
    {
      solve(S_hat)
    },
    error = function(e) {
      warning("S_hat é singular, usando a pseudo-inversa de Moore-Penrose.")
      MASS::ginv(S_hat)
    }
  )

  # VERIFICAÇÃO DE ESTABILIDADE NUMÉRICA PARA W2
  if (any(!is.finite(W2))) {
    warning(
      "A matriz de ponderação W2 contém valores não-finitos após a inversão. Tentando novamente com a pseudo-inversa."
    )
    W2 <- MASS::ginv(S_hat)
  }

  opt_result2 <- optim(
    par = beta1,
    fn = gmm_objective,
    y = y,
    X = X,
    Z = Z,
    W = W2,
    method = optimizer,
    control = list(maxit = max_iter_optim)
  )

  # AVISO DE CONVERGÊNCIA
  if (opt_result2$convergence != 0) {
    warning(
      "Passo 2: O otimizador pode não ter convergido. Código de convergência: ",
      opt_result2$convergence
    )
  }

  beta2 <- opt_result2$par
  names(beta2) <- colnames(X)

  # --- 5. Retorno do Objeto Final ---
  result <- list(
    coefficients = beta2,
    fitted.values = as.vector(X %*% beta2),
    residuals = as.vector(y - X %*% beta2),
    W = W2,
    S_hat = S_hat,
    objective_value = opt_result2$value,
    convergence_step1 = opt_result1$convergence,
    convergence_step2 = opt_result2$convergence,
    beta_step1 = beta1,
    call_args = list(
      formula = formula,
      instruments = instruments,
      tau = tau,
      X_final = X,
      y_final = y,
      Z_final = Z,
      n_obs_final = n
    )
  )

  class(result) <- "gmm_qr"
  return(result)
}

summary.gmm_qr <- function(object, ...) {
  # extract core inputs
  tau <- object$call_args$tau
  beta_hat <- object$coefficients
  W <- object$W
  residuals <- object$residuals
  X <- object$call_args$X_final
  Z <- object$call_args$Z_final
  n <- object$call_args$n_obs_final
  k_X <- ncol(X)

  # compute g_hat using kernel smoothing
  h <- bandwidth.nrd(residuals)
  f_hat_u0_i <- dnorm(residuals / h, mean = 0, sd = 1) / h
  G_hat <- -(t(Z) %*% (f_hat_u0_i * X)) / n

  # compute vcov matrix
  term_in_inverse <- t(G_hat) %*% W %*% G_hat
  vcov_beta <- tryCatch(
    {
      (1 / n) * solve(term_in_inverse)
    },
    error = function(e) {
      warning(
        "vcov matrix is singular. check for multicollinearity or weak instruments."
      )
      matrix(NA, nrow = k_X, ncol = k_X)
    }
  )

  # compute inference stats
  std_errors <- sqrt(diag(vcov_beta))
  t_values <- beta_hat / std_errors
  p_values <- 2 * pnorm(abs(t_values), lower.tail = FALSE)

  # build coefficient table
  summary_table <- data.frame(
    Estimate = beta_hat,
    `Std. Error` = std_errors,
    `t value` = t_values,
    `Pr(>|t|)` = p_values,
    check.names = FALSE
  )

  # run j-test if overidentified
  df_j <- ncol(Z) - ncol(X)
  j_test_result <- NULL
  if (df_j > 0) {
    j_stat <- n * object$objective_value
    j_p_value <- pchisq(j_stat, df = df_j, lower.tail = FALSE)
    j_test_result <- list(statistic = j_stat, df = df_j, p.value = j_p_value)
  }

  # build summary output
  summary_output <- list(
    coefficients = summary_table,
    vcov = vcov_beta,
    j_test = j_test_result,
    tau = tau,
    n_obs = n,
    call = object$call_args$formula,
    instruments = object$call_args$instruments
  )

  class(summary_output) <- "summary.gmm_qr"
  return(summary_output)
}
################################################################################

# print_summary_gmm_qr ----------------------------------------------------
print.summary.gmm_qr <- function(
  x,
  digits = max(3L, getOption("digits") - 3L),
  ...
) {
  # print header
  cat("====================================================\n")
  cat("Single-Equation Quantile GMM Results (tau = ", x$tau, ")\n", sep = "")
  cat("====================================================\n")

  # print model call if available
  if (!is.null(x$call)) {
    cat("Call:\n")
    print(x$call)
    cat("\n")
  }

  # print coefficient table
  cat("Coefficients:\n")
  coefs <- x$coefficients

  # assign significance stars
  signif_stars <- cut(
    coefs$`Pr(>|t|)`,
    breaks = c(-1, 0.001, 0.01, 0.05, 0.1, 1),
    labels = c("***", "**", "*", ".", " "),
    include.lowest = TRUE
  )

  # format table with stars
  coefs_with_stars <- cbind(
    format.data.frame(coefs, digits = digits),
    ` ` = signif_stars
  )
  print.data.frame(coefs_with_stars)

  # print legend
  cat("---\n")
  cat("Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1\n\n")

  # print obs count
  cat("Observations:", x$n_obs, "\n")

  # print j-test if model is overidentified
  if (!is.null(x$j_test)) {
    cat("Overidentifying Restrictions Test (J-Test):\n")
    cat(sprintf(
      "  Chi-squared = %.4f on %d DF,  p-value: %s\n",
      x$j_test$statistic,
      x$j_test$df,
      format.pval(x$j_test$p.value, digits = 4, eps = 1e-4)
    ))
  } else {
    cat("Model is exactly identified. J-test is not applicable.\n")
  }

  invisible(x)
}
