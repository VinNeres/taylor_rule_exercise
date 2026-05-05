# ==============================================================================
# gmm_qr — Quantile GMM Estimator (Single Equation)
# Supports equality and inequality constraints on parameters
# ==============================================================================
#
# CONSTRAINTS SYNTAX (optional argument):
#   A character vector where each element defines one restriction.
#   Use the exact variable name as it appears in your formula.
#   Supported operators: =, >, >=, <, <=
#
#   Examples:
#     constraints = c("x1 = 0.9")            # equality
#     constraints = c("x2 > 0.3")            # strict inequality
#     constraints = c("x3 >= 0.15")          # inequality with equality
#     constraints = c("x1 = 0.9",
#                     "x2 > 0.3",
#                     "x3 >= 0.15")          # mixed, simultaneously
#     constraints = c("(Intercept) = 0")     # restricting the intercept
#
# NOTE ON STRICT INEQUALITIES (> and <):
#   Mathematically, strict inequalities are open constraints and cannot be
#   enforced exactly by numerical optimizers. Internally, they are treated
#   as non-strict (>= or <=) with a small tolerance (epsilon = 1e-8).
#   This is standard practice in constrained optimization.
#
# DEPENDENCIES: quantreg, MASS, alabama
# ==============================================================================

gmm_qr <- function(
    formula,
    instruments    = NULL,
    data,
    tau,
    W              = NULL,
    initial_beta   = NULL,
    two_step       = TRUE,
    max_iter_optim = 5000,
    optimizer      = "BFGS",
    constraints    = NULL,
    bw_method      = "nrd",
    vcov_method    = "standard",
    n_boot         = 200,
    tol_optim      = 1e-8
) {
 
  # --- 0. Dependencies -------------------------------------------------------
  require(quantreg)
  require(MASS)
 
  use_constraints <- !is.null(constraints) && length(constraints) > 0
  if (use_constraints) {
    if (!requireNamespace("alabama", quietly = TRUE))
      stop("Package 'alabama' is required for constrained estimation.")
  }
  if (!(bw_method %in% c("nrd", "hall-sheather", "bofinger")))
    stop("bw_method must be one of: 'nrd', 'hall-sheather', 'bofinger'")
  if (!(vcov_method %in% c("standard", "bootstrap")))
    stop("vcov_method must be one of: 'standard', 'bootstrap'")
  if (optimizer == "BFGS" && use_constraints) {
    message("Note: optimizer switched to 'Nelder-Mead' because constraints were provided.")
    optimizer <- "Nelder-Mead"
  }
 
  # --- 1. Data Preparation ---------------------------------------------------
  mf     <- model.frame(formula, data = data, na.action = na.pass)
  y_full <- model.response(mf)
  X_full <- model.matrix(formula, data = mf)
 
  if (!is.null(instruments)) {
    if (!inherits(instruments, "formula")) stop("'instruments' must be a formula.")
    Z_full <- model.matrix(instruments, data = data, na.action = na.pass)
  } else {
    Z_full <- X_full
  }
 
  complete_obs_idx <- which(complete.cases(y_full, X_full, Z_full))
  y <- as.vector(y_full[complete_obs_idx])
  X <- X_full[complete_obs_idx, , drop = FALSE]
  Z <- Z_full[complete_obs_idx, , drop = FALSE]
 
  n   <- length(y)
  k_X <- ncol(X)
  k_Z <- ncol(Z)
 
  if (k_Z < k_X)
    stop("Model is under-identified: need at least as many instruments as regressors.")
 
  # --- 2. Initial Values -----------------------------------------------------
  if (is.null(initial_beta)) {
    initial_beta <- suppressWarnings(
      quantreg::rq.fit.br(X, y, tau = tau)
    )$coefficients
  }
  if (length(initial_beta) != k_X)
    stop("Length of 'initial_beta' does not match the number of columns in X.")
  names(initial_beta) <- colnames(X)
 
  # --- 3. Parse Constraints --------------------------------------------------
  parsed_constraints <- NULL
  if (use_constraints)
    parsed_constraints <- .parse_constraints(constraints, colnames(X))
 
  build_constraint_fns <- function(parsed) {
    eq_list   <- parsed[parsed$type == "eq",  , drop = FALSE]
    ineq_list <- parsed[parsed$type == "ineq", , drop = FALSE]
 
    heq <- if (nrow(eq_list) > 0) {
      function(beta) vapply(seq_len(nrow(eq_list)),
                            function(i) beta[eq_list$idx[i]] - eq_list$value[i],
                            numeric(1))
    } else NULL
 
    hin <- if (nrow(ineq_list) > 0) {
      function(beta) vapply(seq_len(nrow(ineq_list)), function(i) {
        row <- ineq_list[i, ]
        raw <- beta[row$idx] - row$value
        if (row$direction == "lower") raw else -raw
      }, numeric(1))
    } else NULL
 
    list(heq = heq, hin = hin)
  }
 
  # --- 4. Core Internal Functions --------------------------------------------
  individual_moments <- function(beta, y, X, Z) {
    u   <- y - X %*% beta
    psi <- tau - (u < 0)
    Z * as.vector(psi)
  }
 
  gmm_objective <- function(beta, y, X, Z, W) {
    g_mat <- individual_moments(beta, y, X, Z)
    g_bar <- colMeans(g_mat, na.rm = TRUE)
    as.numeric(t(g_bar) %*% W %*% g_bar)
  }
 
  run_optimizer <- function(par, fn, W, method, maxit, tol, parsed_constraints) {
    if (is.null(parsed_constraints)) {
      result <- tryCatch({
        optim(par, fn, y = y, X = X, Z = Z, W = W,
              method  = method,
              control = list(maxit = maxit, reltol = tol))
      }, error = function(e) {
        warning("Primary optimizer failed, switching to Nelder-Mead: ", conditionMessage(e))
        optim(par, fn, y = y, X = X, Z = Z, W = W,
              method  = "Nelder-Mead",
              control = list(maxit = maxit * 2, reltol = tol))
      })
    } else {
      fns         <- build_constraint_fns(parsed_constraints)
      obj_wrapped <- function(par) fn(par, y, X, Z, W)
      auglag_args <- list(par = par, fn = obj_wrapped,
                          control.outer = list(itmax = maxit, trace = FALSE))
      if (!is.null(fns$heq)) auglag_args$heq <- fns$heq
      if (!is.null(fns$hin)) auglag_args$hin <- fns$hin
      result <- tryCatch(
        do.call(alabama::auglag, auglag_args),
        error = function(e) stop("Constrained optimization failed: ", conditionMessage(e))
      )
    }
    result
  }
 
  # --- 5. Step 1 Estimation --------------------------------------------------
  if (is.null(W)) {
    W1 <- diag(k_Z)
  } else {
    W1       <- W
    two_step <- FALSE
  }
 
  opt1 <- run_optimizer(initial_beta, gmm_objective, W1, optimizer,
                        max_iter_optim, tol_optim, parsed_constraints)
  if (!is.null(opt1$convergence) && opt1$convergence != 0)
    warning("Step 1: optimizer may not have converged. Code: ", opt1$convergence)
 
  beta1        <- opt1$par
  names(beta1) <- colnames(X)
 
  # One-step return (no vcov computed)
  if (!two_step) {
    result <- list(
      coefficients      = beta1,
      fitted.values     = as.vector(X %*% beta1),
      residuals         = as.vector(y - X %*% beta1),
      vcov              = NULL,
      W                 = W1,
      S_hat             = NULL,
      objective_value   = opt1$value,
      convergence       = opt1$convergence,
      tau               = tau,
      n                 = n,
      constraints       = parsed_constraints,
      call_args         = list(formula     = formula,
                               instruments = instruments,
                               tau         = tau,
                               X_final     = X,
                               y_final     = y,
                               Z_final     = Z,
                               n_obs_final = n)
    )
    class(result) <- "gmm_qr"
    return(result)
  }
 
  # --- 6. Step 2: Optimal Weighting Matrix -----------------------------------
  g_hat  <- individual_moments(beta1, y, X, Z)
  S_hat  <- crossprod(g_hat) / n
 
  cond_S <- kappa(S_hat)
  if (cond_S > 1e10)
    warning("S_hat is near-singular (condition number: ", format(cond_S, scientific = TRUE),
            "). Results may be unreliable.")
 
  W2 <- tryCatch(solve(S_hat), error = function(e) {
    warning("S_hat is singular — using Moore-Penrose pseudo-inverse.")
    MASS::ginv(S_hat)
  })
  if (any(!is.finite(W2))) {
    warning("W2 contains non-finite values. Falling back to pseudo-inverse.")
    W2 <- MASS::ginv(S_hat)
  }
 
  # --- 7. Step 2 Estimation --------------------------------------------------
  opt2 <- run_optimizer(beta1, gmm_objective, W2, optimizer,
                        max_iter_optim, tol_optim, parsed_constraints)
  if (!is.null(opt2$convergence) && opt2$convergence != 0)
    warning("Step 2: optimizer may not have converged. Code: ", opt2$convergence)
 
  beta2        <- opt2$par
  names(beta2) <- colnames(X)
 
  # --- 8. Asymptotic Variance-Covariance Matrix ------------------------------
  # Standard sandwich formula for QGMM (Firpo et al., 2022):
  #
  #   V = (1/n) * (G'WG)^{-1} * G'W S W G * (G'WG)^{-1}
  #
  # G = (1/n) * Z'X * f_hat
  #   where f_hat is the sparsity (density of u at 0), estimated via
  #   kernel with Hall-Sheather bandwidth — the same method used by
  #   summary.rq(..., se = "nid") for consistency between RQ and QGMM.
 
  u2    <- as.vector(y - X %*% beta2)
  h_bw  <- tryCatch(
    quantreg::bandwidth.rq(tau, n, hs = TRUE),
    error = function(e) {
      warning("bandwidth.rq failed, using fallback bandwidth.")
      max(0.05, min(0.5, tau * (1 - tau) / sqrt(n)))
    }
  )
  f_hat <- mean(dnorm(u2 / h_bw) / h_bw)
 
  if (f_hat <= 0 || !is.finite(f_hat)) {
    warning("f_hat <= 0 or non-finite. vcov may be unreliable.")
    f_hat <- 1e-6
  }
 
  G     <- (t(Z) %*% X / n) * f_hat   # k_Z × k_X
  GWG   <- t(G) %*% W2 %*% G          # k_X × k_X
 
  GWG_inv <- tryCatch(solve(GWG), error = function(e) {
    warning("GWG singular — using pseudo-inverse for vcov.")
    MASS::ginv(GWG)
  })
 
  # S_hat from step 2 residuals for the meat (re-estimated at beta2)
  g_hat2 <- individual_moments(beta2, y, X, Z)
  S_hat2 <- crossprod(g_hat2) / n
 
  meat  <- t(G) %*% W2 %*% S_hat2 %*% W2 %*% G
  vcov2 <- (GWG_inv %*% meat %*% GWG_inv) / n
  rownames(vcov2) <- colnames(vcov2) <- names(beta2)
 
  # --- 9. J-Test (Hansen overidentification) ---------------------------------
  g_bar2   <- colMeans(g_hat2)
  j_stat   <- n * as.numeric(t(g_bar2) %*% W2 %*% g_bar2)
  j_df     <- k_Z - k_X
  j_pvalue <- if (j_df > 0) pchisq(j_stat, df = j_df, lower.tail = FALSE) else NA
 
  # --- 10. Build Result Object -----------------------------------------------
  result <- list(
    # Estimates
    coefficients      = beta2,
    fitted.values     = as.vector(X %*% beta2),
    residuals         = u2,
 
    # Inference
    vcov              = vcov2,          # <-- asymptotic sandwich vcov
    se                = sqrt(diag(vcov2)),
    tau               = tau,
    n                 = n,
    f_hat             = f_hat,          # sparsity estimate (for reference)
    bw                = h_bw,
 
    # J-Test
    j_stat            = j_stat,
    j_df              = j_df,
    j_pvalue          = j_pvalue,
 
    # Optimisation internals
    W                 = W2,
    S_hat             = S_hat2,
    objective_value   = opt2$value,
    convergence_step1 = opt1$convergence,
    convergence_step2 = opt2$convergence,
    beta_step1        = beta1,
    constraints       = parsed_constraints,
 
    # Raw data (needed for post-estimation)
    call_args         = list(formula     = formula,
                             instruments = instruments,
                             tau         = tau,
                             X_final     = X,
                             y_final     = y,
                             Z_final     = Z,
                             n_obs_final = n)
  )
  class(result) <- "gmm_qr"
  return(result)
}
 
# ==============================================================================
# summary.gmm_qr — updated to use stored vcov
# ==============================================================================
summary.gmm_qr <- function(object, ...) {
 
  beta <- object$coefficients
  se   <- object$se
 
  if (is.null(se)) {
    cat("vcov not available (one-step estimation).\n")
    return(invisible(object))
  }
 
  tval   <- beta / se
  pval   <- 2 * pnorm(-abs(tval))
  stars  <- symnum(pval, corr = FALSE, na = FALSE,
                   cutpoints = c(0, 0.001, 0.01, 0.05, 0.10, 1),
                   symbols   = c("***", "**", "*", ".", " "))
 
  coef_table <- cbind(
    Estimate   = round(beta,  4),
    `Std. Error` = round(se,  4),
    `t value`  = round(tval, 4),
    `Pr(>|t|)` = round(pval, 4)
  )
 
  bw_label <- if (!is.null(object$bw))
    sprintf("standard (bandwidth: %.4f)", object$bw)
  else "standard"
 
  cat(rep("=", 52), "\n", sep = "")
  cat(sprintf("Single-Equation Quantile GMM (tau = %.2f)\n", object$tau))
  cat(rep("=", 52), "\n", sep = "")
  cat("Std. errors:", bw_label, "\n\n")
  cat("Coefficients:\n")
  print(coef_table, quote = FALSE)
  cat("---\nSignif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1\n")
  cat(sprintf("\nObservations: %d \n", object$n))
 
  if (!is.na(object$j_pvalue)) {
    cat(sprintf("J-Test (overidentifying restrictions):\n"))
    cat(sprintf("  Chi-sq = %.4f on %d df,  p-value: %s\n",
                object$j_stat, object$j_df,
                ifelse(object$j_pvalue < 1e-4, "< 1e-04",
                       sprintf("%.4f", object$j_pvalue))))
  }
 
  invisible(object)
}
 
# ==============================================================================
# INTERNAL: Parse constraint strings into a structured data.frame
# ==============================================================================
# Each row of the output has:
#   name      — variable name (string)
#   idx       — index in beta vector (integer)
#   type      — "eq" or "ineq"
#   direction — "lower" (>= value) or "upper" (<= value); NA for eq
#   value     — numeric RHS value

.parse_constraints <- function(constraints, coef_names) {

  # Supported operators, ordered longest-first to avoid partial matches
  operators <- c(">=", "<=", ">", "<", "=")

  result_list <- lapply(seq_along(constraints), function(i) {
    raw <- trimws(constraints[i])

    # Find which operator appears in this string
    matched_op <- NULL
    for (op in operators) {
      if (grepl(op, raw, fixed = TRUE)) {
        matched_op <- op
        break
      }
    }
    if (is.null(matched_op)) {
      stop("Constraint ", i, " ('", raw, "') has no recognized operator. ",
           "Use one of: =, >, >=, <, <=")
    }

    parts <- strsplit(raw, matched_op, fixed = TRUE)[[1]]
    if (length(parts) != 2) {
      stop("Constraint ", i, " ('", raw, "') could not be parsed. ",
           "Expected format: 'variable_name operator value'  e.g. 'x1 >= 0.3'")
    }

    var_name  <- trimws(parts[1])
    rhs_value <- suppressWarnings(as.numeric(trimws(parts[2])))

    if (is.na(rhs_value)) {
      stop("Constraint ", i, ": right-hand side '", trimws(parts[2]),
           "' is not a valid number.")
    }

    # Match variable name to coefficient index
    idx <- which(coef_names == var_name)
    if (length(idx) == 0) {
      stop("Constraint ", i, ": variable '", var_name,
           "' not found in model coefficients.\n",
           "Available names: ", paste(coef_names, collapse = ", "))
    }

    # Classify constraint
    if (matched_op == "=") {
      type      <- "eq"
      direction <- NA_character_
    } else if (matched_op %in% c(">=", ">")) {
      type      <- "ineq"
      direction <- "lower"   # beta[idx] - value >= 0
      if (matched_op == ">") {
        # Strict inequality: shift RHS by small epsilon
        rhs_value <- rhs_value + 1e-8
        message("Constraint ", i, ": strict inequality '", raw,
                "' treated as '>= ", rhs_value, "' (epsilon = 1e-8).")
      }
    } else {  # <= or <
      type      <- "ineq"
      direction <- "upper"   # value - beta[idx] >= 0
      if (matched_op == "<") {
        rhs_value <- rhs_value - 1e-8
        message("Constraint ", i, ": strict inequality '", raw,
                "' treated as '<= ", rhs_value, "' (epsilon = 1e-8).")
      }
    }

    data.frame(name = var_name, idx = idx, type = type,
               direction = direction, value = rhs_value,
               stringsAsFactors = FALSE)
  })

  do.call(rbind, result_list)
}

# ==============================================================================
# print.summary.gmm_qr
# ==============================================================================
print.summary.gmm_qr <- function(x,
                                  digits = max(3L, getOption("digits") - 3L),
                                  ...) {
  cat("====================================================\n")
  cat("Single-Equation Quantile GMM (tau = ", x$tau, ")\n", sep = "")
  cat("====================================================\n")

  if (!is.null(x$call)) {
    cat("Formula: "); print(x$call); cat("\n")
  }
  if (!is.null(x$instruments)) {
    cat("Instruments: "); print(x$instruments); cat("\n")
  }

  cat("Std. errors:", x$vcov_method,
      if (x$vcov_method == "standard") paste0("(bandwidth: ", x$bw_method, ")") else "",
      "\n\n")

  # Active constraints summary
  if (!is.null(x$constraints) && nrow(x$constraints) > 0) {
    cat("Active constraints:\n")
    for (i in seq_len(nrow(x$constraints))) {
      row <- x$constraints[i, ]
      op  <- if (row$type == "eq") "="
             else if (row$direction == "lower") ">="
             else "<="
      cat(sprintf("  %s %s %g\n", row$name, op, row$value))
    }
    cat("\n")
  }

  cat("Coefficients:\n")
  coefs <- x$coefficients

  stars <- cut(coefs$`Pr(>|t|)`,
               breaks = c(-Inf, 0.001, 0.01, 0.05, 0.1, Inf),
               labels = c("***", "**", "*", ".", " "),
               right  = TRUE)

  print.data.frame(cbind(format.data.frame(coefs, digits = digits), ` ` = stars))

  cat("---\nSignif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1\n\n")
  cat("Observations:", x$n_obs, "\n")

  if (!is.null(x$j_test)) {
    cat("J-Test (overidentifying restrictions):\n")
    cat(sprintf("  Chi-sq = %.4f on %d df,  p-value: %s\n",
                x$j_test$statistic,
                x$j_test$df,
                format.pval(x$j_test$p.value, digits = 4, eps = 1e-4)))
  } else {
    cat("Exactly identified — J-test not applicable.\n")
  }

  invisible(x)
}

# ==============================================================================
# INTERNAL: Bandwidth selectors
# ==============================================================================
.compute_bandwidth <- function(residuals, method = "nrd", tau = 0.5, n = length(residuals)) {

  if (method == "nrd") {
    return(bandwidth.nrd(residuals))
  }

  if (method == "hall-sheather") {
    # Hall & Sheather (1988) — good for moderate samples
    alpha <- if (tau <= 0.5) tau else 1 - tau
    z_alpha <- qnorm(1 - alpha / 2)
    bw <- n^(-1/3) * z_alpha^(2/3) *
      ((1.5 * dnorm(z_alpha)^2) / (2 * z_alpha^2 + 1))^(1/3)
    return(bw)
  }

  if (method == "bofinger") {
    # Bofinger (1975) — optimal for density at quantile
    f_tau <- dnorm(qnorm(tau))
    bw <- n^(-1/5) * (4.5 * f_tau^4 / (2 * (qnorm(tau))^2 + 1)^2)^(1/5)
    return(bw)
  }
}

# ==============================================================================
# INTERNAL: Bootstrap VCov
# ==============================================================================
.bootstrap_vcov <- function(object, n_boot = 200, bw_method = "nrd") {

  y   <- object$call_args$y_final
  X   <- object$call_args$X_final
  Z   <- object$call_args$Z_final
  tau <- object$call_args$tau
  n   <- object$call_args$n_obs_final
  W   <- object$W

  boot_betas <- matrix(NA, nrow = n_boot, ncol = ncol(X))

  gmm_obj <- function(beta, y, X, Z, W) {
    u     <- y - X %*% beta
    psi   <- tau - (u < 0)
    g_mat <- Z * as.vector(psi)
    g_bar <- colMeans(g_mat)
    as.numeric(t(g_bar) %*% W %*% g_bar)
  }

  for (b in seq_len(n_boot)) {
    idx_b <- sample(n, replace = TRUE)
    y_b   <- y[idx_b]
    X_b   <- X[idx_b, , drop = FALSE]
    Z_b   <- Z[idx_b, , drop = FALSE]

    tryCatch({
      opt_b <- optim(par     = object$coefficients,
                     fn      = gmm_obj,
                     y = y_b, X = X_b, Z = Z_b, W = W,
                     method  = "Nelder-Mead",
                     control = list(maxit = 3000))
      boot_betas[b, ] <- opt_b$par
    }, error = function(e) NULL)
  }

  # Drop failed replications
  boot_betas <- boot_betas[complete.cases(boot_betas), ]
  n_success  <- nrow(boot_betas)

  if (n_success < n_boot * 0.5) {
    warning("More than 50% of bootstrap replications failed. VCov estimate may be unreliable.")
  }

  vcov_boot <- cov(boot_betas)
  return(vcov_boot)
}

# ==============================================================================
# wald_test.gmm_qr
# Test linear restrictions on coefficients: H0: R * beta = r
# ==============================================================================
wald_test.gmm_qr <- function(object, R_matrix, r_vector, ...) {

  gmm_summary <- summary(object)
  beta_hat    <- object$coefficients
  vcov_beta   <- gmm_summary$vcov

  if (is.null(vcov_beta) || any(is.na(vcov_beta))) {
    stop("VCov matrix could not be computed. Cannot perform Wald test.")
  }

  q    <- nrow(R_matrix)
  diff <- R_matrix %*% beta_hat - r_vector

  middle_term    <- R_matrix %*% vcov_beta %*% t(R_matrix)
  middle_inverse <- tryCatch(solve(middle_term), error = function(e) {
    warning("R*V*R' is singular — using pseudo-inverse.")
    MASS::ginv(middle_term)
  })

  wald_stat <- as.numeric(t(diff) %*% middle_inverse %*% diff)
  p_value   <- pchisq(wald_stat, df = q, lower.tail = FALSE)

  cat("Wald Test\n----------\n")
  cat("H0: R * beta = r\n\n")
  cat(sprintf("Chi-squared = %.4f on %d df,  p-value: %s\n",
              wald_stat, q, format.pval(p_value, digits = 4)))

  invisible(list(wald_statistic = wald_stat, df = q, p_value = p_value))
}

# ==============================================================================
# diagnostics.gmm_qr
# ==============================================================================
diagnostics.gmm_qr <- function(object, lags_autocorr = c(1, 5, 10), ...) {

  if (!inherits(object, "gmm_qr")) stop("Input must be an object of class 'gmm_qr'.")

  residuals <- object$residuals
  X         <- object$call_args$X_final
  tau       <- object$call_args$tau

  cat("=======================================================\n")
  cat("Diagnostics for Quantile GMM (tau = ", tau, ")\n", sep = "")
  cat("=======================================================\n\n")

  # 1. Autocorrelation (Ljung-Box on psi scores)
  cat("--- 1. Serial Correlation Test (Ljung-Box on psi scores) ---\n")
  cat("H0: No serial correlation\n\n")
  psi_res <- tau - (residuals < 0)
  autocorr_results <- list()

  for (lag in lags_autocorr) {
    lb <- Box.test(psi_res, lag = lag, type = "Ljung-Box")
    cat(sprintf("  Lag %2d:  Chi-sq = %7.4f,  df = %d,  p-value = %s\n",
                lag, lb$statistic, lb$parameter,
                format.pval(lb$p.value, digits = 4)))
    autocorr_results[[paste0("lag_", lag)]] <- lb
  }
  cat("\n  Low p-values (< 0.05) suggest dynamic misspecification.\n\n")

  # 2. Heteroskedasticity (Koenker-Bassett score test)
  cat("--- 2. Heteroskedasticity Test (Koenker-Bassett) ---\n")
  cat("H0: Errors are homoskedastic at this quantile\n\n")

  X_no_int <- X[, colnames(X) != "(Intercept)", drop = FALSE]
  psi      <- tau - (residuals < 0)

  kb_stat <- as.numeric(
    t(t(X_no_int) %*% psi) %*%
      solve(t(X_no_int) %*% X_no_int) %*%
      (t(X_no_int) %*% psi)
  ) / (tau * (1 - tau))

  kb_df      <- ncol(X_no_int)
  kb_pvalue  <- pchisq(kb_stat, df = kb_df, lower.tail = FALSE)

  cat(sprintf("  KB statistic = %.4f,  df = %d,  p-value = %s\n\n",
              kb_stat, kb_df, format.pval(kb_pvalue, digits = 4)))
  cat("  Low p-values suggest non-linearity or model misspecification.\n\n")

  # 3. Residuals vs Fitted plot
  cat("--- 3. Visual: Absolute Residuals vs. Fitted ---\n")
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    pd <- data.frame(Fitted = object$fitted.values, AbsRes = abs(residuals))
    p  <- ggplot2::ggplot(pd, ggplot2::aes(x = Fitted, y = AbsRes)) +
      ggplot2::geom_point(alpha = 0.4) +
      ggplot2::geom_smooth(method = "loess", color = "firebrick", se = FALSE) +
      ggplot2::labs(title    = paste0("Abs. Residuals vs. Fitted  (tau = ", tau, ")"),
                    subtitle = "A strong pattern suggests misspecification",
                    x = "Fitted Values", y = "Absolute Residuals") +
      ggplot2::theme_minimal()
    print(p)
  } else {
    plot(object$fitted.values, abs(residuals),
         main = paste0("Abs. Residuals vs. Fitted (tau = ", tau, ")"),
         xlab = "Fitted", ylab = "Absolute Residuals", pch = 16, col = "grey40")
    lines(lowess(object$fitted.values, abs(residuals)), col = "firebrick", lwd = 2)
  }

  invisible(list(
    autocorrelation_tests    = autocorr_results,
    heteroskedasticity_test  = list(statistic = kb_stat, df = kb_df, p.value = kb_pvalue)
  ))
}