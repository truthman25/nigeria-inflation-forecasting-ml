# ==============================================================================
# R/var_model.R
# Multivariate Vector Autoregression (VAR) for Nigerian Inflation & Macro System.
#
# Handles non-stationary I(1) macroeconomic variables rigorously by estimating
# VAR in stationary first-differences when required, selecting lag order via
# AIC/HQ/SC/FPE, verifying eigenvalue stability (< 1), running Portmanteau &
# ARCH diagnostics, Granger causality tests, orthogonalized IRFs, and
# reconstructing level inflation forecasts + prediction intervals cleanly.
# ==============================================================================

#' Fit Multivariate VAR Model on Stationary Macro System
#'
#' @param df Data frame ordered chronologically by \code{Date}.
#' @param vars_cols Character vector of endogenous variables (first element must
#'   be the target inflation variable, e.g. \code{"headline_inflation"}).
#' @param difference Logical; if TRUE (recommended for I(1) macro levels),
#'   estimates VAR on first differences of \code{vars_cols} and integrates
#'   forecasts back to levels.
#' @param lag_max Maximum lag order considered in \code{vars::VARselect}.
#' @param ic Lag selection criterion: \code{"SC(n)"}, \code{"AIC(n)"}, \code{"HQ(n)"}, or \code{"FPE(n)"}.
#' @param fixed_p Optional integer lag order overriding automatic selection.
#' @return List with fitted \code{varest} object, lag selection table, stability
#'   roots, diagnostics, Granger causality table, and metadata for level reconstruction.
fit_var_model <- function(df,
                          vars_cols = c("headline_inflation", "log_fx_ngn_usd", "log_m2_ngn_bn", "mpr_pct", "log_bonny_light_usd"),
                          difference = TRUE,
                          lag_max = 6L,
                          ic = c("SC(n)", "AIC(n)", "HQ(n)", "FPE(n)"),
                          fixed_p = NULL) {
  ic <- match.arg(ic)
  avail <- intersect(vars_cols, names(df))
  if (length(avail) < 2) {
    stop("VAR requires at least 2 available endogenous variables.")
  }

  sub <- df |>
    dplyr::select(Date, dplyr::all_of(avail)) |>
    dplyr::arrange(Date) |>
    tidyr::drop_na()

  if (nrow(sub) < 36) {
    stop(sprintf("Insufficient complete observations (%d) for VAR estimation.", nrow(sub)))
  }

  mat_lvl <- as.matrix(sub[, avail, drop = FALSE])
  storage.mode(mat_lvl) <- "double"

  if (isTRUE(difference)) {
    mat_est <- apply(mat_lvl, 2, diff)
  } else {
    mat_est <- mat_lvl
  }

  max_feasible_p <- max(1L, min(as.integer(lag_max), floor((nrow(mat_est) - 12) / (ncol(mat_est) + 2))))

  sel <- vars::VARselect(mat_est, lag.max = max_feasible_p, type = "const")
  p_opt <- if (!is.null(fixed_p)) {
    max(1L, min(as.integer(fixed_p), max_feasible_p))
  } else {
    max(1L, min(as.integer(sel$selection[ic]), max_feasible_p))
  }

  fit <- eval(bquote(vars::VAR(y = mat_est, p = .(p_opt), type = "const")))
  roots_mod <- vars::roots(fit, modulus = TRUE)
  is_stable <- all(roots_mod < 1)

  if (!is_stable && is.null(fixed_p) && p_opt > 1L) {
    for (p_try in seq(p_opt - 1L, 1L, by = -1L)) {
      fit_try <- eval(bquote(vars::VAR(y = mat_est, p = .(p_try), type = "const")))
      roots_try <- vars::roots(fit_try, modulus = TRUE)
      if (all(roots_try < 1)) {
        fit <- fit_try
        p_opt <- p_try
        roots_mod <- roots_try
        is_stable <- TRUE
        break
      }
    }
  }

  serial_test <- tryCatch(vars::serial.test(fit, lags.pt = min(12L, floor(nrow(mat_est) / 4)), type = "PT.adjusted"), error = function(e) NULL)
  arch_test   <- tryCatch(vars::arch.test(fit, lags.multi = min(5L, floor(nrow(mat_est) / 8))), error = function(e) NULL)
  norm_test   <- tryCatch(vars::normality.test(fit), error = function(e) NULL)

  diag_tbl <- tibble::tibble(
    Test = c(
      "Multivariate Portmanteau Serial Correlation (Adjusted)",
      "Multivariate ARCH-LM Heteroskedasticity",
      "Multivariate Jarque-Bera Normality",
      "Eigenvalue Stability Condition (max modulus < 1)"
    ),
    Statistic = c(
      if (!is.null(serial_test)) round(unname(serial_test$serial$statistic), 3) else NA_real_,
      if (!is.null(arch_test)) round(unname(arch_test$arch.mul$statistic), 3) else NA_real_,
      if (!is.null(norm_test)) round(unname(norm_test$jb.mul$JB$statistic), 3) else NA_real_,
      round(max(roots_mod), 4)
    ),
    P_Value = c(
      if (!is.null(serial_test)) round(serial_test$serial$p.value, 4) else NA_real_,
      if (!is.null(arch_test)) round(arch_test$arch.mul$p.value, 4) else NA_real_,
      if (!is.null(norm_test)) round(norm_test$jb.mul$JB$p.value, 4) else NA_real_,
      NA_real_
    ),
    Status = c(
      if (!is.null(serial_test)) ifelse(serial_test$serial$p.value >= 0.05, "Pass", "Autocorrelation present") else "Unavailable",
      if (!is.null(arch_test)) ifelse(arch_test$arch.mul$p.value >= 0.05, "Pass", "ARCH effects present") else "Unavailable",
      if (!is.null(norm_test)) ifelse(norm_test$jb.mul$JB$p.value >= 0.05, "Pass", "Non-normal shocks") else "Unavailable",
      ifelse(is_stable, "Stable (all roots < 1)", "Unstable (max root >= 1)")
    )
  )

  target_var <- avail[1]
  granger_rows <- lapply(avail[-1], function(cause_var) {
    gc <- tryCatch(vars::causality(fit, cause = cause_var)$Granger, error = function(e) NULL)
    tibble::tibble(
      Cause_Variable = cause_var,
      Target_System = paste("Joint system incl.", target_var),
      F_Stat = if (!is.null(gc)) round(as.numeric(gc$statistic), 3) else NA_real_,
      P_Value = if (!is.null(gc)) round(as.numeric(gc$p.value), 4) else NA_real_,
      Significant_5pct = if (!is.null(gc)) as.numeric(gc$p.value) < 0.05 else NA
    )
  })
  granger_tbl <- dplyr::bind_rows(granger_rows)

  lag_table <- tibble::tibble(
    Criterion = names(sel$selection),
    Optimal_Lag = as.integer(sel$selection)
  )

  list(
    model_id = "var",
    model_name = sprintf("VAR(%d) [%s]", p_opt, ifelse(difference, "First Differences", "Levels")),
    model = fit,
    p = p_opt,
    difference = isTRUE(difference),
    vars_cols = avail,
    target_var = target_var,
    last_train_date = max(sub$Date),
    last_level_target = as.numeric(mat_lvl[nrow(mat_lvl), target_var]),
    last_level_row = mat_lvl[nrow(mat_lvl), ],
    is_stable = is_stable,
    max_root = max(roots_mod),
    lag_selection = lag_table,
    diagnostics = diag_tbl,
    granger_causality = granger_tbl
  )
}

#' Forecast Target Variable from Fitted VAR Model (Level-Reconstructed)
#'
#' @param var_obj Object returned by \code{fit_var_model()}.
#' @param h Forecast horizon in months.
#' @return Tibble with \code{Date}, \code{Horizon}, \code{Point_Forecast},
#'   \code{Lo_80}, \code{Hi_80}, \code{Lo_95}, \code{Hi_95}.
forecast_var_model <- function(var_obj, h = 12L) {
  h <- as.integer(h)
  target <- var_obj$target_var

  pred_80 <- stats::predict(var_obj$model, n.ahead = h, ci = 0.80)$fcst[[target]]
  pred_95 <- stats::predict(var_obj$model, n.ahead = h, ci = 0.95)$fcst[[target]]

  fc_raw <- as.numeric(pred_95[, "fcst"])
  hw_80 <- as.numeric(pred_80[, "CI"])
  hw_95 <- as.numeric(pred_95[, "CI"])

  if (isTRUE(var_obj$difference)) {
    point_fc <- var_obj$last_level_target + cumsum(fc_raw)
    se_step <- hw_95 / stats::qnorm(0.975)
    se_cum <- sqrt(cumsum(se_step^2))
    lo_80 <- point_fc - stats::qnorm(0.90) * se_cum
    hi_80 <- point_fc + stats::qnorm(0.90) * se_cum
    lo_95 <- point_fc - stats::qnorm(0.975) * se_cum
    hi_95 <- point_fc + stats::qnorm(0.975) * se_cum
  } else {
    point_fc <- fc_raw
    lo_80 <- point_fc - hw_80
    hi_80 <- point_fc + hw_80
    lo_95 <- point_fc - hw_95
    hi_95 <- point_fc + hw_95
  }

  fc_dates <- seq(
    lubridate::floor_date(as.Date(var_obj$last_train_date), "month") %m+% months(1),
    by = "month",
    length.out = h
  )

  tibble::tibble(
    Date = fc_dates,
    Horizon = seq_len(h),
    Point_Forecast = point_fc,
    Lo_80 = lo_80,
    Hi_80 = hi_80,
    Lo_95 = lo_95,
    Hi_95 = hi_95
  )
}

#' Compute Orthogonalized Impulse Response Function (IRF) for Inflation
#'
#' @param var_obj Object returned by \code{fit_var_model()}.
#' @param impulse Name of impulse variable.
#' @param n_ahead Horizon in months (default 12).
#' @param runs Bootstrap replications (default 100).
#' @return Tibble of IRF point estimates and 95% confidence bands.
compute_var_irf <- function(var_obj, impulse, n_ahead = 12L, runs = 100L) {
  target <- var_obj$target_var
  if (!(impulse %in% var_obj$vars_cols)) {
    stop(sprintf("Impulse variable '%s' not in VAR system.", impulse))
  }
  set.seed(42)
  # Refit cleanly in local frame so vars::irf() bootstrap update() finds mat_est
  mat_est <- var_obj$model$y
  local_var <- eval(bquote(vars::VAR(y = mat_est, p = .(as.integer(var_obj$p)), type = "const")))
  irf_obj <- vars::irf(
    local_var,
    impulse = impulse,
    response = target,
    n.ahead = as.integer(n_ahead),
    boot = TRUE,
    runs = as.integer(runs),
    ci = 0.95
  )

  tibble::tibble(
    Horizon = 0:as.integer(n_ahead),
    Impulse = impulse,
    Response = target,
    Effect = as.numeric(irf_obj$irf[[impulse]][, 1]),
    Lower_95 = as.numeric(irf_obj$Lower[[impulse]][, 1]),
    Upper_95 = as.numeric(irf_obj$Upper[[impulse]][, 1])
  )
}
