# ==============================================================================
# R/sarima_model.R
# Univariate ARIMA and SARIMA models, including exact preservation of the
# original published undergraduate benchmark: ARIMA(3,2,2)(0,0,2)[12]
# (Yakubu et al., 2025, International Journal of Development Mathematics).
# ==============================================================================

#' Format ARIMA/SARIMA Model Specification String
#'
#' @param model Fitted \code{Arima} object from \code{forecast}.
#' @return Character specification label.
format_sarima_spec <- function(model) {
  ord <- forecast::arimaorder(model)
  ns <- sprintf("ARIMA(%d,%d,%d)", ord["p"], ord["d"], ord["q"])
  has_s <- length(ord) >= 7 && any(ord[c("P", "D", "Q")] > 0)
  if (has_s) {
    sprintf("%s(%d,%d,%d)[%d]", ns, ord["P"], ord["D"], ord["Q"], ord["Frequency"])
  } else {
    ns
  }
}

#' Fit the Exact Historical Benchmark: SARIMA(3,2,2)(0,0,2)[12]
#'
#' Preserves the original undergraduate/IJDM published specification
#' (\code{ARIMA(3,2,2)(0,0,2)[12]}). Can be fitted either on the original
#' Jan 2015 - May 2024 sample (exact published reproduction) or on any updated
#' training window for fair out-of-sample benchmarking.
#'
#' @param ts_obj Monthly \code{ts} object.
#' @return List containing fitted model, specification string, and fit metadata.
fit_benchmark_sarima <- function(ts_obj) {
  fit <- tryCatch(
    forecast::Arima(
      ts_obj,
      order = c(3, 2, 2),
      seasonal = list(order = c(0, 0, 2), period = 12)
    ),
    error = function(e) {
      forecast::Arima(
        ts_obj,
        order = c(3, 2, 2),
        seasonal = list(order = c(0, 0, 2), period = 12),
        method = "CSS"
      )
    }
  )

  list(
    model_id = "sarima_benchmark",
    model_name = "Historical Benchmark: SARIMA(3,2,2)(0,0,2)[12]",
    spec = format_sarima_spec(fit),
    model = fit,
    diagnostics = run_univariate_residual_diagnostics(fit),
    fit_stats = extract_arima_fit_stats(fit, "SARIMA(3,2,2)(0,0,2)[12] (Benchmark)")
  )
}

#' Fit Automatic Non-Seasonal ARIMA Model
#'
#' @param ts_obj Monthly \code{ts} object.
#' @param ic Information criterion: \code{"aicc"}, \code{"aic"}, or \code{"bic"}.
#' @return List containing fitted model, specification, diagnostics, and fit stats.
fit_arima_model <- function(ts_obj, ic = c("aicc", "aic", "bic")) {
  ic <- match.arg(ic)
  fit <- forecast::auto.arima(ts_obj, seasonal = FALSE, ic = ic, stepwise = TRUE, approximation = TRUE)
  spec <- format_sarima_spec(fit)

  list(
    model_id = "arima_auto",
    model_name = paste0("Auto-ARIMA: ", spec),
    spec = spec,
    model = fit,
    diagnostics = run_univariate_residual_diagnostics(fit),
    fit_stats = extract_arima_fit_stats(fit, paste0("ARIMA (", spec, ")"))
  )
}

#' Fit Automatic Seasonal ARIMA (SARIMA) Model
#'
#' @param ts_obj Monthly \code{ts} object.
#' @param ic Information criterion: \code{"aicc"}, \code{"aic"}, or \code{"bic"}.
#' @param stepwise Logical; stepwise search (TRUE) or exhaustive (FALSE).
#' @return List containing fitted model, specification, diagnostics, and fit stats.
fit_sarima_model <- function(ts_obj, ic = c("aicc", "aic", "bic"), stepwise = TRUE) {
  ic <- match.arg(ic)
  fit <- forecast::auto.arima(ts_obj, seasonal = TRUE, ic = ic, stepwise = stepwise, approximation = TRUE)
  spec <- format_sarima_spec(fit)

  list(
    model_id = "sarima_auto",
    model_name = paste0("Auto-SARIMA: ", spec),
    spec = spec,
    model = fit,
    diagnostics = run_univariate_residual_diagnostics(fit),
    fit_stats = extract_arima_fit_stats(fit, paste0("SARIMA (", spec, ")"))
  )
}

#' Fit Manual ARIMA/SARIMA Specification Safely
#'
#' @param ts_obj Monthly \code{ts} object.
#' @param order Integer vector \code{c(p, d, q)}.
#' @param seasonal Integer vector \code{c(P, D, Q)}.
#' @param include_drift Logical; include drift when \code{d + D == 1}.
#' @return List with \code{success}, \code{model}, \code{spec}, \code{diagnostics}, \code{message}.
fit_manual_sarima <- function(ts_obj, order = c(1, 1, 1), seasonal = c(0, 0, 1), include_drift = FALSE) {
  order <- as.integer(order)
  seasonal <- as.integer(seasonal)
  drift_flag <- isTRUE(include_drift) && ((order[2] + seasonal[2]) == 1L)

  tryCatch({
    fit <- forecast::Arima(
      ts_obj,
      order = order,
      seasonal = list(order = seasonal, period = 12),
      include.drift = drift_flag
    )
    list(
      success = TRUE,
      model = fit,
      spec = format_sarima_spec(fit),
      diagnostics = run_univariate_residual_diagnostics(fit),
      fit_stats = extract_arima_fit_stats(fit, format_sarima_spec(fit)),
      message = "Model converged via Maximum Likelihood."
    )
  }, error = function(e) {
    tryCatch({
      fit <- forecast::Arima(
        ts_obj,
        order = order,
        seasonal = list(order = seasonal, period = 12),
        include.drift = drift_flag,
        method = "CSS"
      )
      list(
        success = TRUE,
        model = fit,
        spec = format_sarima_spec(fit),
        diagnostics = run_univariate_residual_diagnostics(fit),
        fit_stats = extract_arima_fit_stats(fit, format_sarima_spec(fit)),
        message = "Model fitted via CSS fallback (MLE non-convergent near boundary)."
      )
    }, error = function(e2) {
      list(
        success = FALSE,
        model = NULL,
        spec = sprintf("ARIMA(%d,%d,%d)(%d,%d,%d)[12]", order[1], order[2], order[3], seasonal[1], seasonal[2], seasonal[3]),
        diagnostics = NULL,
        fit_stats = NULL,
        message = sprintf("Estimation failed: %s", conditionMessage(e))
      )
    })
  })
}

#' Extract Fit Information Criteria & Residual Variance
#'
#' @param model Fitted \code{Arima} object.
#' @param label Character model label.
#' @return One-row tibble of fit statistics.
extract_arima_fit_stats <- function(model, label = NULL) {
  acc <- forecast::accuracy(model)
  tibble::tibble(
    Model = if (!is.null(label)) label else format_sarima_spec(model),
    AIC = tryCatch(round(as.numeric(stats::AIC(model)), 2), error = function(e) NA_real_),
    AICc = if (!is.null(model$aicc)) round(as.numeric(model$aicc), 2) else NA_real_,
    BIC = tryCatch(round(as.numeric(stats::BIC(model)), 2), error = function(e) NA_real_),
    LogLik = tryCatch(round(as.numeric(stats::logLik(model)), 2), error = function(e) NA_real_),
    Sigma2 = if (!is.null(model$sigma2)) round(as.numeric(model$sigma2), 4) else NA_real_,
    InSample_MAE = round(as.numeric(acc[1, "MAE"]), 4),
    InSample_RMSE = round(as.numeric(acc[1, "RMSE"]), 4)
  )
}

#' Extract ARIMA/SARIMA/SARIMAX Parameter Table with Standard Errors & p-values
#'
#' @param model Fitted \code{Arima} object.
#' @return Tibble of parameter estimates, SEs, z-stats, and p-values.
extract_arima_coefs <- function(model) {
  cf <- stats::coef(model)
  if (length(cf) == 0) {
    return(tibble::tibble(Term = character(), Estimate = numeric(), Std_Error = numeric(), Z_Stat = numeric(), P_Value = numeric()))
  }
  vc <- tryCatch(stats::vcov(model), error = function(e) NULL)
  se <- if (!is.null(vc) && nrow(vc) == length(cf)) sqrt(pmax(diag(vc), 0)) else rep(NA_real_, length(cf))
  z <- cf / se
  p <- 2 * (1 - stats::pnorm(abs(z)))

  tibble::tibble(
    Term = names(cf),
    Estimate = round(as.numeric(cf), 4),
    Std_Error = round(as.numeric(se), 4),
    Z_Stat = round(as.numeric(z), 3),
    P_Value = round(as.numeric(p), 4)
  )
}

#' Run Residual Diagnostics for Univariate/SARIMAX Models
#'
#' Performs Ljung-Box autocorrelation tests (lag 12 and 24), Shapiro-Wilk and
#' Jarque-Bera normality tests, and Engle's ARCH-LM test for conditional
#' heteroskedasticity (squared residual Ljung-Box).
#'
#' @param model Fitted \code{Arima} object.
#' @return List containing summary diagnostic tibble and raw residuals.
run_univariate_residual_diagnostics <- function(model) {
  res <- as.numeric(stats::na.omit(stats::residuals(model)))
  n <- length(res)
  fitdf <- length(stats::coef(model))

  lb12_lag <- min(12L, max(fitdf + 2L, floor(n / 4)))
  lb24_lag <- min(24L, max(fitdf + 2L, floor(n / 3)))

  lb12 <- tryCatch(stats::Box.test(res, lag = lb12_lag, type = "Ljung-Box", fitdf = min(fitdf, lb12_lag - 1L)), error = function(e) NULL)
  lb24 <- tryCatch(stats::Box.test(res, lag = lb24_lag, type = "Ljung-Box", fitdf = min(fitdf, lb24_lag - 1L)), error = function(e) NULL)
  arch12 <- tryCatch(stats::Box.test(res^2, lag = min(12L, floor(n / 4)), type = "Ljung-Box"), error = function(e) NULL)
  sw <- tryCatch(if (n >= 3 && n <= 5000) stats::shapiro.test(res) else NULL, error = function(e) NULL)
  jb <- tryCatch(tseries::jarque.bera.test(res), error = function(e) NULL)

  tbl <- tibble::tibble(
    Test = c(
      sprintf("Ljung-Box Autocorrelation (lag %d)", lb12_lag),
      sprintf("Ljung-Box Autocorrelation (lag %d)", lb24_lag),
      "ARCH-LM / Squared Residual Portmanteau (lag 12)",
      "Shapiro-Wilk Normality",
      "Jarque-Bera Normality"
    ),
    Statistic = c(
      if (!is.null(lb12)) round(unname(lb12$statistic), 3) else NA_real_,
      if (!is.null(lb24)) round(unname(lb24$statistic), 3) else NA_real_,
      if (!is.null(arch12)) round(unname(arch12$statistic), 3) else NA_real_,
      if (!is.null(sw)) round(unname(sw$statistic), 4) else NA_real_,
      if (!is.null(jb)) round(unname(jb$statistic), 3) else NA_real_
    ),
    P_Value = c(
      if (!is.null(lb12)) round(lb12$p.value, 4) else NA_real_,
      if (!is.null(lb24)) round(lb24$p.value, 4) else NA_real_,
      if (!is.null(arch12)) round(arch12$p.value, 4) else NA_real_,
      if (!is.null(sw)) round(sw$p.value, 4) else NA_real_,
      if (!is.null(jb)) round(jb$p.value, 4) else NA_real_
    ),
    Interpretation = c(
      if (!is.null(lb12)) ifelse(lb12$p.value >= 0.05, "No remaining autocorrelation (Pass)", "Residual autocorrelation detected") else "Unavailable",
      if (!is.null(lb24)) ifelse(lb24$p.value >= 0.05, "No remaining autocorrelation (Pass)", "Residual autocorrelation detected") else "Unavailable",
      if (!is.null(arch12)) ifelse(arch12$p.value >= 0.05, "Homoskedastic residuals (Pass)", "ARCH / volatility clustering present") else "Unavailable",
      if (!is.null(sw)) ifelse(sw$p.value >= 0.05, "Consistent with normality", "Non-normal / heavy-tailed shocks") else "Unavailable",
      if (!is.null(jb)) ifelse(jb$p.value >= 0.05, "Consistent with normality", "Excess skewness/kurtosis detected") else "Unavailable"
    )
  )

  list(
    table = tbl,
    residuals = res,
    mean_resid = mean(res),
    sd_resid = stats::sd(res)
  )
}

#' Forecast from a Univariate ARIMA/SARIMA Model
#'
#' @param fit Fitted \code{Arima} object.
#' @param h Forecast horizon in months.
#' @param last_date Last observed \code{Date} (first of month).
#' @param levels Prediction interval confidence levels (default \code{c(80, 95)}).
#' @return Tibble with \code{Date}, \code{Horizon}, \code{Point_Forecast},
#'   \code{Lo_80}, \code{Hi_80}, \code{Lo_95}, \code{Hi_95}.
forecast_sarima_model <- function(fit, h = 12L, last_date = NULL, levels = c(80, 95)) {
  fc <- forecast::forecast(fit, h = as.integer(h), level = levels)

  fc_dates <- if (!is.null(last_date)) {
    seq(lubridate::floor_date(as.Date(last_date), "month") %m+% months(1), by = "month", length.out = h)
  } else {
    zoo::as.Date(zoo::as.yearmon(stats::time(fc$mean)))
  }

  tibble::tibble(
    Date = fc_dates,
    Horizon = seq_len(h),
    Point_Forecast = as.numeric(fc$mean),
    Lo_80 = as.numeric(fc$lower[, "80%"]),
    Hi_80 = as.numeric(fc$upper[, "80%"]),
    Lo_95 = as.numeric(fc$lower[, "95%"]),
    Hi_95 = as.numeric(fc$upper[, "95%"])
  )
}
