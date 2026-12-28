# ==============================================================================
# R/exploratory_analysis.R
# Exploratory macroeconomic data analysis: descriptive statistics, correlation
# matrices, classical & STL inflation decomposition, lag cross-correlations,
# and regime summaries.
# ==============================================================================

#' Compute Comprehensive Descriptive Statistics Table
#'
#' @param df Processed monthly panel.
#' @param cols Numeric columns to summarize.
#' @return Tibble of N, Missing, Mean, SD, Min, Q1, Median, Q3, Max, Skewness.
compute_macro_descriptives <- function(df, cols) {
  avail <- intersect(cols, names(df))
  rows <- lapply(avail, function(col) {
    v <- df[[col]]
    v_ok <- stats::na.omit(v)
    n_ok <- length(v_ok)
    if (n_ok == 0) return(NULL)
    q <- stats::quantile(v_ok, probs = c(0.25, 0.50, 0.75), names = FALSE)
    m <- mean(v_ok)
    s <- stats::sd(v_ok)
    skew <- if (n_ok > 2 && s > 0) mean(((v_ok - m) / s)^3) else NA_real_

    tibble::tibble(
      Variable = col,
      N_Obs = n_ok,
      Missing = sum(is.na(v)),
      Mean = round(m, 2),
      SD = round(s, 2),
      Min = round(min(v_ok), 2),
      Q1 = round(q[1], 2),
      Median = round(q[2], 2),
      Q3 = round(q[3], 2),
      Max = round(max(v_ok), 2),
      Skewness = round(skew, 3)
    )
  })
  dplyr::bind_rows(rows)
}

#' Compute Pairwise Pearson & Spearman Correlation Matrix
#'
#' @param df Processed monthly panel.
#' @param cols Numeric columns to include.
#' @param method Correlation method (\code{"pearson"} or \code{"spearman"}).
#' @return Numeric correlation matrix rounded to 4 decimals.
compute_correlation_matrix <- function(df, cols, method = c("pearson", "spearman")) {
  method <- match.arg(method)
  avail <- intersect(cols, names(df))
  sub <- df[, avail, drop = FALSE]
  mat <- stats::cor(sub, use = "pairwise.complete.obs", method = method)
  round(mat, 4)
}

#' Compute Lagged Cross-Correlations Between Headline Inflation and Macro Drivers
#'
#' Evaluates correlation of \code{target_col} at time \eqn{t} with each macro
#' driver at lags \eqn{k = 0, 1, \dots, max\_lag} (strictly backward lags so
#' positive lag \eqn{k} means macro variable leads inflation by \eqn{k} months).
#'
#' @param df Processed monthly panel ordered by \code{Date}.
#' @param target_col Target column (default \code{"headline_inflation"}).
#' @param driver_cols Character vector of macro predictors.
#' @param max_lag Maximum lead lag in months (default 12).
#' @return Long tibble with \code{Variable}, \code{Lag_Months}, \code{Correlation}, \code{N_Pairs}.
compute_lead_lag_correlations <- function(df, target_col = "headline_inflation", driver_cols, max_lag = 12L) {
  df <- dplyr::arrange(df, Date)
  y <- df[[target_col]]
  avail <- intersect(driver_cols, names(df))

  rows <- lapply(avail, function(col) {
    x <- df[[col]]
    dplyr::bind_rows(lapply(0:as.integer(max_lag), function(k) {
      x_lag <- if (k == 0L) x else dplyr::lag(x, k)
      ok <- !is.na(y) & !is.na(x_lag)
      n_p <- sum(ok)
      r <- if (n_p >= 12) stats::cor(y[ok], x_lag[ok]) else NA_real_
      tibble::tibble(
        Variable = col,
        Lag_Months = k,
        Correlation = round(r, 4),
        N_Pairs = n_p
      )
    }))
  })
  dplyr::bind_rows(rows)
}

#' Decompose Monthly Inflation Series (STL, Classical Additive, or Multiplicative)
#'
#' @param df Processed monthly panel ordered by \code{Date}.
#' @param target_col Inflation series to decompose.
#' @param method One of \code{"stl"}, \code{"multiplicative"}, \code{"additive"}.
#' @return Tibble with \code{Date}, \code{Observed}, \code{Trend}, \code{Seasonal}, \code{Remainder}.
decompose_inflation_series <- function(df, target_col = "headline_inflation",
                                       method = c("stl", "multiplicative", "additive")) {
  method <- match.arg(method)
  sub <- df |>
    dplyr::select(Date, value = dplyr::all_of(target_col)) |>
    dplyr::filter(!is.na(value)) |>
    dplyr::arrange(Date)

  if (nrow(sub) < 25) {
    stop("At least 25 monthly observations are required for seasonal decomposition.")
  }

  ts_x <- stats::ts(
    sub$value,
    start = c(lubridate::year(min(sub$Date)), lubridate::month(min(sub$Date))),
    frequency = 12
  )

  if (method == "stl") {
    fit <- stats::stl(ts_x, s.window = "periodic", robust = TRUE)
    comps <- fit$time.series
    tibble::tibble(
      Date = sub$Date,
      Observed = sub$value,
      Trend = as.numeric(comps[, "trend"]),
      Seasonal = as.numeric(comps[, "seasonal"]),
      Remainder = as.numeric(comps[, "remainder"]),
      Method = "STL (Robust)"
    )
  } else {
    fit <- stats::decompose(ts_x, type = method)
    tibble::tibble(
      Date = sub$Date,
      Observed = as.numeric(fit$x),
      Trend = as.numeric(fit$trend),
      Seasonal = as.numeric(fit$seasonal),
      Remainder = as.numeric(fit$random),
      Method = paste("Classical", tools::toTitleCase(method))
    )
  }
}

#' Summarize Annual Inflation and Macroeconomic Trajectory
#'
#' @param df Processed monthly panel.
#' @return Annual summary tibble.
compute_annual_macro_summary <- function(df) {
  df |>
    dplyr::group_by(Year) |>
    dplyr::summarise(
      Months = dplyr::n(),
      Headline_Mean = round(mean(headline_inflation, na.rm = TRUE), 2),
      Headline_Min = round(min(headline_inflation, na.rm = TRUE), 2),
      Headline_Max = round(max(headline_inflation, na.rm = TRUE), 2),
      Food_Mean = round(mean(food_inflation, na.rm = TRUE), 2),
      Core_Mean = round(mean(core_inflation, na.rm = TRUE), 2),
      FX_Mean_NGN = round(mean(fx_ngn_usd, na.rm = TRUE), 1),
      M2_YoY_Mean = round(mean(m2_yoy_pct, na.rm = TRUE), 1),
      MPR_Mean = round(mean(mpr_pct, na.rm = TRUE), 2),
      BonnyLight_Mean = round(mean(bonny_light_usd, na.rm = TRUE), 2),
      Reserves_Mean_Bn = round(mean(reserves_usd_bn, na.rm = TRUE), 2),
      .groups = "drop"
    )
}
