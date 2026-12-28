# ==============================================================================
# R/sarimax_model.R
# Dynamic Regression with SARIMA Errors (SARIMAX).
#
# Rigorously addresses future covariate availability:
#   1. Auxiliary-Forecasted Exogenous Path (Unconditional Forecasting):
#      Fits univariate ARIMA/ETS models to each exogenous predictor strictly on
#      the training window to project future X_{T+1:T+h}, avoiding look-ahead
#      bias during out-of-sample evaluation.
#   2. Scenario-Conditioned Path (Conditional Projections):
#      Accepts explicit future X_{T+1:T+h} paths for baseline, adverse, and
#      favourable macroeconomic stress tests.
#   3. Lagged-Covariate Direct Specification:
#      Uses lagged macroeconomic growth/changes (e.g., t-1, t-3) to reflect
#      realistic publication delays and monetary transmission lags.
# ==============================================================================

#' Build Standardized Exogenous Regressor Matrix for SARIMAX
#'
#' Ensures complete cases, removes near-zero-variance or collinear columns, and
#' stores centering/scaling parameters computed strictly on the training set.
#'
#' @param df Data frame ordered by \code{Date}.
#' @param xreg_cols Character vector of exogenous predictor column names.
#' @param scale_params Optional list with \code{center} and \code{scale} from training data.
#' @return List with scaled matrix \code{xreg}, \code{cols}, and \code{scale_params}.
prepare_sarimax_xreg <- function(df, xreg_cols, scale_params = NULL) {
  avail <- intersect(xreg_cols, names(df))
  if (length(avail) == 0) {
    stop("None of the specified SARIMAX exogenous columns exist in the dataset.")
  }

  X_raw <- as.matrix(df[, avail, drop = FALSE])
  storage.mode(X_raw) <- "double"

  if (is.null(scale_params)) {
    # Drop zero-variance columns
    sds <- apply(X_raw, 2, stats::sd, na.rm = TRUE)
    keep <- !is.na(sds) & sds > 1e-8
    X_raw <- X_raw[, keep, drop = FALSE]
    avail <- colnames(X_raw)

    # Drop exact/near collinear columns via QR rank check
    if (ncol(X_raw) > 1) {
      qr_x <- qr(scale(stats::na.omit(X_raw)))
      if (qr_x$rank < ncol(X_raw)) {
        keep_idx <- qr_x$pivot[seq_len(qr_x$rank)]
        X_raw <- X_raw[, sort(keep_idx), drop = FALSE]
        avail <- colnames(X_raw)
      }
    }

    center <- colMeans(X_raw, na.rm = TRUE)
    scale_v <- apply(X_raw, 2, stats::sd, na.rm = TRUE)
    scale_params <- list(center = center, scale = scale_v, cols = avail)
  } else {
    avail <- scale_params$cols
    X_raw <- as.matrix(df[, avail, drop = FALSE])
    storage.mode(X_raw) <- "double"
  }

  X_scaled <- scale(X_raw, center = scale_params$center, scale = scale_params$scale)
  colnames(X_scaled) <- avail

  list(
    xreg = X_scaled,
    cols = avail,
    scale_params = scale_params
  )
}

#' Fit SARIMAX Model with Automatic Order Selection
#'
#' @param df Training data frame ordered chronologically by \code{Date}.
#' @param target_col Dependent variable name (default \code{"headline_inflation"}).
#' @param xreg_cols Character vector of exogenous predictors.
#' @param ic Information criterion (\code{"aicc"}, \code{"aic"}, or \code{"bic"}).
#' @return List with fitted \code{Arima} model, scaling parameters, auxiliary
#'   exogenous forecasters, coefficients, and residual diagnostics.
fit_sarimax_model <- function(df,
                              target_col = "headline_inflation",
                              xreg_cols = c("fx_ngn_usd_mom_pct", "m2_yoy_pct", "mpr_pct", "brent_usd_mom_pct", "reserves_usd_bn_mom_pct"),
                              ic = c("aicc", "aic", "bic")) {
  ic <- match.arg(ic)
  req_cols <- unique(c("Date", target_col, intersect(xreg_cols, names(df))))
  sub <- df |>
    dplyr::select(dplyr::all_of(req_cols)) |>
    dplyr::arrange(Date) |>
    tidyr::drop_na()

  if (nrow(sub) < 36) {
    stop(sprintf("Insufficient complete rows (%d) for SARIMAX estimation (need >= 36).", nrow(sub)))
  }

  start_yr <- lubridate::year(min(sub$Date))
  start_mo <- lubridate::month(min(sub$Date))
  y_ts <- stats::ts(sub[[target_col]], start = c(start_yr, start_mo), frequency = 12)

  x_prep <- prepare_sarimax_xreg(sub, xreg_cols)

  fit <- tryCatch(
    forecast::auto.arima(
      y_ts,
      xreg = x_prep$xreg,
      seasonal = TRUE,
      ic = ic,
      stepwise = TRUE,
      approximation = TRUE
    ),
    error = function(e) {
      # Fallback: non-seasonal ARIMAX if seasonal SARIMAX hits boundary
      forecast::auto.arima(
        y_ts,
        xreg = x_prep$xreg,
        seasonal = FALSE,
        ic = ic,
        stepwise = TRUE
      )
    }
  )

  # Fit auxiliary univariate ARIMA models for each exogenous regressor on the
  # SAME training window so unconditional h-step forecasts never peek at future X
  aux_models <- lapply(x_prep$cols, function(col) {
    x_ts <- stats::ts(sub[[col]], start = c(start_yr, start_mo), frequency = 12)
    tryCatch(
      forecast::auto.arima(x_ts, seasonal = FALSE, stepwise = TRUE),
      error = function(e) forecast::Arima(x_ts, order = c(1, 0, 0))
    )
  })
  names(aux_models) <- x_prep$cols

  spec <- format_sarima_spec(fit)

  list(
    model_id = "sarimax",
    model_name = paste0("SARIMAX: ", spec),
    spec = spec,
    target_col = target_col,
    xreg_cols = x_prep$cols,
    scale_params = x_prep$scale_params,
    model = fit,
    aux_xreg_models = aux_models,
    train_dates = sub$Date,
    last_train_date = max(sub$Date),
    last_xreg_values = as.list(sub[nrow(sub), x_prep$cols, drop = FALSE]),
    coefs = extract_arima_coefs(fit),
    diagnostics = run_univariate_residual_diagnostics(fit),
    fit_stats = extract_arima_fit_stats(fit, paste0("SARIMAX (", spec, ")"))
  )
}

#' Forecast from a Fitted SARIMAX Model
#'
#' Supports both unconditional forecasting (via training-fitted auxiliary xreg
#' models, zero look-ahead bias) and conditional scenario forecasting (via
#' explicit \code{future_xreg_df}).
#'
#' @param sarimax_obj Object returned by \code{fit_sarimax_model()}.
#' @param h Forecast horizon in months.
#' @param future_xreg_df Optional data frame of future exogenous values (raw scale,
#'   \code{h} rows) for conditional scenario analysis. If NULL, auxiliary models
#'   forecast future exogenous paths automatically.
#' @param levels Confidence levels for prediction intervals.
#' @return Tibble with \code{Date}, \code{Horizon}, \code{Point_Forecast},
#'   \code{Lo_80}, \code{Hi_80}, \code{Lo_95}, \code{Hi_95}, and \code{Xreg_Mode}.
forecast_sarimax_model <- function(sarimax_obj, h = 12L, future_xreg_df = NULL, levels = c(80, 95)) {
  h <- as.integer(h)
  cols <- sarimax_obj$xreg_cols

  if (is.null(future_xreg_df)) {
    # Unconditional out-of-sample forecast using auxiliary training-only models
    x_fc_list <- lapply(cols, function(col) {
      as.numeric(forecast::forecast(sarimax_obj$aux_xreg_models[[col]], h = h)$mean)
    })
    names(x_fc_list) <- cols
    future_raw <- tibble::as_tibble(x_fc_list)
    xreg_mode <- "Auxiliary-Forecasted Exogenous (Unconditional)"
  } else {
    if (nrow(future_xreg_df) < h) {
      stop(sprintf("future_xreg_df has %d rows, fewer than horizon h = %d.", nrow(future_xreg_df), h))
    }
    future_raw <- future_xreg_df[seq_len(h), cols, drop = FALSE]
    xreg_mode <- "Conditional Scenario Exogenous"
  }

  new_xreg <- prepare_sarimax_xreg(future_raw, cols, scale_params = sarimax_obj$scale_params)$xreg
  fc <- forecast::forecast(sarimax_obj$model, xreg = new_xreg, h = h, level = levels)

  fc_dates <- seq(
    lubridate::floor_date(as.Date(sarimax_obj$last_train_date), "month") %m+% months(1),
    by = "month",
    length.out = h
  )

  tibble::tibble(
    Date = fc_dates,
    Horizon = seq_len(h),
    Point_Forecast = as.numeric(fc$mean),
    Lo_80 = as.numeric(fc$lower[, "80%"]),
    Hi_80 = as.numeric(fc$upper[, "80%"]),
    Lo_95 = as.numeric(fc$lower[, "95%"]),
    Hi_95 = as.numeric(fc$upper[, "95%"]),
    Xreg_Mode = xreg_mode
  )
}
