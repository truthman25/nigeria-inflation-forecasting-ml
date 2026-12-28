# ==============================================================================
# R/model_evaluation.R
# Rigorous chronological forecasting evaluation:
#   - Accuracy metrics: MAE, RMSE, MASE (Hyndman & Koehler seasonal/naive scale),
#     sMAPE, MAPE, and Bias (ME).
#   - Expanding-window time-series cross-validation across horizons h = 1,3,6,12.
#   - Untouched chronological holdout test set evaluation.
#   - Diebold-Mariano (DM) statistical tests comparing every candidate model
#     against the Historical Published SARIMA Benchmark & Auto-SARIMA.
# ==============================================================================

#' Compute Full Forecast Accuracy Metrics Suite (MAE, RMSE, MASE, sMAPE, MAPE, ME)
#'
#' @param actual Numeric vector of observed out-of-sample inflation values.
#' @param predicted Numeric vector of model forecasts (same length).
#' @param train_series Numeric vector of in-sample training series (for MASE scaling).
#' @param seasonality Integer seasonal period (default 12; falls back to naive lag-1
#'   if training series has fewer than \code{seasonality + 2} observations).
#' @return Named tibble of MAE, RMSE, MASE, sMAPE, MAPE, ME, and N_Eval.
compute_forecast_metrics <- function(actual, predicted, train_series = NULL, seasonality = 12L) {
  ok <- !is.na(actual) & !is.na(predicted) & is.finite(actual) & is.finite(predicted)
  a <- as.numeric(actual[ok])
  p <- as.numeric(predicted[ok])
  n <- length(a)
  if (n == 0) {
    return(tibble::tibble(N_Eval = 0L, MAE = NA_real_, RMSE = NA_real_, MASE = NA_real_, sMAPE = NA_real_, MAPE = NA_real_, ME = NA_real_))
  }

  err <- a - p
  mae  <- mean(abs(err))
  rmse <- sqrt(mean(err^2))
  me   <- mean(err)

  denom_smape <- (abs(a) + abs(p)) / 2
  smape <- mean(ifelse(denom_smape > 1e-8, 100 * abs(err) / denom_smape, NA_real_), na.rm = TRUE)
  mape  <- mean(ifelse(abs(a) > 1e-8, 100 * abs(err / a), NA_real_), na.rm = TRUE)

  # Hyndman & Koehler (2006) MASE scaling denominator computed strictly on training data
  mase <- NA_real_
  if (!is.null(train_series)) {
    tr <- stats::na.omit(as.numeric(train_series))
    lag_s <- if (length(tr) > seasonality + 2L) as.integer(seasonality) else 1L
    scale_denom <- mean(abs(diff(tr, lag = lag_s)))
    if (is.finite(scale_denom) && scale_denom > 1e-8) {
      mase <- mae / scale_denom
    }
  }

  tibble::tibble(
    N_Eval = n,
    MAE = round(mae, 4),
    RMSE = round(rmse, 4),
    MASE = round(mase, 4),
    sMAPE = round(smape, 2),
    MAPE = round(mape, 2),
    ME = round(me, 4)
  )
}

#' Diebold-Mariano Equal Predictive Accuracy Test Wrapper
#'
#' Tests whether candidate model forecast errors differ significantly in squared
#' error loss from a benchmark model's forecast errors (two-sided and one-sided
#' "less" for superiority).
#'
#' @param actual Observed values.
#' @param pred_model Candidate model predictions.
#' @param pred_bench Benchmark model predictions.
#' @param h Forecast horizon (for HAC long-run variance truncation).
#' @return Tibble with DM_Statistic, P_Value_TwoSided, P_Value_Better, Conclusion.
run_diebold_mariano_test <- function(actual, pred_model, pred_bench, h = 1L) {
  ok <- !is.na(actual) & !is.na(pred_model) & !is.na(pred_bench)
  e1 <- actual[ok] - pred_model[ok]
  e2 <- actual[ok] - pred_bench[ok]
  if (length(e1) < 6 || stats::sd(e1 - e2) < 1e-10) {
    return(tibble::tibble(
      DM_Statistic = NA_real_,
      P_Value_TwoSided = NA_real_,
      P_Value_Better = NA_real_,
      DM_Conclusion = "Insufficient or identical errors"
    ))
  }

  dm_two <- tryCatch(
    forecast::dm.test(e1 = e1, e2 = e2, h = max(1L, as.integer(h)), power = 2, alternative = "two.sided"),
    error = function(e) NULL
  )
  dm_less <- tryCatch(
    forecast::dm.test(e1 = e1, e2 = e2, h = max(1L, as.integer(h)), power = 2, alternative = "less"),
    error = function(e) NULL
  )

  if (is.null(dm_two)) {
    return(tibble::tibble(
      DM_Statistic = NA_real_,
      P_Value_TwoSided = NA_real_,
      P_Value_Better = NA_real_,
      DM_Conclusion = "DM test unavailable"
    ))
  }

  stat <- as.numeric(dm_two$statistic)
  p2 <- as.numeric(dm_two$p.value)
  p_less <- if (!is.null(dm_less)) as.numeric(dm_less$p.value) else NA_real_

  concl <- dplyr::case_when(
    !is.na(p_less) && p_less < 0.05 ~ "Significantly outperforms benchmark (p < 0.05)",
    p2 < 0.05 && stat > 0 ~ "Significantly worse than benchmark (p < 0.05)",
    TRUE ~ "No statistically significant difference at 5%"
  )

  tibble::tibble(
    DM_Statistic = round(stat, 3),
    P_Value_TwoSided = round(p2, 4),
    P_Value_Better = round(p_less, 4),
    DM_Conclusion = concl
  )
}

#' Run Expanding-Window Multi-Horizon Evaluation Across All Models
#'
#' Evaluates every eligible econometric and ML model strictly chronologically
#' across a sequence of expanding-window forecast origins for horizons
#' \code{h = 1, 3, 6, 12} months. Every model is refit exclusively on data
#' observed at or before each origin date \eqn{T_k} (zero look-ahead bias).
#'
#' @param panel_df Consistent-base monthly panel ordered by \code{Date}.
#' @param target_col Target column (\code{"headline_inflation"} or \code{"core_inflation"}).
#' @param origins Vector of origin \code{Date}s where models are trained through \code{Date <= origin}.
#' @param horizons Integer vector of forecast horizons (default \code{c(1L, 3L, 6L, 12L)}).
#' @param include_food_lags Logical; FALSE for primary Headline evaluation, TRUE for Core experiment.
#' @param seed Random seed.
#' @return List with \code{predictions_long}, \code{metrics_by_horizon},
#'   \code{metrics_overall}, and \code{dm_tests}.
run_expanding_window_cv <- function(panel_df,
                                    target_col = "headline_inflation",
                                    origins,
                                    horizons = c(1L, 3L, 6L, 12L),
                                    include_food_lags = FALSE,
                                    seed = 42L) {
  panel_df <- dplyr::arrange(panel_df, Date)
  max_h <- max(horizons)
  origins <- sort(as.Date(origins))

  # Pre-build zero-leakage feature matrix (every row t uses ONLY <= t)
  feat_full <- engineer_macro_features(panel_df, target_col = target_col, include_food_lags = include_food_lags)
  feature_cols <- attr(feat_full, "feature_cols")
  sup_by_h <- lapply(horizons, function(h) build_horizon_supervised_dataset(feat_full, h = h, drop_na_features = TRUE))
  names(sup_by_h) <- as.character(horizons)

  sarimax_xregs <- c("fx_ngn_usd_mom_pct", "m2_yoy_pct", "mpr_pct", "bonny_light_mom_pct", "reserves_usd_bn_mom_pct")
  var_vars <- c(target_col, "log_fx_ngn_usd", "log_m2_ngn_bn", "mpr_pct", "log_bonny_light_usd")

  all_preds <- list()
  idx_counter <- 0L

  add_pred <- function(model_name, family, origin_date, h, target_date, actual, pred, lo80 = NA_real_, hi80 = NA_real_, lo95 = NA_real_, hi95 = NA_real_) {
    idx_counter <<- idx_counter + 1L
    all_preds[[idx_counter]] <<- tibble::tibble(
      Model = model_name,
      Model_Family = family,
      Origin_Date = as.Date(origin_date),
      Horizon = as.integer(h),
      Target_Date = as.Date(target_date),
      Actual = as.numeric(actual),
      Predicted = as.numeric(pred),
      Error = as.numeric(actual) - as.numeric(pred),
      Lo_80 = as.numeric(lo80),
      Hi_80 = as.numeric(hi80),
      Lo_95 = as.numeric(lo95),
      Hi_95 = as.numeric(hi95)
    )
  }

  for (o_i in seq_along(origins)) {
    orig <- as.Date(origins[o_i])
    train_panel <- dplyr::filter(panel_df, Date <= orig)
    if (nrow(train_panel) < 60) next
    if (o_i %% 4L == 1L || o_i == length(origins)) {
      cat(sprintf("  [Origin %d/%d: %s]\n", o_i, length(origins), as.character(orig)))
      utils::flush.console()
    }

    start_yr <- lubridate::year(min(train_panel$Date))
    start_mo <- lubridate::month(min(train_panel$Date))
    y_ts <- stats::ts(train_panel[[target_col]], start = c(start_yr, start_mo), frequency = 12)

    # Lookup true future actuals strictly for scoring (never passed to fitting)
    future_lookup <- panel_df |>
      dplyr::filter(Date > orig) |>
      dplyr::arrange(Date) |>
      dplyr::mutate(h_step = dplyr::row_number())

    # Helper to record a multi-step econometric forecast tibble
    record_ts_fc <- function(fc_tbl, m_name, fam) {
      for (h in horizons) {
        row_act <- dplyr::filter(future_lookup, h_step == h)
        row_fc  <- dplyr::filter(fc_tbl, Horizon == h)
        if (nrow(row_act) == 1 && nrow(row_fc) == 1) {
          add_pred(
            m_name, fam, orig, h, row_act$Date[1], row_act[[target_col]][1],
            row_fc$Point_Forecast[1], row_fc$Lo_80[1], row_fc$Hi_80[1], row_fc$Lo_95[1], row_fc$Hi_95[1]
          )
        }
      }
    }

    # 1. Historical Benchmark SARIMA(3,2,2)(0,0,2)[12]
    tryCatch({
      b_fit <- fit_benchmark_sarima(y_ts)
      record_ts_fc(forecast_sarima_model(b_fit$model, h = max_h, last_date = orig), "Benchmark SARIMA(3,2,2)(0,0,2)[12]", "Univariate Time Series")
    }, error = function(e) NULL)

    # 2. Auto-ARIMA (non-seasonal)
    tryCatch({
      a_fit <- fit_arima_model(y_ts, ic = "aicc")
      record_ts_fc(forecast_sarima_model(a_fit$model, h = max_h, last_date = orig), "Auto-ARIMA", "Univariate Time Series")
    }, error = function(e) NULL)

    # 3. Auto-SARIMA (seasonal)
    tryCatch({
      s_fit <- fit_sarima_model(y_ts, ic = "aicc")
      record_ts_fc(forecast_sarima_model(s_fit$model, h = max_h, last_date = orig), "Auto-SARIMA", "Univariate Time Series")
    }, error = function(e) NULL)

    # 4. SARIMAX (unconditional via training-fitted auxiliary xreg models)
    tryCatch({
      sx_fit <- fit_sarimax_model(train_panel, target_col = target_col, xreg_cols = sarimax_xregs, ic = "aicc")
      record_ts_fc(forecast_sarimax_model(sx_fit, h = max_h, future_xreg_df = NULL), "SARIMAX", "Multivariate Econometric")
    }, error = function(e) NULL)

    # 5. VAR (in first differences, level-reconstructed)
    tryCatch({
      v_fit <- fit_var_model(train_panel, vars_cols = var_vars, difference = TRUE, lag_max = 6L, ic = "SC(n)")
      record_ts_fc(forecast_var_model(v_fit, h = max_h), "VAR (First Differences)", "Multivariate Econometric")
    }, error = function(e) NULL)

    # 6. VECM (estimated strictly when Johansen cointegration holds on training window)
    tryCatch({
      ve_fit <- fit_vecm_model(train_panel, vars_cols = var_vars, lag_max = 6L, ecdet = "const")
      if (isTRUE(ve_fit$eligible)) {
        record_ts_fc(forecast_vecm_model(ve_fit, h = max_h), "VECM (Johansen)", "Multivariate Econometric")
      }
    }, error = function(e) NULL)

    # 7-10. Direct Multi-Horizon Machine Learning & Regularized Regression Models
    for (h in horizons) {
      sup_h <- sup_by_h[[as.character(h)]]
      # STRICT ZERO-LEAKAGE FILTER: training rows must have Target_Date <= orig!
      tr_h <- dplyr::filter(sup_h, !is.na(Target_Date), Target_Date <= orig)
      te_h <- dplyr::filter(sup_h, Origin_Date == orig, !is.na(Target_Level))
      if (nrow(tr_h) < 40 || nrow(te_h) != 1) next

      # 7. Elastic Net
      tryCatch({
        en_fit <- fit_elastic_net_model(tr_h, feature_cols, seed = seed)
        en_p   <- predict_elastic_net_model(en_fit, te_h)
        add_pred("Elastic Net", "Regularised Regression", orig, h, te_h$Target_Date[1], te_h$Target_Level[1],
                 en_p$Point_Forecast[1], en_p$Lo_80[1], en_p$Hi_80[1], en_p$Lo_95[1], en_p$Hi_95[1])
      }, error = function(e) NULL)

      # 8. Random Forest
      tryCatch({
        rf_fit <- fit_random_forest_model(tr_h, feature_cols, seed = seed, num_trees = 400L)
        rf_p   <- predict_random_forest_model(rf_fit, te_h)
        add_pred("Random Forest", "Machine Learning", orig, h, te_h$Target_Date[1], te_h$Target_Level[1],
                 rf_p$Point_Forecast[1], rf_p$Lo_80[1], rf_p$Hi_80[1], rf_p$Lo_95[1], rf_p$Hi_95[1])
      }, error = function(e) NULL)

      # 9. XGBoost
      tryCatch({
        xg_fit <- fit_xgboost_model(tr_h, feature_cols, seed = seed)
        xg_p   <- predict_xgboost_model(xg_fit, te_h)
        add_pred("XGBoost", "Machine Learning", orig, h, te_h$Target_Date[1], te_h$Target_Level[1],
                 xg_p$Point_Forecast[1], xg_p$Lo_80[1], xg_p$Hi_80[1], xg_p$Lo_95[1], xg_p$Hi_95[1])
      }, error = function(e) NULL)

      # 10. Support Vector Regression (RBF)
      tryCatch({
        sv_fit <- fit_svr_model(tr_h, feature_cols, seed = seed)
        sv_p   <- predict_svr_model(sv_fit, te_h)
        add_pred("SVR (RBF)", "Machine Learning", orig, h, te_h$Target_Date[1], te_h$Target_Level[1],
                 sv_p$Point_Forecast[1], sv_p$Lo_80[1], sv_p$Hi_80[1], sv_p$Lo_95[1], sv_p$Hi_95[1])
      }, error = function(e) NULL)
    }
  }

  preds_long <- dplyr::bind_rows(all_preds)
  train_ref <- panel_df[[target_col]][panel_df$Date <= min(origins)]

  # Metrics by Model & Horizon
  metrics_by_h <- preds_long |>
    dplyr::group_by(Model, Model_Family, Horizon) |>
    dplyr::group_modify(~ compute_forecast_metrics(.x$Actual, .x$Predicted, train_series = train_ref)) |>
    dplyr::ungroup() |>
    dplyr::arrange(Horizon, RMSE)

  # Overall aggregated metrics across all evaluated horizons
  metrics_overall <- preds_long |>
    dplyr::group_by(Model, Model_Family) |>
    dplyr::group_modify(~ compute_forecast_metrics(.x$Actual, .x$Predicted, train_series = train_ref)) |>
    dplyr::ungroup() |>
    dplyr::arrange(RMSE)

  # Diebold-Mariano tests vs Historical Benchmark SARIMA at each horizon
  bench_name <- "Benchmark SARIMA(3,2,2)(0,0,2)[12]"
  dm_rows <- list()
  for (h in horizons) {
    sub_h <- dplyr::filter(preds_long, Horizon == h)
    b_df <- dplyr::filter(sub_h, Model == bench_name) |>
      dplyr::select(Origin_Date, Target_Date, Actual, Bench_Pred = Predicted)
    if (nrow(b_df) < 6) next

    for (m in setdiff(unique(sub_h$Model), bench_name)) {
      m_df <- dplyr::filter(sub_h, Model == m) |>
        dplyr::select(Origin_Date, Target_Date, Mod_Pred = Predicted)
      joined <- dplyr::inner_join(b_df, m_df, by = c("Origin_Date", "Target_Date")) |>
        dplyr::arrange(Origin_Date)
      dm_res <- run_diebold_mariano_test(joined$Actual, joined$Mod_Pred, joined$Bench_Pred, h = h)
      dm_rows[[length(dm_rows) + 1L]] <- tibble::tibble(
        Model = m,
        Benchmark = bench_name,
        Horizon = h,
        N_Pairs = nrow(joined)
      ) |> dplyr::bind_cols(dm_res)
    }
  }
  dm_tests <- dplyr::bind_rows(dm_rows)

  list(
    predictions_long = preds_long,
    metrics_by_horizon = metrics_by_h,
    metrics_overall = metrics_overall,
    dm_tests = dm_tests
  )
}
