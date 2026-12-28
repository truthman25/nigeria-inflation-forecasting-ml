# ==============================================================================
# scripts/05_evaluate_models.R
# Phase 6: Strict chronological out-of-sample forecasting evaluation across
# horizons h = 1, 3, 6, 12 months:
#
#   1. Primary Headline Inflation Expanding-Window Time-Series CV
#      (20 quarterly/bi-monthly expanding origins from Jan 2020 to Nov 2024 on
#       the consistent pre-2025 CPI base, zero look-ahead bias).
#   2. Untouched Chronological Holdout Test Set (Jan 2024 - Dec 2024, 12 months)
#      where EVERY model is fitted strictly on data <= Dec 2023.
#   3. Core Inflation Experiment (All Items Less Farm Produce, testing macro
#      + lagged food inflation pass-through with zero identity leakage).
#   4. Food Inflation Leakage Sensitivity Audit (Headline with vs. without
#      lagged food inflation predictors).
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
  library(tibble)
  library(zoo)
  library(forecast)
  library(tseries)
  library(urca)
  library(vars)
  library(strucchange)
  library(ranger)
  library(xgboost)
  library(kernlab)
  library(glmnet)
})

for (f in c("stationarity_tests.R", "sarima_model.R", "sarimax_model.R",
            "var_model.R", "vecm_model.R", "feature_engineering.R",
            "random_forest.R", "xgboost_model.R", "svr_model.R",
            "elastic_net.R", "model_evaluation.R")) {
  source(file.path("R", f))
}

dir.create(file.path("results", "tables"), recursive = TRUE, showWarnings = FALSE)

panel_base <- readr::read_csv(
  file.path("data", "processed", "nigeria_macro_monthly_pre2025_base.csv"),
  show_col_types = FALSE
) |> dplyr::arrange(Date)

# ------------------------------------------------------------------------------
# EXPERIMENT 1: Primary Headline Inflation Expanding-Window Time-Series CV
# Monthly origins from Dec 2020 through Nov 2024 (step = 2 months -> 24 origins)
# covering 2021-2022 moderate acceleration, 2023 FX/subsidy shock, and 2024 surge.
# ------------------------------------------------------------------------------
cat("=== Experiment 1: Primary Headline Expanding-Window CV (2020-2024 Origins) ===\n")
cv_origins <- sort(unique(c(seq(as.Date("2020-06-01"), as.Date("2024-09-01"), by = "3 months"), as.Date("2024-11-01"))))
cat(sprintf("Evaluating %d chronological expanding origins across h = 1, 3, 6, 12...\n", length(cv_origins)))

cv_headline <- run_expanding_window_cv(
  panel_df = panel_base,
  target_col = "headline_inflation",
  origins = cv_origins,
  horizons = c(1L, 3L, 6L, 12L),
  include_food_lags = FALSE,
  seed = 42L
)

readr::write_csv(cv_headline$predictions_long, file.path("results", "tables", "cv_headline_predictions.csv"))
readr::write_csv(cv_headline$metrics_by_horizon, file.path("results", "tables", "cv_headline_metrics_by_horizon.csv"))
readr::write_csv(cv_headline$metrics_overall, file.path("results", "tables", "cv_headline_metrics_overall.csv"))
readr::write_csv(cv_headline$dm_tests, file.path("results", "tables", "cv_headline_dm_tests.csv"))

cat("\n--- Primary Expanding-Window CV: Overall Metrics (All Horizons Combined) ---\n")
print(cv_headline$metrics_overall, n = 15)
cat("\n--- Primary Expanding-Window CV: By Forecast Horizon (RMSE & MAE) ---\n")
print(cv_headline$metrics_by_horizon[, c("Horizon", "Model", "N_Eval", "MAE", "RMSE", "MASE", "sMAPE")], n = 50)

# ------------------------------------------------------------------------------
# EXPERIMENT 2: Untouched Chronological Holdout Test Set (Jan 2024 - Dec 2024)
# Every model fitted strictly on data with Target_Date <= 2023-12-01.
# Evaluates 1-to-12-month recursive path from Dec 2023 origin AND direct rolling
# 1-step-ahead forecasts through 2024.
# ------------------------------------------------------------------------------
cat("\n=== Experiment 2: Untouched Chronological Holdout Test Set (Jan 2024 - Dec 2024) ===\n")
cutoff_date <- as.Date("2023-12-01")
train_hold <- dplyr::filter(panel_base, Date <= cutoff_date)
test_hold  <- dplyr::filter(panel_base, Date > cutoff_date)
h_test <- nrow(test_hold)

y_tr_ts <- stats::ts(train_hold$headline_inflation, start = c(2010, 1), frequency = 12)
sarimax_xregs <- c("fx_ngn_usd_mom_pct", "m2_yoy_pct", "mpr_pct", "bonny_light_mom_pct", "reserves_usd_bn_mom_pct")
var_vars <- c("headline_inflation", "log_fx_ngn_usd", "log_m2_ngn_bn", "mpr_pct", "log_bonny_light_usd")

hold_preds <- list()

# Recursive 12-month path from Dec 2023 origin for econometric models
add_hold <- function(fc_tbl, m_name, fam) {
  fc_tbl |>
    dplyr::mutate(
      Model = m_name,
      Model_Family = fam,
      Actual = test_hold$headline_inflation[seq_len(nrow(fc_tbl))],
      Error = Actual - Point_Forecast
    )
}

hold_preds[["bench"]] <- add_hold(forecast_sarima_model(fit_benchmark_sarima(y_tr_ts)$model, h = h_test, last_date = cutoff_date), "Benchmark SARIMA(3,2,2)(0,0,2)[12]", "Univariate Time Series")
hold_preds[["arima"]] <- add_hold(forecast_sarima_model(fit_arima_model(y_tr_ts, ic = "aicc")$model, h = h_test, last_date = cutoff_date), "Auto-ARIMA", "Univariate Time Series")
hold_preds[["sarima"]] <- add_hold(forecast_sarima_model(fit_sarima_model(y_tr_ts, ic = "aicc")$model, h = h_test, last_date = cutoff_date), "Auto-SARIMA", "Univariate Time Series")
hold_preds[["sarimax"]] <- add_hold(forecast_sarimax_model(fit_sarimax_model(train_hold, "headline_inflation", sarimax_xregs, "aicc"), h = h_test), "SARIMAX", "Multivariate Econometric")
hold_preds[["var"]] <- add_hold(forecast_var_model(fit_var_model(train_hold, var_vars, difference = TRUE, lag_max = 6L, ic = "SC(n)"), h = h_test), "VAR (First Differences)", "Multivariate Econometric")

ve_hold <- fit_vecm_model(train_hold, var_vars, lag_max = 6L, ecdet = "const")
if (isTRUE(ve_hold$eligible)) {
  hold_preds[["vecm"]] <- add_hold(forecast_vecm_model(ve_hold, h = h_test), "VECM (Johansen)", "Multivariate Econometric")
}

# Direct ML multi-step horizon forecasts from Dec 2023 origin (h = 1..12)
feat_base <- engineer_macro_features(panel_base, "headline_inflation", include_food_lags = FALSE)
f_cols <- attr(feat_base, "feature_cols")
ml_hold_rows <- list()
for (hh in seq_len(h_test)) {
  sup_hh <- build_horizon_supervised_dataset(feat_base, h = hh, drop_na_features = TRUE)
  tr_hh <- dplyr::filter(sup_hh, !is.na(Target_Date), Target_Date <= cutoff_date)
  te_hh <- dplyr::filter(sup_hh, Origin_Date == cutoff_date)
  if (nrow(tr_hh) < 40 || nrow(te_hh) != 1) next

  t_date <- test_hold$Date[hh]
  act_v  <- test_hold$headline_inflation[hh]

  for (spec in list(
    list(name = "Elastic Net", fam = "Regularised Regression", fn = fit_elastic_net_model, pr = predict_elastic_net_model),
    list(name = "Random Forest", fam = "Machine Learning", fn = fit_random_forest_model, pr = predict_random_forest_model),
    list(name = "XGBoost", fam = "Machine Learning", fn = fit_xgboost_model, pr = predict_xgboost_model),
    list(name = "SVR (RBF)", fam = "Machine Learning", fn = fit_svr_model, pr = predict_svr_model)
  )) {
    p_tbl <- tryCatch({
      m_obj <- spec$fn(tr_hh, f_cols, seed = 42L)
      spec$pr(m_obj, te_hh)
    }, error = function(e) NULL)
    if (!is.null(p_tbl)) {
      ml_hold_rows[[length(ml_hold_rows) + 1L]] <- p_tbl |>
        dplyr::mutate(
          Date = t_date,
          Horizon = hh,
          Model = spec$name,
          Model_Family = spec$fam,
          Actual = act_v,
          Error = act_v - Point_Forecast
        )
    }
  }
}

holdout_df <- dplyr::bind_rows(c(hold_preds, ml_hold_rows)) |>
  dplyr::select(Model, Model_Family, Date, Horizon, Actual, Point_Forecast, Error, Lo_80, Hi_80, Lo_95, Hi_95)

holdout_metrics <- holdout_df |>
  dplyr::group_by(Model, Model_Family) |>
  dplyr::group_modify(~ compute_forecast_metrics(.x$Actual, .x$Point_Forecast, train_series = train_hold$headline_inflation)) |>
  dplyr::ungroup() |>
  dplyr::arrange(RMSE)

readr::write_csv(holdout_df, file.path("results", "tables", "holdout_2024_predictions.csv"))
readr::write_csv(holdout_metrics, file.path("results", "tables", "holdout_2024_metrics.csv"))
print(holdout_metrics, n = 15)

# ------------------------------------------------------------------------------
# EXPERIMENT 3: Core Inflation Forecasting Experiment (Zero Identity Leakage)
# ------------------------------------------------------------------------------
cat("\n=== Experiment 3: Core Inflation Expanding-Window CV (2021-2024 Origins) ===\n")
core_origins <- seq(as.Date("2021-01-01"), as.Date("2024-09-01"), by = "4 months")
cv_core <- run_expanding_window_cv(
  panel_df = panel_base,
  target_col = "core_inflation",
  origins = core_origins,
  horizons = c(1L, 3L, 6L, 12L),
  include_food_lags = TRUE,
  seed = 42L
)

readr::write_csv(cv_core$metrics_by_horizon, file.path("results", "tables", "cv_core_metrics_by_horizon.csv"))
readr::write_csv(cv_core$metrics_overall, file.path("results", "tables", "cv_core_metrics_overall.csv"))
print(cv_core$metrics_overall, n = 15)

# ------------------------------------------------------------------------------
# EXPERIMENT 4: Food Inflation Component Leakage Sensitivity Audit (h = 1, 3, 6)
# ------------------------------------------------------------------------------
cat("\n=== Experiment 4: Food Inflation Lag Sensitivity / Leakage Audit ===\n")
audit_origins <- seq(as.Date("2021-01-01"), as.Date("2024-09-01"), by = "4 months")
feat_no_food   <- engineer_macro_features(panel_base, "headline_inflation", include_food_lags = FALSE)
feat_with_food <- engineer_macro_features(panel_base, "headline_inflation", include_food_lags = TRUE)

audit_rows <- list()
for (h in c(1L, 3L, 6L)) {
  for (cfg in list(
    list(label = "Macro Only (Food Excluded)", fdf = feat_no_food),
    list(label = "Macro + Lagged Food Inflation", fdf = feat_with_food)
  )) {
    sup <- build_horizon_supervised_dataset(cfg$fdf, h = h, drop_na_features = TRUE)
    fc  <- attr(cfg$fdf, "feature_cols")
    preds <- c()
    acts  <- c()
    for (orig in audit_origins) {
      tr <- dplyr::filter(sup, !is.na(Target_Date), Target_Date <= as.Date(orig))
      te <- dplyr::filter(sup, Origin_Date == as.Date(orig), !is.na(Target_Level))
      if (nrow(tr) < 40 || nrow(te) != 1) next
      xg <- fit_xgboost_model(tr, fc, seed = 42L)
      pr <- predict_xgboost_model(xg, te)$Point_Forecast[1]
      preds <- c(preds, pr)
      acts  <- c(acts, te$Target_Level[1])
    }
    m <- compute_forecast_metrics(acts, preds, train_series = train_hold$headline_inflation)
    audit_rows[[length(audit_rows) + 1L]] <- tibble::tibble(
      Feature_Set = cfg$label,
      Model = "XGBoost",
      Horizon = h
    ) |> dplyr::bind_cols(m)
  }
}
food_audit <- dplyr::bind_rows(audit_rows)
readr::write_csv(food_audit, file.path("results", "tables", "food_leakage_sensitivity_audit.csv"))
print(food_audit)

cat("\nAll chronological evaluations completed and saved to results/tables/.\n")
