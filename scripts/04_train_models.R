# ==============================================================================
# scripts/04_train_models.R
# Trains, diagnoses, and saves all statistical, econometric, and R machine
# learning models to results/models/ and exports summary diagnostics to
# results/tables/.
#
# Also reproduces the exact original published undergraduate benchmark
# ARIMA(3,2,2)(0,0,2)[12] on Jan 2015 - May 2024 (N = 113, AIC = 85.14) to
# guarantee 100% continuity with Yakubu et al. (2025, IJDM).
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
            "random_forest.R", "xgboost_model.R", "svr_model.R", "elastic_net.R")) {
  source(file.path("R", f))
}

dir.create(file.path("results", "models"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path("results", "tables"), recursive = TRUE, showWarnings = FALSE)

panel_base <- readr::read_csv(file.path("data", "processed", "nigeria_macro_monthly_pre2025_base.csv"), show_col_types = FALSE) |>
  dplyr::arrange(Date)
panel_full <- readr::read_csv(file.path("data", "processed", "nigeria_macro_monthly.csv"), show_col_types = FALSE) |>
  dplyr::arrange(Date)
orig_ug <- readr::read_csv(file.path("data", "raw", "original_ug_inflation_2015_2024.csv"), show_col_types = FALSE)

cat("=== 1. Reproducing Original Published Undergraduate Benchmark (Jan 2015 - May 2024) ===\n")
orig_ts <- stats::ts(orig_ug$inflation, start = c(2015, 1), frequency = 12)
orig_bench <- fit_benchmark_sarima(orig_ts)
print(orig_bench$fit_stats)
saveRDS(orig_bench, file.path("results", "models", "original_ug_published_sarima.rds"))
readr::write_csv(extract_arima_coefs(orig_bench$model), file.path("results", "tables", "original_ug_sarima_coefs.csv"))
readr::write_csv(orig_bench$diagnostics$table, file.path("results", "tables", "original_ug_sarima_diagnostics.csv"))

cat("\n=== 2. Fitting Univariate & Multivariate Econometric Models (Consistent Pre-2025 Base: 2010-2024) ===\n")
y_base_ts <- stats::ts(panel_base$headline_inflation, start = c(2010, 1), frequency = 12)

mod_bench_base <- fit_benchmark_sarima(y_base_ts)
mod_arima_base <- fit_arima_model(y_base_ts, ic = "aicc")
mod_sarima_base <- fit_sarima_model(y_base_ts, ic = "aicc")

sarimax_xregs <- c("fx_ngn_usd_mom_pct", "m2_yoy_pct", "mpr_pct", "bonny_light_mom_pct", "reserves_usd_bn_mom_pct")
mod_sarimax_base <- fit_sarimax_model(panel_base, target_col = "headline_inflation", xreg_cols = sarimax_xregs, ic = "aicc")

var_vars <- c("headline_inflation", "log_fx_ngn_usd", "log_m2_ngn_bn", "mpr_pct", "log_bonny_light_usd")
mod_var_base <- fit_var_model(panel_base, vars_cols = var_vars, difference = TRUE, lag_max = 6L, ic = "SC(n)")
mod_vecm_base <- fit_vecm_model(panel_base, vars_cols = var_vars, lag_max = 6L, ecdet = "const")

# Also fit SARIMAX on complete full-series rows (through Oct 2026) for live Scenario Analysis
mv_live <- panel_full |>
  tidyr::drop_na(headline_inflation, fx_ngn_usd_mom_pct, m2_yoy_pct, mpr_pct, bonny_light_mom_pct, reserves_usd_bn_mom_pct)
mod_sarimax_live <- fit_sarimax_model(mv_live, target_col = "headline_inflation", xreg_cols = sarimax_xregs, ic = "aicc")

econ_fit_summary <- dplyr::bind_rows(
  mod_bench_base$fit_stats,
  mod_arima_base$fit_stats,
  mod_sarima_base$fit_stats,
  mod_sarimax_base$fit_stats
)
print(econ_fit_summary)
readr::write_csv(econ_fit_summary, file.path("results", "tables", "econometric_fit_summary.csv"))
readr::write_csv(mod_sarimax_base$coefs, file.path("results", "tables", "sarimax_coefficients.csv"))
readr::write_csv(mod_sarimax_base$diagnostics$table, file.path("results", "tables", "sarimax_diagnostics.csv"))
readr::write_csv(mod_var_base$diagnostics, file.path("results", "tables", "var_diagnostics.csv"))
readr::write_csv(mod_var_base$granger_causality, file.path("results", "tables", "var_granger_causality.csv"))
readr::write_csv(mod_var_base$lag_selection, file.path("results", "tables", "var_lag_selection.csv"))

# Compute VAR IRFs for all 4 macroeconomic shocks on Headline Inflation
irf_all <- dplyr::bind_rows(lapply(var_vars[-1], function(imp) {
  compute_var_irf(mod_var_base, impulse = imp, n_ahead = 12L, runs = 100L)
}))
readr::write_csv(irf_all, file.path("results", "tables", "var_irf_headline.csv"))

if (isTRUE(mod_vecm_base$eligible)) {
  cat(sprintf("VECM estimated successfully: %s\n", mod_vecm_base$model_name))
  readr::write_csv(mod_vecm_base$cointegrating_vector, file.path("results", "tables", "vecm_cointegrating_vectors.csv"))
} else {
  cat(sprintf("VECM not eligible: %s\n", mod_vecm_base$message))
}

saveRDS(
  list(
    benchmark_sarima = mod_bench_base,
    auto_arima = mod_arima_base,
    auto_sarima = mod_sarima_base,
    sarimax = mod_sarimax_base,
    sarimax_live = mod_sarimax_live,
    var = mod_var_base,
    vecm = mod_vecm_base
  ),
  file.path("results", "models", "fitted_econometric_models.rds")
)

cat("\n=== 3. Training & Saving R Machine Learning Models (Horizons h = 1, 3, 6, 12) ===\n")
ml_models <- list()
rf_imp_all <- list()
xgb_imp_all <- list()
en_coef_all <- list()

for (h in c(1L, 3L, 6L, 12L)) {
  sup_h <- readr::read_csv(
    file.path("data", "processed", "features", sprintf("supervised_headline_h%d.csv", h)),
    show_col_types = FALSE
  )
  meta_cols <- c("Origin_Date", "Target_Date", "Horizon", "Base_Level", "Target_Level", "Target_Delta", "Target_Rebased_2025")
  f_cols <- setdiff(names(sup_h), meta_cols)
  tr_h <- dplyr::filter(sup_h, !is.na(Target_Level))

  cat(sprintf("  Training R ML suite for h = %d (N = %d rows, p = %d features)...\n", h, nrow(tr_h), length(f_cols)))
  rf_m  <- fit_random_forest_model(tr_h, f_cols, seed = 42L)
  xgb_m <- fit_xgboost_model(tr_h, f_cols, seed = 42L)
  svr_m <- fit_svr_model(tr_h, f_cols, seed = 42L)
  en_m  <- fit_elastic_net_model(tr_h, f_cols, seed = 42L)

  ml_models[[paste0("h", h)]] <- list(rf = rf_m, xgb = xgb_m, svr = svr_m, en = en_m)
  rf_imp_all[[as.character(h)]]  <- dplyr::mutate(rf_m$importance, Horizon = h, Model = "Random Forest (R)")
  xgb_imp_all[[as.character(h)]] <- dplyr::mutate(xgb_m$importance, Horizon = h, Model = "XGBoost (R)")
  en_coef_all[[as.character(h)]] <- dplyr::mutate(en_m$coefficients, Horizon = h, Model = "Elastic Net (R)")
}

readr::write_csv(dplyr::bind_rows(rf_imp_all), file.path("results", "tables", "r_rf_importance.csv"))
readr::write_csv(dplyr::bind_rows(xgb_imp_all), file.path("results", "tables", "r_xgb_importance.csv"))
readr::write_csv(dplyr::bind_rows(en_coef_all), file.path("results", "tables", "r_elastic_net_coefs.csv"))
saveRDS(ml_models, file.path("results", "models", "fitted_r_ml_models.rds"))

cat("\nAll econometric and R ML models trained and saved successfully.\n")
