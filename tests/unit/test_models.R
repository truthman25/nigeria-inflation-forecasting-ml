# ==============================================================================
# tests/unit/test_models.R
# Unit tests for econometric models, ML models, accuracy metrics, prediction
# interval ordering, and scenario analysis.
# ==============================================================================

if (!exists("p_root")) p_root <- function(...) file.path("..", "..", ...)

testthat::test_that("Published benchmark SARIMA(3,2,2)(0,0,2)[12] reproduces IJDM AIC = 85.14", {
  orig_ug <- readr::read_csv(p_root("data", "raw", "original_ug_inflation_2015_2024.csv"), show_col_types = FALSE)
  orig_ts <- stats::ts(orig_ug$inflation, start = c(2015, 1), frequency = 12)
  b <- fit_benchmark_sarima(orig_ts)

  testthat::expect_equal(b$spec, "ARIMA(3,2,2)(0,0,2)[12]")
  testthat::expect_equal(round(stats::AIC(b$model), 2), 85.14, tolerance = 0.05)

  fc <- forecast_sarima_model(b$model, h = 6L, last_date = as.Date("2024-05-01"))
  testthat::expect_equal(nrow(fc), 6)
  testthat::expect_true(all(fc$Lo_95 <= fc$Lo_80 & fc$Lo_80 <= fc$Point_Forecast & fc$Point_Forecast <= fc$Hi_80 & fc$Hi_80 <= fc$Hi_95))
})

testthat::test_that("SARIMAX, VAR, and conditional VECM fit and forecast cleanly with valid intervals", {
  panel_base <- readr::read_csv(p_root("data", "processed", "nigeria_macro_monthly_pre2025_base.csv"), show_col_types = FALSE)
  xregs <- c("fx_ngn_usd_mom_pct", "m2_yoy_pct", "mpr_pct", "bonny_light_mom_pct", "reserves_usd_bn_mom_pct")
  sx <- fit_sarimax_model(panel_base, "headline_inflation", xregs, ic = "aicc")
  fc_sx <- forecast_sarimax_model(sx, h = 6L)
  testthat::expect_equal(nrow(fc_sx), 6)
  testthat::expect_true(all(is.finite(fc_sx$Point_Forecast)))
  testthat::expect_true(all(fc_sx$Lo_95 <= fc_sx$Point_Forecast & fc_sx$Point_Forecast <= fc_sx$Hi_95))

  v_cols <- c("headline_inflation", "log_fx_ngn_usd", "log_m2_ngn_bn", "mpr_pct", "log_bonny_light_usd")
  v <- fit_var_model(panel_base, v_cols, difference = TRUE, lag_max = 4L)
  testthat::expect_true(v$is_stable)
  fc_v <- forecast_var_model(v, h = 6L)
  testthat::expect_equal(nrow(fc_v), 6)
  testthat::expect_true(all(is.finite(fc_v$Point_Forecast)))

  ve <- fit_vecm_model(panel_base, v_cols, lag_max = 4L)
  testthat::expect_true(is.logical(ve$eligible))
  if (isTRUE(ve$eligible)) {
    fc_ve <- forecast_vecm_model(ve, h = 6L)
    testthat::expect_equal(nrow(fc_ve), 6)
    testthat::expect_true(all(is.finite(fc_ve$Point_Forecast)))
  }
})

testthat::test_that("All four ML models fit chronologically and return valid forecasts and intervals", {
  sup1 <- readr::read_csv(p_root("data", "processed", "features", "supervised_headline_h1.csv"), show_col_types = FALSE)
  meta <- c("Origin_Date", "Target_Date", "Horizon", "Base_Level", "Target_Level", "Target_Delta", "Target_Rebased_2025")
  f_cols <- setdiff(names(sup1), meta)

  tr <- dplyr::filter(sup1, !is.na(Target_Date), Target_Date < as.Date("2024-01-01"))
  te <- dplyr::filter(sup1, !is.na(Target_Date), Target_Date >= as.Date("2024-01-01"))

  for (pair in list(
    list(f = fit_elastic_net_model, p = predict_elastic_net_model),
    list(f = fit_random_forest_model, p = predict_random_forest_model),
    list(f = fit_xgboost_model, p = predict_xgboost_model),
    list(f = fit_svr_model, p = predict_svr_model)
  )) {
    m <- pair$f(tr, f_cols, seed = 42L)
    pr <- pair$p(m, te)
    testthat::expect_equal(nrow(pr), nrow(te))
    testthat::expect_true(all(is.finite(pr$Point_Forecast)))
    testthat::expect_true(all(pr$Lo_95 <= pr$Lo_80 & pr$Lo_80 <= pr$Point_Forecast & pr$Point_Forecast <= pr$Hi_80 & pr$Hi_80 <= pr$Hi_95))
  }
})

testthat::test_that("Forecast evaluation metrics and Scenario Analysis compute accurately", {
  m <- compute_forecast_metrics(c(10, 12, 14), c(11, 12, 13), train_series = seq(8, 15, length.out = 30))
  testthat::expect_equal(round(m$MAE, 4), round(2 / 3, 4), tolerance = 1e-4)
  testthat::expect_gt(m$MASE, 0)
  testthat::expect_gt(m$sMAPE, 0)

  econ <- readRDS(p_root("results", "models", "fitted_econometric_models.rds"))
  scen <- run_macro_scenario_analysis(econ$sarimax_live, h = 6L, custom_fx_pct = 15, custom_pms_pct = 20)
  testthat::expect_equal(nrow(scen$assumptions_table), 4)
  testthat::expect_true(all(is.finite(scen$projections_df$Point_Forecast)))
})
