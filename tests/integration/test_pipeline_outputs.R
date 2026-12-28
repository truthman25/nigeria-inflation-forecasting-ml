# ==============================================================================
# tests/integration/test_pipeline_outputs.R
# End-to-end integration tests validating all generated results tables, SHAP
# outputs, forecast CSVs, saved models, and Shiny app syntax integrity.
# ==============================================================================

if (!exists("p_root")) p_root <- function(...) file.path("..", "..", ...)

testthat::test_that("All required pipeline outputs exist and are non-empty", {
  required_files <- c(
    p_root("data", "processed", "nigeria_macro_monthly.csv"),
    p_root("data", "processed", "nigeria_macro_monthly_pre2025_base.csv"),
    p_root("data", "processed", "unemployment_annual.csv"),
    p_root("data", "processed", "cpi_rebasing_2025_audit.csv"),
    p_root("results", "models", "original_ug_published_sarima.rds"),
    p_root("results", "models", "fitted_econometric_models.rds"),
    p_root("results", "models", "fitted_r_ml_models.rds"),
    p_root("results", "tables", "stationarity_tests_pre2025.csv"),
    p_root("results", "tables", "johansen_cointegration_test.csv"),
    p_root("results", "tables", "cv_headline_metrics_by_horizon.csv"),
    p_root("results", "tables", "cv_headline_metrics_overall.csv"),
    p_root("results", "tables", "cv_headline_dm_tests.csv"),
    p_root("results", "tables", "holdout_2024_metrics.csv"),
    p_root("results", "tables", "cv_core_metrics_overall.csv"),
    p_root("results", "tables", "food_leakage_sensitivity_audit.csv"),
    p_root("results", "tables", "shap_global_importance_h1.csv"),
    p_root("results", "tables", "pdp_profiles_h1.csv"),
    p_root("results", "forecasts", "live_forecasts_12m.csv"),
    p_root("results", "forecasts", "scenario_projections_12m.csv")
  )

  for (f in required_files) {
    testthat::expect_true(file.exists(f), info = paste("Missing artifact:", f))
    testthat::expect_gt(file.info(f)$size, 20, label = paste("Size of", f))
  }
})

testthat::test_that("Expanding-window CV covers all 4 horizons and multiple model families", {
  cv_h <- readr::read_csv(p_root("results", "tables", "cv_headline_metrics_by_horizon.csv"), show_col_types = FALSE)
  testthat::expect_true(all(c(1, 3, 6, 12) %in% cv_h$Horizon))
  testthat::expect_gte(length(unique(cv_h$Model)), 8)
  testthat::expect_true(all(is.finite(cv_h$RMSE) & cv_h$RMSE > 0))
  testthat::expect_true(all(is.finite(cv_h$MAE) & cv_h$MAE > 0))
})

testthat::test_that("Shiny app.R parses without syntax errors", {
  testthat::expect_true(file.exists(p_root("app.R")))
  parsed <- parse(p_root("app.R"))
  testthat::expect_gt(length(parsed), 0)
})
