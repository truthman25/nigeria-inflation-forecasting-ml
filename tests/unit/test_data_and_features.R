# ==============================================================================
# tests/unit/test_data_and_features.R
# Unit tests for data integrity, 2025 rebasing flagging, original UG study
# alignment, and strict zero-leakage feature engineering.
# ==============================================================================

if (!exists("p_root")) p_root <- function(...) file.path("..", "..", ...)

testthat::test_that("Processed macroeconomic datasets exist and contain valid monthly sequence", {
  panel_full <- readr::read_csv(p_root("data", "processed", "nigeria_macro_monthly.csv"), show_col_types = FALSE)
  panel_base <- readr::read_csv(p_root("data", "processed", "nigeria_macro_monthly_pre2025_base.csv"), show_col_types = FALSE)

  testthat::expect_gt(nrow(panel_full), 180)
  testthat::expect_equal(nrow(panel_base), 180)
  testthat::expect_true(all(diff(panel_base$Date) > 0))
  testthat::expect_equal(sum(duplicated(panel_full$Date)), 0)

  # Core variables must have zero NAs on the pre-2025 consistent base
  core_cols <- c("headline_inflation", "food_inflation", "core_inflation",
                 "fx_ngn_usd", "m2_ngn_bn", "mpr_pct", "bonny_light_usd", "reserves_usd_bn")
  for (col in core_cols) {
    testthat::expect_equal(sum(is.na(panel_base[[col]])), 0, info = paste("Missing in", col))
  }
})

testthat::test_that("Original UG dataset (Jan 2015 - May 2024) matches live CBN series identically", {
  audit <- readr::read_csv(p_root("data", "processed", "original_ug_alignment_audit.csv"), show_col_types = FALSE)
  max_diff <- as.numeric(audit$Value[audit$Metric == "Max Absolute Difference (pp)"])
  testthat::expect_lt(max_diff, 0.01)
})

testthat::test_that("Annual unemployment is never silently interpolated into monthly panel", {
  panel_full <- readr::read_csv(p_root("data", "processed", "nigeria_macro_monthly.csv"), show_col_types = FALSE)
  unemp_ann  <- readr::read_csv(p_root("data", "processed", "unemployment_annual.csv"), show_col_types = FALSE)

  testthat::expect_false("unemployment_rate_pct" %in% names(panel_full))
  testthat::expect_gt(nrow(unemp_ann), 15)
})

testthat::test_that("Feature engineering enforces zero look-ahead bias and excludes food from headline", {
  panel_base <- readr::read_csv(p_root("data", "processed", "nigeria_macro_monthly_pre2025_base.csv"), show_col_types = FALSE)
  feat_hl <- engineer_macro_features(panel_base, target_col = "headline_inflation", include_food_lags = FALSE)
  f_cols <- attr(feat_hl, "feature_cols")

  # Food inflation must NOT appear in primary headline features
  testthat::expect_false(any(grepl("food", f_cols, ignore.case = TRUE)))

  # Right-aligned rolling mean at row t must equal mean(y[t-2:t]), never using t+1
  y <- panel_base$headline_inflation
  testthat::expect_equal(feat_hl$inf_roll_mean_3[20], mean(y[18:20]), tolerance = 1e-8)

  # Direct horizon supervised dataset must pair Origin_Date < Target_Date strictly
  sup3 <- build_horizon_supervised_dataset(feat_hl, h = 3L, drop_na_features = TRUE)
  valid <- dplyr::filter(sup3, !is.na(Target_Date))
  testthat::expect_true(all(valid$Target_Date > valid$Origin_Date))
  testthat::expect_equal(valid$Target_Delta, valid$Target_Level - valid$Base_Level, tolerance = 1e-8)
})
