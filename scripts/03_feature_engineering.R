# ==============================================================================
# scripts/03_feature_engineering.R
# Builds strictly zero-leakage supervised ML datasets for horizons h = 1, 3, 6, 12
# for:
#   (A) Primary Headline Inflation (Macroeconomic predictors, NO food inflation)
#   (B) Core Inflation Experiment (Macroeconomic predictors + lagged food spillover)
#   (C) Sensitivity / Target Leakage Audit (Headline WITH lagged food inflation)
#
# Saves standardized CSV matrices to data/processed/ so both R and Python ML
# pipelines consume identical zero-leakage feature sets.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
  library(tibble)
  library(zoo)
})

source(file.path("R", "feature_engineering.R"))

panel_base <- readr::read_csv(file.path("data", "processed", "nigeria_macro_monthly_pre2025_base.csv"), show_col_types = FALSE)
panel_full <- readr::read_csv(file.path("data", "processed", "nigeria_macro_monthly.csv"), show_col_types = FALSE)

out_dir <- file.path("data", "processed", "features")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Build feature frames on Pre-2025 consistent base (primary evaluation sample)
feat_headline_base <- engineer_macro_features(panel_base, target_col = "headline_inflation", include_food_lags = FALSE)
feat_core_base     <- engineer_macro_features(panel_base, target_col = "core_inflation", include_food_lags = TRUE)
feat_headline_food <- engineer_macro_features(panel_base, target_col = "headline_inflation", include_food_lags = TRUE)

# Also build full-series feature frame (through Oct/Nov 2026) for live forecasting
feat_headline_full <- engineer_macro_features(panel_full, target_col = "headline_inflation", include_food_lags = FALSE)

readr::write_csv(feat_headline_base, file.path(out_dir, "features_headline_pre2025.csv"))
readr::write_csv(feat_core_base, file.path(out_dir, "features_core_pre2025.csv"))
readr::write_csv(feat_headline_food, file.path(out_dir, "features_headline_with_food_pre2025.csv"))
readr::write_csv(feat_headline_full, file.path(out_dir, "features_headline_full.csv"))

horizons <- c(1L, 3L, 6L, 12L)
summary_rows <- list()

for (h in horizons) {
  sup_hl <- build_horizon_supervised_dataset(feat_headline_base, h = h, drop_na_features = TRUE)
  sup_cr <- build_horizon_supervised_dataset(feat_core_base, h = h, drop_na_features = TRUE)
  sup_hf <- build_horizon_supervised_dataset(feat_headline_food, h = h, drop_na_features = TRUE)

  readr::write_csv(sup_hl, file.path(out_dir, sprintf("supervised_headline_h%d.csv", h)))
  readr::write_csv(sup_cr, file.path(out_dir, sprintf("supervised_core_h%d.csv", h)))
  readr::write_csv(sup_hf, file.path(out_dir, sprintf("supervised_headline_food_h%d.csv", h)))

  summary_rows[[as.character(h)]] <- tibble::tibble(
    Horizon = h,
    N_Features_Headline = length(attr(feat_headline_base, "feature_cols")),
    N_Complete_TrainEval_Rows = sum(!is.na(sup_hl$Target_Level)),
    First_Origin = as.character(min(sup_hl$Origin_Date[!is.na(sup_hl$Target_Level)])),
    Last_Target = as.character(max(sup_hl$Target_Date[!is.na(sup_hl$Target_Level)])),
    N_Features_Core = length(attr(feat_core_base, "feature_cols"))
  )
}

feat_summary <- dplyr::bind_rows(summary_rows)
readr::write_csv(feat_summary, file.path(out_dir, "feature_engineering_summary.csv"))

cat("=== Feature Engineering Summary (Consistent Pre-2025 CPI Base) ===\n")
print(feat_summary)
cat(sprintf("Headline primary feature count: %d predictors (food inflation excluded).\n",
            length(attr(feat_headline_base, "feature_cols"))))
cat("Feature files saved to data/processed/features/.\n")
