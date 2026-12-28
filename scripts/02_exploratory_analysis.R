# ==============================================================================
# scripts/02_exploratory_analysis.R
# Phase 4A: Exploratory analysis, stationarity & unit root battery (ADF, KPSS,
# Phillips-Perron), Bai-Perron structural break detection, STL & multiplicative
# decomposition, and Johansen cointegration testing.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
  library(tibble)
  library(zoo)
  library(tseries)
  library(forecast)
  library(urca)
  library(vars)
  library(strucchange)
})

source(file.path("R", "exploratory_analysis.R"))
source(file.path("R", "stationarity_tests.R"))

dir.create(file.path("results", "tables"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path("results", "figures"), recursive = TRUE, showWarnings = FALSE)

panel_full <- readr::read_csv(file.path("data", "processed", "nigeria_macro_monthly.csv"), show_col_types = FALSE)
panel_base <- readr::read_csv(file.path("data", "processed", "nigeria_macro_monthly_pre2025_base.csv"), show_col_types = FALSE)

core_vars <- c(
  "headline_inflation", "food_inflation", "core_inflation", "core_ex_energy_inflation",
  "fx_ngn_usd", "m2_ngn_bn", "m2_yoy_pct", "mpr_pct", "tbill_rate_pct",
  "bonny_light_usd", "brent_usd", "reserves_usd_bn", "pms_price_ngn"
)

cat("=== 1. Descriptive Statistics (Full 2010-2026 & Pre-2025 Base 2010-2024) ===\n")
desc_full <- compute_macro_descriptives(panel_full, core_vars)
desc_base <- compute_macro_descriptives(panel_base, core_vars)
readr::write_csv(desc_full, file.path("results", "tables", "descriptives_full_2010_2026.csv"))
readr::write_csv(desc_base, file.path("results", "tables", "descriptives_pre2025_base.csv"))
print(desc_base, n = 20)

cat("\n=== 2. Annual Summary ===\n")
ann_tbl <- compute_annual_macro_summary(panel_full)
readr::write_csv(ann_tbl, file.path("results", "tables", "annual_macro_summary.csv"))
print(ann_tbl, n = 20)

cat("\n=== 3. Correlation Matrices (Consistent Pre-2025 Base) ===\n")
corr_vars <- c(
  "headline_inflation", "food_inflation", "core_inflation",
  "fx_ngn_usd", "fx_ngn_usd_yoy_pct", "m2_yoy_pct", "mpr_pct",
  "bonny_light_usd", "brent_usd", "reserves_usd_bn"
)
cor_pearson  <- compute_correlation_matrix(panel_base, corr_vars, method = "pearson")
cor_spearman <- compute_correlation_matrix(panel_base, corr_vars, method = "spearman")
readr::write_csv(tibble::as_tibble(cor_pearson, rownames = "Variable"), file.path("results", "tables", "correlation_pearson_pre2025.csv"))
readr::write_csv(tibble::as_tibble(cor_spearman, rownames = "Variable"), file.path("results", "tables", "correlation_spearman_pre2025.csv"))

lead_lag <- compute_lead_lag_correlations(
  panel_base,
  target_col = "headline_inflation",
  driver_cols = c("fx_ngn_usd_yoy_pct", "m2_yoy_pct", "mpr_pct", "bonny_light_yoy_pct", "reserves_usd_bn_yoy_pct", "food_inflation"),
  max_lag = 12L
)
readr::write_csv(lead_lag, file.path("results", "tables", "lead_lag_correlations.csv"))

cat("\n=== 4. Inflation Decomposition (STL & Classical Multiplicative) ===\n")
decomp_stl <- decompose_inflation_series(panel_full, "headline_inflation", method = "stl")
decomp_mul <- decompose_inflation_series(panel_base, "headline_inflation", method = "multiplicative")
readr::write_csv(decomp_stl, file.path("results", "tables", "inflation_decomposition_stl.csv"))
readr::write_csv(decomp_mul, file.path("results", "tables", "inflation_decomposition_mult_pre2025.csv"))

cat("\n=== 5. Unit Root & Stationarity Battery (Pre-2025 Consistent Base) ===\n")
stat_vars <- c(
  "headline_inflation", "core_inflation", "food_inflation",
  "log_fx_ngn_usd", "log_m2_ngn_bn", "mpr_pct",
  "log_bonny_light_usd", "log_brent_usd", "log_reserves_usd_bn",
  "fx_ngn_usd_mom_pct", "m2_yoy_pct"
)
stat_tbl <- run_panel_stationarity_tests(panel_base, stat_vars)
readr::write_csv(stat_tbl, file.path("results", "tables", "stationarity_tests_pre2025.csv"))
print(dplyr::filter(stat_tbl, Transformation == "Level (d = 0)")[, c("Variable", "ADF_Stat", "ADF_p", "KPSS_p", "Integration_Order")], n = 20)

cat("\n=== 6. Bai-Perron Structural Break Detection ===\n")
sb_full <- detect_structural_breaks(panel_full, "headline_inflation", h = 0.12, max_breaks = 5L)
sb_base <- detect_structural_breaks(panel_base, "headline_inflation", h = 0.15, max_breaks = 4L)
cat(sprintf("Full series (2010-2026): SupF = %.3f (p = %.5f), %d breaks: %s\n",
            sb_full$supf_stat, sb_full$supf_p, sb_full$n_breaks, paste(sb_full$break_dates, collapse = ", ")))
cat(sprintf("Pre-2025 base (2010-2024): SupF = %.3f (p = %.5f), %d breaks: %s\n",
            sb_base$supf_stat, sb_base$supf_p, sb_base$n_breaks, paste(sb_base$break_dates, collapse = ", ")))
readr::write_csv(sb_full$break_table, file.path("results", "tables", "structural_breaks_full.csv"))
readr::write_csv(sb_full$regime_table, file.path("results", "tables", "structural_regimes_full.csv"))
readr::write_csv(sb_base$break_table, file.path("results", "tables", "structural_breaks_pre2025.csv"))

cat("\n=== 7. Johansen Cointegration Test (Core Macro System, Pre-2025 Base) ===\n")
coint_vars <- c("headline_inflation", "log_fx_ngn_usd", "log_m2_ngn_bn", "mpr_pct", "log_bonny_light_usd")
jo_res <- run_johansen_cointegration(panel_base[, coint_vars], K = 2L, ecdet = "const")
cat(jo_res$message, "\n")
if (isTRUE(jo_res$success)) {
  readr::write_csv(jo_res$combined_table, file.path("results", "tables", "johansen_cointegration_test.csv"))
  print(jo_res$trace_table)
}

cat("\nExploratory & econometric diagnostics saved to results/tables/.\n")
