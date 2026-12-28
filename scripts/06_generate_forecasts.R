# ==============================================================================
# scripts/06_generate_forecasts.R
# Generates:
#   1. Live 12-month forward multi-model forecasts from latest complete
#      macroeconomic observations (full 2010-2026 series, regime-aware).
#   2. Consistent pre-2025 base 12-month forward projections (Dec 2024 origin).
#   3. Baseline, Adverse, and Favourable Macroeconomic Scenario Projections.
#   4. Publication-grade static summary figures saved to results/figures/.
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
  library(ggplot2)
  library(scales)
})

for (f in c("stationarity_tests.R", "sarima_model.R", "sarimax_model.R",
            "var_model.R", "vecm_model.R", "feature_engineering.R",
            "random_forest.R", "xgboost_model.R", "svr_model.R",
            "elastic_net.R", "forecasting.R")) {
  source(file.path("R", f))
}

dir.create(file.path("results", "forecasts"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path("results", "figures"), recursive = TRUE, showWarnings = FALSE)

panel_full <- readr::read_csv(file.path("data", "processed", "nigeria_macro_monthly.csv"), show_col_types = FALSE) |>
  dplyr::arrange(Date)
panel_base <- readr::read_csv(file.path("data", "processed", "nigeria_macro_monthly_pre2025_base.csv"), show_col_types = FALSE) |>
  dplyr::arrange(Date)

cat("=== 1. Generating Multi-Model 12-Month Forecasts (Live Full Series through late 2026) ===\n")
fc_live <- generate_all_model_forecasts(panel_full, target_col = "headline_inflation", h = 12L, seed = 42L)
readr::write_csv(fc_live, file.path("results", "forecasts", "live_forecasts_12m.csv"))
print(dplyr::filter(fc_live, Horizon %in% c(1, 3, 6, 12))[, c("Model", "Date", "Horizon", "Point_Forecast", "Lo_95", "Hi_95")], n = 40)

cat("\n=== 2. Generating Multi-Model 12-Month Forecasts (Pre-2025 Consistent Base Origin: Dec 2024) ===\n")
fc_base <- generate_all_model_forecasts(panel_base, target_col = "headline_inflation", h = 12L, seed = 42L)
readr::write_csv(fc_base, file.path("results", "forecasts", "pre2025_base_forecasts_12m.csv"))

cat("\n=== 3. Generating Baseline / Adverse / Favourable Macroeconomic Scenarios ===\n")
fitted_econ <- readRDS(file.path("results", "models", "fitted_econometric_models.rds"))
scen_live <- run_macro_scenario_analysis(fitted_econ$sarimax_live, h = 12L)
readr::write_csv(scen_live$projections_df, file.path("results", "forecasts", "scenario_projections_12m.csv"))
readr::write_csv(scen_live$assumptions_table, file.path("results", "forecasts", "scenario_assumptions.csv"))
print(scen_live$assumptions_table)

cat("\n=== 4. Generating Publication-Grade Figures ===\n")
theme_pub <- ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(face = "bold", color = "#0F172A", size = 13),
    plot.subtitle = ggplot2::element_text(color = "#475569", size = 10),
    panel.grid.minor = ggplot2::element_blank(),
    legend.position = "bottom"
  )

# Fig 1: Nigeria Inflation Dynamics & 2025 CPI Rebasing Break (2010-2026)
fig1_df <- panel_full |>
  dplyr::select(Date, Headline = headline_inflation, Food = food_inflation, Core = core_inflation) |>
  tidyr::pivot_longer(-Date, names_to = "Series", values_to = "Rate")

p1 <- ggplot2::ggplot(fig1_df, ggplot2::aes(x = Date, y = Rate, color = Series)) +
  ggplot2::geom_vline(xintercept = as.Date("2025-01-01"), linetype = "dashed", color = "#DC2626", linewidth = 0.8) +
  ggplot2::geom_line(linewidth = 0.95) +
  ggplot2::annotate("text", x = as.Date("2025-02-01"), y = 39.5, label = "Jan 2025 NBS\nCPI Rebasing",
                    hjust = 0, vjust = 1, size = 3.2, color = "#DC2626", fontface = "bold") +
  ggplot2::scale_color_manual(values = c("Headline" = "#0F766E", "Food" = "#D97706", "Core" = "#2563EB")) +
  ggplot2::labs(
    title = "Nigeria Monthly Inflation Dynamics: Headline, Food, and Core (2010–2026)",
    subtitle = "Source: Central Bank of Nigeria (CBN) / NBS. Dashed line marks January 2025 CPI rebasing (2024 = 100).",
    x = NULL, y = "Year-on-Year Inflation (%)", color = NULL
  ) +
  theme_pub
ggplot2::ggsave(file.path("results", "figures", "fig01_inflation_components_2010_2026.png"), p1, width = 10, height = 5.2, dpi = 180)

# Fig 2: Expanding-Window CV RMSE by Horizon across All Models
cv_h_path <- file.path("results", "tables", "cv_headline_metrics_by_horizon.csv")
if (file.exists(cv_h_path)) {
  cv_h <- readr::read_csv(cv_h_path, show_col_types = FALSE) |>
    dplyr::mutate(Horizon_Label = factor(paste0("h = ", Horizon, "m"), levels = c("h = 1m", "h = 3m", "h = 6m", "h = 12m")))

  p2 <- ggplot2::ggplot(cv_h, ggplot2::aes(x = reorder(Model, -RMSE), y = RMSE, fill = Model_Family)) +
    ggplot2::geom_col(width = 0.72, alpha = 0.9) +
    ggplot2::coord_flip() +
    ggplot2::facet_wrap(~ Horizon_Label, scales = "free_x") +
    ggplot2::scale_fill_manual(values = c(
      "Univariate Time Series" = "#64748B",
      "Multivariate Econometric" = "#0F766E",
      "Regularised Regression" = "#2563EB",
      "Machine Learning" = "#D97706"
    )) +
    ggplot2::labs(
      title = "Expanding-Window Out-of-Sample RMSE by Forecast Horizon (2020–2024)",
      subtitle = "Lower RMSE indicates better forecasting accuracy on consistent pre-2025 CPI base.",
      x = NULL, y = "Out-of-Sample RMSE (percentage points)", fill = "Model Family"
    ) +
    theme_pub
  ggplot2::ggsave(file.path("results", "figures", "fig02_cv_rmse_by_horizon.png"), p2, width = 11, height = 6.8, dpi = 180)
}

# Fig 3: Untouched 2024 Holdout Actual vs Predicted
hold_path <- file.path("results", "tables", "holdout_2024_predictions.csv")
if (file.exists(hold_path)) {
  hdf <- readr::read_csv(hold_path, show_col_types = FALSE)
  top_mods <- hdf |>
    dplyr::group_by(Model) |>
    dplyr::summarise(rmse = sqrt(mean(Error^2, na.rm = TRUE)), .groups = "drop") |>
    dplyr::arrange(rmse) |>
    dplyr::slice_head(n = 5) |>
    dplyr::pull(Model)
  plot_mods <- unique(c("Benchmark SARIMA(3,2,2)(0,0,2)[12]", top_mods))
  hdf_sub <- dplyr::filter(hdf, Model %in% plot_mods)
  act_df  <- dplyr::distinct(hdf, Date, Actual)

  p3 <- ggplot2::ggplot() +
    ggplot2::geom_line(data = hdf_sub, ggplot2::aes(x = Date, y = Point_Forecast, color = Model), linewidth = 0.9, alpha = 0.85) +
    ggplot2::geom_line(data = act_df, ggplot2::aes(x = Date, y = Actual), color = "#0F172A", linewidth = 1.35) +
    ggplot2::geom_point(data = act_df, ggplot2::aes(x = Date, y = Actual), color = "#0F172A", size = 2.0) +
    ggplot2::labs(
      title = "Untouched Chronological Holdout Test Set (Jan–Dec 2024): Actual vs. Forecasts",
      subtitle = "Black line: Observed CBN headline inflation. All models fitted strictly on data <= Dec 2023.",
      x = NULL, y = "Headline Inflation (%)", color = NULL
    ) +
    theme_pub
  ggplot2::ggsave(file.path("results", "figures", "fig03_holdout_2024_actual_vs_pred.png"), p3, width = 10, height = 5.4, dpi = 180)
}

# Fig 4: Scenario Analysis Conditional Projections
scen_plot_df <- dplyr::filter(scen_live$projections_df, Scenario != "Custom User Scenario")
p4 <- ggplot2::ggplot(scen_plot_df, ggplot2::aes(x = Date, y = Point_Forecast, color = Scenario, fill = Scenario)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = Lo_80, ymax = Hi_80), alpha = 0.14, color = NA) +
  ggplot2::geom_line(linewidth = 1.05) +
  ggplot2::scale_color_manual(values = c(
    "Baseline (Auxiliary Macro Path)" = "#0F766E",
    "Adverse (FX +25%, PMS +30%, Oil -15%, MPR +2pp)" = "#DC2626",
    "Favourable (FX -10%, PMS -15%, Oil +15%, MPR -2pp)" = "#2563EB"
  )) +
  ggplot2::scale_fill_manual(values = c(
    "Baseline (Auxiliary Macro Path)" = "#0F766E",
    "Adverse (FX +25%, PMS +30%, Oil -15%, MPR +2pp)" = "#DC2626",
    "Favourable (FX -10%, PMS -15%, Oil +15%, MPR -2pp)" = "#2563EB"
  )) +
  ggplot2::labs(
    title = "Conditional 12-Month Macroeconomic Scenario Projections (SARIMAX + PMS Overlay)",
    subtitle = "Conditional projections under assumed FX, PMS petrol, crude oil, and MPR shocks (80% bands shown; not causal forecasts).",
    x = NULL, y = "Projected Headline Inflation (%)", color = NULL, fill = NULL
  ) +
  theme_pub
ggplot2::ggsave(file.path("results", "figures", "fig04_macro_scenarios.png"), p4, width = 10, height = 5.4, dpi = 180)

cat("\nForecasts and static publication figures saved to results/forecasts/ and results/figures/.\n")
