# ==============================================================================
# app.R
# Nigeria Inflation Intelligence and Forecasting Platform (Version 2.0)
#
# Interactive R Shiny research platform extending:
#   Yakubu, N., Abdulrahman, H. R., Abubakar, A., & Babando, I. A. (2025).
#   "Modeling and Forecasting Inflation Dynamics in Nigeria: A Time Series Approach."
#   International Journal of Development Mathematics (IJDM), 2(4), 75-85.
#   DOI: https://doi.org/10.62054/ijdm/0204.04
#
# All statistical, econometric, and machine learning logic resides in modular
# R/*.R files; precomputed models and chronological evaluation outputs load
# cleanly via relative paths for fast, responsive deployment.
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(plotly)
  library(DT)
  library(shinycssloaders)
  library(htmltools)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(readxl)
  library(tibble)
  library(lubridate)
  library(zoo)
  library(scales)
  library(forecast)
  library(tseries)
  library(urca)
  library(vars)
  library(strucchange)
})

# Source runtime modular analytical & visualisation functions
# (ML training modules in R/random_forest.R, R/xgboost_model.R, R/svr_model.R,
#  and R/elastic_net.R run offline in scripts/04-06; precomputed outputs load below)
r_modules <- c(
  "data_collection.R",
  "data_cleaning.R",
  "exploratory_analysis.R",
  "stationarity_tests.R",
  "feature_engineering.R",
  "sarima_model.R",
  "sarimax_model.R",
  "var_model.R",
  "vecm_model.R",
  "model_evaluation.R",
  "forecasting.R",
  "visualisations.R"
)
for (mod in r_modules) {
  mod_path <- file.path("R", mod)
  if (file.exists(mod_path)) source(mod_path, local = FALSE)
}

# Safe CSV / RDS loaders (graceful fallback if an optional artifact is missing)
safe_read_csv <- function(path) {
  if (file.exists(path)) readr::read_csv(path, show_col_types = FALSE) else tibble::tibble()
}
safe_read_rds <- function(path) {
  if (file.exists(path)) readRDS(path) else NULL
}

# Load Preprocessed Datasets & Precomputed Empirical Artifacts
PANEL_FULL        <- safe_read_csv(file.path("data", "processed", "nigeria_macro_monthly.csv"))
PANEL_BASE        <- safe_read_csv(file.path("data", "processed", "nigeria_macro_monthly_pre2025_base.csv"))
UNEMP_ANNUAL      <- safe_read_csv(file.path("data", "processed", "unemployment_annual.csv"))
COVERAGE_AUDIT    <- safe_read_csv(file.path("data", "processed", "data_coverage_audit.csv"))
REBASING_AUDIT    <- safe_read_csv(file.path("data", "processed", "cpi_rebasing_2025_audit.csv"))
ORIG_ALIGN_AUDIT  <- safe_read_csv(file.path("data", "processed", "original_ug_alignment_audit.csv"))
OUTLIERS_AUDIT    <- safe_read_csv(file.path("data", "processed", "macro_outliers_audit.csv"))

STATIONARITY_TBL  <- safe_read_csv(file.path("results", "tables", "stationarity_tests_pre2025.csv"))
JOHANSEN_TBL      <- safe_read_csv(file.path("results", "tables", "johansen_cointegration_test.csv"))
LEAD_LAG_TBL      <- safe_read_csv(file.path("results", "tables", "lead_lag_correlations.csv"))
ECON_FIT_SUMMARY  <- safe_read_csv(file.path("results", "tables", "econometric_fit_summary.csv"))
VAR_GRANGER_TBL   <- safe_read_csv(file.path("results", "tables", "var_granger_causality.csv"))
VAR_IRF_TBL       <- safe_read_csv(file.path("results", "tables", "var_irf_headline.csv"))
VECM_BETA_TBL     <- safe_read_csv(file.path("results", "tables", "vecm_cointegrating_vectors.csv"))

CV_OVERALL        <- safe_read_csv(file.path("results", "tables", "cv_headline_metrics_overall.csv"))
CV_BY_H           <- safe_read_csv(file.path("results", "tables", "cv_headline_metrics_by_horizon.csv"))
CV_DM_TESTS       <- safe_read_csv(file.path("results", "tables", "cv_headline_dm_tests.csv"))
HOLDOUT_METRICS   <- safe_read_csv(file.path("results", "tables", "holdout_2024_metrics.csv"))
HOLDOUT_PREDS     <- safe_read_csv(file.path("results", "tables", "holdout_2024_predictions.csv"))
CORE_CV_OVERALL   <- safe_read_csv(file.path("results", "tables", "cv_core_metrics_overall.csv"))
CORE_CV_BY_H      <- safe_read_csv(file.path("results", "tables", "cv_core_metrics_by_horizon.csv"))
FOOD_AUDIT_TBL    <- safe_read_csv(file.path("results", "tables", "food_leakage_sensitivity_audit.csv"))
PY_ML_METRICS     <- safe_read_csv(file.path("results", "tables", "python_ml_full_metrics.csv"))

R_RF_IMP          <- safe_read_csv(file.path("results", "tables", "r_rf_importance.csv"))
R_XGB_IMP         <- safe_read_csv(file.path("results", "tables", "r_xgb_importance.csv"))
R_ENET_COEFS      <- safe_read_csv(file.path("results", "tables", "r_elastic_net_coefs.csv"))
SHAP_LOCAL_TBL    <- safe_read_csv(file.path("results", "tables", "shap_local_latest_origin.csv"))

LIVE_FORECASTS    <- safe_read_csv(file.path("results", "forecasts", "live_forecasts_12m.csv"))
BASE_FORECASTS    <- safe_read_csv(file.path("results", "forecasts", "pre2025_base_forecasts_12m.csv"))
SCEN_PROJECTIONS  <- safe_read_csv(file.path("results", "forecasts", "scenario_projections_12m.csv"))

FITTED_ECON       <- safe_read_rds(file.path("results", "models", "fitted_econometric_models.rds"))
ORIG_BENCH_RDS    <- safe_read_rds(file.path("results", "models", "original_ug_published_sarima.rds"))

# Precompute structural break objects for fast rendering
SB_FULL <- if (nrow(PANEL_FULL) >= 36) detect_structural_breaks(PANEL_FULL, "headline_inflation", h = 0.12, max_breaks = 5L) else NULL
SB_BASE <- if (nrow(PANEL_BASE) >= 36) detect_structural_breaks(PANEL_BASE, "headline_inflation", h = 0.15, max_breaks = 4L) else NULL

# Clean display labels for macroeconomic indicators
MACRO_LABELS <- c(
  headline_inflation = "Headline Inflation (YoY %)",
  food_inflation = "Food Inflation (YoY %)",
  core_inflation = "Core Inflation — Excl. Farm Produce (YoY %)",
  core_ex_energy_inflation = "Core Inflation — Excl. Farm & Energy (YoY %)",
  fx_ngn_usd = "Official Exchange Rate (NGN / USD)",
  fx_ngn_usd_yoy_pct = "Exchange Rate YoY Depreciation (%)",
  m2_ngn_bn = "Broad Money Supply M2 (NGN Billions)",
  m2_yoy_pct = "Broad Money M2 YoY Growth (%)",
  mpr_pct = "Monetary Policy Rate — MPR (%)",
  tbill_rate_pct = "91-Day Treasury Bill Rate (%)",
  bonny_light_usd = "Bonny Light Crude Oil Price (USD/bbl)",
  brent_usd = "International Brent Crude Oil (USD/bbl)",
  reserves_usd_bn = "External / Foreign Reserves (USD Billions)",
  pms_price_ngn = "PMS / Petrol Retail Price (NGN/Litre, NBS)"
)

# Theme & UI helpers
APP_THEME <- bslib::bs_theme(
  version = 5,
  preset = "flatly",
  primary = "#0F766E",
  secondary = "#475569",
  success = "#15803D",
  info = "#0284C7",
  warning = "#D97706",
  danger = "#DC2626",
  bg = "#F8FAFC",
  fg = "#1E293B",
  base_font = bslib::font_google("Inter"),
  heading_font = bslib::font_google("Plus Jakarta Sans"),
  code_font = bslib::font_google("JetBrains Mono")
)

with_spin <- function(el) {
  shinycssloaders::withSpinner(el, type = 6, color = "#0F766E", size = 0.7)
}

sec_header <- function(title, badge_text = NULL, badge_class = "badge-pill-teal") {
  tags$div(
    class = "section-header",
    tags$h2(title),
    if (!is.null(badge_text)) tags$span(class = badge_class, badge_text)
  )
}

# Clean human-readable column headers for DataTables (removes raw underscores)
clean_dt_names <- function(df) {
  if (ncol(df) == 0) return(df)
  names(df) <- gsub("_", " ", names(df), fixed = TRUE)
  df
}

# Dynamic KPI helpers from real observed & evaluated artifacts
latest_row <- if (nrow(PANEL_FULL) > 0) PANEL_FULL[nrow(PANEL_FULL), ] else NULL
best_cv_row <- if (nrow(CV_OVERALL) > 0) CV_OVERALL[1, ] else NULL
best_h1_row <- if (nrow(CV_BY_H) > 0) dplyr::filter(CV_BY_H, Horizon == 1) |> dplyr::arrange(RMSE) |> dplyr::slice(1) else NULL
bench_cv_row <- if (nrow(CV_OVERALL) > 0) dplyr::filter(CV_OVERALL, grepl("Benchmark", Model)) |> dplyr::slice(1) else NULL

# ==============================================================================
# USER INTERFACE (Sections A - J)
# ==============================================================================
ui <- bslib::page_navbar(
  id = "main_nav",
  title = tags$span(
    tags$strong("Nigeria Inflation 2.0"),
    style = "letter-spacing: -0.02em;"
  ),
  window_title = "Nigeria Inflation Intelligence and Forecasting Platform (v2.0)",
  theme = APP_THEME,
  fillable = FALSE,
  header = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")
  ),

  # ----------------------------------------------------------------------------
  # SECTION A: OVERVIEW
  # ----------------------------------------------------------------------------
  bslib::nav_panel(
    title = "Overview",
    icon = icon("chart-line"),
    tags$div(
      class = "research-hero",
      tags$div(
        style = "display:flex; flex-wrap:wrap; gap:0.5rem; margin-bottom:0.65rem;",
        tags$span(class = "badge-pill-teal", "Version 2.0: Econometrics + Machine Learning"),
        tags$span(class = "badge-pill-amber", "Extends Yakubu et al. (2025, IJDM)"),
        tags$span(class = "badge-pill-blue", "Official CBN + NBS + World Bank Data")
      ),
      tags$h1("Nigeria Inflation Intelligence and Forecasting Platform"),
      tags$p(
        "A comparative computational statistics, multivariate econometrics, and machine learning research platform ",
        "investigating whether incorporating macroeconomic indicators (exchange rate, broad money M2, monetary policy rate, ",
        "crude oil prices, external reserves, and petrol price shocks) improves monthly inflation forecasting accuracy in Nigeria ",
        "relative to univariate time-series benchmarks including the published SARIMA(3,2,2)(0,0,2)[12] specification."
      )
    ),

    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      bslib::value_box(
        title = "Latest Headline Inflation",
        value = if (!is.null(latest_row)) sprintf("%.2f%%", latest_row$headline_inflation) else "N/A",
        showcase = icon("percent"),
        theme = "primary",
        if (!is.null(latest_row)) sprintf("Observed %s (2024=100 CPI base)", format(latest_row$Date, "%b %Y")) else ""
      ),
      bslib::value_box(
        title = "Observed Monthly Coverage",
        value = if (nrow(PANEL_FULL) > 0) sprintf("%d Months", nrow(PANEL_FULL)) else "N/A",
        showcase = icon("calendar-alt"),
        theme = "secondary",
        if (nrow(PANEL_FULL) > 0) sprintf("%s – %s (180 pre-2025 base)", format(min(PANEL_FULL$Date), "%b %Y"), format(max(PANEL_FULL$Date), "%b %Y")) else ""
      ),
      bslib::value_box(
        title = "Top 1-Month CV Model",
        value = if (!is.null(best_h1_row) && nrow(best_h1_row) > 0) best_h1_row$Model else "N/A",
        showcase = icon("trophy"),
        theme = "success",
        if (!is.null(best_h1_row) && nrow(best_h1_row) > 0) sprintf("h=1m RMSE: %.3f pp | MAE: %.3f pp", best_h1_row$RMSE, best_h1_row$MAE) else ""
      ),
      bslib::value_box(
        title = "Best Overall CV Model (h=1..12)",
        value = if (!is.null(best_cv_row) && nrow(best_cv_row) > 0) best_cv_row$Model else "N/A",
        showcase = icon("layer-group"),
        theme = "info",
        if (!is.null(best_cv_row) && nrow(best_cv_row) > 0) sprintf("Pooled RMSE: %.3f pp | MASE: %.3f", best_cv_row$RMSE, best_cv_row$MASE) else ""
      )
    ),

    tags$div(
      class = "disclaimer-banner",
      tags$strong("Methodological Transparency Notice (2025 CPI Rebasing): "),
      "In January 2025, NBS rebased Nigeria's CPI from 2009 = 100 to 2024 = 100 (COICOP 2018), creating a mechanical ",
      "-7.19 pp one-month drop in headline YoY inflation (34.80% in Dec 2024 to 27.61% in Jan 2025). ",
      "To avoid artificial distortion, primary cross-model evaluation is conducted on the measurement-consistent ",
      "pre-rebasing base (Jan 2010 – Dec 2024, N = 180, zero missing values across all 11 core indicators), while full 2010–2026 data ",
      "power live monitoring and regime-aware forecasting."
    ),

    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header("Historical Inflation Trajectory & 2025 CPI Rebasing Break (2010–2026)"),
        bslib::card_body(with_spin(plotlyOutput("ov_inflation_plot", height = "390px")))
      ),
      bslib::card(
        bslib::card_header("Out-of-Sample Expanding-Window CV Summary (2020–2024)"),
        bslib::card_body(
          DTOutput("ov_cv_table"),
          tags$p(class = "text-muted mt-2 mb-0", style = "font-size:0.82rem;",
                 "Ranked strictly by out-of-sample pooled RMSE across horizons h = 1, 3, 6, 12 months on consistent 2009=100 base.")
        )
      )
    ),

    bslib::card(
      bslib::card_header("Live 12-Month Forward Forecast Highlights (Multi-Model Consensus Range)"),
      bslib::card_body(
        with_spin(plotlyOutput("ov_forecast_highlights_plot", height = "340px")),
        tags$p(class = "text-muted mt-2 mb-0", style = "font-size:0.82rem;",
               "Forward projections initiated from the latest complete official CBN macroeconomic observations. ",
               "Switch to the Forecasting Centre or Scenario Analysis tabs for prediction intervals and conditional stress tests.")
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # SECTION B: DATA EXPLORER
  # ----------------------------------------------------------------------------
  bslib::nav_panel(
    title = "Data Explorer",
    icon = icon("database"),
    sec_header("Macroeconomic Data Explorer & Provenance Audit", "Official CBN + NBS + World Bank"),

    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 300,
        selectInput(
          "de_var", "Select Macroeconomic Indicator:",
          choices = stats::setNames(names(MACRO_LABELS), unname(MACRO_LABELS)),
          selected = "fx_ngn_usd"
        ),
        dateRangeInput(
          "de_dates", "Date Range:",
          start = if (nrow(PANEL_FULL) > 0) min(PANEL_FULL$Date) else as.Date("2010-01-01"),
          end   = if (nrow(PANEL_FULL) > 0) max(PANEL_FULL$Date) else Sys.Date(),
          min   = if (nrow(PANEL_FULL) > 0) min(PANEL_FULL$Date) else as.Date("2010-01-01"),
          max   = if (nrow(PANEL_FULL) > 0) max(PANEL_FULL$Date) else Sys.Date()
        ),
        tags$hr(),
        tags$h6("Export Processed Datasets", style = "font-weight:600;"),
        downloadButton("dl_full_panel", "Full Panel (2010–2026 CSV)", class = "btn-sm btn-primary w-100 mb-2"),
        downloadButton("dl_base_panel", "Pre-2025 Base (2010–2024 CSV)", class = "btn-sm btn-outline-primary w-100 mb-2"),
        downloadButton("dl_unemp_ann", "Annual Unemployment (CSV)", class = "btn-sm btn-outline-secondary w-100"),
        tags$hr(),
        tags$h6("Optional Local Data Import", style = "font-weight:600;"),
        tags$p("Supply additional local CSV/Excel macro series (e.g., archived pre-2023 NBS PMS monthly prices) to inspect alongside official data without altering raw files.",
               style = "font-size:0.8rem; color:#475569;"),
        fileInput("de_upload_file", "Upload CSV / XLSX:", accept = c(".csv", ".xlsx", ".xls")),
        uiOutput("de_upload_status")
      ),

      bslib::card(
        bslib::card_header("Dual-Axis Macroeconomic Comparison vs. Headline Inflation"),
        bslib::card_body(with_spin(plotlyOutput("de_compare_plot", height = "370px")))
      ),

      bslib::navset_card_tab(
        bslib::nav_panel("Filtered Monthly Table", DTOutput("de_data_table")),
        bslib::nav_panel(
          "Missingness & Coverage Audit",
          tags$p("Zero observations are fabricated or silently interpolated. Notice official NBS Catalog 157 PMS prices cover Nov 2023 – May 2026 (29 months), and World Bank Brent runs through Dec 2024 while CBN Bonny Light runs through Oct 2026.",
                 class = "text-muted", style = "font-size:0.86rem;"),
          DTOutput("de_coverage_table")
        ),
        bslib::nav_panel(
          "2025 CPI Rebasing & Original UG Audit",
          bslib::layout_columns(
            col_widths = c(7, 5),
            tags$div(
              tags$h6("Dec 2024 → Jan 2025 NBS CPI Rebasing Discontinuity", style = "font-weight:600;"),
              DTOutput("de_rebasing_table")
            ),
            tags$div(
              tags$h6("Original UG Dataset Alignment (Jan 2015 – May 2024)", style = "font-weight:600;"),
              DTOutput("de_orig_align_table"),
              tags$h6("Annual Unemployment (Never Interpolated to Monthly)", class = "mt-3", style = "font-weight:600;"),
              DTOutput("de_unemp_table")
            )
          )
        ),
        bslib::nav_panel("Statistical Outliers Audit", DTOutput("de_outliers_table"))
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # SECTION C: EXPLORATORY ANALYSIS
  # ----------------------------------------------------------------------------
  bslib::nav_panel(
    title = "Exploratory Analysis",
    icon = icon("magnifying-glass-chart"),
    sec_header("Exploratory Time-Series, Stationarity & Structural Break Analysis", "ADF · KPSS · PP · Bai-Perron · STL"),

    bslib::navset_card_tab(
      bslib::nav_panel(
        "Correlation & Lead-Lag Dynamics",
        bslib::layout_columns(
          col_widths = c(7, 5),
          tags$div(
            radioButtons("eda_cor_method", "Correlation Method:", choices = c("Pearson" = "pearson", "Spearman (Rank)" = "spearman"), inline = TRUE),
            with_spin(plotlyOutput("eda_cor_heatmap", height = "470px"))
          ),
          tags$div(
            tags$h6("Macroeconomic Lead-Lag Cross-Correlations with Headline Inflation", style = "font-weight:600;"),
            tags$p("Positive lag k indicates macro variable at time t - k correlated with Headline Inflation at time t (pre-2025 consistent base).",
                   style = "font-size:0.83rem; color:#475569;"),
            with_spin(plotlyOutput("eda_leadlag_plot", height = "420px"))
          )
        )
      ),

      bslib::nav_panel(
        "Inflation Decomposition",
        bslib::layout_columns(
          col_widths = c(3, 9),
          tags$div(
            selectInput("eda_decomp_series", "Inflation Series:", choices = c("Headline Inflation" = "headline_inflation", "Food Inflation" = "food_inflation", "Core Inflation" = "core_inflation")),
            selectInput("eda_decomp_method", "Decomposition Method:", choices = c("STL (Robust)" = "stl", "Classical Multiplicative (Original Study)" = "multiplicative", "Classical Additive" = "additive")),
            selectInput("eda_decomp_sample", "Sample Window:", choices = c("Consistent Pre-2025 Base (2010–2024)" = "base", "Full Series (2010–2026)" = "full"))
          ),
          with_spin(plotlyOutput("eda_decomp_plot", height = "520px"))
        )
      ),

      bslib::nav_panel(
        "Stationarity & Unit Root Tests",
        tags$div(
          class = "callout-box",
          tags$strong("Econometric Finding: "),
          "Augmented Dickey-Fuller (ADF), KPSS, and Phillips-Perron (PP) tests confirm that Headline, Core, and Food inflation, ",
          "as well as log Exchange Rate, log Broad Money (M2), MPR, log Crude Oil, and log External Reserves are non-stationary I(1) in levels ",
          "and achieve stationarity upon first-differencing — motivating differenced VAR, Johansen cointegration testing, and target-change ML."
        ),
        DTOutput("eda_stationarity_table")
      ),

      bslib::nav_panel(
        "Structural Break Analysis (Bai-Perron)",
        radioButtons("eda_sb_sample", "Sample for Structural Break Detection:",
                     choices = c("Full Series (2010–2026, incl. 2025 Rebasing)" = "full",
                                 "Pre-2025 Consistent Base (2010–2024)" = "base"),
                     inline = TRUE),
        with_spin(plotlyOutput("eda_sb_plot", height = "380px")),
        bslib::layout_columns(
          col_widths = c(6, 6),
          tags$div(tags$h6("Detected Break Dates", style = "font-weight:600;"), DTOutput("eda_sb_breaks_table")),
          tags$div(tags$h6("Macroeconomic Regime Statistics", style = "font-weight:600;"), DTOutput("eda_sb_regimes_table"))
        )
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # SECTION D: MODEL LABORATORY
  # ----------------------------------------------------------------------------
  bslib::nav_panel(
    title = "Model Laboratory",
    icon = icon("flask"),
    sec_header("Interactive Econometric & Statistical Model Laboratory", "SARIMA · SARIMAX · VAR · VECM"),

    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 320,
        selectInput(
          "lab_model_type", "Select Model Family:",
          choices = c(
            "Published Benchmark SARIMA(3,2,2)(0,0,2)[12]" = "bench",
            "Custom Manual SARIMA(p,d,q)(P,D,Q)[12]" = "manual_sarima",
            "Dynamic Regression SARIMAX" = "sarimax",
            "Vector Autoregression (VAR)" = "var",
            "Vector Error Correction Model (VECM)" = "vecm"
          )
        ),
        selectInput(
          "lab_sample", "Estimation Sample:",
          choices = c(
            "Consistent Pre-2025 Base (Jan 2010 – Dec 2024, N=180)" = "base",
            "Original UG Study Window (Jan 2015 – May 2024, N=113)" = "orig",
            "Full Series (Jan 2010 – Oct/Nov 2026)" = "full"
          ),
          selected = "base"
        ),
        conditionalPanel(
          condition = "input.lab_model_type == 'manual_sarima'",
          bslib::layout_columns(
            col_widths = c(4, 4, 4),
            numericInput("lab_p", "p", 1, 0, 5),
            numericInput("lab_d", "d", 1, 0, 2),
            numericInput("lab_q", "q", 1, 0, 5)
          ),
          bslib::layout_columns(
            col_widths = c(4, 4, 4),
            numericInput("lab_P", "P", 0, 0, 2),
            numericInput("lab_D", "D", 0, 0, 1),
            numericInput("lab_Q", "Q", 1, 0, 2)
          )
        ),
        conditionalPanel(
          condition = "input.lab_model_type == 'sarimax'",
          checkboxGroupInput(
            "lab_xregs", "Exogenous Macro Regressors:",
            choices = c(
              "FX MoM % Change" = "fx_ngn_usd_mom_pct",
              "Broad Money M2 YoY %" = "m2_yoy_pct",
              "Monetary Policy Rate (%)" = "mpr_pct",
              "Bonny Light Oil MoM %" = "bonny_light_mom_pct",
              "Foreign Reserves MoM %" = "reserves_usd_bn_mom_pct"
            ),
            selected = c("fx_ngn_usd_mom_pct", "m2_yoy_pct", "mpr_pct", "bonny_light_mom_pct", "reserves_usd_bn_mom_pct")
          )
        ),
        conditionalPanel(
          condition = "input.lab_model_type == 'var' || input.lab_model_type == 'vecm'",
          checkboxGroupInput(
            "lab_var_cols", "Endogenous Macro System (+ Headline Inflation):",
            choices = c(
              "log(FX NGN/USD)" = "log_fx_ngn_usd",
              "log(M2 NGN Bn)" = "log_m2_ngn_bn",
              "MPR (%)" = "mpr_pct",
              "log(Bonny Light USD)" = "log_bonny_light_usd",
              "log(Reserves USD Bn)" = "log_reserves_usd_bn"
            ),
            selected = c("log_fx_ngn_usd", "log_m2_ngn_bn", "mpr_pct", "log_bonny_light_usd")
          ),
          selectInput("lab_var_ic", "Lag Selection Criterion:", choices = c("BIC / SC(n)" = "SC(n)", "AIC(n)" = "AIC(n)", "HQ(n)" = "HQ(n)"))
        ),
        actionButton("lab_fit_btn", "Estimate Specification", icon = icon("play"), class = "btn-primary w-100 mt-2")
      ),

      uiOutput("lab_status_banner"),
      bslib::layout_columns(
        col_widths = c(6, 6),
        bslib::card(
          bslib::card_header("Model Fit / Specification Summary"),
          bslib::card_body(DTOutput("lab_fit_table"))
        ),
        bslib::card(
          bslib::card_header("Diagnostic Tests (Autocorrelation, Stability, ARCH, Normality)"),
          bslib::card_body(DTOutput("lab_diag_table"))
        )
      ),
      bslib::card(
        bslib::card_header("Estimated Parameters / Johansen Cointegration / Granger Causality"),
        bslib::card_body(DTOutput("lab_detail_table"))
      ),
      bslib::card(
        bslib::card_header("Residual Diagnostics / Impulse Response Visualization"),
        bslib::card_body(with_spin(plotlyOutput("lab_diag_plot", height = "340px")))
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # SECTION E: FORECASTING CENTRE
  # ----------------------------------------------------------------------------
  bslib::nav_panel(
    title = "Forecasting Centre",
    icon = icon("chart-area"),
    sec_header("Multi-Model Forecasting Centre & Prediction Intervals", "Horizons h = 1 to 24 Months"),

    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 300,
        selectInput(
          "fc_regime", "Forecast Origin & Series:",
          choices = c(
            "Live Latest Official Data (Late 2026 Origin, Rebased CPI)" = "live",
            "Consistent Pre-2025 Base (Dec 2024 Origin, 2009=100 Base)" = "base"
          ),
          selected = "live"
        ),
        selectInput("fc_model", "Select Forecasting Model:", choices = NULL),
        sliderInput("fc_horizon", "Forecast Horizon (Months):", min = 1, max = 12, value = 12, step = 1),
        checkboxInput("fc_show_pi", "Display 80% and 95% Prediction Intervals", value = TRUE),
        tags$hr(),
        downloadButton("dl_fc_csv", "Export Active Forecast (CSV)", class = "btn-primary btn-sm w-100 mb-2"),
        downloadButton("dl_all_fc_csv", "Export All Models (CSV)", class = "btn-outline-primary btn-sm w-100")
      ),

      bslib::card(
        bslib::card_header("Forward Inflation Forecast Fan Chart"),
        bslib::card_body(with_spin(plotlyOutput("fc_fan_plot", height = "390px")))
      ),
      bslib::layout_columns(
        col_widths = c(6, 6),
        bslib::card(
          bslib::card_header("Forecast Values & Prediction Intervals"),
          bslib::card_body(DTOutput("fc_table"))
        ),
        bslib::card(
          bslib::card_header("Actual vs. Predicted (Untouched Chronological 2024 Holdout)"),
          bslib::card_body(with_spin(plotlyOutput("fc_holdout_plot", height = "340px")))
        )
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # SECTION F: MODEL COMPARISON
  # ----------------------------------------------------------------------------
  bslib::nav_panel(
    title = "Model Comparison",
    icon = icon("scale-balanced"),
    sec_header("Chronological Out-of-Sample Model Comparison & Diebold-Mariano Tests", "Expanding-Window CV · Untouched 2024 Holdout"),

    uiOutput("mc_winner_callout"),

    bslib::layout_columns(
      col_widths = c(4, 4, 4),
      selectInput(
        "mc_experiment", "Evaluation Protocol:",
        choices = c(
          "Primary Headline — Expanding-Window CV (2020–2024)" = "cv_headline",
          "Untouched Chronological Holdout Test Year (2024)" = "holdout_2024",
          "Core Inflation Experiment (Zero Food Leakage)" = "cv_core",
          "Python ML Cross-Verification (2024 Holdout)" = "py_holdout"
        )
      ),
      selectInput("mc_metric", "Ranking Metric:", choices = c("RMSE", "MAE", "MASE", "sMAPE", "MAPE"), selected = "RMSE"),
      selectInput("mc_horizon", "Forecast Horizon Filter:", choices = c("All Horizons (Pooled)" = "all", "1 Month (h=1)" = "1", "3 Months (h=3)" = "3", "6 Months (h=6)" = "6", "12 Months (h=12)" = "12"))
    ),

    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header("Out-of-Sample Accuracy Ranking"),
        bslib::card_body(with_spin(plotlyOutput("mc_bar_plot", height = "400px")))
      ),
      bslib::card(
        bslib::card_header("Forecast Error Degradation Across Horizons (h = 1, 3, 6, 12)"),
        bslib::card_body(with_spin(plotlyOutput("mc_horizon_plot", height = "400px")))
      )
    ),

    bslib::navset_card_tab(
      bslib::nav_panel("Full Metrics Comparison Table", DTOutput("mc_metrics_table")),
      bslib::nav_panel(
        "Diebold-Mariano Tests vs. Published Benchmark SARIMA",
        tags$p("Tests null hypothesis of equal squared-error predictive accuracy against Historical Benchmark SARIMA(3,2,2)(0,0,2)[12] using HAC variance correction.",
               class = "text-muted", style = "font-size:0.85rem;"),
        DTOutput("mc_dm_table")
      ),
      bslib::nav_panel(
        "Food Inflation Leakage Sensitivity Audit",
        tags$p("Evaluates XGBoost on Headline Inflation with vs. without lagged Food Inflation predictors. Because Food constitutes >50% of Nigeria's CPI basket, primary Headline models exclude Food Inflation to isolate true macroeconomic predictive power.",
               class = "text-muted", style = "font-size:0.85rem;"),
        DTOutput("mc_food_audit_table")
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # SECTION G: MODEL INTERPRETATION
  # ----------------------------------------------------------------------------
  bslib::nav_panel(
    title = "Model Interpretation",
    icon = icon("brain"),
    sec_header("Machine Learning Interpretability: SHAP Values & Partial Dependence", "Python TreeExplainer/LinearExplainer + R Feature Importance"),

    bslib::layout_columns(
      col_widths = c(4, 4, 4),
      selectInput("mi_horizon", "Forecast Horizon:", choices = c("1 Month Ahead (h=1)" = "1", "3 Months Ahead (h=3)" = "3", "6 Months Ahead (h=6)" = "6", "12 Months Ahead (h=12)" = "12"), selected = "1"),
      selectInput("mi_model", "SHAP Model:", choices = c("XGBoost", "Random Forest", "Elastic Net"), selected = "XGBoost"),
      selectInput(
        "mi_pdp_feature", "Partial Dependence Driver:",
        choices = c(
          "Current Inflation Level (inf_lag0)" = "inf_lag0",
          "1-Month Inflation Momentum (inf_mom_diff1)" = "inf_mom_diff1",
          "FX YoY Depreciation % (fx_yoy_pct)" = "fx_yoy_pct",
          "FX MoM % Change (fx_mom_pct)" = "fx_mom_pct",
          "Broad Money M2 YoY % (m2_yoy_pct)" = "m2_yoy_pct",
          "Monetary Policy Rate (mpr_pct)" = "mpr_pct",
          "Real Policy Rate Proxy (real_mpr_proxy)" = "real_mpr_proxy",
          "Crude Oil YoY % (oil_yoy_pct)" = "oil_yoy_pct",
          "Foreign Reserves USD Bn (reserves_usd_bn)" = "reserves_usd_bn"
        ),
        selected = "fx_yoy_pct"
      )
    ),

    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header("Global SHAP Feature Importance (Mean |SHAP|)"),
        bslib::card_body(with_spin(plotlyOutput("mi_shap_bar", height = "420px")))
      ),
      bslib::card(
        bslib::card_header("SHAP Directional Beeswarm Distribution (Colored by Feature Z-Score)"),
        bslib::card_body(with_spin(plotlyOutput("mi_shap_beeswarm", height = "420px")))
      )
    ),

    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header("1D Partial Dependence Profile (XGBoost vs. Random Forest)"),
        bslib::card_body(with_spin(plotlyOutput("mi_pdp_plot", height = "360px")))
      ),
      bslib::card(
        bslib::card_header("R Native Importance & Regularised Coefficients"),
        bslib::card_body(
          bslib::navset_tab(
            bslib::nav_panel("R XGBoost Gain", DTOutput("mi_r_xgb_tbl")),
            bslib::nav_panel("R Random Forest Perm.", DTOutput("mi_r_rf_tbl")),
            bslib::nav_panel("R Elastic Net Coefs", DTOutput("mi_r_enet_tbl")),
            bslib::nav_panel("Latest Local SHAP", DTOutput("mi_local_shap_tbl"))
          )
        )
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # SECTION H: SCENARIO ANALYSIS
  # ----------------------------------------------------------------------------
  bslib::nav_panel(
    title = "Scenario Analysis",
    icon = icon("sliders"),
    sec_header("Conditional Macroeconomic Scenario & Stress Testing", "Conditional Projections — Not Causal Forecasts"),

    tags$div(
      class = "disclaimer-banner",
      tags$strong("Important Caveat — Conditional Projections Only: "),
      "Scenario outputs reflect conditional predictive trajectories from the fitted SARIMAX dynamic regression model plus a ",
      "transparent empirical PMS petrol pass-through sensitivity overlay. They illustrate macroeconomic sensitivity under hypothetical ",
      "assumptions and do NOT establish structural causality or guarantee future inflation outcomes."
    ),

    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 320,
        tags$h6("Custom Scenario Shock Assumptions (Cumulative Over Horizon)", style = "font-weight:600;"),
        sliderInput("sc_fx", "Exchange Rate Change (NGN/USD %):", min = -25, max = 50, value = 15, step = 5, post = "%"),
        sliderInput("sc_pms", "PMS / Petrol Retail Price Change (%):", min = -30, max = 60, value = 20, step = 5, post = "%"),
        sliderInput("sc_oil", "Crude Oil Price Change (%):", min = -40, max = 50, value = -10, step = 5, post = "%"),
        sliderInput("sc_mpr", "Monetary Policy Rate Adjustment (pp):", min = -6, max = 6, value = 1.5, step = 0.5, post = " pp"),
        sliderInput("sc_h", "Projection Horizon (Months):", min = 3, max = 18, value = 12, step = 3),
        tags$hr(),
        downloadButton("dl_scen_csv", "Download Scenario Projections (CSV)", class = "btn-primary btn-sm w-100")
      ),

      bslib::card(
        bslib::card_header("Baseline, Adverse, Favourable & Custom Scenario Trajectories"),
        bslib::card_body(with_spin(plotlyOutput("sc_plot", height = "410px")))
      ),
      bslib::card(
        bslib::card_header("Scenario Assumptions & Horizon-End Conditional Projections"),
        bslib::card_body(DTOutput("sc_summary_table"))
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # SECTION I: RESEARCH DOCUMENTATION
  # ----------------------------------------------------------------------------
  bslib::nav_panel(
    title = "Research Documentation",
    icon = icon("book-open"),
    sec_header("Research Design, Methodology, Findings & Limitations", "Reproducible Academic Documentation"),

    bslib::navset_card_tab(
      bslib::nav_panel(
        "Research Question & Continuity",
        tags$h4("From Univariate ARIMA (v1.0) to Multivariate Econometrics & Machine Learning (v2.0)"),
        tags$p(
          "The original undergraduate thesis (Abdulrahman, 2024) and peer-reviewed journal article ",
          "(Yakubu et al., 2025, International Journal of Development Mathematics) modeled monthly Nigerian headline inflation ",
          "from January 2015 to May 2024 (N = 113) using Box-Jenkins SARIMA(3,2,2)(0,0,2)[12] (AIC = 85.14). ",
          "While univariate ARIMA effectively captures autoregressive momentum, Nigeria's 2023–2024 structural reforms ",
          "(exchange rate unification, fuel subsidy removal, aggressive monetary tightening) exposed the limits of univariate extrapolation."
        ),
        tags$div(
          class = "callout-box",
          tags$strong("Central Research Question: "),
          "Does incorporating macroeconomic indicators (exchange rate, broad money M2, monetary policy rate, international/Nigerian crude oil, ",
          "and external reserves) improve the out-of-sample accuracy of monthly Nigerian inflation forecasts compared with univariate time-series benchmarks?"
        ),
        tags$h5("Preservation of Original Intellectual Contribution"),
        tags$ul(
          tags$li("Original dataset (Jan 2015 – May 2024) verified 113/113 exact match (0.0000 pp max diff) against live CBN API."),
          tags$li("Published SARIMA(3,2,2)(0,0,2)[12] reproduced verbatim (AIC = 85.14, AICc = 86.55, BIC = 106.82) and retained as the primary historical benchmark across all chronological evaluations."),
          tags$li("Original repository (truthman25/MY-UG-Inflation-Project) remains completely untouched.")
        )
      ),

      bslib::nav_panel(
        "Methodology & Model Equations",
        tags$h5("1. Univariate & Dynamic Econometric Models"),
        tags$div(class = "equation-block",
                 "SARIMA(p,d,q)(P,D,Q)[12]:  phi(B) Phi(B^12) (1 - B)^d (1 - B^12)^D y_t = theta(B) Theta(B^12) eps_t\n",
                 "SARIMAX:                   y_t = beta' X_t + eta_t,   where eta_t ~ SARIMA(p,d,q)(P,D,Q)[12]"),
        tags$p("For unconditional out-of-sample SARIMAX evaluation, future exogenous predictors X_{T+1:T+h} are forecasted strictly using training-window auxiliary univariate ARIMA models — preventing any look-ahead bias."),
        tags$h5("2. Multivariate VAR & Conditional VECM"),
        tags$div(class = "equation-block",
                 "VAR(p) in differences:     Delta Z_t = c + sum_{i=1}^p A_i Delta Z_{t-i} + u_t\n",
                 "VECM(K, r):                Delta Z_t = alpha beta' Z_{t-1} + sum_{i=1}^{K-1} Gamma_i Delta Z_{t-i} + u_t"),
        tags$p("Because Johansen trace tests reject r = 0 and r <= 1 at 1%/5% significance (confirming cointegration rank r = 2 among 5 I(1) variables on 2010–2024), both differenced VAR and VECM are econometrically justified."),
        tags$h5("3. Direct Multi-Horizon Machine Learning & Regularised Regression"),
        tags$div(class = "equation-block",
                 "Direct target change:      Delta_h y_t = y_{t+h} - y_t = f_h(F_t) + e_{t+h},   h in {1, 3, 6, 12}\n",
                 "Reconstructed forecast:    y_hat_{t+h|t} = y_t + f_hat_h(F_t)"),
        tags$p("Modeling target changes Delta_h y_t allows tree ensembles (Random Forest, XGBoost), RBF SVR, and Elastic Net to adapt smoothly to rising inflation regimes without flat-topping at historical maxima. Every scaling transform and hyperparameter search runs strictly inside chronological inner-validation folds.")
      ),

      bslib::nav_panel(
        "Limitations & Data Integrity",
        tags$ul(
          tags$li(tags$strong("2025 CPI Rebasing Discontinuity: "), "NBS transitioned from 2009 = 100 to 2024 = 100 (COICOP 2018) in Jan 2025 (-7.19 pp headline break). Primary evaluation isolates the consistent 2010–2024 base."),
          tags$li(tags$strong("PMS Retail Price Coverage: "), "Official downloadable NBS Catalog 157 Excel sheets span Nov 2023 – May 2026 (29 months). Zero pre-2023 values are fabricated; local CSV/Excel import is supported."),
          tags$li(tags$strong("Unemployment Frequency: "), "World Bank / ILOSTAT / NBS unemployment is strictly annual (2000–2025) and is never artificially interpolated into monthly observations."),
          tags$li(tags$strong("Food Inflation Target Leakage: "), "Because Food CPI comprises >50% of Headline CPI, Food Inflation is excluded from primary Headline ML models and evaluated via a dedicated Core Inflation experiment and leakage audit."),
          tags$li(tags$strong("Predictive vs. Causal Inference: "), "SHAP attributions, Granger tests, and scenario projections measure predictive sensitivity, not structural causal effects.")
        )
      ),

      bslib::nav_panel(
        "Key References",
        tags$ol(
          tags$li("Yakubu, N., Abdulrahman, H. R., Abubakar, A., & Babando, I. A. (2025). Modeling and Forecasting Inflation Dynamics in Nigeria: A Time Series Approach. International Journal of Development Mathematics, 2(4), 75–85. DOI: 10.62054/ijdm/0204.04."),
          tags$li("Box, G. E. P., Jenkins, G. M., Reinsel, G. C., & Ljung, G. M. (2015). Time Series Analysis: Forecasting and Control (5th ed.). Wiley."),
          tags$li("Hyndman, R. J., & Koehler, A. B. (2006). Another look at measures of forecast accuracy. International Journal of Forecasting, 22(4), 679–688."),
          tags$li("Diebold, F. X., & Mariano, R. S. (1995). Comparing predictive accuracy. Journal of Business & Economic Statistics, 13(3), 253–263."),
          tags$li("Johansen, S. (1991). Estimation and hypothesis testing of cointegration vectors in Gaussian vector autoregressive models. Econometrica, 59(6), 1551–1580."),
          tags$li("Medeiros, M. C., Vasconcelos, G. F. R., Veiga, Á., & Zilberman, E. (2021). Forecasting inflation in a data-rich environment: The benefits of machine learning methods. JBES, 39(1), 98–119."),
          tags$li("Lundberg, S. M., & Lee, S.-I. (2017). A unified approach to interpreting model predictions (SHAP). NeurIPS 30.")
        )
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # SECTION J: ABOUT
  # ----------------------------------------------------------------------------
  bslib::nav_panel(
    title = "About",
    icon = icon("user-graduate"),
    sec_header("Researcher Profile & Academic Provenance", "Nigeria Inflation Forecasting 2.0"),

    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header("Principal Researcher"),
        bslib::card_body(
          tags$h4("Habeeb Remilekun Abdulrahman"),
          tags$p(tags$strong("B.Tech Statistics"), " — Department of Statistics, Faculty of Physical Sciences, Modibbo Adama University, Yola, Adamawa State, Nigeria."),
          tags$p("Research interests span Computational Statistics, Multivariate Econometrics, Time Series Forecasting, Machine Learning Interpretability, Macroeconomic Policy Analytics, and Reproducible Statistical Software Engineering in R and Python."),
          tags$hr(),
          tags$h6("Project & Publication Links", style = "font-weight:600;"),
          tags$ul(
            tags$li(tags$strong("Published Journal Article (IJDM 2025): "),
                    tags$a(href = "https://doi.org/10.62054/ijdm/0204.04", target = "_blank", "https://doi.org/10.62054/ijdm/0204.04")),
            tags$li(tags$strong("Original Undergraduate Repository (v1.0): "),
                    tags$a(href = "https://github.com/truthman25/MY-UG-Inflation-Project", target = "_blank", "github.com/truthman25/MY-UG-Inflation-Project")),
            tags$li(tags$strong("Original Live Shiny App (v1.0): "),
                    tags$a(href = "https://habeebabdulrahman-nigeria-inflation-forecasting.share.connect.posit.cloud/", target = "_blank", "Posit Connect Cloud (v1.0)")),
            tags$li(tags$strong("Extended Research Repository (v2.0): "),
                    tags$a(href = "https://github.com/truthman25/nigeria-inflation-forecasting-ml", target = "_blank", "github.com/truthman25/nigeria-inflation-forecasting-ml")),
            tags$li(tags$strong("Live Interactive Platform (v2.0): "),
                    tags$a(href = "https://01a2bb9b-269b-ed53-6c9e-a9ac00faaf4e.share.connect.posit.cloud/", target = "_blank", "Posit Connect Cloud (v2.0)"))
          )
        )
      ),
      bslib::card(
        bslib::card_header("Cite the Original Published Study"),
        bslib::card_body(
          tags$h6("APA 7th Edition", style = "font-weight:600;"),
          tags$div(
            class = "citation-block",
            "Yakubu, N., Abdulrahman, H. R., Abubakar, A., & Babando, I. A. (2025). Modeling and Forecasting Inflation Dynamics in Nigeria: A Time Series Approach. International Journal of Development Mathematics, 2(4), 75-85. https://doi.org/10.62054/ijdm/0204.04"
          ),
          tags$h6("BibTeX", class = "mt-3", style = "font-weight:600;"),
          tags$div(
            class = "citation-block",
            "@article{yakubu2025modeling,\n  title   = {Modeling and Forecasting Inflation Dynamics in Nigeria: A Time Series Approach},\n  author  = {Yakubu, Nasiru and Abdulrahman, Habeeb R. and Abubakar, Adamu and Babando, Ikrimat A.},\n  journal = {International Journal of Development Mathematics},\n  volume  = {2},\n  number  = {4},\n  pages   = {075--085},\n  year    = {2025},\n  doi     = {10.62054/ijdm/0204.04}\n}"
          )
        )
      )
    ),
    tags$div(
      class = "app-footer",
      "Nigeria Inflation Intelligence and Forecasting Platform (v2.0) · Built with R Shiny, bslib, Plotly, forecast, vars, urca, ranger, xgboost, glmnet, kernlab & Python SHAP · MIT License"
    )
  )
)

# ==============================================================================
# SERVER LOGIC
# ==============================================================================
server <- function(input, output, session) {

  # --- SECTION A: OVERVIEW ---
  output$ov_inflation_plot <- renderPlotly({
    req(nrow(PANEL_FULL) > 0)
    plot_inflation_overview(PANEL_FULL)
  })

  output$ov_cv_table <- renderDT({
    req(nrow(CV_OVERALL) > 0)
    DT::datatable(
      clean_dt_names(CV_OVERALL |> dplyr::select(Model, Model_Family, MAE, RMSE, MASE, sMAPE)),
      options = list(pageLength = 10, dom = "t", ordering = TRUE, scrollX = TRUE),
      rownames = FALSE
    ) |>
      DT::formatRound(c("MAE", "RMSE", "MASE"), 3) |>
      DT::formatRound("sMAPE", 2)
  })

  output$ov_forecast_highlights_plot <- renderPlotly({
    req(nrow(LIVE_FORECASTS) > 0, nrow(PANEL_FULL) > 0)
    hist_tail <- utils::tail(dplyr::filter(PANEL_FULL, !is.na(headline_inflation)), 36)
    p <- plotly::plot_ly() |>
      plotly::add_lines(
        data = hist_tail, x = ~Date, y = ~headline_inflation,
        name = "Observed Historical", line = list(color = "#0F172A", width = 2.8)
      )
    for (m in unique(LIVE_FORECASTS$Model)) {
      sub <- dplyr::filter(LIVE_FORECASTS, Model == m) |> dplyr::arrange(Date)
      p <- p |>
        plotly::add_trace(
          data = sub, x = ~Date, y = ~Point_Forecast,
          type = "scatter", mode = if (nrow(sub) <= 4) "markers+lines" else "lines",
          name = m, line = list(width = 1.9, dash = "dot")
        )
    }
    apply_clean_layout(p, "Live 12-Month Multi-Model Forecast Comparison", NULL, "Headline Inflation (%)")
  })

  # --- SECTION B: DATA EXPLORER ---
  user_uploaded_df <- reactiveVal(NULL)

  observeEvent(input$de_upload_file, {
    req(input$de_upload_file)
    res <- tryCatch(
      import_user_macro_file(input$de_upload_file$datapath, target_name = "user_custom_series"),
      error = function(e) e
    )
    if (inherits(res, "error")) {
      user_uploaded_df(NULL)
      output$de_upload_status <- renderUI(tags$div(class = "text-danger mt-1", style = "font-size:0.8rem;", res$message))
    } else {
      user_uploaded_df(res)
      output$de_upload_status <- renderUI(tags$div(class = "text-success mt-1", style = "font-size:0.8rem;",
                                                   sprintf("Loaded %d monthly observations (%s to %s).", nrow(res), min(res$Date), max(res$Date))))
    }
  })

  filtered_panel <- reactive({
    req(nrow(PANEL_FULL) > 0, input$de_dates)
    df <- PANEL_FULL |>
      dplyr::filter(Date >= as.Date(input$de_dates[1]), Date <= as.Date(input$de_dates[2]))
    u <- user_uploaded_df()
    if (!is.null(u)) {
      df <- dplyr::left_join(df, u, by = "Date")
    }
    df
  })

  output$de_compare_plot <- renderPlotly({
    df <- filtered_panel()
    req(nrow(df) > 2, input$de_var %in% names(df))
    lbl <- unname(MACRO_LABELS[input$de_var])
    plot_macro_comparison(df, input$de_var, lbl)
  })

  output$de_data_table <- renderDT({
    df <- filtered_panel() |>
      dplyr::select(dplyr::any_of(c(
        "Date", "headline_inflation", "food_inflation", "core_inflation",
        "fx_ngn_usd", "m2_ngn_bn", "m2_yoy_pct", "mpr_pct", "bonny_light_usd",
        "reserves_usd_bn", "pms_price_ngn", "cpi_rebased_2025", "user_custom_series"
      )))
    DT::datatable(df, options = list(pageLength = 12, scrollX = TRUE), rownames = FALSE) |>
      DT::formatRound(setdiff(names(df), c("Date", "cpi_rebased_2025")), 2)
  })

  output$de_coverage_table <- renderDT({
    DT::datatable(COVERAGE_AUDIT, options = list(pageLength = 15, scrollX = TRUE, dom = "t"), rownames = FALSE)
  })
  output$de_rebasing_table <- renderDT({
    DT::datatable(REBASING_AUDIT, options = list(pageLength = 12, dom = "t", scrollX = TRUE), rownames = FALSE) |>
      DT::formatRound(intersect(c("headline_inflation", "headline_mom_pp", "food_inflation", "core_inflation"), names(REBASING_AUDIT)), 2)
  })
  output$de_orig_align_table <- renderDT({
    DT::datatable(ORIG_ALIGN_AUDIT, options = list(dom = "t"), rownames = FALSE)
  })
  output$de_unemp_table <- renderDT({
    DT::datatable(UNEMP_ANNUAL |> dplyr::arrange(dplyr::desc(Year)), options = list(pageLength = 8, dom = "tp"), rownames = FALSE) |>
      DT::formatRound("unemployment_rate_pct", 2)
  })
  output$de_outliers_table <- renderDT({
    DT::datatable(OUTLIERS_AUDIT, options = list(pageLength = 12, scrollX = TRUE), rownames = FALSE)
  })

  output$dl_full_panel <- downloadHandler(
    filename = function() "nigeria_macro_monthly_2010_2026.csv",
    content = function(file) readr::write_csv(PANEL_FULL, file)
  )
  output$dl_base_panel <- downloadHandler(
    filename = function() "nigeria_macro_monthly_pre2025_base_2010_2024.csv",
    content = function(file) readr::write_csv(PANEL_BASE, file)
  )
  output$dl_unemp_ann <- downloadHandler(
    filename = function() "nigeria_unemployment_annual.csv",
    content = function(file) readr::write_csv(UNEMP_ANNUAL, file)
  )

  # --- SECTION C: EXPLORATORY ANALYSIS ---
  output$eda_cor_heatmap <- renderPlotly({
    req(nrow(PANEL_BASE) > 0)
    cols <- c("headline_inflation", "food_inflation", "core_inflation",
              "fx_ngn_usd", "fx_ngn_usd_yoy_pct", "m2_yoy_pct", "mpr_pct",
              "bonny_light_usd", "reserves_usd_bn")
    mat <- compute_correlation_matrix(PANEL_BASE, cols, method = input$eda_cor_method)
    plot_correlation_heatmap(mat)
  })

  output$eda_leadlag_plot <- renderPlotly({
    req(nrow(LEAD_LAG_TBL) > 0)
    p <- plotly::plot_ly(
      LEAD_LAG_TBL, x = ~Lag_Months, y = ~Correlation, color = ~Variable,
      type = "scatter", mode = "lines+markers", line = list(width = 2.1)
    )
    apply_clean_layout(p, "Lead-Lag Correlation (Driver at t - k vs. Inflation at t)", "Lead Lag k (Months)", "Pearson Correlation (r)")
  })

  output$eda_decomp_plot <- renderPlotly({
    df_use <- if (input$eda_decomp_sample == "base") PANEL_BASE else PANEL_FULL
    req(nrow(df_use) >= 25)
    dec <- decompose_inflation_series(df_use, target_col = input$eda_decomp_series, method = input$eda_decomp_method)
    plot_decomposition_plotly(dec)
  })

  output$eda_stationarity_table <- renderDT({
    DT::datatable(STATIONARITY_TBL, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })

  sb_active <- reactive({
    if (input$eda_sb_sample == "full") SB_FULL else SB_BASE
  })

  output$eda_sb_plot <- renderPlotly({
    sb <- sb_active()
    req(!is.null(sb), isTRUE(sb$success))
    plot_structural_breaks(sb)
  })
  output$eda_sb_breaks_table <- renderDT({
    sb <- sb_active()
    req(!is.null(sb))
    DT::datatable(sb$break_table, options = list(dom = "t", scrollX = TRUE), rownames = FALSE)
  })
  output$eda_sb_regimes_table <- renderDT({
    sb <- sb_active()
    req(!is.null(sb))
    DT::datatable(sb$regime_table, options = list(dom = "t", scrollX = TRUE), rownames = FALSE)
  })

  # --- SECTION D: MODEL LABORATORY ---
  lab_result <- eventReactive(input$lab_fit_btn, {
    df_s <- if (input$lab_sample == "base") {
      PANEL_BASE
    } else if (input$lab_sample == "orig") {
      dplyr::filter(PANEL_BASE, Date >= as.Date("2015-01-01"), Date <= as.Date("2024-05-01"))
    } else {
      PANEL_FULL |> tidyr::drop_na(headline_inflation, fx_ngn_usd_mom_pct, m2_yoy_pct, mpr_pct, bonny_light_mom_pct, reserves_usd_bn_mom_pct)
    }

    y_ts <- stats::ts(
      df_s$headline_inflation,
      start = c(lubridate::year(min(df_s$Date)), lubridate::month(min(df_s$Date))),
      frequency = 12
    )

    if (input$lab_model_type == "bench") {
      fit <- fit_benchmark_sarima(y_ts)
      list(
        type = "arima", status = paste("Fitted Historical Benchmark:", fit$spec),
        fit_tbl = fit$fit_stats, diag_tbl = fit$diagnostics$table,
        detail_tbl = extract_arima_coefs(fit$model), resid = fit$diagnostics$residuals, dates = df_s$Date
      )
    } else if (input$lab_model_type == "manual_sarima") {
      res <- fit_manual_sarima(y_ts, c(input$lab_p, input$lab_d, input$lab_q), c(input$lab_P, input$lab_D, input$lab_Q))
      if (!isTRUE(res$success)) {
        list(type = "error", status = res$message, fit_tbl = tibble::tibble(), diag_tbl = tibble::tibble(), detail_tbl = tibble::tibble())
      } else {
        list(
          type = "arima", status = paste(res$spec, "—", res$message),
          fit_tbl = res$fit_stats, diag_tbl = res$diagnostics$table,
          detail_tbl = extract_arima_coefs(res$model), resid = res$diagnostics$residuals, dates = df_s$Date
        )
      }
    } else if (input$lab_model_type == "sarimax") {
      xregs <- input$lab_xregs
      if (length(xregs) == 0) {
        return(list(type = "error", status = "Select at least one exogenous regressor for SARIMAX.", fit_tbl = tibble::tibble(), diag_tbl = tibble::tibble(), detail_tbl = tibble::tibble()))
      }
      fit <- fit_sarimax_model(df_s, "headline_inflation", xregs, ic = "aicc")
      list(
        type = "arima", status = paste("Fitted SARIMAX:", fit$spec, "with", length(fit$xreg_cols), "standardized macro regressors."),
        fit_tbl = fit$fit_stats, diag_tbl = fit$diagnostics$table,
        detail_tbl = fit$coefs, resid = fit$diagnostics$residuals, dates = fit$train_dates
      )
    } else if (input$lab_model_type == "var") {
      cols <- unique(c("headline_inflation", input$lab_var_cols))
      if (length(cols) < 2) {
        return(list(type = "error", status = "Select at least one macro variable for VAR.", fit_tbl = tibble::tibble(), diag_tbl = tibble::tibble(), detail_tbl = tibble::tibble()))
      }
      fit <- fit_var_model(df_s, cols, difference = TRUE, lag_max = 6L, ic = input$lab_var_ic)
      irf_df <- compute_var_irf(fit, impulse = cols[2], n_ahead = 12L, runs = 60L)
      list(
        type = "var", status = paste("Fitted", fit$model_name, "| Stable:", fit$is_stable, sprintf("(max root = %.4f)", fit$max_root)),
        fit_tbl = fit$lag_selection, diag_tbl = fit$diagnostics,
        detail_tbl = fit$granger_causality, irf_df = irf_df
      )
    } else {
      cols <- unique(c("headline_inflation", input$lab_var_cols))
      fit <- fit_vecm_model(df_s, cols, lag_max = 6L, ecdet = "const")
      list(
        type = "vecm", status = fit$message,
        fit_tbl = if (!is.null(fit$johansen$trace_table)) fit$johansen$trace_table else tibble::tibble(),
        diag_tbl = if (!is.null(fit$johansen$eigen_table)) fit$johansen$eigen_table else tibble::tibble(),
        detail_tbl = if (isTRUE(fit$eligible)) fit$cointegrating_vector else tibble::tibble(Note = fit$message)
      )
    }
  }, ignoreNULL = FALSE)

  output$lab_status_banner <- renderUI({
    r <- lab_result()
    cls <- if (identical(r$type, "error")) "disclaimer-banner" else "callout-box"
    tags$div(class = cls, tags$strong("Model Laboratory Status: "), r$status)
  })
  output$lab_fit_table <- renderDT({
    DT::datatable(clean_dt_names(lab_result()$fit_tbl), options = list(dom = "t", scrollX = TRUE), rownames = FALSE)
  })
  output$lab_diag_table <- renderDT({
    DT::datatable(clean_dt_names(lab_result()$diag_tbl), options = list(dom = "t", scrollX = TRUE), rownames = FALSE)
  })
  output$lab_detail_table <- renderDT({
    DT::datatable(clean_dt_names(lab_result()$detail_tbl), options = list(pageLength = 12, scrollX = TRUE), rownames = FALSE)
  })
  output$lab_diag_plot <- renderPlotly({
    r <- lab_result()
    if (identical(r$type, "arima") && !is.null(r$resid)) {
      res_df <- tibble::tibble(Index = seq_along(r$resid), Residual = r$resid)
      p <- plotly::plot_ly(res_df, x = ~Index, y = ~Residual, type = "scatter", mode = "lines+markers",
                           line = list(color = "#0F766E", width = 1.6), marker = list(size = 4)) |>
        plotly::layout(shapes = list(list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = 0, y1 = 0,
                                          line = list(color = "#DC2626", dash = "dash"))))
      apply_clean_layout(p, "In-Sample Model Residuals Over Time", "Observation Index", "Residual (pp)", show_legend = FALSE)
    } else if (identical(r$type, "var") && !is.null(r$irf_df)) {
      irf <- r$irf_df
      p <- plotly::plot_ly(irf, x = ~Horizon) |>
        plotly::add_ribbons(ymin = ~Lower_95, ymax = ~Upper_95, name = "95% Bootstrap Band",
                            fillcolor = "rgba(15, 118, 110, 0.18)", line = list(color = "transparent")) |>
        plotly::add_lines(y = ~Effect, name = "IRF Point Estimate", line = list(color = "#0F766E", width = 2.4))
      apply_clean_layout(p, paste("Orthogonalized IRF: Shock to", irf$Impulse[1], "→ Headline Inflation"), "Months After Shock", "Response (pp)")
    } else {
      plotly::plot_ly() |>
        plotly::layout(annotations = list(list(text = "Johansen Cointegration & VECM vectors displayed in tables above.", showarrow = FALSE)))
    }
  })

  # --- SECTION E: FORECASTING CENTRE ---
  active_fc_source <- reactive({
    if (input$fc_regime == "live") LIVE_FORECASTS else BASE_FORECASTS
  })

  observe({
    fc_all <- active_fc_source()
    req(nrow(fc_all) > 0)
    mods <- unique(fc_all$Model)
    updateSelectInput(session, "fc_model", choices = mods, selected = mods[1])
  })

  active_fc_filtered <- reactive({
    fc_all <- active_fc_source()
    req(nrow(fc_all) > 0, input$fc_model)
    dplyr::filter(fc_all, Model == input$fc_model, Horizon <= as.integer(input$fc_horizon)) |>
      dplyr::arrange(Horizon)
  })

  output$fc_fan_plot <- renderPlotly({
    fc_df <- active_fc_filtered()
    hist_df <- if (input$fc_regime == "live") PANEL_FULL else PANEL_BASE
    req(nrow(fc_df) > 0)
    plot_forecast_fan(
      hist_df, fc_df, target_col = "headline_inflation",
      show_pi = isTRUE(input$fc_show_pi),
      title = sprintf("%s — %d-Month Forecast", input$fc_model, max(fc_df$Horizon))
    )
  })

  output$fc_table <- renderDT({
    fc_df <- active_fc_filtered() |>
      dplyr::select(Date, Horizon, Point_Forecast, Lo_80, Hi_80, Lo_95, Hi_95)
    DT::datatable(clean_dt_names(fc_df), options = list(pageLength = 12, dom = "t", scrollX = TRUE), rownames = FALSE) |>
      DT::formatRound(c("Point Forecast", "Lo 80", "Hi 80", "Lo 95", "Hi 95"), 2)
  })

  output$fc_holdout_plot <- renderPlotly({
    req(nrow(HOLDOUT_PREDS) > 0)
    top4 <- HOLDOUT_METRICS |> dplyr::slice_head(n = 4) |> dplyr::pull(Model)
    plot_holdout_actual_vs_pred(HOLDOUT_PREDS, unique(c("Benchmark SARIMA(3,2,2)(0,0,2)[12]", top4)))
  })

  output$dl_fc_csv <- downloadHandler(
    filename = function() paste0("nigeria_inflation_forecast_", gsub("[^A-Za-z0-9]+", "_", input$fc_model), ".csv"),
    content = function(file) readr::write_csv(active_fc_filtered(), file)
  )
  output$dl_all_fc_csv <- downloadHandler(
    filename = function() paste0("nigeria_inflation_all_models_", input$fc_regime, ".csv"),
    content = function(file) readr::write_csv(active_fc_source(), file)
  )

  # --- SECTION F: MODEL COMPARISON ---
  active_mc_data <- reactive({
    switch(
      input$mc_experiment,
      cv_headline = if (input$mc_horizon == "all") CV_OVERALL else dplyr::filter(CV_BY_H, Horizon == as.integer(input$mc_horizon)),
      holdout_2024 = HOLDOUT_METRICS,
      cv_core = if (input$mc_horizon == "all") CORE_CV_OVERALL else dplyr::filter(CORE_CV_BY_H, Horizon == as.integer(input$mc_horizon)),
      py_holdout = {
        df <- PY_ML_METRICS |> dplyr::mutate(Model_Family = "Machine Learning (Python)")
        if (input$mc_horizon != "all") dplyr::filter(df, Horizon == as.integer(input$mc_horizon)) else {
          df |> dplyr::group_by(Model, Model_Family) |>
            dplyr::summarise(N_Eval = sum(N_Eval), MAE = mean(MAE), RMSE = mean(RMSE), MASE = mean(MASE), sMAPE = mean(sMAPE), MAPE = mean(MAPE), .groups = "drop")
        }
      }
    )
  })

  output$mc_winner_callout <- renderUI({
    df <- active_mc_data()
    req(nrow(df) > 0, input$mc_metric %in% names(df))
    best <- df |> dplyr::filter(!is.na(.data[[input$mc_metric]])) |> dplyr::arrange(.data[[input$mc_metric]]) |> dplyr::slice(1)
    tags$div(
      class = "callout-box",
      tags$strong("Empirically Best-Performing Model (Strictly Out-of-Sample): "),
      tags$strong(best$Model), sprintf(" (%s)", best$Model_Family), " achieved the lowest ",
      tags$strong(input$mc_metric), sprintf(" = %.3f", best[[input$mc_metric]]),
      sprintf(" (MAE = %.3f, RMSE = %.3f, sMAPE = %.2f%%).", best$MAE, best$RMSE, best$sMAPE)
    )
  })

  output$mc_bar_plot <- renderPlotly({
    df <- active_mc_data()
    req(nrow(df) > 0)
    h_arg <- if (input$mc_horizon == "all" || input$mc_experiment == "holdout_2024") NULL else as.integer(input$mc_horizon)
    plot_model_comparison_bar(df, metric = input$mc_metric, horizon_filter = h_arg)
  })

  output$mc_horizon_plot <- renderPlotly({
    df_h <- if (input$mc_experiment == "cv_core") CORE_CV_BY_H else if (input$mc_experiment == "py_holdout") PY_ML_METRICS else CV_BY_H
    req(nrow(df_h) > 0)
    plot_horizon_degradation(df_h, metric = input$mc_metric)
  })

  output$mc_metrics_table <- renderDT({
    df <- active_mc_data() |> dplyr::arrange(.data[[input$mc_metric]])
    DT::datatable(df, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE) |>
      DT::formatRound(intersect(c("MAE", "RMSE", "MASE", "ME"), names(df)), 3) |>
      DT::formatRound(intersect(c("sMAPE", "MAPE"), names(df)), 2)
  })

  output$mc_dm_table <- renderDT({
    DT::datatable(CV_DM_TESTS, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })

  output$mc_food_audit_table <- renderDT({
    DT::datatable(FOOD_AUDIT_TBL, options = list(pageLength = 10, dom = "t", scrollX = TRUE), rownames = FALSE)
  })

  # --- SECTION G: MODEL INTERPRETATION ---
  shap_global_h <- reactive({
    safe_read_csv(file.path("results", "tables", sprintf("shap_global_importance_h%s.csv", input$mi_horizon)))
  })
  shap_obs_h <- reactive({
    safe_read_csv(file.path("results", "tables", sprintf("shap_observations_h%s.csv", input$mi_horizon)))
  })
  pdp_h <- reactive({
    safe_read_csv(file.path("results", "tables", sprintf("pdp_profiles_h%s.csv", input$mi_horizon)))
  })

  output$mi_shap_bar <- renderPlotly({
    df <- shap_global_h()
    req(nrow(df) > 0)
    plot_shap_bar(df, model_name = input$mi_model, top_n = 14L)
  })

  output$mi_shap_beeswarm <- renderPlotly({
    df <- shap_obs_h()
    req(nrow(df) > 0)
    plot_shap_beeswarm(df, model_name = input$mi_model, top_n = 12L)
  })

  output$mi_pdp_plot <- renderPlotly({
    df <- pdp_h()
    req(nrow(df) > 0)
    plot_pdp_curve(df, feature_name = input$mi_pdp_feature)
  })

  output$mi_r_xgb_tbl <- renderDT({
    df <- dplyr::filter(R_XGB_IMP, Horizon == as.integer(input$mi_horizon)) |> dplyr::slice_head(n = 12)
    DT::datatable(df, options = list(pageLength = 8, dom = "tp", scrollX = TRUE), rownames = FALSE) |>
      DT::formatRound(intersect(c("Importance", "Cover", "Frequency"), names(df)), 4)
  })
  output$mi_r_rf_tbl <- renderDT({
    df <- dplyr::filter(R_RF_IMP, Horizon == as.integer(input$mi_horizon)) |> dplyr::slice_head(n = 12)
    DT::datatable(df, options = list(pageLength = 8, dom = "tp", scrollX = TRUE), rownames = FALSE) |>
      DT::formatRound("Importance", 4)
  })
  output$mi_r_enet_tbl <- renderDT({
    df <- dplyr::filter(R_ENET_COEFS, Horizon == as.integer(input$mi_horizon))
    DT::datatable(df, options = list(pageLength = 8, dom = "tp", scrollX = TRUE), rownames = FALSE) |>
      DT::formatRound("Coefficient", 4)
  })
  output$mi_local_shap_tbl <- renderDT({
    df <- dplyr::filter(SHAP_LOCAL_TBL, Horizon == as.integer(input$mi_horizon))
    DT::datatable(df, options = list(pageLength = 10, dom = "t", scrollX = TRUE), rownames = FALSE)
  })

  # --- SECTION H: SCENARIO ANALYSIS ---
  scen_reactive <- reactive({
    req(!is.null(FITTED_ECON), !is.null(FITTED_ECON$sarimax_live))
    run_macro_scenario_analysis(
      sarimax_obj = FITTED_ECON$sarimax_live,
      h = as.integer(input$sc_h),
      custom_fx_pct = input$sc_fx,
      custom_pms_pct = input$sc_pms,
      custom_oil_pct = input$sc_oil,
      custom_mpr_pp = input$sc_mpr
    )
  })

  output$sc_plot <- renderPlotly({
    sc <- scen_reactive()
    plot_scenario_projections(sc$projections_df, PANEL_FULL)
  })

  output$sc_summary_table <- renderDT({
    sc <- scen_reactive()
    DT::datatable(sc$assumptions_table, options = list(dom = "t", scrollX = TRUE), rownames = FALSE)
  })

  output$dl_scen_csv <- downloadHandler(
    filename = function() "nigeria_inflation_scenario_projections.csv",
    content = function(file) readr::write_csv(scen_reactive()$projections_df, file)
  )
}

shinyApp(ui = ui, server = server)
