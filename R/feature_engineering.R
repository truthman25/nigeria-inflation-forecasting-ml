# ==============================================================================
# R/feature_engineering.R
# Strict zero-leakage feature engineering for multi-horizon monthly inflation
# forecasting (h = 1, 3, 6, 12 months ahead).
#
# CRITICAL LEAKAGE GUARANTEES:
#   1. Every predictor feature at row index t uses ONLY information observed
#      at or before month t (trailing lags, trailing rolling statistics).
#   2. Direct horizon-h target is defined as y_{t+h} (and target change
#      delta_h = y_{t+h} - y_t), paired strictly with predictors at time t.
#   3. Food inflation is EXCLUDED from the primary Headline inflation predictor
#      set to eliminate CPI-component target leakage; separate Core inflation
#      and Food-lag sensitivity feature sets are explicitly supported.
#   4. Standardization / scaling parameters are NEVER computed globally here;
#      each ML model fits scalers strictly inside each chronological training fold.
# ==============================================================================

#' Helper: Trailing Rolling Mean Ending at Time t (Zero Future Leakage)
#'
#' @param x Numeric vector.
#' @param k Window width in months.
#' @return Numeric vector aligned right (uses t-k+1 .. t).
roll_mean_right <- function(x, k) {
  as.numeric(zoo::rollapplyr(x, width = k, FUN = function(z) if (all(is.na(z))) NA_real_ else mean(z, na.rm = TRUE), fill = NA, partial = FALSE))
}

#' Helper: Trailing Rolling Standard Deviation Ending at Time t
#'
#' @param x Numeric vector.
#' @param k Window width in months.
#' @return Numeric vector aligned right.
roll_sd_right <- function(x, k) {
  as.numeric(zoo::rollapplyr(x, width = k, FUN = function(z) if (sum(!is.na(z)) < 2) NA_real_ else stats::sd(z, na.rm = TRUE), fill = NA, partial = FALSE))
}

#' Engineer Lagged Macroeconomic & Time-Series Features (Time-t Information Set)
#'
#' Constructs predictors observed up to and including month \eqn{t} for forecasting
#' inflation at \eqn{t + h}. Explicitly separates Headline-safe macroeconomic
#' predictors from Food inflation predictors.
#'
#' @param df Processed monthly panel ordered chronologically by \code{Date}.
#' @param target_col Name of inflation series being modeled (\code{"headline_inflation"}
#'   or \code{"core_inflation"}).
#' @param include_food_lags Logical; if TRUE, adds lagged food inflation and
#'   food-core spread (appropriate for Core inflation spillover experiments or
#'   explicit leakage sensitivity audits; FALSE by default for Headline modeling).
#' @param include_pms Logical; if TRUE and PMS coverage is sufficient, includes
#'   PMS petrol price changes (note: official NBS Catalog 157 starts Nov 2023).
#' @return Tibble containing \code{Date}, \code{target_level}, engineered
#'   predictor columns, and attribute \code{feature_cols}.
engineer_macro_features <- function(df,
                                    target_col = c("headline_inflation", "core_inflation"),
                                    include_food_lags = FALSE,
                                    include_pms = FALSE) {
  target_col <- match.arg(target_col)
  df <- dplyr::arrange(df, Date)

  y <- df[[target_col]]

  # Build oil price column: prefer CBN Bonny Light (complete 2006-2026) and also keep Brent if available
  oil_price <- df$bonny_light_usd
  oil_mom   <- df$bonny_light_mom_pct
  oil_yoy   <- df$bonny_light_yoy_pct

  feat <- tibble::tibble(
    Date = df$Date,
    Year = df$Year,
    Month = df$Month,
    cpi_rebased_2025 = df$cpi_rebased_2025,
    target_level = y,

    # --- 1. Target Inflation Autoregressive Lags & Momentum (observed at <= t) ---
    inf_lag0 = y,
    inf_lag1 = dplyr::lag(y, 1L),
    inf_lag2 = dplyr::lag(y, 2L),
    inf_lag3 = dplyr::lag(y, 3L),
    inf_lag6 = dplyr::lag(y, 6L),
    inf_lag12 = dplyr::lag(y, 12L),
    inf_mom_diff1 = y - dplyr::lag(y, 1L),
    inf_mom_diff3 = y - dplyr::lag(y, 3L),
    inf_yoy_diff12 = y - dplyr::lag(y, 12L),
    inf_accel = (y - dplyr::lag(y, 1L)) - (dplyr::lag(y, 1L) - dplyr::lag(y, 2L)),

    # --- 2. Trailing Rolling Moments (Strictly Right-Aligned) ---
    inf_roll_mean_3 = roll_mean_right(y, 3L),
    inf_roll_mean_6 = roll_mean_right(y, 6L),
    inf_roll_mean_12 = roll_mean_right(y, 12L),
    inf_roll_sd_3 = roll_sd_right(y, 3L),
    inf_roll_sd_6 = roll_sd_right(y, 6L),
    inf_roll_sd_12 = roll_sd_right(y, 12L),
    inf_dev_from_12m = y - roll_mean_right(y, 12L),

    # --- 3. Exchange Rate (NGN/USD) Dynamics & Lags ---
    fx_mom_pct = df$fx_ngn_usd_mom_pct,
    fx_mom_lag1 = dplyr::lag(df$fx_ngn_usd_mom_pct, 1L),
    fx_mom_lag3 = dplyr::lag(df$fx_ngn_usd_mom_pct, 3L),
    fx_yoy_pct = df$fx_ngn_usd_yoy_pct,
    fx_yoy_lag3 = dplyr::lag(df$fx_ngn_usd_yoy_pct, 3L),
    fx_roll_mean_3m_mom = roll_mean_right(df$fx_ngn_usd_mom_pct, 3L),
    fx_roll_sd_6m_mom = roll_sd_right(df$fx_ngn_usd_mom_pct, 6L),

    # --- 4. Broad Money Supply (M2) Growth & Monetary Transmission Lags ---
    m2_mom_pct = df$m2_mom_pct,
    m2_yoy_pct = df$m2_yoy_pct,
    m2_yoy_lag3 = dplyr::lag(df$m2_yoy_pct, 3L),
    m2_yoy_lag6 = dplyr::lag(df$m2_yoy_pct, 6L),
    m2_roll_mean_6m_yoy = roll_mean_right(df$m2_yoy_pct, 6L),

    # --- 5. Monetary Policy Rate (MPR) & Real Policy Stance ---
    mpr_pct = df$mpr_pct,
    mpr_mom_pp = df$mpr_mom_pp,
    mpr_change_3m_pp = df$mpr_pct - dplyr::lag(df$mpr_pct, 3L),
    mpr_yoy_pp = df$mpr_yoy_pp,
    real_mpr_proxy = df$mpr_pct - y,
    tbill_rate_pct = df$tbill_rate_pct,

    # --- 6. Crude Oil Prices (Bonny Light USD/bbl) & Volatility ---
    oil_mom_pct = oil_mom,
    oil_yoy_pct = oil_yoy,
    oil_yoy_lag3 = dplyr::lag(oil_yoy, 3L),
    oil_roll_sd_6m_mom = roll_sd_right(oil_mom, 6L),

    # --- 7. External / Foreign Reserves (USD Billions) ---
    reserves_usd_bn = df$reserves_usd_bn,
    reserves_mom_pct = df$reserves_usd_bn_mom_pct,
    reserves_yoy_pct = df$reserves_usd_bn_yoy_pct,
    reserves_yoy_lag3 = dplyr::lag(df$reserves_usd_bn_yoy_pct, 3L),

    # --- 8. Cyclical Calendar Seasonality ---
    month_sin = sin(2 * pi * df$Month / 12),
    month_cos = cos(2 * pi * df$Month / 12),

    # --- 9. Economically Grounded Interaction Terms ---
    fx_x_m2_pressure = (df$fx_ngn_usd_yoy_pct / 100) * (df$m2_yoy_pct / 100),
    fx_x_oil_terms = (df$fx_ngn_usd_yoy_pct / 100) * (oil_yoy / 100),
    mpr_x_m2_stance = (df$mpr_pct / 100) * (df$m2_yoy_pct / 100)
  )

  if (isTRUE(include_food_lags) && "food_inflation" %in% names(df)) {
    feat <- feat |>
      dplyr::mutate(
        food_inf_lag0 = df$food_inflation,
        food_inf_lag1 = dplyr::lag(df$food_inflation, 1L),
        food_inf_mom_pp = df$food_mom_pp,
        food_core_spread_pp = df$food_core_spread_pp
      )
  }

  if (isTRUE(include_pms) && "pms_price_ngn" %in% names(df)) {
    feat <- feat |>
      dplyr::mutate(
        pms_price_ngn = df$pms_price_ngn,
        pms_mom_pct = df$pms_mom_pct,
        pms_yoy_pct = df$pms_yoy_pct
      )
  }

  meta_cols <- c("Date", "Year", "Month", "cpi_rebased_2025", "target_level")
  feature_cols <- setdiff(names(feat), meta_cols)
  attr(feat, "feature_cols") <- feature_cols
  attr(feat, "target_col") <- target_col
  feat
}

#' Create Direct Horizon-h Supervised Dataset (Zero Look-Ahead Bias)
#'
#' Pairs information set \eqn{\mathcal{F}_t} (features at \code{Origin_Date = t})
#' with target inflation at \code{Target_Date = t + h}, recording both the level
#' target \eqn{y_{t+h}} and the change target \eqn{\Delta_h y = y_{t+h} - y_t}.
#' Predicting \eqn{\Delta_h y} and reconstructing \eqn{\hat{y}_{t+h} = y_t + \widehat{\Delta_h y}}
#' enables tree-based ML models (Random Forest, XGBoost) to track trending
#' inflation regimes without flat-topping at historical maxima.
#'
#' @param feat_df Output of \code{engineer_macro_features()}.
#' @param h Integer forecast horizon in months (1, 3, 6, or 12).
#' @param drop_na_features Logical; drop rows with incomplete predictors (TRUE for model training).
#' @return Tibble with \code{Origin_Date}, \code{Target_Date}, \code{Horizon},
#'   \code{Base_Level} (\eqn{y_t}), \code{Target_Level} (\eqn{y_{t+h}}),
#'   \code{Target_Delta} (\eqn{y_{t+h} - y_t}), and all feature columns.
build_horizon_supervised_dataset <- function(feat_df, h = 1L, drop_na_features = TRUE) {
  h <- as.integer(h)
  feature_cols <- attr(feat_df, "feature_cols")
  if (is.null(feature_cols)) {
    meta_cols <- c("Date", "Year", "Month", "cpi_rebased_2025", "target_level")
    feature_cols <- setdiff(names(feat_df), meta_cols)
  }

  sup <- feat_df |>
    dplyr::arrange(Date) |>
    dplyr::mutate(
      Origin_Date = Date,
      Target_Date = dplyr::lead(Date, h),
      Horizon = h,
      Base_Level = target_level,
      Target_Level = dplyr::lead(target_level, h),
      Target_Delta = Target_Level - Base_Level,
      Target_Rebased_2025 = dplyr::lead(cpi_rebased_2025, h)
    ) |>
    dplyr::select(
      Origin_Date, Target_Date, Horizon, Base_Level, Target_Level, Target_Delta,
      Target_Rebased_2025, dplyr::all_of(feature_cols)
    )

  if (isTRUE(drop_na_features)) {
    # Keep rows where features are complete (note: Target_Level may be NA for the
    # final h live-forecast origin rows; callers filter !is.na(Target_Level) for training)
    complete_x <- stats::complete.cases(sup[, feature_cols, drop = FALSE])
    sup <- sup[complete_x, , drop = FALSE]
  }

  attr(sup, "feature_cols") <- feature_cols
  sup
}
