# ==============================================================================
# R/forecasting.R
# Unified multi-model forecasting engine and conditional macroeconomic
# Scenario Analysis module (Baseline, Adverse, Favourable, and Custom Shocks).
#
# CRITICAL INTERPRETATION RULE:
#   Scenario projections are strictly CONDITIONAL PROJECTIONS under assumed
#   macroeconomic paths — NOT causal estimates or guaranteed outcomes.
# ==============================================================================

#' Generate Multi-Model Forward Forecasts from Latest Complete Panel
#'
#' Fits each eligible model on the supplied monthly panel and generates
#' \code{h}-month forward forecasts with 80% and 95% prediction intervals.
#'
#' @param panel_df Monthly panel ordered chronologically by \code{Date}.
#' @param target_col Target column (\code{"headline_inflation"} or \code{"core_inflation"}).
#' @param h Forecast horizon in months (default 12).
#' @param seed Random seed.
#' @return Tibble combining multi-model forecasts with \code{Model}, \code{Model_Family},
#'   \code{Date}, \code{Horizon}, \code{Point_Forecast}, \code{Lo_80}, \code{Hi_80},
#'   \code{Lo_95}, \code{Hi_95}.
generate_all_model_forecasts <- function(panel_df, target_col = "headline_inflation", h = 12L, seed = 42L) {
  panel_df <- dplyr::arrange(panel_df, Date)
  # Use rows where core macro variables are observed for multivariate models
  core_req <- c(target_col, "fx_ngn_usd", "m2_ngn_bn", "mpr_pct", "bonny_light_usd", "reserves_usd_bn")
  mv_df <- panel_df |> tidyr::drop_na(dplyr::all_of(core_req))

  last_date_uni <- max(panel_df$Date[!is.na(panel_df[[target_col]])])
  y_uni <- panel_df |> dplyr::filter(!is.na(.data[[target_col]]))
  y_ts <- stats::ts(
    y_uni[[target_col]],
    start = c(lubridate::year(min(y_uni$Date)), lubridate::month(min(y_uni$Date))),
    frequency = 12
  )

  out_list <- list()

  # 1. Historical Benchmark SARIMA(3,2,2)(0,0,2)[12]
  tryCatch({
    b <- fit_benchmark_sarima(y_ts)
    out_list[["bench"]] <- forecast_sarima_model(b$model, h = h, last_date = last_date_uni) |>
      dplyr::mutate(Model = "Benchmark SARIMA(3,2,2)(0,0,2)[12]", Model_Family = "Univariate Time Series")
  }, error = function(e) NULL)

  # 2. Auto-ARIMA
  tryCatch({
    a <- fit_arima_model(y_ts, ic = "aicc")
    out_list[["arima"]] <- forecast_sarima_model(a$model, h = h, last_date = last_date_uni) |>
      dplyr::mutate(Model = paste0("Auto-ARIMA (", a$spec, ")"), Model_Family = "Univariate Time Series")
  }, error = function(e) NULL)

  # 3. Auto-SARIMA
  tryCatch({
    s <- fit_sarima_model(y_ts, ic = "aicc")
    out_list[["sarima"]] <- forecast_sarima_model(s$model, h = h, last_date = last_date_uni) |>
      dplyr::mutate(Model = paste0("Auto-SARIMA (", s$spec, ")"), Model_Family = "Univariate Time Series")
  }, error = function(e) NULL)

  # 4. SARIMAX (unconditional auxiliary-forecasted xreg)
  sarimax_xregs <- c("fx_ngn_usd_mom_pct", "m2_yoy_pct", "mpr_pct", "bonny_light_mom_pct", "reserves_usd_bn_mom_pct")
  tryCatch({
    sx <- fit_sarimax_model(mv_df, target_col = target_col, xreg_cols = sarimax_xregs, ic = "aicc")
    out_list[["sarimax"]] <- forecast_sarimax_model(sx, h = h, future_xreg_df = NULL) |>
      dplyr::select(-Xreg_Mode) |>
      dplyr::mutate(Model = paste0("SARIMAX (", sx$spec, ")"), Model_Family = "Multivariate Econometric")
  }, error = function(e) NULL)

  # 5. VAR (First Differences)
  var_vars <- c(target_col, "log_fx_ngn_usd", "log_m2_ngn_bn", "mpr_pct", "log_bonny_light_usd")
  tryCatch({
    v <- fit_var_model(mv_df, vars_cols = var_vars, difference = TRUE, lag_max = 6L, ic = "SC(n)")
    out_list[["var"]] <- forecast_var_model(v, h = h) |>
      dplyr::mutate(Model = v$model_name, Model_Family = "Multivariate Econometric")
  }, error = function(e) NULL)

  # 6. VECM (only if Johansen cointegration holds)
  tryCatch({
    ve <- fit_vecm_model(mv_df, vars_cols = var_vars, lag_max = 6L, ecdet = "const")
    if (isTRUE(ve$eligible)) {
      out_list[["vecm"]] <- forecast_vecm_model(ve, h = h) |>
        dplyr::mutate(Model = ve$model_name, Model_Family = "Multivariate Econometric")
    }
  }, error = function(e) NULL)

  # 7-10. Direct Multi-Horizon ML Forecasts at h_grid intersecting 1..h (1, 3, 6, 12)
  feat_df <- engineer_macro_features(mv_df, target_col = target_col, include_food_lags = (target_col == "core_inflation"))
  f_cols <- attr(feat_df, "feature_cols")
  ml_horizons <- intersect(c(1L, 3L, 6L, 12L), seq_len(h))

  ml_rows <- list()
  for (hh in ml_horizons) {
    sup_h <- build_horizon_supervised_dataset(feat_df, h = hh, drop_na_features = TRUE)
    tr_h <- dplyr::filter(sup_h, !is.na(Target_Level))
    origin_row <- sup_h[nrow(sup_h), , drop = FALSE]
    fc_date <- lubridate::floor_date(as.Date(origin_row$Origin_Date[1]), "month") %m+% months(hh)

    if (nrow(tr_h) < 40) next

    # Elastic Net
    tryCatch({
      en <- fit_elastic_net_model(tr_h, f_cols, seed = seed)
      p  <- predict_elastic_net_model(en, origin_row)
      ml_rows[[length(ml_rows) + 1L]] <- p |> dplyr::mutate(Date = fc_date, Horizon = hh, Model = "Elastic Net", Model_Family = "Regularised Regression")
    }, error = function(e) NULL)

    # Random Forest
    tryCatch({
      rf <- fit_random_forest_model(tr_h, f_cols, seed = seed)
      p  <- predict_random_forest_model(rf, origin_row)
      ml_rows[[length(ml_rows) + 1L]] <- p |> dplyr::mutate(Date = fc_date, Horizon = hh, Model = "Random Forest", Model_Family = "Machine Learning")
    }, error = function(e) NULL)

    # XGBoost
    tryCatch({
      xg <- fit_xgboost_model(tr_h, f_cols, seed = seed)
      p  <- predict_xgboost_model(xg, origin_row)
      ml_rows[[length(ml_rows) + 1L]] <- p |> dplyr::mutate(Date = fc_date, Horizon = hh, Model = "XGBoost", Model_Family = "Machine Learning")
    }, error = function(e) NULL)

    # SVR
    tryCatch({
      sv <- fit_svr_model(tr_h, f_cols, seed = seed)
      p  <- predict_svr_model(sv, origin_row)
      ml_rows[[length(ml_rows) + 1L]] <- p |> dplyr::mutate(Date = fc_date, Horizon = hh, Model = "SVR (RBF)", Model_Family = "Machine Learning")
    }, error = function(e) NULL)
  }

  dplyr::bind_rows(c(out_list, ml_rows)) |>
    dplyr::select(Model, Model_Family, Date, Horizon, Point_Forecast, Lo_80, Hi_80, Lo_95, Hi_95) |>
    dplyr::arrange(Model, Horizon)
}

#' Run Macroeconomic Scenario Analysis (Conditional Projections via SARIMAX + Petrol Pass-Through)
#'
#' Constructs Baseline, Adverse, Favourable, and optional Custom macroeconomic
#' assumption trajectories for:
#'   - Exchange rate monthly depreciation/appreciation (\code{fx_shock_pct} cumulative over horizon)
#'   - Monetary Policy Rate adjustment (\code{mpr_shock_pp} in percentage points)
#'   - Crude oil price shock (\code{oil_shock_pct} cumulative % change)
#'   - PMS/Petrol retail price shock (\code{pms_shock_pct} cumulative % change,
#'     mapped via empirically calibrated transport/energy pass-through sensitivity
#'     since official NBS PMS history starts Nov 2023)
#'
#' @param sarimax_obj Fitted SARIMAX model object from \code{fit_sarimax_model()}.
#' @param h Forecast horizon in months (default 12).
#' @param custom_fx_pct Custom cumulative FX change (%) over horizon (positive = Naira depreciation).
#' @param custom_pms_pct Custom cumulative PMS petrol price change (%) over horizon.
#' @param custom_oil_pct Custom cumulative crude oil price change (%) over horizon.
#' @param custom_mpr_pp Custom MPR change (percentage points) over horizon.
#' @param pms_passthrough Empirical direct energy/transport CPI sensitivity per 10% PMS increase
#'   (default 0.35 pp over horizon, transparently documented as a conditional sensitivity parameter).
#' @return List with \code{projections_df} and \code{assumptions_table}.
run_macro_scenario_analysis <- function(sarimax_obj,
                                        h = 12L,
                                        custom_fx_pct = 0,
                                        custom_pms_pct = 0,
                                        custom_oil_pct = 0,
                                        custom_mpr_pp = 0,
                                        pms_passthrough_per_10pct = 0.35) {
  h <- as.integer(h)
  cols <- sarimax_obj$xreg_cols

  # Baseline future exogenous trajectory from auxiliary univariate models
  base_list <- lapply(cols, function(col) {
    as.numeric(forecast::forecast(sarimax_obj$aux_xreg_models[[col]], h = h)$mean)
  })
  names(base_list) <- cols
  base_xreg <- tibble::as_tibble(base_list)

  # Helper to construct a shocked exogenous path and project via SARIMAX
  build_scenario <- function(label, fx_cum_pct, pms_cum_pct, oil_cum_pct, mpr_delta_pp) {
    x_df <- base_xreg
    # Distribute cumulative shocks smoothly across months 1..h
    fx_monthly_add  <- fx_cum_pct / h
    oil_monthly_add <- oil_cum_pct / h
    mpr_ramp        <- seq(mpr_delta_pp / h, mpr_delta_pp, length.out = h)

    if ("fx_ngn_usd_mom_pct" %in% cols) x_df$fx_ngn_usd_mom_pct <- x_df$fx_ngn_usd_mom_pct + fx_monthly_add
    if ("bonny_light_mom_pct" %in% cols) x_df$bonny_light_mom_pct <- x_df$bonny_light_mom_pct + oil_monthly_add
    if ("brent_usd_mom_pct" %in% cols) x_df$brent_usd_mom_pct <- x_df$brent_usd_mom_pct + oil_monthly_add
    if ("mpr_pct" %in% cols) x_df$mpr_pct <- pmax(1, x_df$mpr_pct + mpr_ramp)

    fc <- forecast_sarimax_model(sarimax_obj, h = h, future_xreg_df = x_df, levels = c(80, 95))

    # Overlay transparent conditional PMS petrol sensitivity ramp (explicitly documented)
    pms_effect <- (pms_cum_pct / 10) * pms_passthrough_per_10pct * (seq_len(h) / h)

    fc |>
      dplyr::mutate(
        Scenario = label,
        Point_Forecast = Point_Forecast + pms_effect,
        Lo_80 = Lo_80 + pms_effect,
        Hi_80 = Hi_80 + pms_effect,
        Lo_95 = Lo_95 + pms_effect,
        Hi_95 = Hi_95 + pms_effect,
        PMS_Overlay_pp = round(pms_effect, 3),
        Note = "Conditional projection (not causal forecast)"
      )
  }

  scen_base <- build_scenario("Baseline (Auxiliary Macro Path)", 0, 0, 0, 0)
  scen_adv  <- build_scenario("Adverse (FX +25%, PMS +30%, Oil -15%, MPR +2pp)", 25, 30, -15, 2.0)
  scen_fav  <- build_scenario("Favourable (FX -10%, PMS -15%, Oil +15%, MPR -2pp)", -10, -15, 15, -2.0)
  scen_cust <- build_scenario("Custom User Scenario", custom_fx_pct, custom_pms_pct, custom_oil_pct, custom_mpr_pp)

  proj <- dplyr::bind_rows(scen_base, scen_adv, scen_fav, scen_cust)

  assumptions <- tibble::tibble(
    Scenario = c(
      "Baseline (Auxiliary Macro Path)",
      "Adverse (FX +25%, PMS +30%, Oil -15%, MPR +2pp)",
      "Favourable (FX -10%, PMS -15%, Oil +15%, MPR -2pp)",
      "Custom User Scenario"
    ),
    FX_Change_Pct = c(0, 25, -10, custom_fx_pct),
    PMS_Change_Pct = c(0, 30, -15, custom_pms_pct),
    Oil_Change_Pct = c(0, -15, 15, custom_oil_pct),
    MPR_Change_pp = c(0, 2.0, -2.0, custom_mpr_pp),
    Horizon_End_Forecast = round(c(
      dplyr::last(scen_base$Point_Forecast),
      dplyr::last(scen_adv$Point_Forecast),
      dplyr::last(scen_fav$Point_Forecast),
      dplyr::last(scen_cust$Point_Forecast)
    ), 2)
  )

  list(
    projections_df = proj,
    assumptions_table = assumptions,
    disclaimer = "All scenario trajectories are conditional predictive projections derived from SARIMAX dynamics and a transparent PMS pass-through overlay. They illustrate macroeconomic sensitivity and do not represent causal structural estimates or guaranteed future outcomes."
  )
}
