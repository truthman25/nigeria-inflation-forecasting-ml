# ==============================================================================
# R/visualisations.R
# Reusable, publication-grade interactive Plotly chart builders for the
# Nigeria Inflation Intelligence and Forecasting Platform (v2.0).
# ==============================================================================

PLOT_PALETTE <- list(
  primary = "#0F766E",
  navy = "#0F172A",
  amber = "#D97706",
  blue = "#2563EB",
  red = "#DC2626",
  slate = "#64748B",
  emerald = "#059669",
  purple = "#7C3AED"
)

#' Shared Plotly Layout Helper
apply_clean_layout <- function(p, title = NULL, xlab = NULL, ylab = NULL, show_legend = TRUE) {
  p |>
    plotly::layout(
      title = if (!is.null(title)) list(text = paste0("<b>", title, "</b>"), x = 0.02, xanchor = "left", font = list(size = 13, color = "#0F172A")) else NULL,
      xaxis = list(title = list(text = xlab, standoff = 10), automargin = TRUE, showgrid = TRUE, gridcolor = "#E2E8F0", zeroline = FALSE),
      yaxis = list(title = list(text = ylab, standoff = 10), automargin = TRUE, showgrid = TRUE, gridcolor = "#E2E8F0", zeroline = FALSE),
      showlegend = show_legend,
      legend = list(orientation = "h", x = 0, y = -0.26, font = list(size = 10.5)),
      hovermode = "x unified",
      paper_bgcolor = "#FFFFFF",
      plot_bgcolor = "#FFFFFF",
      margin = list(l = 60, r = 28, t = 46, b = 82)
    ) |>
    plotly::config(displaylogo = FALSE, responsive = TRUE, modeBarButtonsToRemove = c("lasso2d", "select2d"))
}

#' Plot Headline, Food, and Core Inflation Trajectory with 2025 Rebasing Marker
plot_inflation_overview <- function(panel_df) {
  p <- plotly::plot_ly(panel_df, x = ~Date) |>
    plotly::add_lines(y = ~headline_inflation, name = "Headline Inflation (%)",
                      line = list(color = PLOT_PALETTE$primary, width = 2.6)) |>
    plotly::add_lines(y = ~food_inflation, name = "Food Inflation (%)",
                      line = list(color = PLOT_PALETTE$amber, width = 1.8, dash = "dot")) |>
    plotly::add_lines(y = ~core_inflation, name = "Core Inflation (%)",
                      line = list(color = PLOT_PALETTE$blue, width = 1.9)) |>
    plotly::layout(
      shapes = list(
        list(
          type = "line", x0 = as.Date("2025-01-01"), x1 = as.Date("2025-01-01"),
          y0 = 0, y1 = 1, yref = "paper",
          line = list(color = PLOT_PALETTE$red, width = 1.5, dash = "dash")
        )
      ),
      annotations = list(
        list(
          x = as.Date("2025-01-01"), y = 0.96, yref = "paper",
          text = "Jan 2025 CPI Rebasing<br>(2024 = 100)", showarrow = FALSE,
          xanchor = "left", font = list(size = 10, color = PLOT_PALETTE$red),
          bgcolor = "rgba(255,255,255,0.85)"
        )
      )
    )
  apply_clean_layout(p, "Nigeria Monthly Inflation Trajectory (Headline, Food & Core)", NULL, "YoY Inflation (%)")
}

#' Plot Dual-Axis Comparison of Headline Inflation vs Selected Macro Variable
plot_macro_comparison <- function(df, macro_col, macro_label) {
  p <- plotly::plot_ly(df, x = ~Date) |>
    plotly::add_lines(
      y = ~headline_inflation, name = "Headline Inflation (%)",
      line = list(color = PLOT_PALETTE$primary, width = 2.4), yaxis = "y"
    ) |>
    plotly::add_lines(
      y = df[[macro_col]], name = macro_label,
      line = list(color = PLOT_PALETTE$amber, width = 2.0), yaxis = "y2"
    ) |>
    plotly::layout(
      yaxis2 = list(
        overlaying = "y", side = "right",
        title = list(text = macro_label, standoff = 14),
        automargin = TRUE, showgrid = FALSE, zeroline = FALSE
      ),
      margin = list(l = 60, r = 82, t = 46, b = 80)
    )
  apply_clean_layout(p, paste("Headline Inflation vs.", macro_label), NULL, "Headline Inflation (%)")
}

#' Plot Interactive Correlation Heatmap
plot_correlation_heatmap <- function(cor_mat) {
  vars <- rownames(cor_mat)
  txt <- matrix(sprintf("%.2f", cor_mat), nrow = nrow(cor_mat))
  plotly::plot_ly(
    x = vars, y = vars, z = cor_mat,
    type = "heatmap",
    colorscale = list(c(0, "#1D4ED8"), c(0.5, "#F8FAFC"), c(1, "#DC2626")),
    zmin = -1, zmax = 1,
    text = txt, texttemplate = "%{text}",
    hovertemplate = "X: %{x}<br>Y: %{y}<br>r = %{z:.3f}<extra></extra>"
  ) |>
    plotly::layout(
      title = list(text = "<b>Correlation Matrix (Pre-2025 Base)</b>", x = 0.02, xanchor = "left", font = list(size = 13)),
      xaxis = list(tickangle = -35, automargin = TRUE),
      yaxis = list(autorange = "reversed", automargin = TRUE),
      margin = list(l = 120, r = 20, t = 46, b = 100)
    ) |>
    plotly::config(displaylogo = FALSE, responsive = TRUE)
}

#' Plot Seasonal Decomposition Subplots (Observed, Trend, Seasonal, Remainder)
plot_decomposition_plotly <- function(decomp_df) {
  p1 <- plotly::plot_ly(decomp_df, x = ~Date, y = ~Observed, type = "scatter", mode = "lines",
                        name = "Observed", line = list(color = PLOT_PALETTE$navy, width = 2))
  p2 <- plotly::plot_ly(decomp_df, x = ~Date, y = ~Trend, type = "scatter", mode = "lines",
                        name = "Trend", line = list(color = PLOT_PALETTE$primary, width = 2.2))
  p3 <- plotly::plot_ly(decomp_df, x = ~Date, y = ~Seasonal, type = "scatter", mode = "lines",
                        name = "Seasonal", line = list(color = PLOT_PALETTE$blue, width = 1.6))
  p4 <- plotly::plot_ly(decomp_df, x = ~Date, y = ~Remainder, type = "scatter", mode = "lines",
                        name = "Remainder", line = list(color = PLOT_PALETTE$amber, width = 1.4))

  plotly::subplot(p1, p2, p3, p4, nrows = 4, shareX = TRUE, titleY = TRUE) |>
    plotly::layout(
      title = list(text = paste0("<b>Inflation Decomposition — ", unique(decomp_df$Method)[1], "</b>"), font = list(size = 14)),
      showlegend = FALSE,
      hovermode = "x unified",
      margin = list(l = 55, r = 20, t = 45, b = 35)
    ) |>
    plotly::config(displaylogo = FALSE)
}

#' Plot Structural Breaks and Regime Means
plot_structural_breaks <- function(sb_res) {
  df <- sb_res$segmented_df
  shapes <- lapply(sb_res$break_dates, function(bd) {
    list(
      type = "line", x0 = bd, x1 = bd, y0 = 0, y1 = 1, yref = "paper",
      line = list(color = PLOT_PALETTE$red, width = 1.4, dash = "dash")
    )
  })
  p <- plotly::plot_ly(df, x = ~Date) |>
    plotly::add_lines(y = ~value, name = "Observed Inflation (%)",
                      line = list(color = PLOT_PALETTE$primary, width = 2.2)) |>
    plotly::add_lines(y = ~Regime_Mean, name = "Bai-Perron Regime Mean",
                      line = list(color = PLOT_PALETTE$red, width = 2.0, shape = "hv")) |>
    plotly::layout(shapes = shapes)
  apply_clean_layout(
    p,
    sprintf("Bai-Perron Structural Breaks (%d Breaks Detected; SupF = %.2f, p = %.4f)",
            sb_res$n_breaks, sb_res$supf_stat, sb_res$supf_p),
    NULL, "Inflation (%)"
  )
}

#' Plot Multi-Horizon Model Comparison Bar Chart (RMSE / MAE / MASE / sMAPE)
plot_model_comparison_bar <- function(metrics_df, metric = "RMSE", horizon_filter = NULL) {
  df <- metrics_df
  if (!is.null(horizon_filter) && "Horizon" %in% names(df)) {
    df <- dplyr::filter(df, Horizon == as.integer(horizon_filter))
  }
  df <- df |>
    dplyr::filter(!is.na(.data[[metric]])) |>
    dplyr::arrange(.data[[metric]])
  df$Model <- factor(df$Model, levels = rev(unique(df$Model)))

  fam_colors <- c(
    "Univariate Time Series" = "#64748B",
    "Multivariate Econometric" = "#0F766E",
    "Regularised Regression" = "#2563EB",
    "Machine Learning" = "#D97706"
  )

  p <- plotly::plot_ly(
    df,
    x = df[[metric]],
    y = ~Model,
    color = ~Model_Family,
    colors = fam_colors,
    type = "bar",
    orientation = "h",
    hovertemplate = paste0("%{y}<br>", metric, ": %{x:.3f}<extra></extra>")
  ) |>
    plotly::layout(
      margin = list(l = 220, r = 24, t = 48, b = 55),
      barmode = "group"
    )
  title_txt <- if (!is.null(horizon_filter)) {
    sprintf("Out-of-Sample %s Comparison (h = %d Months Ahead)", metric, as.integer(horizon_filter))
  } else {
    sprintf("Overall Out-of-Sample %s Comparison (All Horizons)", metric)
  }
  apply_clean_layout(p, title_txt, metric, NULL)
}

#' Plot Performance Across Forecast Horizons (h = 1, 3, 6, 12)
plot_horizon_degradation <- function(cv_by_h, metric = "RMSE") {
  p <- plotly::plot_ly(
    cv_by_h,
    x = ~Horizon,
    y = cv_by_h[[metric]],
    color = ~Model,
    type = "scatter",
    mode = "lines+markers",
    line = list(width = 2.2),
    marker = list(size = 7)
  ) |>
    plotly::layout(xaxis = list(tickvals = c(1, 3, 6, 12), ticktext = c("1m", "3m", "6m", "12m")))
  apply_clean_layout(p, paste("Forecast", metric, "Across Horizons (Expanding-Window CV)"), "Forecast Horizon (Months)", metric)
}

#' Plot Single Model Forecast with Historical Context & 80%/95% Intervals
plot_forecast_fan <- function(hist_df, fc_df, target_col = "headline_inflation", show_pi = TRUE, title = "Inflation Forecast") {
  hist_tail <- utils::tail(dplyr::filter(hist_df, !is.na(.data[[target_col]])), 48)
  p <- plotly::plot_ly()

  if (isTRUE(show_pi) && all(c("Lo_95", "Hi_95") %in% names(fc_df)) && any(!is.na(fc_df$Lo_95))) {
    p <- p |>
      plotly::add_ribbons(
        data = fc_df, x = ~Date, ymin = ~Lo_95, ymax = ~Hi_95,
        name = "95% Prediction Interval",
        fillcolor = "rgba(15, 118, 110, 0.14)", line = list(color = "transparent")
      ) |>
      plotly::add_ribbons(
        data = fc_df, x = ~Date, ymin = ~Lo_80, ymax = ~Hi_80,
        name = "80% Prediction Interval",
        fillcolor = "rgba(15, 118, 110, 0.26)", line = list(color = "transparent")
      )
  }

  p <- p |>
    plotly::add_lines(
      data = hist_tail, x = ~Date, y = hist_tail[[target_col]],
      name = "Observed Historical", line = list(color = PLOT_PALETTE$navy, width = 2.3)
    ) |>
    plotly::add_lines(
      data = fc_df, x = ~Date, y = ~Point_Forecast,
      name = "Point Forecast", line = list(color = PLOT_PALETTE$primary, width = 2.6),
      mode = "lines+markers", marker = list(size = 6)
    )
  apply_clean_layout(p, title, NULL, "Inflation (%)")
}

#' Plot Actual vs Predicted on Untouched Holdout Test Set
plot_holdout_actual_vs_pred <- function(holdout_df, selected_models = NULL) {
  df <- holdout_df
  if (!is.null(selected_models) && length(selected_models) > 0) {
    df <- dplyr::filter(df, Model %in% selected_models)
  }
  act <- dplyr::distinct(holdout_df, Date, Actual) |> dplyr::arrange(Date)

  p <- plotly::plot_ly() |>
    plotly::add_trace(
      data = act, x = ~Date, y = ~Actual, type = "scatter", mode = "lines+markers",
      name = "Observed Actual (2024)", line = list(color = "#0F172A", width = 3.2),
      marker = list(size = 7, color = "#0F172A")
    )

  for (m in unique(df$Model)) {
    sub <- dplyr::filter(df, Model == m) |> dplyr::arrange(Date)
    p <- p |>
      plotly::add_lines(
        data = sub, x = ~Date, y = ~Point_Forecast, name = m,
        line = list(width = 2.0, dash = "dot")
      )
  }
  apply_clean_layout(p, "Untouched Chronological Holdout Test Set (Jan–Dec 2024): Actual vs. Forecasts", NULL, "Headline Inflation (%)")
}

#' Plot Global SHAP Mean |SHAP| Bar Chart
plot_shap_bar <- function(shap_global_df, model_name = "XGBoost", top_n = 15L) {
  sub <- shap_global_df |>
    dplyr::filter(Model == model_name) |>
    dplyr::arrange(dplyr::desc(Mean_Abs_SHAP)) |>
    dplyr::slice_head(n = top_n)
  sub$Feature <- factor(sub$Feature, levels = rev(sub$Feature))

  p <- plotly::plot_ly(
    sub, x = ~Mean_Abs_SHAP, y = ~Feature, type = "bar", orientation = "h",
    marker = list(color = PLOT_PALETTE$primary),
    hovertemplate = "%{y}<br>Mean |SHAP|: %{x:.4f} pp<extra></extra>"
  ) |>
    plotly::layout(margin = list(l = 185, r = 24, t = 48, b = 55))
  apply_clean_layout(p, paste(model_name, "Global Feature Importance (Mean |SHAP|)"), "Mean |SHAP Value| (pp)", NULL, show_legend = FALSE)
}

#' Plot Interactive SHAP Beeswarm / Directional Attribution Scatter
plot_shap_beeswarm <- function(shap_obs_df, model_name = "XGBoost", top_n = 12L) {
  sub <- dplyr::filter(shap_obs_df, Model == model_name)
  top_feats <- sub |>
    dplyr::group_by(Feature) |>
    dplyr::summarise(m = mean(abs(SHAP_Value), na.rm = TRUE), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(m)) |>
    dplyr::slice_head(n = top_n) |>
    dplyr::pull(Feature)

  sub <- dplyr::filter(sub, Feature %in% top_feats)
  sub$Feature <- factor(sub$Feature, levels = rev(top_feats))

  p <- plotly::plot_ly(
    sub,
    x = ~SHAP_Value,
    y = ~Feature,
    type = "scatter",
    mode = "markers",
    marker = list(
      size = 7,
      opacity = 0.78,
      color = ~Feature_ZScore,
      colorscale = "RdBu",
      reversescale = TRUE,
      cmin = -2, cmax = 2,
      colorbar = list(title = "Feature<br>Z-Score", thickness = 12)
    ),
    text = ~sprintf("Date: %s<br>Value: %.3f<br>SHAP: %+.4f pp", Origin_Date, Feature_Value, SHAP_Value),
    hoverinfo = "text"
  ) |>
    plotly::layout(
      shapes = list(list(type = "line", x0 = 0, x1 = 0, y0 = 0, y1 = 1, yref = "paper",
                         line = list(color = "#94A3B8", width = 1, dash = "dot"))),
      margin = list(l = 185, r = 30, t = 48, b = 55)
    )
  apply_clean_layout(p, paste(model_name, "SHAP Value Distribution (Directional Impact on Inflation Change)"), "SHAP Value (Impact on Delta Inflation, pp)", NULL, show_legend = FALSE)
}

#' Plot 1D Partial Dependence Curve
plot_pdp_curve <- function(pdp_df, feature_name) {
  sub <- dplyr::filter(pdp_df, Feature == feature_name)
  p <- plotly::plot_ly(
    sub, x = ~Grid_Value, y = ~Partial_Dependence_Delta,
    color = ~Model, colors = c("XGBoost" = PLOT_PALETTE$primary, "Random Forest" = PLOT_PALETTE$amber),
    type = "scatter", mode = "lines+markers", line = list(width = 2.4)
  )
  apply_clean_layout(p, paste("Partial Dependence Profile:", feature_name), feature_name, "Expected Horizon Change in Inflation (pp)")
}

#' Plot Conditional Macroeconomic Scenario Projections
plot_scenario_projections <- function(scen_df, hist_df) {
  hist_tail <- utils::tail(dplyr::filter(hist_df, !is.na(headline_inflation)), 24)
  scen_colors <- c(
    "Baseline (Auxiliary Macro Path)" = PLOT_PALETTE$primary,
    "Adverse (FX +25%, PMS +30%, Oil -15%, MPR +2pp)" = PLOT_PALETTE$red,
    "Favourable (FX -10%, PMS -15%, Oil +15%, MPR -2pp)" = PLOT_PALETTE$blue,
    "Custom User Scenario" = PLOT_PALETTE$purple
  )

  p <- plotly::plot_ly() |>
    plotly::add_lines(
      data = hist_tail, x = ~Date, y = ~headline_inflation,
      name = "Observed Historical", line = list(color = PLOT_PALETTE$navy, width = 2.6)
    )

  for (sc in unique(scen_df$Scenario)) {
    sub <- dplyr::filter(scen_df, Scenario == sc)
    col_use <- unname(scen_colors[sc])
    if (is.na(col_use)) col_use <- PLOT_PALETTE$amber
    p <- p |>
      plotly::add_lines(
        data = sub, x = ~Date, y = ~Point_Forecast,
        name = sc, line = list(color = col_use, width = 2.4, dash = ifelse(grepl("Custom", sc), "dash", "solid"))
      )
  }
  apply_clean_layout(p, "Conditional 12-Month Inflation Projections Across Macroeconomic Scenarios", NULL, "Projected Headline Inflation (%)")
}
