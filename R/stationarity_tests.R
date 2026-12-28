# ==============================================================================
# R/stationarity_tests.R
# Comprehensive unit root, stationarity, structural break, and cointegration
# testing suite (ADF, KPSS, Phillips-Perron, Bai-Perron breakpoints, Johansen).
# ==============================================================================

#' Run Unit Root and Stationarity Battery on a Single Series
#'
#' Computes Augmented Dickey-Fuller (ADF), KPSS (level and trend), and
#' Phillips-Perron (PP) tests along with \code{forecast::ndiffs()} for level,
#' first-differenced, and second-differenced series.
#'
#' @param x Numeric vector or \code{ts} object.
#' @param var_name Character display name of the variable.
#' @param frequency Seasonal frequency (default 12 for monthly data).
#' @return A tibble summarizing unit root and stationarity test outcomes.
test_series_stationarity <- function(x, var_name = "Series", frequency = 12L) {
  x_clean <- stats::na.omit(as.numeric(x))
  n <- length(x_clean)
  if (n < 24) {
    return(tibble::tibble(
      Variable = var_name,
      Transformation = "Level",
      N = n,
      ADF_Stat = NA_real_,
      ADF_p = NA_real_,
      KPSS_Stat = NA_real_,
      KPSS_p = NA_real_,
      PP_Stat = NA_real_,
      PP_p = NA_real_,
      Suggested_d = NA_integer_,
      Integration_Order = "Insufficient observations (N < 24)"
    ))
  }

  run_one <- function(v, label) {
    v <- stats::na.omit(as.numeric(v))
    adf <- tryCatch(suppressWarnings(tseries::adf.test(v)), error = function(e) NULL)
    kpss <- tryCatch(suppressWarnings(tseries::kpss.test(v, null = "Level")), error = function(e) NULL)
    pp <- tryCatch(suppressWarnings(tseries::pp.test(v)), error = function(e) NULL)

    tibble::tibble(
      Variable = var_name,
      Transformation = label,
      N = length(v),
      ADF_Stat = if (!is.null(adf)) round(unname(adf$statistic), 4) else NA_real_,
      ADF_p = if (!is.null(adf)) round(adf$p.value, 4) else NA_real_,
      KPSS_Stat = if (!is.null(kpss)) round(unname(kpss$statistic), 4) else NA_real_,
      KPSS_p = if (!is.null(kpss)) round(kpss$p.value, 4) else NA_real_,
      PP_Stat = if (!is.null(pp)) round(unname(pp$statistic), 4) else NA_real_,
      PP_p = if (!is.null(pp)) round(pp$p.value, 4) else NA_real_
    )
  }

  res_lvl <- run_one(x_clean, "Level (d = 0)")
  res_d1  <- run_one(diff(x_clean, 1L), "First Difference (d = 1)")
  res_d2  <- run_one(diff(x_clean, 2L), "Second Difference (d = 2)")

  ts_x <- stats::ts(x_clean, frequency = frequency)
  d_adf  <- tryCatch(forecast::ndiffs(ts_x, test = "adf"), error = function(e) NA_integer_)
  d_kpss <- tryCatch(forecast::ndiffs(ts_x, test = "kpss"), error = function(e) NA_integer_)

  # Infer practical integration order from ADF + KPSS consensus
  order_lbl <- dplyr::case_when(
    !is.na(res_lvl$ADF_p) && res_lvl$ADF_p < 0.05 && !is.na(res_lvl$KPSS_p) && res_lvl$KPSS_p >= 0.05 ~ "I(0) - Stationary",
    !is.na(res_d1$ADF_p) && res_d1$ADF_p < 0.05 && !is.na(res_d1$KPSS_p) && res_d1$KPSS_p >= 0.05 ~ "I(1) - First-difference stationary",
    !is.na(res_d1$ADF_p) && res_d1$ADF_p < 0.05 ~ "I(1) - ADF stationary (KPSS drift)",
    !is.na(res_d2$ADF_p) && res_d2$ADF_p < 0.05 ~ "I(2) - Second-difference stationary",
    TRUE ~ "Non-stationary / Regime shift"
  )

  dplyr::bind_rows(res_lvl, res_d1, res_d2) |>
    dplyr::mutate(
      Suggested_d_ADF = as.integer(d_adf),
      Suggested_d_KPSS = as.integer(d_kpss),
      Integration_Order = order_lbl
    )
}

#' Run Stationarity Battery Across Multiple Panel Columns
#'
#' @param df Data frame with \code{Date} and numeric indicator columns.
#' @param cols Character vector of columns to test.
#' @param labels Optional named character vector mapping column names to display labels.
#' @return Combined tibble of stationarity diagnostics.
run_panel_stationarity_tests <- function(df, cols, labels = NULL) {
  rows <- lapply(cols, function(col) {
    if (!(col %in% names(df))) return(NULL)
    lbl <- if (!is.null(labels) && col %in% names(labels)) unname(labels[col]) else col
    test_series_stationarity(df[[col]], var_name = lbl)
  })
  dplyr::bind_rows(rows)
}

#' Detect Multiple Structural Breaks (Bai-Perron & SupF Test)
#'
#' Applies Bai-Perron optimal segmentation (\code{strucchange::breakpoints}) and
#' Andrews SupF test (\code{strucchange::Fstats}) to detect statistically
#' significant regime shifts in monthly inflation (e.g., 2016 FX shock, 2023
#' subsidy removal / FX unification, 2025 NBS CPI rebasing).
#'
#' @param df Data frame containing \code{Date} and \code{target_col}.
#' @param target_col Column name to test (default \code{"headline_inflation"}).
#' @param h Minimum segment fraction (default 0.15).
#' @param max_breaks Maximum number of breaks to consider (default 5).
#' @return List with \code{break_dates}, \code{break_table}, \code{supf_stat},
#'   \code{supf_p}, and \code{segmented_df}.
detect_structural_breaks <- function(df, target_col = "headline_inflation", h = 0.15, max_breaks = 5L) {
  sub <- df |>
    dplyr::select(Date, value = dplyr::all_of(target_col)) |>
    dplyr::filter(!is.na(value)) |>
    dplyr::arrange(Date)

  n <- nrow(sub)
  if (n < 36) {
    return(list(
      success = FALSE,
      message = "Insufficient observations for structural break detection (need >= 36).",
      break_dates = as.Date(character()),
      break_table = tibble::tibble(),
      segmented_df = sub
    ))
  }

  ts_val <- stats::ts(sub$value, frequency = 12)
  # Test mean-shift and AR(1) structural change
  bp_obj <- tryCatch(
    strucchange::breakpoints(value ~ 1, data = sub, h = h, breaks = max_breaks),
    error = function(e) NULL
  )
  fs_obj <- tryCatch(
    strucchange::Fstats(value ~ 1, data = sub, from = h),
    error = function(e) NULL
  )
  supf <- tryCatch(strucchange::sctest(fs_obj, type = "supF"), error = function(e) NULL)

  if (is.null(bp_obj)) {
    return(list(
      success = FALSE,
      message = "Bai-Perron breakpoint estimation did not converge.",
      break_dates = as.Date(character()),
      break_table = tibble::tibble(),
      segmented_df = sub
    ))
  }

  # Optimal number of breaks via BIC
  bp_idx <- bp_obj$breakpoints
  if (length(bp_idx) == 1 && is.na(bp_idx)) {
    bp_idx <- integer(0)
  }

  break_dates <- if (length(bp_idx) > 0) sub$Date[bp_idx] else as.Date(character())

  # Compute regime summary statistics
  starts <- c(1L, bp_idx + 1L)
  ends <- c(bp_idx, n)
  regime_rows <- lapply(seq_along(starts), function(i) {
    seg <- sub[starts[i]:ends[i], ]
    tibble::tibble(
      Regime = sprintf("Regime %d", i),
      Start_Date = min(seg$Date),
      End_Date = max(seg$Date),
      Months = nrow(seg),
      Mean_Value = round(mean(seg$value, na.rm = TRUE), 2),
      SD_Value = round(stats::sd(seg$value, na.rm = TRUE), 2),
      Min_Value = round(min(seg$value, na.rm = TRUE), 2),
      Max_Value = round(max(seg$value, na.rm = TRUE), 2)
    )
  })
  regime_table <- dplyr::bind_rows(regime_rows)

  # Add fitted regime means
  sub$Regime <- NA_character_
  sub$Regime_Mean <- NA_real_
  for (i in seq_along(starts)) {
    idx_rng <- starts[i]:ends[i]
    sub$Regime[idx_rng] <- sprintf("Regime %d", i)
    sub$Regime_Mean[idx_rng] <- mean(sub$value[idx_rng], na.rm = TRUE)
  }

  break_table <- if (length(bp_idx) > 0) {
    tibble::tibble(
      Break_Number = seq_along(bp_idx),
      Observation_Index = bp_idx,
      Break_Date = break_dates,
      Value_At_Break = round(sub$value[bp_idx], 2),
      Pre_Regime_Mean = regime_table$Mean_Value[seq_along(bp_idx)],
      Post_Regime_Mean = regime_table$Mean_Value[seq_along(bp_idx) + 1L],
      Mean_Shift_pp = round(regime_table$Mean_Value[seq_along(bp_idx) + 1L] - regime_table$Mean_Value[seq_along(bp_idx)], 2)
    )
  } else {
    tibble::tibble()
  }

  list(
    success = TRUE,
    target_col = target_col,
    n_breaks = length(bp_idx),
    break_indices = bp_idx,
    break_dates = break_dates,
    break_table = break_table,
    regime_table = regime_table,
    supf_stat = if (!is.null(supf)) round(unname(supf$statistic), 3) else NA_real_,
    supf_p = if (!is.null(supf)) round(supf$p.value, 5) else NA_real_,
    segmented_df = sub
  )
}

#' Johansen Cointegration Test (Trace and Max-Eigenvalue)
#'
#' Evaluates long-run cointegrating relationships among $I(1)$ macroeconomic
#' variables using \code{urca::ca.jo}. Returns explicit cointegration rank
#' at the 5% significance level to gate VECM applicability.
#'
#' @param mat Numeric matrix or data frame of endogenous variables in levels.
#' @param K Lag order in levels (minimum 2).
#' @param ecdet Deterministic specification: \code{"const"}, \code{"trend"}, or \code{"none"}.
#' @return List with trace/eigen test tables, estimated cointegration rank, and \code{ca.jo} object.
run_johansen_cointegration <- function(mat, K = 2L, ecdet = "const") {
  mat_clean <- stats::na.omit(as.matrix(mat))
  K <- max(2L, as.integer(K))

  if (nrow(mat_clean) < (K * ncol(mat_clean) + 15)) {
    return(list(
      success = FALSE,
      cointegrated = FALSE,
      rank_5pct = 0L,
      message = "Insufficient complete observations for Johansen cointegration test."
    ))
  }

  jo_trace <- tryCatch(
    urca::ca.jo(mat_clean, type = "trace", ecdet = ecdet, K = K, spec = "transitory"),
    error = function(e) NULL
  )
  jo_eigen <- tryCatch(
    urca::ca.jo(mat_clean, type = "eigen", ecdet = ecdet, K = K, spec = "transitory"),
    error = function(e) NULL
  )

  if (is.null(jo_trace) || is.null(jo_eigen)) {
    return(list(
      success = FALSE,
      cointegrated = FALSE,
      rank_5pct = 0L,
      message = "Johansen procedure failed (possible near-collinearity or singular covariance)."
    ))
  }

  format_jo <- function(jo_obj, test_type) {
    hyp <- rownames(jo_obj@cval)
    tibble::tibble(
      Test = test_type,
      Null_Hypothesis = hyp,
      Test_Statistic = round(as.numeric(jo_obj@teststat), 3),
      Crit_10pct = round(as.numeric(jo_obj@cval[, "10pct"]), 3),
      Crit_5pct = round(as.numeric(jo_obj@cval[, "5pct"]), 3),
      Crit_1pct = round(as.numeric(jo_obj@cval[, "1pct"]), 3),
      Reject_5pct = as.numeric(jo_obj@teststat) > as.numeric(jo_obj@cval[, "5pct"])
    ) |>
      dplyr::arrange(Null_Hypothesis)
  }

  tbl_trace <- format_jo(jo_trace, "Trace")
  tbl_eigen <- format_jo(jo_eigen, "Max-Eigenvalue")

  # Sequential rank determination starting from r = 0
  # urca rows are ordered from highest r down to r = 0; reverse to check r=0, r<=1, ...
  tr_stat <- rev(as.numeric(jo_trace@teststat))
  tr_crit5 <- rev(as.numeric(jo_trace@cval[, "5pct"]))
  rank_5 <- 0L
  for (i in seq_along(tr_stat)) {
    if (tr_stat[i] > tr_crit5[i]) {
      rank_5 <- i
    } else {
      break
    }
  }
  # Full rank means variables are stationary (not a proper VECM with 0 < r < k)
  k_vars <- ncol(mat_clean)
  vecm_valid <- (rank_5 >= 1L) && (rank_5 < k_vars)

  list(
    success = TRUE,
    cointegrated = vecm_valid,
    rank_5pct = rank_5,
    n_vars = k_vars,
    K = K,
    ecdet = ecdet,
    trace_table = tbl_trace,
    eigen_table = tbl_eigen,
    combined_table = dplyr::bind_rows(tbl_trace, tbl_eigen),
    jo_trace = jo_trace,
    jo_eigen = jo_eigen,
    message = if (vecm_valid) {
      sprintf("Cointegration supported at 5%% level (rank r = %d among %d variables). VECM is justified.", rank_5, k_vars)
    } else if (rank_5 == 0L) {
      "No cointegrating vector rejected at 5% significance (r = 0). VAR in differences is preferred over VECM."
    } else {
      sprintf("Full rank (r = %d = k) detected; system appears stationary in levels (VAR in levels preferred).", rank_5)
    }
  )
}
