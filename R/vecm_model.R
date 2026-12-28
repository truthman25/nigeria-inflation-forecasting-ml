# ==============================================================================
# R/vecm_model.R
# Vector Error Correction Model (VECM) — Conditionally Estimated ONLY When
# Johansen Cointegration Conditions (0 < rank < k at 5%) Are Empirically Met.
# ==============================================================================

#' Fit Vector Error Correction Model (VECM) Conditionally on Johansen Test
#'
#' Evaluates optimal level lag order \code{K}, performs the Johansen trace and
#' max-eigenvalue cointegration tests via \code{run_johansen_cointegration()},
#' and estimates the VECM (\code{urca::cajorls} and level-representation
#' \code{vars::vec2var}) strictly when \code{0 < r < k}.
#'
#' @param df Data frame ordered chronologically by \code{Date}.
#' @param vars_cols Character vector of $I(1)$ endogenous level variables
#'   (first variable is target inflation).
#' @param lag_max Maximum lag in levels for \code{VARselect}.
#' @param ecdet Deterministic specification in cointegrating relation (\code{"const"}).
#' @return List with \code{eligible}, \code{johansen}, \code{vecm_rls},
#'   \code{vec2var_model}, \code{cointegrating_vector}, and \code{message}.
fit_vecm_model <- function(df,
                           vars_cols = c("headline_inflation", "log_fx_ngn_usd", "log_m2_ngn_bn", "mpr_pct", "log_brent_usd"),
                           lag_max = 6L,
                           ecdet = "const") {
  avail <- intersect(vars_cols, names(df))
  if (length(avail) < 2) {
    return(list(
      model_id = "vecm",
      eligible = FALSE,
      message = "VECM requires at least 2 available level variables."
    ))
  }

  sub <- df |>
    dplyr::select(Date, dplyr::all_of(avail)) |>
    dplyr::arrange(Date) |>
    tidyr::drop_na()

  if (nrow(sub) < 40) {
    return(list(
      model_id = "vecm",
      eligible = FALSE,
      message = sprintf("Insufficient complete rows (%d) for Johansen/VECM estimation.", nrow(sub))
    ))
  }

  mat_lvl <- as.matrix(sub[, avail, drop = FALSE])
  storage.mode(mat_lvl) <- "double"

  max_k <- max(2L, min(as.integer(lag_max), floor((nrow(mat_lvl) - 15) / (ncol(mat_lvl) + 2))))
  sel <- vars::VARselect(mat_lvl, lag.max = max_k, type = "const")
  K_opt <- max(2L, min(as.integer(sel$selection["SC(n)"]), max_k))

  jo <- run_johansen_cointegration(mat_lvl, K = K_opt, ecdet = ecdet)

  if (!isTRUE(jo$cointegrated)) {
    return(list(
      model_id = "vecm",
      model_name = "VECM (Not Eligible — No Cointegration)",
      eligible = FALSE,
      vars_cols = avail,
      target_var = avail[1],
      K = K_opt,
      rank = jo$rank_5pct,
      johansen = jo,
      message = jo$message
    ))
  }

  r_use <- jo$rank_5pct
  rls_fit <- urca::cajorls(jo$jo_trace, r = r_use)
  v2v_fit <- vars::vec2var(jo$jo_trace, r = r_use)

  beta_mat <- as.data.frame(rls_fit$beta)
  beta_tbl <- tibble::tibble(Term = rownames(beta_mat)) |>
    dplyr::bind_cols(dplyr::mutate(beta_mat, dplyr::across(dplyr::everything(), ~ round(.x, 4))))

  list(
    model_id = "vecm",
    model_name = sprintf("VECM(K=%d, r=%d)", K_opt, r_use),
    eligible = TRUE,
    vars_cols = avail,
    target_var = avail[1],
    K = K_opt,
    rank = r_use,
    last_train_date = max(sub$Date),
    johansen = jo,
    vecm_rls = rls_fit,
    vec2var_model = v2v_fit,
    cointegrating_vector = beta_tbl,
    message = jo$message
  )
}

#' Forecast Target Variable from Fitted VECM (via vec2var Level Representation)
#'
#' @param vecm_obj Object returned by \code{fit_vecm_model()}.
#' @param h Forecast horizon in months.
#' @return Tibble with \code{Date}, \code{Horizon}, \code{Point_Forecast},
#'   \code{Lo_80}, \code{Hi_80}, \code{Lo_95}, \code{Hi_95}.
forecast_vecm_model <- function(vecm_obj, h = 12L) {
  if (!isTRUE(vecm_obj$eligible)) {
    stop(sprintf("Cannot forecast from VECM: %s", vecm_obj$message))
  }
  h <- as.integer(h)
  target <- vecm_obj$target_var

  pred_80 <- stats::predict(vecm_obj$vec2var_model, n.ahead = h, ci = 0.80)$fcst[[target]]
  pred_95 <- stats::predict(vecm_obj$vec2var_model, n.ahead = h, ci = 0.95)$fcst[[target]]

  fc_dates <- seq(
    lubridate::floor_date(as.Date(vecm_obj$last_train_date), "month") %m+% months(1),
    by = "month",
    length.out = h
  )

  tibble::tibble(
    Date = fc_dates,
    Horizon = seq_len(h),
    Point_Forecast = as.numeric(pred_95[, "fcst"]),
    Lo_80 = as.numeric(pred_80[, "lower"]),
    Hi_80 = as.numeric(pred_80[, "upper"]),
    Lo_95 = as.numeric(pred_95[, "lower"]),
    Hi_95 = as.numeric(pred_95[, "upper"])
  )
}
