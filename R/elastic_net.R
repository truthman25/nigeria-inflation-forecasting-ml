# ==============================================================================
# R/elastic_net.R
# Elastic Net Regularised Regression (glmnet) for direct multi-horizon monthly
# inflation forecasting.
#
# Tunes mixing parameter alpha in {0.0, 0.2, 0.5, 0.8, 1.0} and penalty lambda
# strictly via chronological expanding/tail validation inside the training set
# (never random k-fold shuffling), preserving temporal structure and yielding
# sparse, interpretable standardized macroeconomic coefficients.
# ==============================================================================

#' Fit and Tune Elastic Net Regression via Chronological Inner Validation
#'
#' @param train_df Supervised training data frame for horizon \code{h}.
#' @param feature_cols Character vector of predictor names.
#' @param seed Random seed.
#' @return List with fitted \code{glmnet} object, best \code{alpha} and \code{lambda},
#'   non-zero coefficient table, and residual SD.
fit_elastic_net_model <- function(train_df, feature_cols, seed = 42L) {
  df <- train_df |>
    dplyr::filter(!is.na(Target_Delta)) |>
    dplyr::arrange(Origin_Date)

  avail <- intersect(feature_cols, names(df))
  sds <- vapply(avail, function(c) stats::sd(df[[c]], na.rm = TRUE), numeric(1))
  avail <- avail[!is.na(sds) & sds > 1e-8]

  n <- nrow(df)
  if (n < 30) {
    stop(sprintf("Insufficient training rows (%d) for Elastic Net.", n))
  }

  val_n <- max(10L, min(24L, floor(n * 0.20)))
  split_idx <- n - val_n

  X_tr <- as.matrix(df[seq_len(split_idx), avail, drop = FALSE])
  y_tr <- as.numeric(df$Target_Delta[seq_len(split_idx)])
  X_va <- as.matrix(df[(split_idx + 1L):n, avail, drop = FALSE])
  base_va <- as.numeric(df$Base_Level[(split_idx + 1L):n])
  lvl_va  <- as.numeric(df$Target_Level[(split_idx + 1L):n])

  alphas <- c(0.0, 0.2, 0.5, 0.8, 1.0)
  best_rmse <- Inf
  best_alpha <- 0.5
  best_lambda <- 0.1
  val_resids <- NULL

  set.seed(seed)
  for (a in alphas) {
    fit_path <- glmnet::glmnet(x = X_tr, y = y_tr, alpha = a, standardize = TRUE)
    preds_mat <- stats::predict(fit_path, newx = X_va)
    for (j in seq_along(fit_path$lambda)) {
      pred_lvl <- base_va + as.numeric(preds_mat[, j])
      rmse_j <- sqrt(mean((lvl_va - pred_lvl)^2, na.rm = TRUE))
      if (is.finite(rmse_j) && rmse_j < best_rmse) {
        best_rmse <- rmse_j
        best_alpha <- a
        best_lambda <- fit_path$lambda[j]
        val_resids <- lvl_va - pred_lvl
      }
    }
  }

  # Refit on full training set using best alpha and lambda
  X_full <- as.matrix(df[, avail, drop = FALSE])
  y_full <- as.numeric(df$Target_Delta)
  final_fit <- glmnet::glmnet(x = X_full, y = y_full, alpha = best_alpha, standardize = TRUE)

  coef_vec <- as.matrix(stats::coef(final_fit, s = best_lambda))
  coef_tbl <- tibble::tibble(
    Feature = rownames(coef_vec),
    Coefficient = as.numeric(coef_vec[, 1])
  ) |>
    dplyr::filter(Feature != "(Intercept)", abs(Coefficient) > 1e-6) |>
    dplyr::arrange(dplyr::desc(abs(Coefficient)))

  resid_sd <- if (!is.null(val_resids) && length(val_resids) >= 5) {
    stats::sd(val_resids, na.rm = TRUE)
  } else {
    stats::sd(y_full - as.numeric(stats::predict(final_fit, newx = X_full, s = best_lambda)), na.rm = TRUE)
  }

  list(
    model_id = "elastic_net",
    model_name = sprintf("Elastic Net (alpha=%.1f)", best_alpha),
    model = final_fit,
    feature_cols = avail,
    best_params = list(alpha = best_alpha, lambda = best_lambda),
    inner_val_rmse = best_rmse,
    resid_sd = resid_sd,
    coefficients = coef_tbl
  )
}

#' Predict Inflation Levels & Empirical Prediction Intervals from Elastic Net
#'
#' @param enet_obj Object returned by \code{fit_elastic_net_model()}.
#' @param newdata Data frame with \code{Base_Level} and predictor columns.
#' @return Tibble with \code{Point_Forecast}, \code{Lo_80}, \code{Hi_80},
#'   \code{Lo_95}, \code{Hi_95}.
predict_elastic_net_model <- function(enet_obj, newdata) {
  X_new <- as.matrix(newdata[, enet_obj$feature_cols, drop = FALSE])
  pred_delta <- as.numeric(stats::predict(enet_obj$model, newx = X_new, s = enet_obj$best_params$lambda))
  point_fc <- newdata$Base_Level + pred_delta
  sd_e <- enet_obj$resid_sd

  tibble::tibble(
    Point_Forecast = point_fc,
    Lo_80 = point_fc - stats::qnorm(0.90) * sd_e,
    Hi_80 = point_fc + stats::qnorm(0.90) * sd_e,
    Lo_95 = point_fc - stats::qnorm(0.975) * sd_e,
    Hi_95 = point_fc + stats::qnorm(0.975) * sd_e
  )
}
