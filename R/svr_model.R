# ==============================================================================
# R/svr_model.R
# Support Vector Regression (kernlab::ksvm, RBF kernel) for direct multi-horizon
# monthly inflation forecasting.
#
# Strict chronological scaling & inner-validation tuning of cost C and epsilon
# inside the training set to prevent any standardization or hyperparameter leakage.
# ==============================================================================

#' Fit and Tune RBF-Kernel Support Vector Regression (SVR)
#'
#' @param train_df Supervised training data frame for horizon \code{h}.
#' @param feature_cols Character vector of predictor names.
#' @param seed Random seed.
#' @return List with fitted \code{ksvm} object, training scaler parameters,
#'   best hyperparameters, and residual SD.
fit_svr_model <- function(train_df, feature_cols, seed = 42L) {
  df <- train_df |>
    dplyr::filter(!is.na(Target_Delta)) |>
    dplyr::arrange(Origin_Date)

  avail <- intersect(feature_cols, names(df))
  sds <- vapply(avail, function(c) stats::sd(df[[c]], na.rm = TRUE), numeric(1))
  avail <- avail[!is.na(sds) & sds > 1e-8]

  n <- nrow(df)
  if (n < 30) {
    stop(sprintf("Insufficient training rows (%d) for SVR.", n))
  }

  val_n <- max(10L, min(24L, floor(n * 0.20)))
  split_idx <- n - val_n

  # Scale strictly on inner training slice during tuning
  X_tr_raw <- as.matrix(df[seq_len(split_idx), avail, drop = FALSE])
  tr_center <- colMeans(X_tr_raw)
  tr_scale  <- apply(X_tr_raw, 2, stats::sd)
  tr_scale[tr_scale < 1e-8] <- 1
  X_tr <- scale(X_tr_raw, center = tr_center, scale = tr_scale)
  y_tr <- as.numeric(df$Target_Delta[seq_len(split_idx)])

  X_va_raw <- as.matrix(df[(split_idx + 1L):n, avail, drop = FALSE])
  X_va <- scale(X_va_raw, center = tr_center, scale = tr_scale)
  base_va <- as.numeric(df$Base_Level[(split_idx + 1L):n])
  lvl_va  <- as.numeric(df$Target_Level[(split_idx + 1L):n])

  grid <- expand.grid(
    C = c(0.5, 2.0, 8.0),
    epsilon = c(0.05, 0.15),
    KEEP.OUT.ATTRS = FALSE
  )

  best_rmse <- Inf
  best_params <- list(C = 1.0, epsilon = 0.1)
  val_resids <- NULL

  for (i in seq_len(nrow(grid))) {
    set.seed(seed + i)
    fit_i <- tryCatch(
      kernlab::ksvm(
        x = X_tr,
        y = y_tr,
        type = "eps-svr",
        kernel = "rbfdot",
        C = grid$C[i],
        epsilon = grid$epsilon[i],
        scaled = FALSE
      ),
      error = function(e) NULL
    )
    if (is.null(fit_i)) next
    pred_delta <- as.numeric(kernlab::predict(fit_i, X_va))
    pred_lvl <- base_va + pred_delta
    rmse_i <- sqrt(mean((lvl_va - pred_lvl)^2, na.rm = TRUE))
    if (is.finite(rmse_i) && rmse_i < best_rmse) {
      best_rmse <- rmse_i
      best_params <- list(C = grid$C[i], epsilon = grid$epsilon[i])
      val_resids <- lvl_va - pred_lvl
    }
  }

  # Refit scaler & SVR on full training set
  X_full_raw <- as.matrix(df[, avail, drop = FALSE])
  full_center <- colMeans(X_full_raw)
  full_scale  <- apply(X_full_raw, 2, stats::sd)
  full_scale[full_scale < 1e-8] <- 1
  X_full <- scale(X_full_raw, center = full_center, scale = full_scale)
  y_full <- as.numeric(df$Target_Delta)

  set.seed(seed)
  final_fit <- kernlab::ksvm(
    x = X_full,
    y = y_full,
    type = "eps-svr",
    kernel = "rbfdot",
    C = best_params$C,
    epsilon = best_params$epsilon,
    scaled = FALSE
  )

  resid_sd <- if (!is.null(val_resids) && length(val_resids) >= 5) {
    stats::sd(val_resids, na.rm = TRUE)
  } else {
    stats::sd(y_full - as.numeric(kernlab::predict(final_fit, X_full)), na.rm = TRUE)
  }

  list(
    model_id = "svr",
    model_name = "Support Vector Regression (RBF)",
    model = final_fit,
    feature_cols = avail,
    scaler = list(center = full_center, scale = full_scale),
    best_params = best_params,
    inner_val_rmse = best_rmse,
    resid_sd = resid_sd
  )
}

#' Predict Inflation Levels & Empirical Prediction Intervals from SVR
#'
#' @param svr_obj Object returned by \code{fit_svr_model()}.
#' @param newdata Data frame with \code{Base_Level} and predictor columns.
#' @return Tibble with \code{Point_Forecast}, \code{Lo_80}, \code{Hi_80},
#'   \code{Lo_95}, \code{Hi_95}.
predict_svr_model <- function(svr_obj, newdata) {
  X_raw <- as.matrix(newdata[, svr_obj$feature_cols, drop = FALSE])
  X_sc  <- scale(X_raw, center = svr_obj$scaler$center, scale = svr_obj$scaler$scale)
  pred_delta <- as.numeric(kernlab::predict(svr_obj$model, X_sc))
  point_fc <- newdata$Base_Level + pred_delta
  sd_e <- svr_obj$resid_sd

  tibble::tibble(
    Point_Forecast = point_fc,
    Lo_80 = point_fc - stats::qnorm(0.90) * sd_e,
    Hi_80 = point_fc + stats::qnorm(0.90) * sd_e,
    Lo_95 = point_fc - stats::qnorm(0.975) * sd_e,
    Hi_95 = point_fc + stats::qnorm(0.975) * sd_e
  )
}
