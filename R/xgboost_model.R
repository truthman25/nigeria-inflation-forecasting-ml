# ==============================================================================
# R/xgboost_model.R
# Extreme Gradient Boosting (xgboost) direct multi-horizon inflation model.
#
# Uses strictly chronological inner validation inside the training window for
# hyperparameter & tree-count tuning (preventing overfitting on monthly macro
# sample sizes), predicts Target_Delta (y_{t+h} - y_t), and reconstructs level
# forecasts with validation-calibrated empirical prediction intervals.
# ==============================================================================

#' Fit and Tune XGBoost Regressor via Chronological Inner Validation
#'
#' @param train_df Supervised training data frame for horizon \code{h}.
#' @param feature_cols Character vector of predictor names.
#' @param seed Random seed.
#' @return List with fitted \code{xgb.Booster}, best hyperparameters,
#'   gain importance tibble, and residual SD.
fit_xgboost_model <- function(train_df, feature_cols, seed = 42L) {
  df <- train_df |>
    dplyr::filter(!is.na(Target_Delta)) |>
    dplyr::arrange(Origin_Date)

  avail <- intersect(feature_cols, names(df))
  sds <- vapply(avail, function(c) stats::sd(df[[c]], na.rm = TRUE), numeric(1))
  avail <- avail[!is.na(sds) & sds > 1e-8]

  n <- nrow(df)
  if (n < 30) {
    stop(sprintf("Insufficient training rows (%d) for XGBoost.", n))
  }

  val_n <- max(10L, min(24L, floor(n * 0.20)))
  split_idx <- n - val_n

  X_tr <- as.matrix(df[seq_len(split_idx), avail, drop = FALSE])
  y_tr <- as.numeric(df$Target_Delta[seq_len(split_idx)])
  X_va <- as.matrix(df[(split_idx + 1L):n, avail, drop = FALSE])
  y_va <- as.numeric(df$Target_Delta[(split_idx + 1L):n])
  base_va <- as.numeric(df$Base_Level[(split_idx + 1L):n])
  lvl_va <- as.numeric(df$Target_Level[(split_idx + 1L):n])

  dtr <- xgboost::xgb.DMatrix(data = X_tr, label = y_tr)
  dva <- xgboost::xgb.DMatrix(data = X_va, label = y_va)

  grid <- expand.grid(
    max_depth = c(2L, 3L),
    eta = c(0.04, 0.08),
    subsample = c(0.8),
    colsample_bytree = c(0.8),
    reg_lambda = c(1.0, 5.0),
    KEEP.OUT.ATTRS = FALSE
  )

  best_rmse <- Inf
  best_cfg <- NULL
  best_nrounds <- 50L
  val_resids <- NULL

  for (i in seq_len(nrow(grid))) {
    set.seed(seed + i)
    params <- list(
      objective = "reg:squarederror",
      eval_metric = "rmse",
      max_depth = grid$max_depth[i],
      eta = grid$eta[i],
      subsample = grid$subsample[i],
      colsample_bytree = grid$colsample_bytree[i],
      reg_lambda = grid$reg_lambda[i],
      min_child_weight = 3,
      nthread = 2L
    )

    fit_i <- tryCatch(
      xgboost::xgb.train(
        params = params,
        data = dtr,
        nrounds = 120L,
        evals = list(val = dva),
        early_stopping_rounds = 15L,
        verbose = 0L
      ),
      error = function(e) {
        xgboost::xgb.train(
          params = params,
          data = dtr,
          nrounds = 70L,
          verbose = 0L
        )
      }
    )

    pred_delta <- as.numeric(stats::predict(fit_i, dva))
    pred_lvl <- base_va + pred_delta
    rmse_i <- sqrt(mean((lvl_va - pred_lvl)^2, na.rm = TRUE))

    if (is.finite(rmse_i) && rmse_i < best_rmse) {
      best_rmse <- rmse_i
      best_cfg <- params
      n_best <- tryCatch({
        bi <- fit_i$best_iteration
        if (is.null(bi) || is.na(bi) || bi < 10L) 60L else as.integer(bi)
      }, error = function(e) 60L)
      best_nrounds <- n_best
      val_resids <- lvl_va - pred_lvl
    }
  }

  # Refit on full training matrix
  X_full <- as.matrix(df[, avail, drop = FALSE])
  y_full <- as.numeric(df$Target_Delta)
  dfull <- xgboost::xgb.DMatrix(data = X_full, label = y_full)

  set.seed(seed)
  final_fit <- xgboost::xgb.train(
    params = best_cfg,
    data = dfull,
    nrounds = max(20L, best_nrounds),
    verbose = 0L
  )

  imp_tbl <- tryCatch({
    imp_raw <- xgboost::xgb.importance(feature_names = avail, model = final_fit)
    tibble::as_tibble(imp_raw) |>
      dplyr::transmute(Feature = Feature, Importance = Gain, Cover = Cover, Frequency = Frequency) |>
      dplyr::arrange(dplyr::desc(Importance))
  }, error = function(e) {
    tibble::tibble(Feature = avail, Importance = 0)
  })

  resid_sd <- if (!is.null(val_resids) && length(val_resids) >= 5) {
    stats::sd(val_resids, na.rm = TRUE)
  } else {
    stats::sd(y_full - as.numeric(stats::predict(final_fit, dfull)), na.rm = TRUE)
  }

  list(
    model_id = "xgboost",
    model_name = "XGBoost (xgboost)",
    model = final_fit,
    feature_cols = avail,
    best_params = c(best_cfg, list(nrounds = best_nrounds)),
    inner_val_rmse = best_rmse,
    resid_sd = resid_sd,
    importance = imp_tbl
  )
}

#' Predict Inflation Levels & Empirical Prediction Intervals from XGBoost
#'
#' @param xgb_obj Object returned by \code{fit_xgboost_model()}.
#' @param newdata Data frame with \code{Base_Level} and predictor columns.
#' @return Tibble with \code{Point_Forecast}, \code{Lo_80}, \code{Hi_80},
#'   \code{Lo_95}, \code{Hi_95}.
predict_xgboost_model <- function(xgb_obj, newdata) {
  X_new <- as.matrix(newdata[, xgb_obj$feature_cols, drop = FALSE])
  dnew <- xgboost::xgb.DMatrix(data = X_new)
  pred_delta <- as.numeric(stats::predict(xgb_obj$model, dnew))
  point_fc <- newdata$Base_Level + pred_delta
  sd_e <- xgb_obj$resid_sd

  tibble::tibble(
    Point_Forecast = point_fc,
    Lo_80 = point_fc - stats::qnorm(0.90) * sd_e,
    Hi_80 = point_fc + stats::qnorm(0.90) * sd_e,
    Lo_95 = point_fc - stats::qnorm(0.975) * sd_e,
    Hi_95 = point_fc + stats::qnorm(0.975) * sd_e
  )
}
