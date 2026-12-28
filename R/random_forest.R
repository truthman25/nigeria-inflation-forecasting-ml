# ==============================================================================
# R/random_forest.R
# Random Forest (ranger) direct multi-horizon inflation forecasting model.
#
# Key methodological safeguards:
#   - Predicts horizon-h inflation change (Target_Delta = y_{t+h} - y_t) and
#     reconstructs level forecast y_hat_{t+h} = y_t + delta_hat, enabling tree
#     ensembles to track rising inflation regimes without flat-topping.
#   - Hyperparameters (mtry, min.node.size) are tuned strictly on a chronological
#     tail validation slice INSIDE the training period (zero leakage).
#   - Permutation importance and residual-based empirical prediction intervals
#     are extracted cleanly.
# ==============================================================================

#' Fit and Tune Random Forest Model via Chronological Inner Validation
#'
#' @param train_df Supervised training data frame for horizon \code{h} containing
#'   \code{Origin_Date}, \code{Base_Level}, \code{Target_Level}, \code{Target_Delta},
#'   and \code{feature_cols}.
#' @param feature_cols Character vector of predictor names.
#' @param seed Integer random seed for exact reproducibility.
#' @param num_trees Number of trees (default 500).
#' @return List with fitted \code{ranger} model, best hyperparameters,
#'   variable importance tibble, and residual SD for prediction intervals.
fit_random_forest_model <- function(train_df, feature_cols, seed = 42L, num_trees = 500L) {
  df <- train_df |>
    dplyr::filter(!is.na(Target_Delta)) |>
    dplyr::arrange(Origin_Date)

  avail <- intersect(feature_cols, names(df))
  # Remove zero-variance columns strictly within training set
  sds <- vapply(avail, function(c) stats::sd(df[[c]], na.rm = TRUE), numeric(1))
  avail <- avail[!is.na(sds) & sds > 1e-8]

  n <- nrow(df)
  if (n < 30) {
    stop(sprintf("Insufficient training rows (%d) for Random Forest.", n))
  }

  # Chronological inner validation split (last 20% of training rows, min 10)
  val_n <- max(10L, min(24L, floor(n * 0.20)))
  split_idx <- n - val_n
  inner_tr <- df[seq_len(split_idx), c("Target_Delta", avail), drop = FALSE]
  inner_va <- df[(split_idx + 1L):n, c("Target_Delta", "Base_Level", "Target_Level", avail), drop = FALSE]

  p <- length(avail)
  grid <- expand.grid(
    mtry = unique(pmax(2L, pmin(p, c(floor(sqrt(p)), floor(p / 3))))),
    min.node.size = c(3L, 8L),
    KEEP.OUT.ATTRS = FALSE
  )

  best_rmse <- Inf
  best_params <- list(mtry = grid$mtry[1], min.node.size = grid$min.node.size[1])
  val_resids <- NULL

  for (i in seq_len(nrow(grid))) {
    set.seed(seed + i)
    m <- ranger::ranger(
      Target_Delta ~ .,
      data = inner_tr,
      num.trees = 200L,
      mtry = grid$mtry[i],
      min.node.size = grid$min.node.size[i],
      seed = seed + i,
      num.threads = 2L
    )
    pred_delta <- stats::predict(m, data = inner_va[, avail, drop = FALSE])$predictions
    pred_lvl <- inner_va$Base_Level + pred_delta
    rmse_i <- sqrt(mean((inner_va$Target_Level - pred_lvl)^2, na.rm = TRUE))
    if (is.finite(rmse_i) && rmse_i < best_rmse) {
      best_rmse <- rmse_i
      best_params <- list(mtry = grid$mtry[i], min.node.size = grid$min.node.size[i])
      val_resids <- inner_va$Target_Level - pred_lvl
    }
  }

  # Refit final model on full training set with best hyperparameters
  set.seed(seed)
  final_fit <- ranger::ranger(
    Target_Delta ~ .,
    data = df[, c("Target_Delta", avail), drop = FALSE],
    num.trees = as.integer(num_trees),
    mtry = best_params$mtry,
    min.node.size = best_params$min.node.size,
    importance = "permutation",
    seed = seed,
    num.threads = 1L
  )

  imp <- ranger::importance(final_fit)
  imp_tbl <- tibble::tibble(
    Feature = names(imp),
    Importance = as.numeric(imp)
  ) |>
    dplyr::arrange(dplyr::desc(Importance))

  resid_sd <- if (!is.null(val_resids) && length(val_resids) >= 5) {
    stats::sd(val_resids, na.rm = TRUE)
  } else {
    sqrt(final_fit$prediction.error)
  }

  list(
    model_id = "random_forest",
    model_name = "Random Forest (ranger)",
    model = final_fit,
    feature_cols = avail,
    best_params = best_params,
    inner_val_rmse = best_rmse,
    resid_sd = resid_sd,
    importance = imp_tbl
  )
}

#' Predict Inflation Levels & Empirical Prediction Intervals from Random Forest
#'
#' @param rf_obj Object returned by \code{fit_random_forest_model()}.
#' @param newdata Data frame with \code{Base_Level} and predictor columns.
#' @return Tibble with \code{Point_Forecast}, \code{Lo_80}, \code{Hi_80},
#'   \code{Lo_95}, \code{Hi_95}.
predict_random_forest_model <- function(rf_obj, newdata) {
  preds_delta <- stats::predict(
    rf_obj$model,
    data = newdata[, rf_obj$feature_cols, drop = FALSE]
  )$predictions
  point_fc <- newdata$Base_Level + as.numeric(preds_delta)
  sd_e <- rf_obj$resid_sd

  tibble::tibble(
    Point_Forecast = point_fc,
    Lo_80 = point_fc - stats::qnorm(0.90) * sd_e,
    Hi_80 = point_fc + stats::qnorm(0.90) * sd_e,
    Lo_95 = point_fc - stats::qnorm(0.975) * sd_e,
    Hi_95 = point_fc + stats::qnorm(0.975) * sd_e
  )
}
