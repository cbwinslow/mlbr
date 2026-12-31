# metrics.R - Canonical vectorized scoring, calibration & plot-closure utilities

#' Binary Cross-Entropy (Log-Loss)
#'
#' Numerically stable, vectorized binary log-loss with probability clipping.
#' Fails fast on length mismatch, non-finite inputs, or labels outside `{0, 1}`.
#'
#' @param y Numeric or integer vector of binary outcomes (`0` or `1`).
#' @param p Numeric vector of predicted probabilities in `[0, 1]`.
#' @param eps Clipping floor/ceiling (default `1e-9`).
#' @return Scalar numeric mean binary log-loss.
#' @export
mlbr_logloss <- function(y, p, eps = 1e-9) {
  y <- as.numeric(y)
  p <- as.numeric(p)
  if (length(y) == 0L || length(y) != length(p)) {
    stop("mlbr_logloss(): `y` and `p` must be non-empty vectors of equal length.", call. = FALSE)
  }
  if (any(!is.finite(y)) || any(!is.finite(p))) {
    stop("mlbr_logloss(): `y` and `p` must contain only finite values.", call. = FALSE)
  }
  if (any(y != 0 & y != 1)) {
    stop("mlbr_logloss(): `y` must contain only binary 0/1 outcomes.", call. = FALSE)
  }
  if (!is.numeric(eps) || length(eps) != 1L || !is.finite(eps) || eps <= 0 || eps >= 0.5) {
    stop("mlbr_logloss(): `eps` must be a single finite number in (0, 0.5).", call. = FALSE)
  }
  p_clip <- pmin(pmax(p, eps), 1 - eps)
  -mean(y * log(p_clip) + (1 - y) * log(1 - p_clip))
}

#' Brier Score
#'
#' Mean squared error between predicted probabilities and binary outcomes.
#'
#' @param y Numeric or integer vector of binary outcomes (`0` or `1`).
#' @param p Numeric vector of predicted probabilities.
#' @return Scalar numeric Brier score.
#' @export
mlbr_brier <- function(y, p) {
  y <- as.numeric(y)
  p <- as.numeric(p)
  if (length(y) == 0L || length(y) != length(p)) {
    stop("mlbr_brier(): `y` and `p` must be non-empty vectors of equal length.", call. = FALSE)
  }
  if (any(!is.finite(y)) || any(!is.finite(p))) {
    stop("mlbr_brier(): `y` and `p` must contain only finite values.", call. = FALSE)
  }
  if (any(y != 0 & y != 1)) {
    stop("mlbr_brier(): `y` must contain only binary 0/1 outcomes.", call. = FALSE)
  }
  mean((p - y)^2)
}

#' Exact O(N log N) Mann-Whitney ROC AUC
#'
#' Fast, exact rank-based ROC AUC suitable for millions of rows (avoids slow
#' threshold sweeps). Returns `NA_real_` if `y` has only one class.
#'
#' @param y Numeric or integer vector of binary outcomes (`0` or `1`).
#' @param p Numeric vector of predicted scores or probabilities.
#' @return Scalar numeric ROC AUC in `[0, 1]`, or `NA_real_` if degenerate.
#' @export
mlbr_auc <- function(y, p) {
  y <- as.numeric(y)
  p <- as.numeric(p)
  if (length(y) == 0L || length(y) != length(p)) {
    stop("mlbr_auc(): `y` and `p` must be non-empty vectors of equal length.", call. = FALSE)
  }
  if (any(!is.finite(y)) || any(!is.finite(p))) {
    stop("mlbr_auc(): `y` and `p` must contain only finite values.", call. = FALSE)
  }
  if (any(y != 0 & y != 1)) {
    stop("mlbr_auc(): `y` must contain only binary 0/1 outcomes.", call. = FALSE)
  }
  n1 <- sum(y == 1)
  n0 <- length(y) - n1
  if (n1 == 0 || n0 == 0) return(NA_real_)
  r <- rank(p, ties.method = "average")
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (as.numeric(n1) * as.numeric(n0))
}

#' Expected Calibration Error (ECE)
#'
#' Computes weighted mean absolute calibration error across quantile or
#' equal-width probability bins, optionally returning the per-bin calibration
#' tibble.
#'
#' @param y Numeric or integer vector of binary outcomes (`0` or `1`).
#' @param p Numeric vector of predicted probabilities in `[0, 1]`.
#' @param n_bins Integer number of calibration bins (default `10L`).
#' @param strategy Binning strategy: `"quantile"` (default) or `"uniform"`.
#' @param return_bins Logical; if `TRUE`, returns a list with `ece` and `bins`.
#' @return Scalar numeric ECE (or list with `ece` and `bins` tibble).
#' @export
mlbr_ece <- function(y, p, n_bins = 10L, strategy = c("quantile", "uniform"),
                     return_bins = FALSE) {
  strategy <- match.arg(strategy)
  y <- as.numeric(y)
  p <- as.numeric(p)
  n_bins <- as.integer(n_bins)
  if (length(y) == 0L || length(y) != length(p)) {
    stop("mlbr_ece(): `y` and `p` must be non-empty vectors of equal length.", call. = FALSE)
  }
  if (any(!is.finite(y)) || any(!is.finite(p))) {
    stop("mlbr_ece(): `y` and `p` must contain only finite values.", call. = FALSE)
  }
  if (any(y != 0 & y != 1)) {
    stop("mlbr_ece(): `y` must contain only binary 0/1 outcomes.", call. = FALSE)
  }
  if (length(n_bins) != 1L || is.na(n_bins) || n_bins < 2L) {
    stop("mlbr_ece(): `n_bins` must be an integer >= 2.", call. = FALSE)
  }

  if (strategy == "quantile") {
    qs <- unique(stats::quantile(p, probs = seq(0, 1, length.out = n_bins + 1L), names = FALSE))
    if (length(qs) < 2L) {
      bin_id <- rep(1L, length(p))
    } else {
      bin_id <- as.integer(cut(p, breaks = qs, include.lowest = TRUE, labels = FALSE))
    }
  } else {
    brks <- seq(0, 1, length.out = n_bins + 1L)
    p_clamped <- pmin(pmax(p, 0), 1)
    bin_id <- as.integer(cut(p_clamped, breaks = brks, include.lowest = TRUE, labels = FALSE))
  }

  n_total <- length(y)
  uniq_bins <- sort(unique(bin_id))
  rows <- lapply(uniq_bins, function(b) {
    idx <- which(bin_id == b)
    n_b <- length(idx)
    mp <- mean(p[idx])
    my <- mean(y[idx])
    tibble::tibble(
      bin = b,
      n = n_b,
      weight = n_b / n_total,
      mean_pred = mp,
      mean_obs = my,
      abs_gap = abs(mp - my)
    )
  })
  bins_tbl <- dplyr::bind_rows(rows)
  ece_val <- sum(bins_tbl$weight * bins_tbl$abs_gap)

  if (isTRUE(return_bins)) {
    return(list(ece = ece_val, bins = bins_tbl))
  }
  ece_val
}

#' Root Mean Squared Error (RMSE)
#'
#' @param y Numeric vector of observed continuous targets.
#' @param yhat Numeric vector of predicted values.
#' @return Scalar numeric RMSE.
#' @export
mlbr_rmse <- function(y, yhat) {
  y <- as.numeric(y)
  yhat <- as.numeric(yhat)
  if (length(y) == 0L || length(y) != length(yhat)) {
    stop("mlbr_rmse(): `y` and `yhat` must be non-empty vectors of equal length.", call. = FALSE)
  }
  if (any(!is.finite(y)) || any(!is.finite(yhat))) {
    stop("mlbr_rmse(): `y` and `yhat` must contain only finite values.", call. = FALSE)
  }
  sqrt(mean((yhat - y)^2))
}

#' Mean Absolute Error (MAE)
#'
#' @param y Numeric vector of observed continuous targets.
#' @param yhat Numeric vector of predicted values.
#' @return Scalar numeric MAE.
#' @export
mlbr_mae <- function(y, yhat) {
  y <- as.numeric(y)
  yhat <- as.numeric(yhat)
  if (length(y) == 0L || length(y) != length(yhat)) {
    stop("mlbr_mae(): `y` and `yhat` must be non-empty vectors of equal length.", call. = FALSE)
  }
  if (any(!is.finite(y)) || any(!is.finite(yhat))) {
    stop("mlbr_mae(): `y` and `yhat` must contain only finite values.", call. = FALSE)
  }
  mean(abs(yhat - y))
}

#' Out-of-Sample Coefficient of Determination (R-squared)
#'
#' Computes \eqn{1 - \sum (y - \hat{y})^2 / \sum (y - \bar{y})^2}. Returns
#' `NA_real_` if `y` has zero variance.
#'
#' @param y Numeric vector of observed continuous targets.
#' @param yhat Numeric vector of predicted values.
#' @return Scalar numeric R-squared (can be negative out-of-sample).
#' @export
mlbr_r2 <- function(y, yhat) {
  y <- as.numeric(y)
  yhat <- as.numeric(yhat)
  if (length(y) == 0L || length(y) != length(yhat)) {
    stop("mlbr_r2(): `y` and `yhat` must be non-empty vectors of equal length.", call. = FALSE)
  }
  if (any(!is.finite(y)) || any(!is.finite(yhat))) {
    stop("mlbr_r2(): `y` and `yhat` must contain only finite values.", call. = FALSE)
  }
  sst <- sum((y - mean(y))^2)
  if (sst == 0) return(NA_real_)
  1 - sum((y - yhat)^2) / sst
}

#' Strip Heavy Local Environments from a ggplot2 Object Before Serialization
#'
#' Prevents 500 MB `.rds` closure bloat when `ggplot()` is constructed inside a
#' function scope holding large data frames. Safely re-parents `plot_env` and
#' mapping quosure environments to `globalenv()` when they are non-namespace
#' local frames.
#'
#' @param plot A `ggplot` object (other objects are returned unchanged).
#' @return The `ggplot` object with clean serialization environments.
#' @export
mlbr_strip_plot_env <- function(plot) {
  if (!inherits(plot, "ggplot")) return(plot)

  clean_env <- function(e) {
    if (is.environment(e) &&
        !inherits(e, "ggproto") &&
        !identical(e, globalenv()) &&
        !identical(e, emptyenv()) &&
        !identical(e, baseenv()) &&
        !isNamespace(e)) {
      return(globalenv())
    }
    e
  }

  clean_mapping <- function(m) {
    if (is.null(m) || length(m) == 0L) return(m)
    for (i in seq_along(m)) {
      if (inherits(m[[i]], "quosure") || inherits(m[[i]], "formula")) {
        environment(m[[i]]) <- clean_env(environment(m[[i]]))
      }
    }
    m
  }

  if (S7::S7_inherits(plot)) {
    pnames <- S7::prop_names(plot)
    if ("plot_env" %in% pnames) {
      S7::prop(plot, "plot_env") <- clean_env(S7::prop(plot, "plot_env"))
    }
    if ("mapping" %in% pnames) {
      S7::prop(plot, "mapping") <- clean_mapping(S7::prop(plot, "mapping"))
    }
    if ("layers" %in% pnames) {
      lays <- S7::prop(plot, "layers")
      for (k in seq_along(lays)) {
        if (!is.null(lays[[k]]$mapping)) {
          lays[[k]]$mapping <- clean_mapping(lays[[k]]$mapping)
        }
      }
      S7::prop(plot, "layers") <- lays
    }
    return(plot)
  }

  # Fallback for ggplot2 < 4.0 S3 list objects
  if (!is.null(plot$plot_env)) {
    plot$plot_env <- clean_env(plot$plot_env)
  }
  if (!is.null(plot$mapping)) {
    plot$mapping <- clean_mapping(plot$mapping)
  }
  if (!is.null(plot$layers)) {
    for (k in seq_along(plot$layers)) {
      if (!is.null(plot$layers[[k]]$mapping)) {
        plot$layers[[k]]$mapping <- clean_mapping(plot$layers[[k]]$mapping)
      }
    }
  }
  plot
}

#' Build a ggplot2 Object in a Clean Environment (Zero `.rds` Closure Bloat)
#'
#' Executes a plot-building function `fn(...)` after re-parenting `fn`'s
#' environment to `globalenv()` and stripping residual local plot environments.
#' This guarantees that `ggplot2` 4.0 `ggproto`/`S7` closures never capture
#' multi-million-row data frames from enclosing `main()` scopes when saved to
#' `.rds` files.
#'
#' @param fn A function that takes explicit data arguments and returns a `ggplot`.
#' @param ... Explicit arguments forwarded to `fn`.
#' @return A clean `ggplot` object safe for compact `saveRDS()` serialization.
#' @export
mlbr_clean_plot <- function(fn, ...) {
  if (!is.function(fn)) {
    stop("mlbr_clean_plot(): `fn` must be a function.", call. = FALSE)
  }
  environment(fn) <- globalenv()
  mlbr_strip_plot_env(fn(...))
}

#' Multi-Class Cross-Entropy (Log-Loss)
#'
#' Numerically stable, vectorized multi-class log-loss for an `N x K`
#' probability matrix whose columns are named by class label.
#'
#' @param y Character or factor vector of observed class labels (length `N`).
#' @param prob_mat Numeric matrix (`N x K`) of predicted probabilities with
#'   column names covering all observed labels in `y`.
#' @param eps Clipping floor/ceiling (default `1e-9`).
#' @return Scalar numeric mean multi-class log-loss.
#' @export
mlbr_multiclass_logloss <- function(y, prob_mat, eps = 1e-9) {
  y <- as.character(y)
  if (!is.matrix(prob_mat) || !is.numeric(prob_mat)) {
    stop("mlbr_multiclass_logloss(): `prob_mat` must be a numeric matrix.", call. = FALSE)
  }
  if (length(y) == 0L || nrow(prob_mat) != length(y)) {
    stop("mlbr_multiclass_logloss(): length(y) must match nrow(prob_mat) and be > 0.", call. = FALSE)
  }
  if (any(is.na(y)) || any(!is.finite(prob_mat))) {
    stop("mlbr_multiclass_logloss(): inputs must not contain NA or non-finite values.", call. = FALSE)
  }
  if (!is.numeric(eps) || length(eps) != 1L || !is.finite(eps) || eps <= 0 || eps >= 0.5) {
    stop("mlbr_multiclass_logloss(): `eps` must be a single finite number in (0, 0.5).", call. = FALSE)
  }
  cls <- colnames(prob_mat)
  if (is.null(cls) || any(!nzchar(cls))) {
    stop("mlbr_multiclass_logloss(): `prob_mat` must have non-empty column names.", call. = FALSE)
  }
  col_idx <- match(y, cls)
  if (any(is.na(col_idx))) {
    bad <- unique(y[is.na(col_idx)])
    stop(sprintf("mlbr_multiclass_logloss(): unknown labels in `y`: %s",
                 paste(bad, collapse = ", ")), call. = FALSE)
  }
  p_true <- prob_mat[cbind(seq_along(y), col_idx)]
  p_clip <- pmin(pmax(p_true, eps), 1 - eps)
  -mean(log(p_clip))
}

#' Multi-Class Brier Score
#'
#' Computes mean squared error across all `K` classes:
#' \eqn{\frac{1}{N} \sum_{i=1}^N \sum_{k=1}^K (p_{ik} - I(y_i = k))^2}.
#'
#' @param y Character or factor vector of observed class labels (length `N`).
#' @param prob_mat Numeric matrix (`N x K`) of predicted probabilities with
#'   column names covering all observed labels in `y`.
#' @return Scalar numeric multi-class Brier score in `[0, 2]`.
#' @export
mlbr_multiclass_brier <- function(y, prob_mat) {
  y <- as.character(y)
  if (!is.matrix(prob_mat) || !is.numeric(prob_mat)) {
    stop("mlbr_multiclass_brier(): `prob_mat` must be a numeric matrix.", call. = FALSE)
  }
  if (length(y) == 0L || nrow(prob_mat) != length(y)) {
    stop("mlbr_multiclass_brier(): length(y) must match nrow(prob_mat) and be > 0.", call. = FALSE)
  }
  if (any(is.na(y)) || any(!is.finite(prob_mat))) {
    stop("mlbr_multiclass_brier(): inputs must not contain NA or non-finite values.", call. = FALSE)
  }
  cls <- colnames(prob_mat)
  if (is.null(cls) || any(!nzchar(cls))) {
    stop("mlbr_multiclass_brier(): `prob_mat` must have non-empty column names.", call. = FALSE)
  }
  col_idx <- match(y, cls)
  if (any(is.na(col_idx))) {
    bad <- unique(y[is.na(col_idx)])
    stop(sprintf("mlbr_multiclass_brier(): unknown labels in `y`: %s",
                 paste(bad, collapse = ", ")), call. = FALSE)
  }
  p_true <- prob_mat[cbind(seq_along(y), col_idx)]
  mean(rowSums(prob_mat^2) - 2 * p_true + 1)
}

#' Denominator-Weighted Cluster-Resampled Bootstrap Delta (RMSE or Mean Loss)
#'
#' Computes the difference between candidate and baseline losses (`cand - base`)
#' in basis points using multinomial cluster resampling (`n_boot` replicates),
#' supporting exact observation weighting (e.g., `PA`, `AB`, `BF`) so evaluation
#' matches weighted training losses (`ADR-097`).
#'
#' @param loss_base Numeric vector of baseline per-observation losses (squared
#'   errors when `mode = "rmse"`, or linear/log-loss values when `mode = "mean"`).
#' @param loss_cand Numeric vector of candidate per-observation losses.
#' @param cluster_id Vector of cluster identifiers (e.g., `game_pk` or `batter_id`).
#' @param weights Optional positive numeric vector of observation weights; defaults
#'   to uniform weights `1.0`.
#' @param mode Character scalar: `"rmse"` (relative bps `10000 * (rc - rb) / rb`)
#'   or `"mean"` (absolute bps `10000 * (mc - mb)`).
#' @param n_boot Integer number of cluster-bootstrap replicates (default `4000L`).
#' @param seed Integer RNG seed for reproducibility.
#' @return A 1-row `tibble` with `n_obs`, `n_clusters`, `metric_base`,
#'   `metric_cand`, `delta_bps`, `ci_lo_bps`, `ci_hi_bps`, and `p_improve`.
#' @export
mlbr_boot_metric_delta <- function(loss_base, loss_cand, cluster_id,
                                   weights = NULL,
                                   mode = c("rmse", "mean"),
                                   n_boot = 4000L, seed = 42L) {
  mode <- match.arg(mode)
  if (length(loss_base) != length(loss_cand) || length(loss_base) != length(cluster_id)) {
    stop("mlbr_boot_metric_delta(): `loss_base`, `loss_cand`, and `cluster_id` must have equal length.", call. = FALSE)
  }
  if (is.null(weights)) weights <- rep(1.0, length(loss_base))
  if (length(weights) != length(loss_base)) {
    stop("mlbr_boot_metric_delta(): `weights` must match length of `loss_base`.", call. = FALSE)
  }
  ok <- is.finite(loss_base) & is.finite(loss_cand) & is.finite(weights) & weights > 0 & !is.na(cluster_id)
  if (!any(ok)) {
    stop("mlbr_boot_metric_delta(): no valid finite observations with positive weight.", call. = FALSE)
  }
  lb <- as.numeric(loss_base[ok])
  lc <- as.numeric(loss_cand[ok])
  w_obs <- as.numeric(weights[ok])
  cl <- as.character(cluster_id[ok])

  idx_by_cl <- split(seq_along(lb), cl)
  n_cl  <- length(idx_by_cl)
  cl_sb <- vapply(idx_by_cl, function(ix) sum(w_obs[ix] * lb[ix]), numeric(1))
  cl_sc <- vapply(idx_by_cl, function(ix) sum(w_obs[ix] * lc[ix]), numeric(1))
  cl_w  <- vapply(idx_by_cl, function(ix) sum(w_obs[ix]), numeric(1))

  eval_fn <- if (mode == "rmse") function(s, tw) sqrt(s / tw) else function(s, tw) s / tw
  val_b <- eval_fn(sum(cl_sb), sum(cl_w))
  val_c <- eval_fn(sum(cl_sc), sum(cl_w))
  delta_bps <- if (mode == "rmse") 10000 * (val_c - val_b) / val_b else 10000 * (val_c - val_b)

  set.seed(as.integer(seed))
  draws <- numeric(as.integer(n_boot))
  prob_cl <- rep(1 / n_cl, n_cl)
  for (b in seq_len(as.integer(n_boot))) {
    w <- as.integer(stats::rmultinom(1L, size = n_cl, prob = prob_cl))
    tw <- sum(w * cl_w)
    vb <- eval_fn(sum(w * cl_sb), tw)
    vc <- eval_fn(sum(w * cl_sc), tw)
    draws[b] <- if (mode == "rmse") 10000 * (vc - vb) / vb else 10000 * (vc - vb)
  }
  tibble::tibble(
    n_obs       = length(lb),
    n_clusters  = n_cl,
    metric_base = val_b,
    metric_cand = val_c,
    delta_bps   = delta_bps,
    ci_lo_bps   = unname(stats::quantile(draws, 0.025)),
    ci_hi_bps   = unname(stats::quantile(draws, 0.975)),
    p_improve   = mean(draws < 0)
  )
}

#' Symmetric Weighted Ridge Regression with Unpenalized Anchor Prior
#'
#' Fits a `glmnet::cv.glmnet` Ridge model (`alpha = 0`) with `penalty.factor = 0`
#' exclusively on `anchor_col` (e.g., Marcel prior) and uniform L2 shrinkage on
#' all covariates in `cov_cols`, preventing asymmetric OLS-vs-Ridge overfitting
#' when benchmarking feature sets (`ADR-097`).
#'
#' @param df_tr Training data frame.
#' @param df_te Test/scoring data frame.
#' @param y_col Name of numeric response column in `df_tr`.
#' @param anchor_col Name of unpenalized anchor/prior column in `df_tr` and `df_te`.
#' @param w_col Name of positive weight column in `df_tr` (or `NULL` for uniform).
#' @param cov_cols Character vector of covariate column names to shrink via L2.
#' @param nfolds Integer number of CV folds (default `5L`).
#' @param s Lambda selection rule passed to `predict.cv.glmnet` (`"lambda.min"` or `"lambda.1se"`).
#' @param seed Integer RNG seed for CV fold assignment.
#' @return A list with elements `cv` (`cv.glmnet` object) and `pred_te` (numeric vector).
#' @export
mlbr_fit_sym_ridge <- function(df_tr, df_te, y_col, anchor_col, w_col = NULL,
                               cov_cols, nfolds = 5L, s = "lambda.min", seed = 42L) {
  if (!requireNamespace("glmnet", quietly = TRUE)) {
    stop("mlbr_fit_sym_ridge(): package `glmnet` is required.", call. = FALSE)
  }
  req_tr <- c(y_col, anchor_col, cov_cols, if (!is.null(w_col)) w_col)
  req_te <- c(anchor_col, cov_cols)
  miss_tr <- setdiff(req_tr, names(df_tr))
  miss_te <- setdiff(req_te, names(df_te))
  if (length(miss_tr) > 0L) stop("mlbr_fit_sym_ridge(): missing training cols: ", paste(miss_tr, collapse = ", "), call. = FALSE)
  if (length(miss_te) > 0L) stop("mlbr_fit_sym_ridge(): missing test cols: ", paste(miss_te, collapse = ", "), call. = FALSE)

  X_tr <- as.matrix(df_tr[, c(anchor_col, cov_cols), drop = FALSE])
  X_te <- as.matrix(df_te[, c(anchor_col, cov_cols), drop = FALSE])
  y_tr <- as.numeric(df_tr[[y_col]])
  w_tr <- if (is.null(w_col)) rep(1.0, nrow(df_tr)) else as.numeric(df_tr[[w_col]])
  if (any(!is.finite(X_tr)) || any(!is.finite(y_tr)) || any(!is.finite(w_tr)) || any(w_tr <= 0)) {
    stop("mlbr_fit_sym_ridge(): training matrix, response, and weights must be finite (weights > 0).", call. = FALSE)
  }
  if (any(!is.finite(X_te))) {
    stop("mlbr_fit_sym_ridge(): test matrix contains non-finite values.", call. = FALSE)
  }
  pf <- c(0, rep(1, length(cov_cols)))
  set.seed(as.integer(seed))
  cv <- glmnet::cv.glmnet(X_tr, y_tr, alpha = 0, nfolds = as.integer(nfolds),
                          weights = w_tr, penalty.factor = pf)
  list(
    cv = cv,
    pred_te = as.numeric(stats::predict(cv, newx = X_te, s = s))
  )
}
