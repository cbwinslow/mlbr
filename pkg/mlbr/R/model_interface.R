# model_interface.R - Polymorphic S3 model contract for mlbr

#' Construct a Base Polymorphic `mlbr_model` Object
#'
#' Lightweight S3 wrapper giving every `mlbr` statistical or ML model a shared
#' polymorphic contract: `mlbr_predict()`, `mlbr_evaluate()`, `mlbr_calibrate()`,
#' `print()`, and `summary()`.
#'
#' @param fit Underlying fitted model object (e.g. `glm`, `lm`, `xgb.Booster`, list).
#' @param model_type Character string identifying the model family.
#' @param task Prediction task: `"binary"`, `"continuous"`, or `"multiclass"`.
#' @param target Optional character name of the target variable.
#' @param features Character vector of required feature column names.
#' @param metadata Optional named list of provenance metadata (train window, ADR, etc.).
#' @param class Optional subclass name(s) prepended before `"mlbr_model"`.
#' @return An S3 object inheriting from `"mlbr_model"`.
#' @export
new_mlbr_model <- function(fit,
                           model_type,
                           task = c("binary", "continuous", "multiclass"),
                           target = NULL,
                           features = character(),
                           metadata = list(),
                           class = character()) {
  task <- match.arg(task)
  if (!is.character(model_type) || length(model_type) != 1L || !nzchar(model_type)) {
    stop("new_mlbr_model(): `model_type` must be a non-empty character scalar.", call. = FALSE)
  }
  structure(
    list(
      fit = fit,
      model_type = model_type,
      task = task,
      target = target,
      features = as.character(features),
      metadata = metadata
    ),
    class = unique(c(class, "mlbr_model"))
  )
}

#' Wrap a Fitted `glm` or `lm` Object as a Polymorphic `mlbr_linear_model`
#'
#' @param fit A fitted `glm` or `lm` object.
#' @param target Optional target variable name.
#' @param features Optional character vector of required feature names.
#' @param task `"binary"` (default for binomial `glm`) or `"continuous"`.
#' @param metadata Optional named list of metadata.
#' @return An S3 object of class `c("mlbr_linear_model", "mlbr_model")`.
#' @export
mlbr_linear_model <- function(fit,
                              target = NULL,
                              features = character(),
                              task = NULL,
                              metadata = list()) {
  if (!inherits(fit, c("glm", "lm"))) {
    stop("mlbr_linear_model(): `fit` must inherit from `glm` or `lm`.", call. = FALSE)
  }
  if (is.null(task)) {
    is_binom <- inherits(fit, "glm") && identical(stats::family(fit)$family, "binomial")
    task <- if (is_binom) "binary" else "continuous"
  } else {
    task <- match.arg(task, c("binary", "continuous"))
  }
  if (length(features) == 0L) {
    trm <- stats::terms(fit)
    features <- attr(trm, "term.labels")
  }
  new_mlbr_model(
    fit = fit,
    model_type = if (inherits(fit, "glm")) "glm" else "lm",
    task = task,
    target = target,
    features = features,
    metadata = metadata,
    class = "mlbr_linear_model"
  )
}

#' Polymorphic Prediction Generic for `mlbr_model` Objects
#'
#' @param object An `mlbr_model` object.
#' @param newdata Data frame or tibble of predictors.
#' @param ... Additional method-specific arguments.
#' @return Numeric vector (or matrix for multiclass) of predictions.
#' @export
mlbr_predict <- function(object, newdata, ...) {
  UseMethod("mlbr_predict")
}

#' @export
mlbr_predict.mlbr_model <- function(object, newdata, ...) {
  stop(sprintf(
    "No `mlbr_predict()` method implemented for model class: %s",
    paste(class(object), collapse = ", ")
  ), call. = FALSE)
}

#' @export
mlbr_predict.mlbr_linear_model <- function(object, newdata, ...) {
  if (!is.data.frame(newdata)) {
    stop("mlbr_predict.mlbr_linear_model(): `newdata` must be a data.frame.", call. = FALSE)
  }
  if (inherits(object$fit, "glm")) {
    as.numeric(stats::predict(object$fit, newdata = newdata, type = "response", ...))
  } else {
    as.numeric(stats::predict(object$fit, newdata = newdata, ...))
  }
}

#' Polymorphic Evaluation Generic for `mlbr_model` Objects
#'
#' Evaluates predictions on `newdata` against observed `y` using the canonical
#' `mlbr` metric suite (`mlbr_logloss`, `mlbr_brier`, `mlbr_auc`, `mlbr_ece` for
#' binary tasks; `mlbr_rmse`, `mlbr_mae`, `mlbr_r2` for continuous tasks).
#'
#' @param object An `mlbr_model` object.
#' @param newdata Data frame or tibble of predictors.
#' @param y Numeric vector of observed outcomes.
#' @param ... Additional arguments passed to `mlbr_predict()`.
#' @return A 1-row `tibble` of standardized evaluation metrics.
#' @export
mlbr_evaluate <- function(object, newdata, y, ...) {
  UseMethod("mlbr_evaluate")
}

#' @export
mlbr_evaluate.mlbr_model <- function(object, newdata, y, ...) {
  preds <- mlbr_predict(object, newdata, ...)
  if (object$task == "binary") {
    tibble::tibble(
      model_type = object$model_type,
      task = object$task,
      n = length(y),
      logloss = mlbr_logloss(y, preds),
      brier = mlbr_brier(y, preds),
      auc = mlbr_auc(y, preds),
      ece = mlbr_ece(y, preds)
    )
  } else if (object$task == "continuous") {
    tibble::tibble(
      model_type = object$model_type,
      task = object$task,
      n = length(y),
      rmse = mlbr_rmse(y, preds),
      mae = mlbr_mae(y, preds),
      r2 = mlbr_r2(y, preds)
    )
  } else if (object$task == "multiclass") {
    tibble::tibble(
      model_type = object$model_type,
      task = object$task,
      n = length(y),
      logloss = mlbr_multiclass_logloss(y, preds),
      brier = mlbr_multiclass_brier(y, preds)
    )
  } else {
    stop("mlbr_evaluate(): default method supports `binary`, `continuous`, and `multiclass` tasks.", call. = FALSE)
  }
}

#' Post-Hoc Logit Calibration Generic for Binary `mlbr_model` Objects
#'
#' Fits either a 1-parameter logit-intercept shift (`method = "intercept"`) or
#' a 2-parameter Platt temperature + intercept calibrator (`method = "platt"`)
#' on a held-out calibration split, returning an `"mlbr_calibrated_model"` S3
#' wrapper whose `mlbr_predict()` automatically applies the calibration.
#'
#' @param object A binary `mlbr_model` object.
#' @param newdata Held-out calibration predictor data frame.
#' @param y Binary 0/1 outcomes on the calibration split.
#' @param method `"intercept"` (1-DOF logit shift) or `"platt"` (2-DOF slope + intercept).
#' @param eps Probability clipping floor/ceiling before logit transform (default `1e-6`).
#' @param ... Additional arguments passed to `mlbr_predict()`.
#' @return An S3 object of class `c("mlbr_calibrated_model", "mlbr_model")`.
#' @export
mlbr_calibrate <- function(object, newdata, y, method = c("intercept", "platt"),
                           eps = 1e-6, ...) {
  UseMethod("mlbr_calibrate")
}

#' @export
mlbr_calibrate.mlbr_model <- function(object, newdata, y,
                                      method = c("intercept", "platt"),
                                      eps = 1e-6, ...) {
  if (object$task != "binary") {
    stop("mlbr_calibrate(): calibration is only supported for binary models.", call. = FALSE)
  }
  method <- match.arg(method)
  raw_p <- mlbr_predict(object, newdata, ...)
  y_num <- as.numeric(y)
  if (length(y_num) == 0L || length(y_num) != length(raw_p)) {
    stop("mlbr_calibrate(): `y` and predictions must be non-empty vectors of equal length.", call. = FALSE)
  }
  if (any(!is.finite(y_num)) || any(y_num != 0 & y_num != 1)) {
    stop("mlbr_calibrate(): `y` must contain only finite binary 0/1 outcomes.", call. = FALSE)
  }
  p_clip <- pmin(pmax(raw_p, eps), 1 - eps)
  raw_logit <- stats::qlogis(p_clip)
  cal_df <- data.frame(y = y_num, raw_logit = raw_logit)

  if (method == "intercept") {
    cal_fit <- stats::glm(y ~ 1 + offset(raw_logit), data = cal_df, family = stats::binomial())
    intercept <- unname(stats::coef(cal_fit)[["(Intercept)"]])
    slope <- 1.0
  } else {
    cal_fit <- stats::glm(y ~ raw_logit, data = cal_df, family = stats::binomial())
    co <- stats::coef(cal_fit)
    intercept <- unname(co[["(Intercept)"]])
    slope <- unname(co[["raw_logit"]])
  }
  if (!is.finite(intercept) || !is.finite(slope)) {
    stop("mlbr_calibrate(): calibration fit produced non-finite parameters (degenerate predictions).", call. = FALSE)
  }

  new_mlbr_model(
    fit = list(base_model = object, intercept = intercept, slope = slope, eps = eps),
    model_type = paste0(object$model_type, "+", method),
    task = "binary",
    target = object$target,
    features = object$features,
    metadata = c(object$metadata, list(calibration_method = method, n_cal = length(y))),
    class = "mlbr_calibrated_model"
  )
}

#' @export
mlbr_predict.mlbr_calibrated_model <- function(object, newdata, ...) {
  raw_p <- mlbr_predict(object$fit$base_model, newdata, ...)
  eps <- object$fit$eps
  p_clip <- pmin(pmax(raw_p, eps), 1 - eps)
  stats::plogis(object$fit$intercept + object$fit$slope * stats::qlogis(p_clip))
}

#' @export
print.mlbr_model <- function(x, ...) {
  cat(sprintf("<mlbr_model: %s | task=%s | features=%d>\n",
              x$model_type, x$task, length(x$features)))
  invisible(x)
}

#' @export
summary.mlbr_model <- function(object, ...) {
  list(
    class = class(object),
    model_type = object$model_type,
    task = object$task,
    target = object$target,
    n_features = length(object$features),
    features = object$features,
    metadata = object$metadata
  )
}
