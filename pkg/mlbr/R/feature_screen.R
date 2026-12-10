# feature_screen.R - leakage-safe scaling, transform and interaction screening.
#
# Two jobs:
#   1. Scaled copies of numeric columns (`<col>_mn`, `<col>_z`, `<col>_rz`) whose
#      parameters come only from training rows (or, for a stored table, from earlier
#      seasons), so no future information leaks into a past row.
#   2. A rolling-origin screen that asks, for every numeric feature, whether a
#      nonlinear transform (square, cube, log, logit, natural spline) or a pairwise
#      interaction lowers out-of-sample log loss when added to a fixed base GLM, with
#      Benjamini-Hochberg control on the screen seasons and a separate confirm fold.
#
# Note on scaling: an unregularized GLM gives identical predictions for x and any
# affine rescaling a + b*x, so `_mn`/`_z`/`_rz` columns alone cannot improve such a
# model. They matter for penalized models (glmnet/ridge), distance methods (k-NN comps),
# neural nets, comparing coefficient sizes, and for centering before squares/products
# (which reduces collinearity with the main effect). The screen centers on training
# means for that reason.

utils::globalVariables(c("delta_bps"))

.fs_numeric_cols <- function(df, cols) {
  cols <- intersect(cols, names(df))
  cols[vapply(df[cols], is.numeric, logical(1))]
}

#' Fit scaling parameters on training rows
#'
#' @param df data.frame.
#' @param cols numeric columns to scale.
#' @param rows logical or integer index of the training rows (default all rows).
#'   Pass only training rows: parameters fit on test rows leak future information.
#' @return data.frame with one row per column: `mean`, `sd`, `min`, `max`,
#'   `median`, `iqr`.
#' @export
feature_scale_fit <- function(df, cols, rows = NULL) {
  df <- as.data.frame(df)
  cols <- .fs_numeric_cols(df, cols)
  if (length(cols) == 0L) stop("No numeric columns to scale.", call. = FALSE)
  if (is.null(rows)) rows <- seq_len(nrow(df))
  do.call(rbind, lapply(cols, function(c) {
    x <- df[[c]][rows]
    data.frame(column = c, mean = mean(x, na.rm = TRUE), sd = stats::sd(x, na.rm = TRUE),
               min = min(x, na.rm = TRUE), max = max(x, na.rm = TRUE),
               median = stats::median(x, na.rm = TRUE), iqr = stats::IQR(x, na.rm = TRUE),
               stringsAsFactors = FALSE)
  }))
}

#' Add scaled copies of columns
#'
#' Appends, for each column in `params`:
#' * `<col>_mn` mean normalization, `(x - mean) / (max - min)`;
#' * `<col>_z`  z-score, `(x - mean) / sd`;
#' * `<col>_rz` robust z, `(x - median) / IQR` (less sensitive to outliers than the
#'   other two, because min, max and sd are all pulled by extreme values).
#' A zero denominator gives `NA`. Original columns are left unchanged.
#'
#' @param df data.frame.
#' @param params output of [feature_scale_fit()].
#' @param methods any of `"mn"`, `"z"`, `"rz"`.
#' @return `df` with the new columns appended.
#' @export
feature_scale_apply <- function(df, params, methods = c("mn", "z", "rz")) {
  methods <- match.arg(methods, several.ok = TRUE)
  out <- as.data.frame(df)
  safe_div <- function(a, b) if (is.finite(b) && b > 0) a / b else rep(NA_real_, length(a))
  for (i in seq_len(nrow(params))) {
    p <- params[i, ]; x <- out[[p$column]]
    if ("mn" %in% methods) out[[paste0(p$column, "_mn")]] <- safe_div(x - p$mean, p$max - p$min)
    if ("z"  %in% methods) out[[paste0(p$column, "_z")]]  <- safe_div(x - p$mean, p$sd)
    if ("rz" %in% methods) out[[paste0(p$column, "_rz")]] <- safe_div(x - p$median, p$iqr)
  }
  out
}

#' Causal (expanding-window) scaled columns for a stored table
#'
#' For each season S, scaling parameters come from all rows with season < S, so a
#' stored `_mn`/`_z`/`_rz` column never uses information from its own or later
#' seasons. The first season has no history and gets `NA`.
#'
#' @inheritParams feature_scale_apply
#' @param cols numeric columns to scale.
#' @param season_col name of the season column.
#' @return `df` with scaled columns appended.
#' @export
feature_scale_expanding <- function(df, cols, season_col = "season",
                                    methods = c("mn", "z", "rz")) {
  df <- as.data.frame(df)
  cols <- .fs_numeric_cols(df, cols)
  seasons <- sort(unique(df[[season_col]]))
  pieces <- lapply(seasons, function(s) {
    cur <- df[df[[season_col]] == s, , drop = FALSE]
    hist <- df[[season_col]] < s
    if (!any(hist)) {
      params <- feature_scale_fit(cur, cols)
      params[, c("mean", "sd", "min", "max", "median", "iqr")] <- NA_real_
    } else {
      params <- feature_scale_fit(df, cols, rows = hist)
    }
    feature_scale_apply(cur, params, methods)
  })
  out <- do.call(rbind, pieces)
  ord <- order(match(rownames(out), rownames(df)))
  out <- out[ord, , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Distribution diagnostics that suggest transforms
#'
#' @param df data.frame.
#' @param cols numeric columns.
#' @return data.frame with `skew`, `excess_kurtosis`, `min`, `max`, `n_unique`,
#'   `share_zero`, `na_rate`, `in_unit_interval` and a `suggest` string
#'   (`log` for right-skewed non-negative data, `logit` for proportions,
#'   `signed_log` for heavy-tailed data that crosses zero).
#' @export
feature_diagnostics <- function(df, cols) {
  df <- as.data.frame(df)
  cols <- .fs_numeric_cols(df, cols)
  do.call(rbind, lapply(cols, function(c) {
    x <- df[[c]]; xx <- x[is.finite(x)]
    m <- mean(xx); s <- stats::sd(xx)
    skew <- if (s > 0) mean(((xx - m) / s)^3) else NA_real_
    kurt <- if (s > 0) mean(((xx - m) / s)^4) - 3 else NA_real_
    unit <- length(xx) > 0 && min(xx) > 0 && max(xx) < 1
    sug <- if (unit) "logit"
      else if (length(xx) && min(xx) >= 0 && is.finite(skew) && skew > 1) "log"
      else if (length(xx) && min(xx) < 0 && max(xx) > 0 && is.finite(kurt) && kurt > 3) "signed_log"
      else ""
    data.frame(column = c, skew = skew, excess_kurtosis = kurt,
               min = if (length(xx)) min(xx) else NA_real_,
               max = if (length(xx)) max(xx) else NA_real_,
               n_unique = length(unique(xx)), share_zero = mean(xx == 0),
               na_rate = mean(!is.finite(x)), in_unit_interval = unit, suggest = sug,
               stringsAsFactors = FALSE)
  }))
}

# One candidate transform as a matrix, with parameters (centering, spline knots,
# log offset) taken from the training rows only. Returns NULL when not applicable.
.fs_transform <- function(x, train, type) {
  xtr <- x[train]
  mu <- mean(xtr)
  out <- switch(type,
    sq   = cbind((x - mu)^2),
    cube = cbind((x - mu)^3),
    log  = if (min(xtr) >= 0 && min(x) >= 0) cbind(log1p(x)) else NULL,
    signed_log = cbind(sign(x) * log1p(abs(x))),
    logit = if (min(x) > 0 && max(x) < 1) cbind(stats::qlogis(x)) else NULL,
    ns3 = {
      kn <- stats::quantile(xtr, c(1, 2) / 3, names = FALSE)
      bk <- range(xtr)
      if (length(unique(c(kn, bk))) < 4L) NULL
      else splines::ns(pmin(pmax(x, bk[1]), bk[2]), knots = kn, Boundary.knots = bk)[, , drop = FALSE]
    },
    stop("Unknown transform: ", type, call. = FALSE))
  if (is.null(out) || any(!is.finite(out))) return(NULL)
  # For ns3 the extra columns sit next to the linear term already in the base model.
  unclass(out)
}

.fs_family <- function(family) switch(family, binomial = stats::binomial(), poisson = stats::poisson(),
                                     stop("family must be 'binomial' or 'poisson'.", call. = FALSE))

.fs_fit_predict <- function(X, y, train, test, start = NULL, return_coef = FALSE, family = "binomial") {
  fam <- .fs_family(family)
  Xtr <- cbind(1, X[train, , drop = FALSE])
  if (!is.null(start)) start <- c(start, rep(0, ncol(Xtr) - length(start)))
  fit <- suppressWarnings(stats::glm.fit(Xtr, y[train], family = fam, start = start))
  b <- fit$coefficients; b[is.na(b)] <- 0
  p <- fam$linkinv(drop(cbind(1, X[test, , drop = FALSE]) %*% b))
  if (return_coef) list(p = p, coef = b) else p
}

# Per-row negative log-likelihood (log loss for binomial, Poisson NLL for counts).
.fs_ll <- function(y, p, family = "binomial") {
  if (family == "poisson") {
    mu <- pmax(p, 1e-7)
    return(mu - y * log(mu) + lgamma(y + 1))
  }
  p <- pmin(pmax(p, 1e-7), 1 - 1e-7)
  -(y * log(p) + (1 - y) * log(1 - p))
}

#' Screen transforms and interactions with rolling-origin log loss
#'
#' For each test season T (train on seasons < T), fits a base logistic GLM on
#' `base_features`, then refits with one candidate added at a time:
#' * a transform of one feature (`transforms`, built by training-fold parameters);
#' * a centered product of two features (`interaction_features`, all pairs), plus
#'   the main effect of either feature when it is not already a base feature;
#' * an extra feature from `extra_features` (new columns you want to test).
#' Each candidate's per-row log loss difference versus the base model is averaged
#' (in basis points; negative = better). Screen seasons give a paired z-test and
#' Benjamini-Hochberg q-value across all candidates; candidates with
#' `q < alpha` that improve in at least `min_season_share` of screen seasons are
#' re-scored on `confirm_seasons`, which played no part in choosing them.
#'
#' @param df data.frame with the target, season column and features (no NAs in them).
#' @param target binary 0/1 column (`family = "binomial"`) or non-negative count
#'   (`family = "poisson"`; the loss is then the Poisson negative log-likelihood).
#' @param base_features numeric features in every model.
#' @param screen_seasons seasons used to choose candidates.
#' @param confirm_seasons later seasons used only to confirm them.
#' @param transforms subset of `c("sq", "cube", "log", "signed_log", "logit", "ns3")`.
#' @param transform_features features to transform (default `base_features`).
#' @param interaction_features features whose pairs are tested (default none).
#' @param extra_features new candidate columns tested one at a time.
#' @param season_col season column name.
#' @param alpha BH false-discovery level.
#' @param min_season_share minimum share of screen seasons that must improve.
#' @param cores parallel workers (forked; 1 = sequential).
#' @param family `"binomial"` (log loss) or `"poisson"` (Poisson NLL).
#' @return list with `candidates` (one row per candidate, screen and confirm
#'   metrics, `screen_pass`, `confirmed`) and `by_season`.
#' @export
feature_screen <- function(df, target, base_features, screen_seasons, confirm_seasons = integer(),
                           transforms = c("sq", "cube", "log", "logit", "ns3"),
                           transform_features = base_features,
                           interaction_features = character(), extra_features = character(),
                           season_col = "season", alpha = 0.05, min_season_share = 0.6,
                           cores = 1L, family = c("binomial", "poisson")) {
  family <- match.arg(family)
  df <- as.data.frame(df)
  need <- unique(c(target, season_col, base_features, transform_features,
                   interaction_features, extra_features))
  miss <- setdiff(need, names(df))
  if (length(miss)) stop("Missing columns: ", paste(miss, collapse = ", "), call. = FALSE)
  feats <- unique(c(base_features, transform_features, interaction_features, extra_features))
  bad <- feats[vapply(feats, function(f) any(!is.finite(df[[f]])), logical(1))]
  if (length(bad)) stop("Non-finite values in: ", paste(bad, collapse = ", "), call. = FALSE)
  y <- as.numeric(df[[target]])
  if (family == "binomial" && !all(y %in% c(0, 1))) stop("Target must be 0/1.", call. = FALSE)
  if (family == "poisson" && (any(y < 0) || any(y != round(y)))) {
    stop("Poisson target must be non-negative integers.", call. = FALSE)
  }

  cands <- c(
    unlist(lapply(transform_features, function(f) lapply(transforms, function(t)
      list(id = paste0(t, "(", f, ")"), kind = "transform", a = f, b = NA_character_, t = t))),
      recursive = FALSE),
    if (length(interaction_features) > 1L) {
      pr <- utils::combn(interaction_features, 2L)
      lapply(seq_len(ncol(pr)), function(j) list(id = paste0(pr[1, j], " x ", pr[2, j]),
        kind = "interaction", a = pr[1, j], b = pr[2, j], t = NA_character_))
    },
    lapply(extra_features, function(f) list(id = paste0("+", f), kind = "extra",
      a = f, b = NA_character_, t = NA_character_))
  )
  Xbase <- as.matrix(df[base_features])
  seasons <- c(screen_seasons, confirm_seasons)

  # Per fold: base predictions, then each candidate.
  run_fold <- function(T) {
    train <- df[[season_col]] < T; test <- df[[season_col]] == T
    if (!any(test) || !any(train)) return(NULL)
    base_fit <- .fs_fit_predict(Xbase, y, train, test, return_coef = TRUE, family = family)
    ll_base <- .fs_ll(y[test], base_fit$p, family)
    rows <- lapply(cands, function(cd) {
      add <- switch(cd$kind,
        transform = .fs_transform(df[[cd$a]], train, cd$t),
        interaction = {
          a <- df[[cd$a]]; b <- df[[cd$b]]
          mains <- setdiff(c(cd$a, cd$b), base_features)  # keep the hierarchy principle
          cbind((a - mean(a[train])) * (b - mean(b[train])), as.matrix(df[mains]))
        },
        extra = cbind(df[[cd$a]]))
      if (is.null(add)) return(NULL)
      # Warm start from the base fit: same optimum, fewer IRLS iterations.
      ll <- .fs_ll(y[test], .fs_fit_predict(cbind(Xbase, add), y, train, test,
                                            start = base_fit$coef, family = family), family)
      d <- ll - ll_base
      data.frame(candidate = cd$id, season = T, n = length(d),
                 sum_delta = sum(d), sum_delta_sq = sum(d^2), stringsAsFactors = FALSE)
    })
    out <- do.call(rbind, rows)
    if (!is.null(out)) out$base_logloss <- mean(ll_base)
    out
  }
  folds <- if (cores > 1L && .Platform$OS.type == "unix") {
    parallel::mclapply(seasons, run_fold, mc.cores = cores)
  } else lapply(seasons, run_fold)
  errs <- vapply(folds, inherits, logical(1), "try-error")
  if (any(errs)) stop("Fold failed: ", as.character(folds[errs][[1]]), call. = FALSE)
  by_season <- do.call(rbind, folds)
  if (is.null(by_season)) stop("No folds produced results.", call. = FALSE)
  by_season$delta_bps <- 1e4 * by_season$sum_delta / by_season$n

  summarise <- function(bs) {
    do.call(rbind, lapply(split(bs, bs$candidate), function(g) {
      n <- sum(g$n); m <- sum(g$sum_delta) / n
      v <- (sum(g$sum_delta_sq) / n - m^2) * n / max(n - 1, 1)
      se <- sqrt(v / n)
      data.frame(candidate = g$candidate[1], n = n, delta_bps = 1e4 * m,
                 ci_lo_bps = 1e4 * (m - 1.96 * se), ci_hi_bps = 1e4 * (m + 1.96 * se),
                 p_value = if (se > 0) stats::pnorm(m / se) else NA_real_,
                 share_seasons_better = mean(g$sum_delta < 0), n_seasons = nrow(g),
                 stringsAsFactors = FALSE)
    }))
  }
  scr <- summarise(by_season[by_season$season %in% screen_seasons, ])
  scr$q_value <- stats::p.adjust(scr$p_value, method = "BH")
  scr$screen_pass <- !is.na(scr$q_value) & scr$q_value < alpha & scr$delta_bps < 0 &
    scr$share_seasons_better >= min_season_share
  names(scr)[-1] <- paste0("screen_", names(scr)[-1])
  names(scr)[names(scr) == "screen_screen_pass"] <- "screen_pass"
  meta <- do.call(rbind, lapply(cands, function(cd)
    data.frame(candidate = cd$id, kind = cd$kind, feature_a = cd$a, feature_b = cd$b,
               transform = cd$t, stringsAsFactors = FALSE)))
  res <- merge(meta, scr, by = "candidate")
  if (length(confirm_seasons)) {
    cf <- summarise(by_season[by_season$season %in% confirm_seasons, ])
    cf <- cf[, c("candidate", "delta_bps", "ci_lo_bps", "ci_hi_bps", "p_value",
                 "share_seasons_better")]
    names(cf)[-1] <- paste0("confirm_", names(cf)[-1])
    res <- merge(res, cf, by = "candidate", all.x = TRUE)
    res$confirmed <- res$screen_pass & !is.na(res$confirm_delta_bps) & res$confirm_delta_bps < 0
  }
  res <- res[order(res$screen_delta_bps), ]
  rownames(res) <- NULL
  list(candidates = res, by_season = by_season)
}
