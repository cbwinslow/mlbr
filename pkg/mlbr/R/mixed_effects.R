# mixed_effects.R - Sparse Crossed Random-Effects REML-EM Solver (Henderson MME)

#' Fit a Crossed Random-Intercepts Linear Mixed Model via Henderson's MME REML-EM
#'
#' Solves the crossed random-effects linear mixed model
#' \deqn{y = X \beta + \sum_{g=1}^G Z_g u_g + \varepsilon, \quad u_g \sim N(0, \sigma_g^2 I_{q_g}), \quad \varepsilon \sim N(0, \sigma_\varepsilon^2 I_n)}
#' using exact Henderson Mixed Model Equations (MME) and Expectation-Maximization
#' REML updates (Harville 1977; Searle, Casella & McCulloch 1992).
#'
#' Because the cross-product matrix \eqn{W^\top W} is accumulated once via sparse
#' `Matrix` arithmetic, fitting crossed effects (such as pitcher, batter,
#' catcher, and park) across 350,000+ pitches runs in seconds with zero external
#' C++ ABI fragility, returning exact variance components, Intraclass
#' Correlation Coefficients (ICCs), BLUPs, and empirical-Bayes posterior
#' conditional standard errors (`post_se`).
#'
#' @param data Data frame containing the outcome, fixed-effect covariates, and
#'   random-effect grouping columns.
#' @param fixed_formula One- or two-sided formula specifying fixed effects
#'   (e.g. `is_whiff ~ balls + strikes + same_hand`).
#' @param random_groups Character vector of grouping column names in `data`
#'   (e.g. `c("pitcher", "batter", "catcher", "home_team")`).
#' @param max_iter Maximum number of REML-EM iterations (default `100L`).
#' @param tol Relative convergence tolerance on variance components (default `1e-5`).
#' @param min_var Floor for variance components to preserve SPD stability
#'   (default `1e-10`).
#' @return An S3 list of class `c("mlbr_crossed_re", "mlbr_model")` containing
#'   `variance_components` (tibble), `fixed_effects` (named numeric vector),
#'   `random_effects` (tibble with `entity_type`, `entity_id`, `blup`, `post_se`),
#'   `n_obs`, `converged`, and `iterations`.
#' @export
mlbr_crossed_re_fit <- function(data,
                                fixed_formula,
                                random_groups,
                                max_iter = 100L,
                                tol = 1e-5,
                                min_var = 1e-10) {
  if (!is.data.frame(data) || nrow(data) < 5L) {
    stop("mlbr_crossed_re_fit(): `data` must be a data frame with >= 5 rows.", call. = FALSE)
  }
  if (!inherits(fixed_formula, "formula") || length(fixed_formula) < 3L) {
    stop("mlbr_crossed_re_fit(): `fixed_formula` must be a two-sided formula.", call. = FALSE)
  }
  if (!is.character(random_groups) || length(random_groups) < 1L ||
      anyDuplicated(random_groups) || !all(random_groups %in% names(data))) {
    stop("mlbr_crossed_re_fit(): `random_groups` must name unique existing columns in `data`.", call. = FALSE)
  }
  if (!is.numeric(max_iter) || length(max_iter) != 1L || !is.finite(max_iter) || max_iter < 1) {
    stop("mlbr_crossed_re_fit(): `max_iter` must be a single finite number >= 1.", call. = FALSE)
  }
  if (!is.numeric(tol) || length(tol) != 1L || !is.finite(tol) || tol <= 0) {
    stop("mlbr_crossed_re_fit(): `tol` must be a single finite number > 0.", call. = FALSE)
  }
  if (!is.numeric(min_var) || length(min_var) != 1L || !is.finite(min_var) || min_var <= 0) {
    stop("mlbr_crossed_re_fit(): `min_var` must be a single finite number > 0.", call. = FALSE)
  }

  mf <- stats::model.frame(fixed_formula, data = data, na.action = stats::na.fail)
  y <- as.numeric(stats::model.response(mf))
  X <- stats::model.matrix(fixed_formula, data = mf)
  n <- length(y)
  p <- ncol(X)
  if (any(!is.finite(y))) {
    stop("mlbr_crossed_re_fit(): response contains non-finite values.", call. = FALSE)
  }

  # Build sparse random-effect design matrices Z_g
  G <- length(random_groups)
  Z_list <- vector("list", G)
  group_levels <- vector("list", G)
  q_vec <- integer(G)
  for (g in seq_len(G)) {
    col_g <- data[[random_groups[g]]]
    if (any(is.na(col_g))) {
      stop(sprintf("mlbr_crossed_re_fit(): grouping column `%s` contains NA values.",
                   random_groups[g]), call. = FALSE)
    }
    f_g <- factor(as.character(col_g))
    lvls <- levels(f_g)
    q_g <- length(lvls)
    if (q_g < 2L) {
      stop(sprintf("mlbr_crossed_re_fit(): grouping column `%s` must have >= 2 levels.",
                   random_groups[g]), call. = FALSE)
    }
    group_levels[[g]] <- lvls
    q_vec[g] <- q_g
    Z_list[[g]] <- Matrix::sparseMatrix(
      i = seq_len(n),
      j = as.integer(f_g),
      x = 1.0,
      dims = c(n, q_g)
    )
  }

  Z <- do.call(cbind, Z_list)
  W <- cbind(Matrix::Matrix(X, sparse = TRUE), Z)
  M <- ncol(W)
  WtW <- as.matrix(Matrix::crossprod(W))
  Wty <- as.numeric(Matrix::crossprod(W, y))
  yty <- sum(y * y)

  # Index ranges for each random group in [1..M]
  grp_idx <- vector("list", G)
  offset <- p
  for (g in seq_len(G)) {
    grp_idx[[g]] <- (offset + 1L):(offset + q_vec[g])
    offset <- offset + q_vec[g]
  }

  # Initialize variance components from total residual variance of OLS
  var_y <- stats::var(y)
  if (!is.finite(var_y) || var_y <= 0) {
    stop("mlbr_crossed_re_fit(): response has zero variance.", call. = FALSE)
  }
  sigma2_e <- var_y * 0.85
  sigma2_g <- rep(max(var_y * 0.15 / G, min_var * 10), G)

  converged <- FALSE
  theta <- numeric(M)
  C_inv_diag <- numeric(M)
  iter_used <- 0L

  for (it in seq_len(as.integer(max_iter))) {
    iter_used <- it
    lam <- sigma2_e / pmax(sigma2_g, min_var)

    # Assemble Henderson MME coefficient matrix C = W'W + D
    C_mat <- WtW
    for (g in seq_len(G)) {
      idx <- grp_idx[[g]]
      diag(C_mat)[idx] <- diag(C_mat)[idx] + lam[g]
    }
    # Tiny ridge on fixed effects only if nearly rank-deficient
    R_chol <- tryCatch(chol(C_mat), error = function(e) {
      diag(C_mat)[seq_len(p)] <- diag(C_mat)[seq_len(p)] + 1e-8
      chol(C_mat)
    })
    theta <- backsolve(R_chol, forwardsolve(t(R_chol), Wty))
    C_inv <- chol2inv(R_chol)
    C_inv_diag <- diag(C_inv)

    # Compute exact residual sum of squares ||y - W theta||^2 in O(M)
    pen_quad <- 0
    tr_D_Cinv <- 0
    sigma2_g_new <- numeric(G)
    for (g in seq_len(G)) {
      idx <- grp_idx[[g]]
      u_g <- theta[idx]
      tr_g <- sum(C_inv_diag[idx])
      u2_g <- sum(u_g * u_g)
      pen_quad <- pen_quad + lam[g] * u2_g
      tr_D_Cinv <- tr_D_Cinv + lam[g] * tr_g
      # Exact Harville (1977) / Schall (1991) REML fixed-point update
      df_g <- q_vec[g] - lam[g] * tr_g
      if (df_g > 1e-6) {
        sigma2_g_new[g] <- max(u2_g / df_g, min_var)
      } else {
        sigma2_g_new[g] <- max((u2_g + sigma2_e * tr_g) / q_vec[g], min_var)
      }
    }

    rss <- max(yty - sum(theta * Wty) - pen_quad, 0)
    # Exact REML fixed-point update for residual variance
    df_eff <- M - tr_D_Cinv
    denom_e <- max(n - df_eff, 1.0)
    sigma2_e_new <- max(rss / denom_e, min_var)

    rel_diff <- max(
      abs(sigma2_e_new - sigma2_e) / max(sigma2_e, 1e-8),
      max(abs(sigma2_g_new - sigma2_g) / pmax(sigma2_g, 1e-8))
    )

    sigma2_e <- sigma2_e_new
    sigma2_g <- sigma2_g_new

    if (rel_diff < tol) {
      converged <- TRUE
      break
    }
  }

  # Final solve at converged variance components for exact BLUPs & posterior SEs
  lam <- sigma2_e / pmax(sigma2_g, min_var)
  C_mat <- WtW
  for (g in seq_len(G)) {
    idx <- grp_idx[[g]]
    diag(C_mat)[idx] <- diag(C_mat)[idx] + lam[g]
  }
  R_chol <- tryCatch(chol(C_mat), error = function(e) {
    diag(C_mat)[seq_len(p)] <- diag(C_mat)[seq_len(p)] + 1e-8
    chol(C_mat)
  })
  theta <- backsolve(R_chol, forwardsolve(t(R_chol), Wty))
  C_inv_diag <- diag(chol2inv(R_chol))

  beta_hat <- theta[seq_len(p)]
  names(beta_hat) <- colnames(X)

  tot_var <- sum(sigma2_g) + sigma2_e
  vc_tbl <- tibble::tibble(
    component = c(random_groups, "Residual"),
    n_levels = c(q_vec, n),
    variance = c(sigma2_g, sigma2_e),
    sd = sqrt(c(sigma2_g, sigma2_e)),
    icc = c(sigma2_g, sigma2_e) / tot_var
  )

  re_tbl <- dplyr::bind_rows(lapply(seq_len(G), function(g) {
    idx <- grp_idx[[g]]
    tibble::tibble(
      entity_type = random_groups[g],
      entity_id = group_levels[[g]],
      blup = theta[idx],
      post_se = sqrt(pmax(sigma2_e * C_inv_diag[idx], 0))
    )
  }))

  fit <- list(
    fixed_effects = beta_hat,
    fixed_formula = fixed_formula,
    variance_components = vc_tbl,
    random_effects = re_tbl,
    n_obs = n,
    converged = converged,
    iterations = iter_used
  )

  new_mlbr_model(
    fit = fit,
    model_type = "crossed_re_reml_em",
    task = "continuous",
    target = deparse1(fixed_formula[[2]]),
    features = c(colnames(X), random_groups),
    metadata = list(
      n_obs = n,
      random_groups = random_groups,
      converged = converged,
      iterations = iter_used
    ),
    class = "mlbr_crossed_re"
  )
}

#' Predict from a Crossed Random-Effects Mixed Model
#'
#' Computes fixed-effect predictions `X %*% beta` plus empirical-Bayes random
#' intercepts (`blup`) for each grouping factor, defaulting unseen levels to `0`.
#'
#' @param object An `"mlbr_crossed_re"` model returned by [mlbr_crossed_re_fit()].
#' @param newdata Data frame of predictors containing fixed-effect and grouping columns.
#' @param ... Unused.
#' @return Numeric vector of predictions.
#' @export
mlbr_predict.mlbr_crossed_re <- function(object, newdata, ...) {
  if (!is.data.frame(newdata)) {
    stop("mlbr_predict.mlbr_crossed_re(): `newdata` must be a data.frame.", call. = FALSE)
  }
  rhs <- stats::delete.response(stats::terms(object$fit$fixed_formula))
  X_new <- stats::model.matrix(rhs, data = newdata)
  pred <- as.numeric(X_new %*% object$fit$fixed_effects)
  re_tbl <- object$fit$random_effects
  for (g in object$metadata$random_groups) {
    if (g %in% names(newdata)) {
      sub_re <- re_tbl[re_tbl$entity_type == g, , drop = FALSE]
      lut <- stats::setNames(sub_re$blup, as.character(sub_re$entity_id))
      add <- unname(lut[as.character(newdata[[g]])])
      add[is.na(add)] <- 0.0
      pred <- pred + add
    }
  }
  pred
}
