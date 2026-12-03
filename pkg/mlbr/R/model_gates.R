#' Pre-Registered Model Promotion Gate
#'
#' A deterministic, side-effect-free implementation of the promotion rule used
#' across `mlbr` Tier-4/Tier-5 experiments. It exists because promotion criteria
#' have historically lived only in prose inside specs, which let a decision
#' record silently substitute one rule (training AIC) for another (locked
#' out-of-sample log-loss) after the test window had been seen.
#'
#' The rule has three parts, in this order:
#'
#' 1. **Power / MDE pre-check** — if both `mde_bps` (minimum detectable effect
#'    from [gate_mde()]) and `target_delta_bps` (pre-registered expected gain in
#'    basis points) are supplied, the trial must be adequately powered
#'    (`target_delta_bps >= mde_bps`). Underpowered trials fail this check so
#'    sub-noise claims are refused up front. When omitted, recorded as
#'    `"not_applicable"`.
#' 2. **Training screen** — if both `challenger_aic` and `incumbent_aic` are
#'    supplied, the challenger must not have a worse (higher) AIC. When the
#'    incumbent is not a nested model of the challenger (for example a static
#'    baseline), pass `NULL` for both and the screen is recorded as
#'    `"not_applicable"` rather than silently passing.
#' 3. **Out-of-sample gate** — the challenger must beat the incumbent on locked
#'    OOS log-loss (`logloss`), *and* must not degrade 2nd-half log-loss by more
#'    than `max_2h_degradation_bps`. The 2nd-half clause is what stops a model
#'    whose edge decays within the season from being promoted on a full-season
#'    average. An optional AUC floor is applied when both AUCs are given.
#'
#' `promote` is `TRUE` only when every applicable check passes. The returned
#' `checks` data frame is intended to be written verbatim into
#' `experiments/registry.json` so the decision is auditable.
#'
#' This gate compares **point estimates**. On a single season of games that is
#' often insufficient; pair it with [gate_bootstrap()] and [gate_mde()] before
#' treating a pass as evidence of a real edge.
#'
#' @param incumbent_logloss Numeric scalar, locked OOS log-loss of the model
#'   currently in production.
#' @param challenger_logloss Numeric scalar, locked OOS log-loss of the
#'   candidate.
#' @param incumbent_logloss_2h Numeric scalar, 2nd-half OOS log-loss of the
#'   incumbent (same games and split definition as the challenger).
#' @param challenger_logloss_2h Numeric scalar, 2nd-half OOS log-loss of the
#'   candidate.
#' @param incumbent_auc Optional numeric scalar, OOS ROC-AUC of the incumbent.
#' @param challenger_auc Optional numeric scalar, OOS ROC-AUC of the candidate.
#' @param incumbent_aic Optional numeric scalar, training AIC of the incumbent.
#'   Must be supplied together with `challenger_aic`, or both left `NULL`.
#' @param challenger_aic Optional numeric scalar, training AIC of the candidate.
#' @param min_logloss_gain_bps Minimum improvement in OOS log-loss, in basis
#'   points, required to promote. Defaults to `0` (any strict improvement).
#' @param max_2h_degradation_bps Maximum tolerated 2nd-half log-loss
#'   degradation, in basis points. Defaults to `0` (no degradation allowed).
#' @param min_auc_gain Minimum OOS AUC improvement required when AUCs are
#'   supplied. Defaults to `0`.
#' @param mde_bps Optional positive numeric scalar, minimum detectable effect
#'   (in bps) from [gate_mde()]. Must be supplied together with
#'   `target_delta_bps`, or both left `NULL`.
#' @param target_delta_bps Optional positive numeric scalar, pre-registered
#'   target OOS log-loss improvement (in bps). Must be supplied together with
#'   `mde_bps`, or both left `NULL`.
#'
#' @return A list with `promote` (logical), `decision` (`"PROMOTE"` or
#'   `"RETAIN"`), `reasons` (character vector, human-readable), `metrics` (a
#'   one-row data frame of the inputs and derived deltas), and `checks` (a data
#'   frame with one row per check: `check`, `status` (`"PASS"`, `"FAIL"`,
#'   `"not_applicable"`), `detail`).
#'
#' @examples
#' # EXP-034: T2 beat T0 on full-season OOS log-loss but decayed in the 2nd half.
#' gate_promotion(
#'   incumbent_logloss = 0.691091, challenger_logloss = 0.690473,
#'   incumbent_logloss_2h = 0.693035, challenger_logloss_2h = 0.693501
#' )$decision
#' #> "RETAIN"
#'
#' @export
gate_promotion <- function(incumbent_logloss,
                           challenger_logloss,
                           incumbent_logloss_2h,
                           challenger_logloss_2h,
                           incumbent_auc = NULL,
                           challenger_auc = NULL,
                           incumbent_aic = NULL,
                           challenger_aic = NULL,
                           min_logloss_gain_bps = 0,
                           max_2h_degradation_bps = 0,
                           min_auc_gain = 0,
                           mde_bps = NULL,
                           target_delta_bps = NULL) {
  scalar <- function(x, nm, required = TRUE) {
    if (is.null(x) && !required) return(NA_real_)
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x)) {
      stop(sprintf("`%s` must be a single finite numeric value.", nm), call. = FALSE)
    }
    as.numeric(x)
  }
  bps <- function(x) 1e4 * x

  inc_ll   <- scalar(incumbent_logloss, "incumbent_logloss")
  ch_ll    <- scalar(challenger_logloss, "challenger_logloss")
  inc_ll2h <- scalar(incumbent_logloss_2h, "incumbent_logloss_2h")
  ch_ll2h  <- scalar(challenger_logloss_2h, "challenger_logloss_2h")
  inc_auc  <- scalar(incumbent_auc, "incumbent_auc", required = FALSE)
  ch_auc   <- scalar(challenger_auc, "challenger_auc", required = FALSE)
  inc_aic  <- scalar(incumbent_aic, "incumbent_aic", required = FALSE)
  ch_aic   <- scalar(challenger_aic, "challenger_aic", required = FALSE)
  mde_val  <- scalar(mde_bps, "mde_bps", required = FALSE)
  tgt_val  <- scalar(target_delta_bps, "target_delta_bps", required = FALSE)

  if (xor(is.na(inc_aic), is.na(ch_aic))) {
    stop("`incumbent_aic` and `challenger_aic` must be supplied together, or both omitted.",
         call. = FALSE)
  }
  if (xor(is.na(inc_auc), is.na(ch_auc))) {
    stop("`incumbent_auc` and `challenger_auc` must be supplied together, or both omitted.",
         call. = FALSE)
  }
  if (xor(is.na(mde_val), is.na(tgt_val))) {
    stop("`mde_bps` and `target_delta_bps` must be supplied together, or both omitted.",
         call. = FALSE)
  }
  if (!is.na(mde_val) && (mde_val <= 0 || tgt_val <= 0)) {
    stop("`mde_bps` and `target_delta_bps` must both be strictly positive.", call. = FALSE)
  }
  if (!is.numeric(min_logloss_gain_bps) || length(min_logloss_gain_bps) != 1L ||
      !is.finite(min_logloss_gain_bps)) {
    stop("`min_logloss_gain_bps` must be a single finite numeric value.", call. = FALSE)
  }
  if (!is.numeric(max_2h_degradation_bps) || length(max_2h_degradation_bps) != 1L ||
      !is.finite(max_2h_degradation_bps)) {
    stop("`max_2h_degradation_bps` must be a single finite numeric value.", call. = FALSE)
  }
  if (!is.numeric(min_auc_gain) || length(min_auc_gain) != 1L || !is.finite(min_auc_gain)) {
    stop("`min_auc_gain` must be a single finite numeric value.", call. = FALSE)
  }

  d_ll    <- bps(ch_ll - inc_ll)        # negative = challenger better
  d_ll2h  <- bps(ch_ll2h - inc_ll2h)    # positive = challenger worse in 2nd half
  d_auc   <- ch_auc - inc_auc           # positive = challenger better
  d_aic   <- ch_aic - inc_aic           # negative = challenger better

  checks <- list()

  if (is.na(mde_val)) {
    checks[[length(checks) + 1L]] <- data.frame(
      check = "power_mde_precheck", status = "not_applicable",
      detail = "MDE pre-check not supplied",
      stringsAsFactors = FALSE
    )
  } else if (tgt_val >= mde_val) {
    checks[[length(checks) + 1L]] <- data.frame(
      check = "power_mde_precheck", status = "PASS",
      detail = sprintf("powered trial: target %.2f bps >= MDE %.2f bps", tgt_val, mde_val),
      stringsAsFactors = FALSE
    )
  } else {
    checks[[length(checks) + 1L]] <- data.frame(
      check = "power_mde_precheck", status = "FAIL",
      detail = sprintf("underpowered trial: target %.2f bps < MDE %.2f bps", tgt_val, mde_val),
      stringsAsFactors = FALSE
    )
  }

  if (is.na(inc_aic)) {
    checks[[length(checks) + 1L]] <- data.frame(
      check = "training_aic_screen", status = "not_applicable",
      detail = "incumbent is not a nested model of the challenger; screen not applied",
      stringsAsFactors = FALSE
    )
  } else if (d_aic <= 0) {
    checks[[length(checks) + 1L]] <- data.frame(
      check = "training_aic_screen", status = "PASS",
      detail = sprintf("challenger AIC %.2f vs incumbent %.2f (delta %+.2f)",
                       ch_aic, inc_aic, d_aic),
      stringsAsFactors = FALSE
    )
  } else {
    checks[[length(checks) + 1L]] <- data.frame(
      check = "training_aic_screen", status = "FAIL",
      detail = sprintf("challenger AIC %.2f worse than incumbent %.2f (delta %+.2f)",
                       ch_aic, inc_aic, d_aic),
      stringsAsFactors = FALSE
    )
  }

  if (d_ll <= -min_logloss_gain_bps) {
    checks[[length(checks) + 1L]] <- data.frame(
      check = "oos_logloss", status = "PASS",
      detail = sprintf("challenger %.6f vs incumbent %.6f (%+.2f bps)",
                       ch_ll, inc_ll, d_ll),
      stringsAsFactors = FALSE
    )
  } else {
    checks[[length(checks) + 1L]] <- data.frame(
      check = "oos_logloss", status = "FAIL",
      detail = sprintf("no sufficient gain: challenger %.6f vs incumbent %.6f (%+.2f bps, need <= %+.2f)",
                       ch_ll, inc_ll, d_ll, -min_logloss_gain_bps),
      stringsAsFactors = FALSE
    )
  }

  if (d_ll2h <= max_2h_degradation_bps) {
    checks[[length(checks) + 1L]] <- data.frame(
      check = "oos_2h_stability", status = "PASS",
      detail = sprintf("2nd-half challenger %.6f vs incumbent %.6f (%+.2f bps)",
                       ch_ll2h, inc_ll2h, d_ll2h),
      stringsAsFactors = FALSE
    )
  } else {
    checks[[length(checks) + 1L]] <- data.frame(
      check = "oos_2h_stability", status = "FAIL",
      detail = sprintf("2nd-half degradation: challenger %.6f vs incumbent %.6f (%+.2f bps > %+.2f allowed)",
                       ch_ll2h, inc_ll2h, d_ll2h, max_2h_degradation_bps),
      stringsAsFactors = FALSE
    )
  }

  if (is.na(inc_auc)) {
    checks[[length(checks) + 1L]] <- data.frame(
      check = "oos_auc", status = "not_applicable",
      detail = "AUC not supplied", stringsAsFactors = FALSE
    )
  } else if (d_auc >= min_auc_gain) {
    checks[[length(checks) + 1L]] <- data.frame(
      check = "oos_auc", status = "PASS",
      detail = sprintf("challenger %.4f vs incumbent %.4f (%+.4f)",
                       ch_auc, inc_auc, d_auc),
      stringsAsFactors = FALSE
    )
  } else {
    checks[[length(checks) + 1L]] <- data.frame(
      check = "oos_auc", status = "FAIL",
      detail = sprintf("AUC did not improve: challenger %.4f vs incumbent %.4f (%+.4f)",
                       ch_auc, inc_auc, d_auc),
      stringsAsFactors = FALSE
    )
  }

  checks <- do.call(rbind, checks)
  rownames(checks) <- NULL

  failed <- checks[checks$status == "FAIL", , drop = FALSE]
  promote <- nrow(failed) == 0L

  reasons <- if (promote) {
    sprintf("Promoted: OOS log-loss %+.2f bps and no 2nd-half degradation (%+.2f bps).",
            d_ll, d_ll2h)
  } else {
    paste0("Retained incumbent. Failed check(s): ",
           paste(sprintf("%s (%s)", failed$check, failed$detail), collapse = "; "), ".")
  }

  metrics <- data.frame(
    incumbent_logloss = inc_ll, challenger_logloss = ch_ll,
    delta_logloss_bps = d_ll,
    incumbent_logloss_2h = inc_ll2h, challenger_logloss_2h = ch_ll2h,
    delta_logloss_2h_bps = d_ll2h,
    incumbent_auc = inc_auc, challenger_auc = ch_auc, delta_auc = d_auc,
    incumbent_aic = inc_aic, challenger_aic = ch_aic, delta_aic = d_aic,
    mde_bps = mde_val, target_delta_bps = tgt_val,
    promote = promote,
    stringsAsFactors = FALSE
  )

  list(
    promote = promote,
    decision = if (promote) "PROMOTE" else "RETAIN",
    reasons = reasons,
    metrics = metrics,
    checks = checks
  )
}

#' Paired Bootstrap Significance Check for Two Forecasts
#'
#' Companion to [gate_promotion()]. `gate_promotion()` compares point estimates;
#' on a single season of games that is frequently not enough to separate two
#' models (see `EXP-035`, where a `-25 bps` point improvement had a 95% interval
#' of `[-60.8, +10.9]` bps). This function answers the question the point
#' estimate cannot: **is the difference larger than sampling noise?**
#'
#' The statistic is the mean paired log-loss difference,
#' `mean(LL_challenger) - mean(LL_incumbent)`, expressed in basis points.
#' Negative values favour the challenger. The interval is a percentile bootstrap
#' over games, which preserves the pairing and does not assume independence
#' beyond exchangeability of games.
#'
#' @param y Integer/numeric vector of 0/1 outcomes for the shared evaluation set.
#' @param p_incumbent Numeric vector of predicted probabilities, incumbent model.
#' @param p_challenger Numeric vector of predicted probabilities, challenger model.
#' @param n_boot Number of bootstrap resamples.
#' @param conf Confidence level for the interval.
#' @param seed Integer seed, so results are reproducible across runs.
#'
#' @return A list with `delta_bps` (point estimate, negative = challenger
#'   better), `lo_bps`, `hi_bps`, `sd_delta_bps` (per-game SD of paired loss
#'   differences, in bps — feeds directly into [gate_mde()]), `se_bps` (standard
#'   error of the mean paired difference, in bps), `p_challenger_worse`
#'   (bootstrap probability the challenger is no better), `significant` (`TRUE`
#'   when the whole interval is below zero, i.e. the challenger wins at `conf`),
#'   and `table` (a one-row data frame suitable for writing into
#'   `experiments/registry.json`).
#'
#' @examples
#' set.seed(1)
#' y <- rbinom(500, 1, 0.5)
#' p_inc <- rep(0.5, 500)
#' p_chal <- plogis(qlogis(0.5) + 0.05 * (y - 0.5))
#' gate_bootstrap(y, p_inc, p_chal, n_boot = 500)$delta_bps
#'
#' @export
gate_bootstrap <- function(y, p_incumbent, p_challenger,
                           n_boot = 4000L, conf = 0.95, seed = 20261203L) {
  n <- length(y)
  if (n < 30L) stop("`y` must have at least 30 observations.", call. = FALSE)
  if (length(p_incumbent) != n || length(p_challenger) != n) {
    stop("`y`, `p_incumbent` and `p_challenger` must have equal length.", call. = FALSE)
  }
  if (!all(y %in% c(0, 1))) stop("`y` must contain only 0 and 1.", call. = FALSE)
  if (anyNA(p_incumbent) || anyNA(p_challenger)) {
    stop("Predictions must not contain NA; align or drop rows before calling.", call. = FALSE)
  }
  if (any(p_incumbent < 0 | p_incumbent > 1) || any(p_challenger < 0 | p_challenger > 1)) {
    stop("Predictions must lie in [0, 1].", call. = FALSE)
  }
  if (!is.numeric(conf) || length(conf) != 1L || conf <= 0 || conf >= 1) {
    stop("`conf` must be a single number strictly between 0 and 1.", call. = FALSE)
  }
  n_boot <- as.integer(n_boot)
  if (is.na(n_boot) || n_boot < 100L) stop("`n_boot` must be an integer >= 100.", call. = FALSE)

  ll <- function(p) {
    p <- pmin(pmax(p, 1e-7), 1 - 1e-7)
    -(y * log(p) + (1 - y) * log(1 - p))
  }
  d <- ll(p_challenger) - ll(p_incumbent)   # > 0 means challenger worse
  sd_delta_bps <- 1e4 * stats::sd(d)
  se_bps       <- sd_delta_bps / sqrt(n)

  set.seed(as.integer(seed))
  idx <- matrix(sample.int(n, n * n_boot, replace = TRUE), nrow = n)
  boot <- colMeans(matrix(d[idx], nrow = n))

  alpha <- (1 - conf) / 2
  out <- data.frame(
    n = n,
    n_boot = n_boot,
    delta_bps = 1e4 * mean(d),
    lo_bps = 1e4 * stats::quantile(boot, alpha, names = FALSE),
    hi_bps = 1e4 * stats::quantile(boot, 1 - alpha, names = FALSE),
    sd_delta_bps = sd_delta_bps,
    se_bps = se_bps,
    p_challenger_worse = mean(boot >= 0),
    stringsAsFactors = FALSE
  )
  out$significant <- out$hi_bps < 0

  list(
    delta_bps = out$delta_bps,
    lo_bps = out$lo_bps,
    hi_bps = out$hi_bps,
    sd_delta_bps = sd_delta_bps,
    se_bps = se_bps,
    p_challenger_worse = out$p_challenger_worse,
    significant = out$significant,
    conf = conf,
    table = out
  )
}

#' Minimum Detectable Effect (MDE) Pre-Check for Paired Log-Loss Trials
#'
#' Computes the statistical resolution floor and Minimum Detectable Effect
#' (in basis points) for a paired per-game log-loss comparison of size `n` with
#' per-game paired loss-difference standard deviation `sd_delta_bps`.
#'
#' Intended to be run **before** opening a locked out-of-sample window so
#' underpowered trials (where the pre-registered target improvement is smaller
#' than the sample's resolution floor) are flagged up front rather than
#' producing ambiguous null results (see `EXP-035`, where `n = 2,430` games
#' resolved only `~40 bps` at 95%).
#'
#' @param n Integer scalar >= 30, number of paired evaluation games.
#' @param sd_delta_bps Positive numeric scalar, per-game standard deviation of
#'   `1e4 * (LL_challenger - LL_incumbent)` (for example from a prior season's
#'   [gate_bootstrap()] `$sd_delta_bps`).
#' @param target_delta_bps Optional positive numeric scalar, pre-registered
#'   target OOS log-loss improvement in basis points. When supplied, also
#'   computes `powered`, `achieved_power`, and `required_n`.
#' @param alpha Type-I error rate, strictly between 0 and 1. Defaults to `0.05`.
#' @param power Desired statistical power (`1 - beta`), strictly between 0 and
#'   1. Defaults to `0.80`.
#' @param one_sided Logical; if `FALSE` (default), uses `qnorm(1 - alpha / 2)`
#'   so the critical value matches [gate_bootstrap()]'s two-sided `(1 - alpha)`
#'   confidence interval (`hi_bps < 0`). Set `TRUE` for a one-sided `alpha` test.
#'
#' @return A list with `n`, `sd_delta_bps`, `se_bps`, `ci_halfwidth_bps`
#'   (two-sided `(1 - alpha)` CI half-width), `mde_bps`, `target_delta_bps`,
#'   `powered` (logical or `NA`), `achieved_power` (numeric or `NA`),
#'   `required_n` (numeric or `NA_real_`), `alpha`, `power`, `one_sided`, and `table`
#'   (a one-row data frame suitable for `experiments/registry.json`).
#'
#' @examples
#' # Single MLB season (n = 2,430) with typical Totals paired SD (~1,000 bps)
#' gate_mde(n = 2430L, sd_delta_bps = 1000, target_delta_bps = 15)$powered
#' #> FALSE
#'
#' @export
gate_mde <- function(n,
                     sd_delta_bps,
                     target_delta_bps = NULL,
                     alpha = 0.05,
                     power = 0.80,
                     one_sided = FALSE) {
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n < 30 || n != floor(n)) {
    stop("`n` must be a single integer >= 30.", call. = FALSE)
  }
  n <- as.integer(n)
  if (!is.numeric(sd_delta_bps) || length(sd_delta_bps) != 1L ||
      !is.finite(sd_delta_bps) || sd_delta_bps <= 0) {
    stop("`sd_delta_bps` must be a single finite positive numeric value.", call. = FALSE)
  }
  if (!is.null(target_delta_bps)) {
    if (!is.numeric(target_delta_bps) || length(target_delta_bps) != 1L ||
        !is.finite(target_delta_bps) || target_delta_bps <= 0) {
      stop("`target_delta_bps` must be a single finite positive numeric value.", call. = FALSE)
    }
    target_delta_bps <- as.numeric(target_delta_bps)
  } else {
    target_delta_bps <- NA_real_
  }
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) ||
      alpha <= 0 || alpha >= 1) {
    stop("`alpha` must be a single number strictly between 0 and 1.", call. = FALSE)
  }
  if (!is.numeric(power) || length(power) != 1L || !is.finite(power) ||
      power <= 0 || power >= 1) {
    stop("`power` must be a single number strictly between 0 and 1.", call. = FALSE)
  }
  if (!is.logical(one_sided) || length(one_sided) != 1L || is.na(one_sided)) {
    stop("`one_sided` must be a single non-NA logical value.", call. = FALSE)
  }

  se_bps           <- as.numeric(sd_delta_bps) / sqrt(n)
  z_crit           <- if (one_sided) stats::qnorm(1 - alpha) else stats::qnorm(1 - alpha / 2)
  z_pow            <- stats::qnorm(power)
  if ((z_crit + z_pow) <= 0) {
    stop("`power` is too low relative to `alpha` (requires qnorm(power) + z_crit > 0).",
         call. = FALSE)
  }
  ci_halfwidth_bps <- stats::qnorm(1 - alpha / 2) * se_bps
  mde_bps          <- (z_crit + z_pow) * se_bps

  if (is.na(target_delta_bps)) {
    powered        <- NA
    achieved_power <- NA_real_
    required_n     <- NA_real_
  } else {
    powered        <- target_delta_bps >= mde_bps
    achieved_power <- stats::pnorm((target_delta_bps / se_bps) - z_crit)
    required_n     <- ceiling(((z_crit + z_pow) * sd_delta_bps / target_delta_bps)^2)
  }

  tbl <- data.frame(
    n = n,
    sd_delta_bps = as.numeric(sd_delta_bps),
    se_bps = se_bps,
    ci_halfwidth_bps = ci_halfwidth_bps,
    mde_bps = mde_bps,
    target_delta_bps = target_delta_bps,
    powered = powered,
    achieved_power = achieved_power,
    required_n = required_n,
    alpha = alpha,
    power = power,
    one_sided = one_sided,
    stringsAsFactors = FALSE
  )

  list(
    n = n,
    sd_delta_bps = as.numeric(sd_delta_bps),
    se_bps = se_bps,
    ci_halfwidth_bps = ci_halfwidth_bps,
    mde_bps = mde_bps,
    target_delta_bps = target_delta_bps,
    powered = powered,
    achieved_power = achieved_power,
    required_n = required_n,
    alpha = alpha,
    power = power,
    one_sided = one_sided,
    table = tbl
  )
}
