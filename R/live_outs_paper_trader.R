#!/usr/bin/env Rscript
# ==============================================================================
# Live End-of-Inning KXMLBOUTS Paper-Trading Runner (EXP-103 / ADR-102)
# ==============================================================================
# Operationalizes the audited EXP-102 live KXMLBOUTS (Pitcher Outs Recorded)
# hook-coupled discrete survival engine (`M3_Hook_Spline_GAM`, PAPER_TRACK_2027):
#   - Checkpoints: End of Innings I = 1:5 (strictly starting pitchers via sp_keys)
#   - Model: Stage 1 between-inning hook hazard GLM (5-fold date-grouped OOF) +
#            Stage 2 natural-spline conditional discrete survival GAM across r=1:18
#   - Execution discipline (ADR-023 / ADR-045 / ADR-086 / ADR-090 / ADR-102):
#       * Pre-registered T5_all default (spread <= 6c, edge >= 5c, side = "all")
#       * Side filter applied BEFORE 1-per-checkpoint edge deduplication
#       * Exact order-level Kalshi 0.5x taker fee via mlbr::kalshi_taker_fee()
#       * Adverse slippage cushion (+1c default; live hard cap <= 2c IOC)
#       * Per-signal depth cap Q_max = 25 (live hard cap [1, 50])
#       * Strict Fractional Kelly <= 0.02x, per-trade cap <= 0.50% SOD bankroll
#       * Intraday max-daily-risk cap <= 25% SOD bankroll
#       * Strictly read-only paper mode (NEVER submits live orders; ADR-021 guard)
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(splines)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

resolve_outs_repo_file <- function(rel_path) {
  if (file.exists(rel_path)) return(rel_path)
  up <- file.path("..", rel_path)
  if (file.exists(up)) return(up)
  lake <- Sys.getenv("MLBR_LAKE_ROOT", "")
  if (nzchar(lake) && file.exists(file.path(lake, rel_path))) {
    return(file.path(lake, rel_path))
  }
  stop(sprintf("Could not locate required repo file: %s", rel_path), call. = FALSE)
}

# Reuse shared MLB API, Kalshi public REST, sizing, and season-resolution helpers
if (!exists("fetch_kalshi_open_kprop_markets", mode = "function")) {
  source(resolve_outs_repo_file("R/live_kprop_paper_trader.R"), local = FALSE)
}

# ------------------------------------------------------------------------------
# 1. CLI Parsing & Guardrail Validation
# ------------------------------------------------------------------------------

parse_outs_cli_args <- function(args) {
  cfg <- list(
    mode                   = "live",
    tier                   = "T5",
    side                   = "all",
    kelly_mult             = 0.02,
    cap_per_trade          = 0.005,
    max_daily_risk         = 0.25,
    slippage_c             = 1.0,
    max_contracts          = 25L,
    min_vol_20m            = 0.0,
    bankroll_init          = 10000.0,
    fee_multiplier         = 0.5,
    dry_run                = TRUE,
    once                   = FALSE,
    poll_sec               = 30.0,
    max_runtime_sec        = NA_real_,
    live_date              = format(Sys.Date(), "%Y-%m-%d"),
    out_dir                = "data/paper_trading",
    ignore_circuit_breaker = FALSE
  )
  require_val <- function(flag, idx) {
    if (idx >= length(args) || is.na(args[idx + 1L]) || !nzchar(args[idx + 1L])) {
      stop(sprintf("Missing value for CLI argument: %s", flag), call. = FALSE)
    }
    args[idx + 1L]
  }
  i <- 1L
  while (i <= length(args)) {
    a <- args[i]
    if (a == "--mode")                { cfg$mode <- require_val(a, i); i <- i + 2L }
    else if (a == "--tier")           { cfg$tier <- toupper(require_val(a, i)); i <- i + 2L }
    else if (a == "--side")           { cfg$side <- tolower(require_val(a, i)); i <- i + 2L }
    else if (a == "--kelly")          { cfg$kelly_mult <- suppressWarnings(as.numeric(require_val(a, i))); i <- i + 2L }
    else if (a == "--cap")            { cfg$cap_per_trade <- suppressWarnings(as.numeric(require_val(a, i))); i <- i + 2L }
    else if (a == "--max-daily-risk") { cfg$max_daily_risk <- suppressWarnings(as.numeric(require_val(a, i))); i <- i + 2L }
    else if (a == "--slippage-c")     { cfg$slippage_c <- suppressWarnings(as.numeric(require_val(a, i))); i <- i + 2L }
    else if (a == "--max-contracts")  { cfg$max_contracts <- suppressWarnings(as.integer(require_val(a, i))); i <- i + 2L }
    else if (a == "--min-vol-20m")    { cfg$min_vol_20m <- suppressWarnings(as.numeric(require_val(a, i))); i <- i + 2L }
    else if (a == "--bankroll")       { cfg$bankroll_init <- suppressWarnings(as.numeric(require_val(a, i))); i <- i + 2L }
    else if (a == "--out-dir")        { cfg$out_dir <- require_val(a, i); i <- i + 2L }
    else if (a == "--poll-sec")       { cfg$poll_sec <- suppressWarnings(as.numeric(require_val(a, i))); i <- i + 2L }
    else if (a == "--max-runtime-sec"){
      raw_rt <- require_val(a, i)
      parsed_rt <- suppressWarnings(as.numeric(raw_rt))
      if (is.na(parsed_rt) || !is.finite(parsed_rt) || parsed_rt <= 0) {
        stop("Invalid --max-runtime-sec: must be a positive finite number.", call. = FALSE)
      }
      cfg$max_runtime_sec <- parsed_rt; i <- i + 2L
    }
    else if (a == "--date")           { cfg$live_date <- require_val(a, i); i <- i + 2L }
    else if (a == "--dry-run")        { cfg$dry_run <- TRUE; i <- i + 1L }
    else if (a == "--once")           { cfg$once <- TRUE; i <- i + 1L }
    else if (a == "--ignore-circuit-breaker") { cfg$ignore_circuit_breaker <- TRUE; i <- i + 1L }
    else { stop(sprintf("Unknown CLI argument: %s", a), call. = FALSE) }
  }
  validate_outs_trader_config(cfg)
}

validate_outs_trader_config <- function(cfg) {
  if (!identical(cfg$mode, "live")) {
    stop("Invalid --mode: KXMLBOUTS runner supports 'live' paper mode only (use models/102_pitcher_outs_prop_engine.R for historical OOS replay).", call. = FALSE)
  }
  if (!isTRUE(cfg$dry_run)) {
    stop("ADR-102 GUARDRAIL VIOLATION: KXMLBOUTS is PAPER_TRACK_2027 only (--dry-run must be TRUE).", call. = FALSE)
  }
  if (!(cfg$tier %in% c("T5", "T6"))) {
    stop("Invalid --tier: must be 'T5' (spread<=6c, edge>=5c) or 'T6' (spread<=4c, edge>=8c).", call. = FALSE)
  }
  if (!(cfg$side %in% c("all", "no_only", "yes_only"))) {
    stop("Invalid --side: must be 'all', 'no_only', or 'yes_only'.", call. = FALSE)
  }
  if (is.na(cfg$kelly_mult) || cfg$kelly_mult <= 0 || cfg$kelly_mult > 0.05) {
    stop("ADR-045 RISK GUARDRAIL VIOLATION: --kelly must be in (0, 0.05].", call. = FALSE)
  }
  if (is.na(cfg$cap_per_trade) || cfg$cap_per_trade <= 0 || cfg$cap_per_trade > 0.02) {
    stop("ADR-045 RISK GUARDRAIL VIOLATION: --cap must be in (0, 0.02].", call. = FALSE)
  }
  if (is.na(cfg$max_daily_risk) || cfg$max_daily_risk <= 0 || cfg$max_daily_risk > 0.50) {
    stop("ADR-045 RISK GUARDRAIL VIOLATION: --max-daily-risk must be in (0, 0.50].", call. = FALSE)
  }
  if (is.na(cfg$slippage_c) || cfg$slippage_c < 0 || cfg$slippage_c > 2) {
    stop("ADR-086 LIVE GUARDRAIL VIOLATION: --slippage-c must be in [0, 2] in live mode.", call. = FALSE)
  }
  if (is.na(cfg$max_contracts) || cfg$max_contracts < 1L || cfg$max_contracts > 50L) {
    stop("ADR-090 LIVE DEPTH GUARDRAIL VIOLATION: --max-contracts must be in [1, 50] in live mode (default 25).", call. = FALSE)
  }
  if (is.na(cfg$min_vol_20m) || cfg$min_vol_20m < 0) {
    stop("Invalid --min-vol-20m: must be >= 0.", call. = FALSE)
  }
  if (is.na(cfg$bankroll_init) || cfg$bankroll_init <= 0) {
    stop("Invalid --bankroll: must be > 0.", call. = FALSE)
  }
  if (is.na(cfg$poll_sec) || cfg$poll_sec < 10 || cfg$poll_sec > 300) {
    stop("Invalid --poll-sec: must be in [10, 300].", call. = FALSE)
  }
  if (is.null(cfg$max_runtime_sec)) cfg$max_runtime_sec <- NA_real_
  if (!is.na(cfg$max_runtime_sec) && (!is.finite(cfg$max_runtime_sec) || cfg$max_runtime_sec <= 0)) {
    stop("Invalid --max-runtime-sec: must be a positive finite number.", call. = FALSE)
  }
  if (is.na(cfg$out_dir) || !nzchar(cfg$out_dir) ||
      grepl("^(/|[A-Za-z]:)", cfg$out_dir) ||
      grepl("(^|/)\\.\\.(/|$)", cfg$out_dir) ||
      grepl("^(data/gold|site)(/|$)", cfg$out_dir)) {
    stop("ADR-021 GUARDRAIL VIOLATION: --out-dir must be a relative path outside data/gold and site.", call. = FALSE)
  }
  d_chk <- suppressWarnings(tryCatch(as.Date(cfg$live_date, format = "%Y-%m-%d"), error = function(e) as.Date(NA)))
  if (is.na(d_chk) || format(d_chk, "%Y-%m-%d") != as.character(cfg$live_date)) {
    stop("Invalid --date: must be YYYY-MM-DD.", call. = FALSE)
  }
  cfg$fee_multiplier <- cfg$fee_multiplier %||% 0.5
  cfg$max_spread <- if (cfg$tier == "T5") 0.06 else 0.04
  cfg$min_edge   <- if (cfg$tier == "T5") 0.05 else 0.08
  cfg
}

resolve_outs_safe_out_dir <- function(lake, out_dir) {
  norm_rel <- gsub("\\\\", "/", out_dir)
  if (grepl("^(/|[A-Za-z]:)", norm_rel) || grepl("(^|/)\\.\\.(/|$)", norm_rel)) {
    stop("ADR-021 GUARDRAIL VIOLATION: out_dir must be a safe relative path.", call. = FALSE)
  }
  lake_real <- normalizePath(lake, winslash = "/", mustWork = TRUE)
  allowed_raw <- file.path(lake_real, "data/paper_trading")
  if (!dir.exists(allowed_raw)) {
    dir.create(allowed_raw, recursive = TRUE, showWarnings = FALSE)
  }
  allowed <- normalizePath(allowed_raw, winslash = "/", mustWork = TRUE)

  cand <- file.path(lake_real, norm_rel)
  cur <- cand
  tail_parts <- character(0L)
  while (!file.exists(cur) && dirname(cur) != cur) {
    lnk <- suppressWarnings(Sys.readlink(cur))
    if (!is.na(lnk) && nzchar(lnk)) {
      stop(sprintf("ADR-021 GUARDRAIL VIOLATION: broken symlink in out_dir path (%s -> %s).", cur, lnk), call. = FALSE)
    }
    tail_parts <- c(basename(cur), tail_parts)
    cur <- dirname(cur)
  }
  base_real <- normalizePath(cur, winslash = "/", mustWork = TRUE)
  resolved <- if (length(tail_parts) == 0L) base_real else do.call(file.path, as.list(c(base_real, tail_parts)))
  if (!(resolved == allowed || startsWith(resolved, paste0(allowed, "/")))) {
    stop(sprintf("ADR-021 GUARDRAIL VIOLATION: resolved out_dir (%s) must reside inside %s.", resolved, allowed), call. = FALSE)
  }
  resolved
}

# ------------------------------------------------------------------------------
# 2. Starter Outs Calculation & M3_Hook_Spline_GAM Model (EXP-102)
# ------------------------------------------------------------------------------

compute_sp_inning_outs <- function(pitches_df, sp_keys_df) {
  if (is.null(pitches_df) || nrow(pitches_df) == 0L || is.null(sp_keys_df) || nrow(sp_keys_df) == 0L) {
    return(tibble(
      game_pk = integer(), half_inning = character(), sp_mlbam = integer(),
      inning = integer(), inn_outs = integer(), outs_so_far = integer(), final_outs = integer()
    ))
  }
  sp_pitches <- pitches_df |>
    mutate(
      game_pk     = as.integer(game_pk),
      half_inning = tolower(as.character(half_inning)),
      pitcher_id  = as.integer(pitcher_id),
      inning      = as.integer(inning)
    ) |>
    inner_join(
      sp_keys_df |>
        mutate(game_pk = as.integer(game_pk),
               half_inning = tolower(as.character(half_inning)),
               sp_mlbam = as.integer(sp_mlbam)) |>
        select(game_pk, half_inning, sp_mlbam),
      by = c("game_pk", "half_inning")
    ) |>
    filter(pitcher_id == sp_mlbam)

  if (nrow(sp_pitches) == 0L) {
    return(tibble(
      game_pk = integer(), half_inning = character(), sp_mlbam = integer(),
      inning = integer(), inn_outs = integer(), outs_so_far = integer(), final_outs = integer()
    ))
  }

  sp_pitches |>
    group_by(game_pk, half_inning, sp_mlbam, inning) |>
    summarise(
      inn_outs = as.integer(suppressWarnings(max(outs_after, na.rm = TRUE) - min(outs_before, na.rm = TRUE))),
      .groups  = "drop"
    ) |>
    mutate(inn_outs = ifelse(is.finite(inn_outs), pmax(pmin(inn_outs, 3L), 0L), 0L)) |>
    arrange(game_pk, half_inning, sp_mlbam, inning) |>
    group_by(game_pk, half_inning, sp_mlbam) |>
    mutate(
      outs_so_far = cumsum(inn_outs),
      final_outs  = sum(inn_outs)
    ) |>
    ungroup()
}

build_outs_training_checkpoints <- function(live_ts, sched) {
  sp_keys <- live_ts |>
    filter(inning == 1L) |>
    arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
    group_by(game_pk, half_inning) |>
    summarise(
      sp_mlbam = as.integer(first(pitcher_id)),
      sp_name  = as.character(first(pitcher_name)),
      .groups  = "drop"
    )

  sp_inn_outs <- compute_sp_inning_outs(live_ts, sp_keys)
  bp_feat <- mlbr::bullpen_workload_features(live_ts, sched)

  chk_raw <- mlbr::pitch_biomech_fatigue_features(live_ts, sp_keys_df = sp_keys, innings = 1:5) |>
    mutate(
      game_date   = as.Date(game_date),
      sp_mlbam    = as.integer(sp_mlbam),
      half_inning = tolower(as.character(half_inning))
    ) |>
    left_join(
      sp_keys |> mutate(half_inning = tolower(as.character(half_inning))) |> select(game_pk, half_inning, sp_name),
      by = c("game_pk", "half_inning")
    ) |>
    left_join(
      bp_feat |> mutate(half_inning = tolower(as.character(half_inning))) |> select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d),
      by = c("game_pk", "half_inning")
    ) |>
    inner_join(
      sp_inn_outs |> select(game_pk, half_inning, sp_mlbam, inning, outs_so_far, final_outs),
      by = c("game_pk", "half_inning", "sp_mlbam", "inning")
    ) |>
    mutate(
      bp_pitches_3d = coalesce(bp_pitches_3d, 0.0),
      bp_pitches_7d = coalesce(bp_pitches_7d, 0.0),
      outs_rem      = pmax(final_outs - outs_so_far, 0L)
    )

  # Strictly causal starter prior from sp_inn_outs (includes < 1.0 IP blowups, d < t)
  game_start_dates <- live_ts |>
    group_by(game_pk) |>
    summarise(game_date = min(as.Date(game_date), na.rm = TRUE), .groups = "drop")

  sp_prior_by_date <- sp_inn_outs |>
    left_join(game_start_dates, by = "game_pk") |>
    group_by(sp_mlbam, game_date, game_pk) |>
    summarise(start_outs = max(final_outs), .groups = "drop") |>
    group_by(sp_mlbam, game_date) |>
    summarise(n_starts = n(), sum_outs = sum(start_outs), .groups = "drop") |>
    arrange(sp_mlbam, game_date) |>
    group_by(sp_mlbam) |>
    mutate(
      prev_starts = cumsum(n_starts) - n_starts,
      prev_outs   = cumsum(sum_outs) - sum_outs,
      dyn_outs_mu = (prev_outs + 6.0 * 15.5) / (prev_starts + 6.0)
    ) |>
    ungroup()

  sp_prior_latest <- sp_inn_outs |>
    group_by(sp_mlbam, game_pk) |>
    summarise(start_outs = max(final_outs), .groups = "drop") |>
    group_by(sp_mlbam) |>
    summarise(
      n_starts    = n(),
      dyn_outs_mu = (sum(start_outs) + 6.0 * 15.5) / (n() + 6.0),
      .groups     = "drop"
    )

  chk <- chk_raw |>
    left_join(sp_prior_by_date |> select(sp_mlbam, game_date, dyn_outs_mu, prev_starts),
              by = c("sp_mlbam", "game_date")) |>
    mutate(
      dyn_outs_mu     = coalesce(dyn_outs_mu, 15.5),
      prev_starts     = coalesce(prev_starts, 0L),
      inn_f           = factor(inning, levels = 1:5),
      pitches_per_out = pitches_so_far / pmax(outs_so_far, 1.0),
      dv_ff           = coalesce(dv_ff, 0.0),
      dv_ff_in_game   = coalesce(dv_ff_in_game, 0.0),
      dext_ff         = coalesce(dext_ff, 0.0),
      drel_drift      = coalesce(drel_drift, 0.0),
      score_diff      = coalesce(score_diff, 0.0),
      abs_score_diff  = coalesce(abs_score_diff, 0.0)
    )

  list(checkpoints = chk, sp_prior_latest = sp_prior_latest)
}

fit_live_outs_model <- function(tr_chk, n_folds = 5L) {
  req <- c("game_date", "inning", "pitches_so_far", "outs_so_far", "outs_rem",
           "hooked_before_next", "pitches_in_cur_inn", "runs_in_cur_inn",
           "bb_in_cur_inn", "runs_allowed_so_far", "bb_so_far", "score_diff",
           "abs_score_diff", "dv_ff", "dv_ff_in_game", "dext_ff", "drel_drift",
           "bp_pitches_3d", "bp_pitches_7d", "dyn_outs_mu")
  miss <- setdiff(req, names(tr_chk))
  if (length(miss) > 0L) {
    stop("fit_live_outs_model(): missing required columns: ", paste(miss, collapse = ", "), call. = FALSE)
  }

  tr <- tr_chk |>
    mutate(
      game_date       = as.Date(game_date),
      inn_f           = factor(inning, levels = 1:5),
      pitches_per_out = pitches_so_far / pmax(outs_so_far, 1.0)
    )

  # Stage 1: Between-inning hook hazard (logistic)
  f_hook <- hooked_before_next ~ pitches_so_far + inn_f + pitches_so_far:inning +
    pitches_per_out + pitches_in_cur_inn + runs_in_cur_inn + bb_in_cur_inn +
    runs_allowed_so_far + bb_so_far + score_diff + abs_score_diff +
    dv_ff + dv_ff_in_game + dext_ff + drel_drift +
    bp_pitches_3d + bp_pitches_7d + dyn_outs_mu

  fit_hook <- suppressWarnings(glm(f_hook, data = tr, family = binomial()))

  # Date-grouped K-fold OOF p_hook_oof for Stage 2 training
  u_dates <- sort(unique(tr$game_date))
  k_use <- min(as.integer(n_folds), length(u_dates))
  tr$p_hook_oof <- NA_real_
  if (k_use >= 2L) {
    fold_map <- ceiling(seq_along(u_dates) * k_use / length(u_dates))
    folds <- fold_map[match(tr$game_date, u_dates)]
    for (k in seq_len(k_use)) {
      idx_v <- which(folds == k)
      idx_t <- which(folds != k)
      fh_k <- suppressWarnings(glm(f_hook, data = tr[idx_t, , drop = FALSE], family = binomial()))
      tr$p_hook_oof[idx_v] <- pmin(pmax(as.numeric(suppressWarnings(
        predict(fh_k, newdata = tr[idx_v, , drop = FALSE], type = "response")
      )), 1e-4), 1 - 1e-4)
    }
  } else {
    tr$p_hook_oof <- pmin(pmax(as.numeric(predict(fit_hook, type = "response")), 1e-4), 1 - 1e-4)
  }

  # Stage 2: Conditional discrete survival M3_Hook_Spline_GAM across r = 1..18
  r_grid <- 1:18
  tr_ret <- tr |>
    filter(hooked_before_next == 0L) |>
    mutate(p_hook_feat = p_hook_oof) |>
    crossing(r = r_grid) |>
    mutate(
      y_ge_r      = as.integer(outs_rem >= r),
      rem_inns    = ceiling(r / 3.0),
      r_mod3      = factor(r %% 3L, levels = c(0L, 1L, 2L)),
      proj_p_at_r = pitches_so_far + r * pitches_per_out
    )

  safe_knots <- function(x, probs) {
    b <- range(x, na.rm = TRUE)
    ks <- unique(as.numeric(quantile(x, probs = probs, na.rm = TRUE)))
    ks[ks > b[1] & ks < b[2]]
  }
  p_bndry    <- range(tr_ret$pitches_so_far, na.rm = TRUE)
  p_knots    <- safe_knots(tr_ret$pitches_so_far, c(0.25, 0.50, 0.75))
  proj_bndry <- range(tr_ret$proj_p_at_r, na.rm = TRUE)
  proj_knots <- safe_knots(tr_ret$proj_p_at_r, c(0.25, 0.50, 0.75))
  r_knots    <- c(3, 6, 9, 12)
  r_bndry    <- c(1, 18)

  f_m3 <- y_ge_r ~ ns(r, knots = r_knots, Boundary.knots = r_bndry) *
    ns(pitches_so_far, knots = p_knots, Boundary.knots = p_bndry) +
    rem_inns + r_mod3 + ns(proj_p_at_r, knots = proj_knots, Boundary.knots = proj_bndry) +
    inn_f + pitches_per_out + pitches_in_cur_inn + runs_in_cur_inn +
    runs_allowed_so_far + bb_so_far + score_diff + abs_score_diff +
    dv_ff + dv_ff_in_game + dext_ff + drel_drift +
    bp_pitches_3d + bp_pitches_7d + dyn_outs_mu + p_hook_feat +
    dyn_outs_mu:r

  fit_m3 <- suppressWarnings(glm(f_m3, data = tr_ret, family = binomial()))

  list(
    model_name = "M3_Hook_Spline_GAM",
    fit_hook   = fit_hook,
    fit_m3     = fit_m3,
    p_knots    = p_knots,
    p_bndry    = p_bndry,
    proj_knots = proj_knots,
    proj_bndry = proj_bndry,
    r_knots    = r_knots,
    r_bndry    = r_bndry,
    n_train    = nrow(tr),
    n_ret      = nrow(tr_ret)
  )
}

load_or_fit_outs_model <- function(live_ts, sched, d_today, out_dir_full, n_folds = 5L) {
  d_str <- format(as.Date(d_today), "%Y-%m-%d")
  gd_ok <- if (nrow(live_ts) > 0L && "game_date" %in% names(live_ts)) {
    g <- as.Date(live_ts$game_date)
    g[!is.na(g)]
  } else as.Date(character())
  max_gd <- if (length(gd_ok) > 0L) format(max(gd_ok), "%Y-%m-%d") else "none"
  n_games <- if (nrow(live_ts) > 0L && "game_pk" %in% names(live_ts)) as.integer(dplyr::n_distinct(live_ts$game_pk)) else 0L
  fp <- list(
    live_date     = d_str,
    max_game_date = max_gd,
    n_rows        = as.integer(nrow(live_ts)),
    n_games       = n_games,
    n_sched_rows  = as.integer(nrow(sched)),
    n_folds       = as.integer(n_folds),
    model_version = "M3_Hook_Spline_GAM_v1"
  )
  cache_path <- file.path(out_dir_full, sprintf("cache_m3_outs_%s.rds", d_str))

  if (file.exists(cache_path) && !nzchar(suppressWarnings(Sys.readlink(cache_path)))) {
    cached <- tryCatch(readRDS(cache_path), error = function(e) NULL)
    if (is.list(cached) && identical(cached$fingerprint, fp) &&
        is.list(cached$fit_obj) && all(c("fit_hook", "fit_m3") %in% names(cached$fit_obj)) &&
        is.data.frame(cached$sp_prior_latest) && all(c("sp_mlbam", "dyn_outs_mu") %in% names(cached$sp_prior_latest))) {
      return(list(
        fit_obj         = cached$fit_obj,
        sp_prior_latest = cached$sp_prior_latest,
        from_cache      = TRUE,
        cache_path      = cache_path
      ))
    }
  }

  built <- build_outs_training_checkpoints(live_ts, sched)
  fit_obj <- fit_live_outs_model(built$checkpoints, n_folds = n_folds)

  dir.create(dirname(cache_path), recursive = TRUE, showWarnings = FALSE)
  tmp_cache <- tempfile("cache_m3_tmp_", tmpdir = dirname(cache_path), fileext = ".rds")
  tryCatch({
    saveRDS(list(fingerprint = fp, fit_obj = fit_obj, sp_prior_latest = built$sp_prior_latest), tmp_cache)
    if (!file.rename(tmp_cache, cache_path)) unlink(tmp_cache)
  }, error = function(e) {
    if (file.exists(tmp_cache)) unlink(tmp_cache)
    warning(sprintf("Could not persist M3 model cache (%s): %s", cache_path, conditionMessage(e)), call. = FALSE)
  })

  list(
    fit_obj         = fit_obj,
    sp_prior_latest = built$sp_prior_latest,
    from_cache      = FALSE,
    cache_path      = cache_path
  )
}

predict_live_outs_prob <- function(fit_obj, newdata_df) {
  if (is.null(newdata_df) || nrow(newdata_df) == 0L) {
    return(tibble(p_hook_next = numeric(), p_cond = numeric(), p_model = numeric()))
  }
  nd <- newdata_df |>
    mutate(
      inn_f           = factor(inning, levels = 1:5),
      pitches_per_out = pitches_so_far / pmax(outs_so_far, 1.0),
      strike_req      = as.integer(ceiling(as.numeric(strike))),
      r               = as.integer(strike_req - as.integer(outs_so_far)),
      r_clip          = pmin(pmax(r, 1L), 18L),
      rem_inns        = ceiling(r_clip / 3.0),
      r_mod3          = factor(r_clip %% 3L, levels = c(0L, 1L, 2L)),
      proj_p_at_r     = pitches_so_far + r_clip * pitches_per_out
    )

  p_hook_hat <- pmin(pmax(as.numeric(suppressWarnings(
    predict(fit_obj$fit_hook, newdata = nd, type = "response")
  )), 1e-4), 1 - 1e-4)
  nd$p_hook_feat <- p_hook_hat

  nd_s2 <- nd |> mutate(r = r_clip)
  p_cond_hat <- pmin(pmax(as.numeric(suppressWarnings(
    predict(fit_obj$fit_m3, newdata = nd_s2, type = "response")
  )), 1e-4), 1 - 1e-4)

  p_model <- ifelse(
    nd$r <= 0L, 0.999,
    ifelse(nd$r > 18L, 0.001, pmin(pmax((1.0 - p_hook_hat) * p_cond_hat, 1e-4), 1 - 1e-4))
  )

  tibble(p_hook_next = p_hook_hat, p_cond = p_cond_hat, p_model = p_model)
}

# ------------------------------------------------------------------------------
# 3. Order Selection (Side Filter BEFORE Per-Checkpoint Deduplication)
# ------------------------------------------------------------------------------

score_and_select_outs_orders <- function(quotes_df, cfg) {
  req <- c("game_pk", "game_date", "sp_mlbam", "inning", "strike",
           "p_model", "yes_bid", "yes_ask", "vol_20m")
  miss <- setdiff(req, names(quotes_df))
  if (length(miss) > 0L) {
    stop("score_and_select_outs_orders(): missing required columns: ", paste(miss, collapse = ", "), call. = FALSE)
  }
  slip  <- cfg$slippage_c / 100.0
  fee_m <- cfg$fee_multiplier %||% 0.5
  side_mode <- tolower(cfg$side %||% "all")

  base <- quotes_df |>
    mutate(spread = yes_ask - yes_bid) |>
    filter(
      !is.na(yes_bid), !is.na(yes_ask), !is.na(p_model),
      yes_bid > 0, yes_ask < 1, spread >= 0,
      spread <= cfg$max_spread,
      coalesce(vol_20m, 0.0) >= cfg$min_vol_20m
    ) |>
    mutate(
      p_yes_eff     = pmin(yes_ask + slip, 0.99),
      p_no_eff      = pmin((1.0 - yes_bid) + slip, 0.99),
      fee_yes_unit  = mlbr::kalshi_taker_fee(p_yes_eff, multiplier = fee_m, contracts = 1L, round_up = FALSE),
      fee_no_unit   = mlbr::kalshi_taker_fee(p_no_eff,  multiplier = fee_m, contracts = 1L, round_up = FALSE),
      edge_yes      = p_model - (p_yes_eff + fee_yes_unit),
      edge_no       = (1.0 - p_model) - (p_no_eff + fee_no_unit)
    )

  if (nrow(base) == 0L) return(base)

  if (side_mode == "no_only") {
    cand <- base |>
      mutate(
        side          = "NO",
        edge          = edge_no,
        p_side        = 1.0 - p_model,
        p_eff_side    = p_no_eff,
        cost_unit_est = p_no_eff + fee_no_unit
      )
  } else if (side_mode == "yes_only") {
    cand <- base |>
      mutate(
        side          = "YES",
        edge          = edge_yes,
        p_side        = p_model,
        p_eff_side    = p_yes_eff,
        cost_unit_est = p_yes_eff + fee_yes_unit
      )
  } else {
    cand <- base |>
      mutate(
        side          = ifelse(edge_yes >= edge_no, "YES", "NO"),
        edge          = pmax(edge_yes, edge_no),
        p_side        = ifelse(side == "YES", p_model, 1.0 - p_model),
        p_eff_side    = ifelse(side == "YES", p_yes_eff, p_no_eff),
        cost_unit_est = ifelse(side == "YES", p_yes_eff + fee_yes_unit, p_no_eff + fee_no_unit)
      )
  }

  has_book_sz <- all(c("yes_bid_size_fp", "yes_ask_size_fp") %in% names(cand))
  cand <- cand |>
    mutate(
      top_of_book_size = if (has_book_sz) {
        ifelse(side == "YES", as.numeric(yes_ask_size_fp), as.numeric(yes_bid_size_fp))
      } else {
        NA_real_
      }
    ) |>
    filter(edge >= cfg$min_edge, cost_unit_est > 0.01, cost_unit_est < 0.99) |>
    group_by(game_pk, sp_mlbam, inning) |>
    slice_max(edge, n = 1L, with_ties = FALSE) |>
    ungroup()

  if ("ts_chk" %in% names(cand)) {
    cand <- cand |> arrange(game_date, ts_chk, game_pk, inning, sp_mlbam)
  } else {
    cand <- cand |> arrange(game_date, game_pk, inning, sp_mlbam)
  }
  cand
}

# ------------------------------------------------------------------------------
# 4. Circuit Breaker & SOD Bankroll for KXMLBOUTS
# ------------------------------------------------------------------------------

check_outs_circuit_breaker <- function(out_dir_full,
                                       bankroll_init = 10000.0,
                                       dd_warn = -0.12,
                                       dd_halt = -0.25,
                                       dd5_warn = -0.08,
                                       e_kill_halt = 20.0) {
  sum_path <- file.path(out_dir_full, "live_outs_daily_settlement.parquet")
  if (!file.exists(sum_path)) {
    return(list(status = "NO_DATA", reason = "No KXMLBOUTS daily settlement file yet.", health = NULL))
  }
  daily <- arrow::read_parquet(sum_path)
  rpt_env <- new.env(parent = globalenv())
  sys.source(resolve_outs_repo_file("R/report_paper_trading.R"), envir = rpt_env)
  h <- rpt_env$compute_paper_health(
    daily,
    bankroll_init = bankroll_init,
    dd_warn       = dd_warn,
    dd_halt       = dd_halt,
    dd5_warn      = dd5_warn,
    e_kill_halt   = e_kill_halt
  )
  reason <- sprintf(
    "circuit_status=%s | cur_dd=%.2f%% | cur_5d_dd=%.2f%% | shafer_E=%.2f | kill_E=%.2f (%s) | bankroll=$%.2f",
    h$circuit_status[1L], 100 * h$cur_dd[1L], 100 * h$cur_5d_dd[1L],
    h$shafer_e_val[1L], h$shafer_kill_e[1L], h$shafer_norm[1L], h$end_bankroll[1L]
  )
  list(status = as.character(h$circuit_status[1L]), reason = reason, health = h)
}

resolve_outs_sod_bankroll <- function(out_dir_full, bankroll_init, d_today) {
  sum_path <- file.path(out_dir_full, "live_outs_daily_settlement.parquet")
  if (!file.exists(sum_path)) return(bankroll_init)
  d <- arrow::read_parquet(sum_path) |>
    as_tibble() |>
    mutate(game_date = as.Date(game_date)) |>
    filter(game_date < as.Date(d_today), n_settled > 0L)
  if (nrow(d) == 0L) return(bankroll_init)
  max(bankroll_init + sum(d$settled_pnl_usd, na.rm = TRUE), 1.0)
}

# ------------------------------------------------------------------------------
# 5. Single Live Poll Cycle & Daemon Loop (Strictly Read-Only Paper Mode)
# ------------------------------------------------------------------------------

run_live_outs_poll_cycle <- function(cfg,
                                     fit_obj,
                                     sp_prior_df,
                                     bp_df,
                                     ledger_path,
                                     game_date = Sys.Date(),
                                     http_get = default_http_get,
                                     hist_pitches_df = NULL,
                                     seen_path = paste0(ledger_path, ".seen.rds"),
                                     now_utc = as.numeric(Sys.time()),
                                     max_age_sec = 180.0,
                                     min_age_sec = 60.0) {
  d_today <- as.Date(game_date)
  sched <- fetch_mlb_live_schedule(d_today, http_get = http_get)
  live_games <- sched |> filter(abstract_state == "Live", !(game_type %in% NON_COMPETITIVE_GAME_TYPES))
  if (nrow(live_games) == 0L) {
    return(list(status = "NO_LIVE_GAMES", n_live_games = 0L, n_new_orders = 0L, orders = tibble()))
  }

  existing_ledger <- if (file.exists(ledger_path)) arrow::read_parquet(ledger_path) else tibble()
  seen_file_keys  <- if (file.exists(seen_path)) as.character(readRDS(seen_path)) else character()
  ledger_keys     <- if (nrow(existing_ledger) > 0L) {
    paste(existing_ledger$game_pk, existing_ledger$sp_mlbam, existing_ledger$inning, sep = "_")
  } else character()
  seen_keys <- unique(c(seen_file_keys, ledger_keys))
  cum_stake_today <- if (nrow(existing_ledger) > 0L && "stake_usd" %in% names(existing_ledger)) {
    sum(existing_ledger$stake_usd[as.Date(existing_ledger$game_date) == d_today], na.rm = TRUE)
  } else 0.0

  bundle_list <- lapply(live_games$game_pk, function(gpk) {
    tryCatch(
      fetch_mlb_live_game_bundle(gpk, d_today, http_get = http_get),
      error = function(e) {
        warning(sprintf("Live feed fetch failed for game_pk=%d: %s", gpk, conditionMessage(e)), call. = FALSE)
        NULL
      }
    )
  })
  bundle_list <- Filter(function(x) !is.null(x) && !is.null(x$pitches) && nrow(x$pitches) > 0L, bundle_list)
  if (length(bundle_list) == 0L) {
    return(list(status = "NO_LIVE_PITCHES", n_live_games = nrow(live_games), n_new_orders = 0L, orders = tibble()))
  }
  live_pitches <- bind_rows(lapply(bundle_list, `[[`, "pitches"))
  all_done <- detect_completed_sp_checkpoints(live_pitches, max_inning = 5L) |>
    mutate(chk_key = paste(game_pk, sp_mlbam, inning, sep = "_"))

  new_chks <- all_done |> filter(!(chk_key %in% seen_keys))
  if (nrow(new_chks) == 0L) {
    return(list(status = "NO_NEW_CHECKPOINTS", n_live_games = nrow(live_games), n_new_orders = 0L, orders = tibble()))
  }

  too_young <- is.finite(max_age_sec) & (now_utc - new_chks$ts_chk) < min_age_sec &
    (now_utc - new_chks$ts_chk) >= -60.0
  young_keys <- new_chks$chk_key[too_young]
  new_chks <- new_chks[!too_young, , drop = FALSE]
  if (nrow(new_chks) == 0L && length(young_keys) > 0L) {
    return(list(status = "AWAITING_ENTRY_WINDOW", n_live_games = nrow(live_games), n_new_orders = 0L, orders = tibble()))
  }

  finish <- function(status, orders = tibble()) {
    dir.create(dirname(seen_path), recursive = TRUE, showWarnings = FALSE)
    tmp_seen <- sprintf("%s.tmp.%d", seen_path, Sys.getpid())
    saveRDS(unique(c(seen_keys, new_chks$chk_key)), tmp_seen)
    if (!file.rename(tmp_seen, seen_path)) {
      unlink(tmp_seen)
      stop(sprintf("Atomic rename failed writing seen checkpoints: %s", seen_path), call. = FALSE)
    }
    list(status = status, n_live_games = nrow(live_games), n_new_orders = nrow(orders), orders = orders)
  }

  fresh_chks <- new_chks |>
    filter(!is.finite(max_age_sec) | ((now_utc - ts_chk) <= max_age_sec & (now_utc - ts_chk) >= min_age_sec))
  if (nrow(fresh_chks) == 0L) {
    return(finish("STALE_CHECKPOINTS_SKIPPED"))
  }

  active_sps <- unique(fresh_chks$sp_mlbam)
  sp_keys_live <- fresh_chks |> distinct(game_pk, half_inning, sp_mlbam)
  live_inn_outs <- compute_sp_inning_outs(live_pitches, sp_keys_live)

  if (!is.null(hist_pitches_df) && nrow(hist_pitches_df) > 0L) {
    hist_sub <- hist_pitches_df |>
      filter(as.integer(pitcher_id) %in% active_sps, as.Date(game_date) < d_today)
    hist_keys <- hist_sub |>
      filter(inning == 1L) |>
      arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
      group_by(game_pk, half_inning) |>
      summarise(sp_mlbam = as.integer(first(pitcher_id)), .groups = "drop")
    common_cols <- intersect(names(hist_sub), names(live_pitches))
    comb_pitches <- bind_rows(hist_sub[, common_cols, drop = FALSE],
                              live_pitches[, common_cols, drop = FALSE])
    comb_keys <- bind_rows(hist_keys, sp_keys_live) |> distinct(game_pk, half_inning, .keep_all = TRUE)
    bio_all <- mlbr::pitch_biomech_fatigue_features(comb_pitches, sp_keys_df = comb_keys, innings = 1:5)
  } else {
    bio_all <- mlbr::pitch_biomech_fatigue_features(live_pitches, sp_keys_df = sp_keys_live, innings = 1:5)
  }

  if (is.null(bio_all) || nrow(bio_all) == 0L || !("sp_mlbam" %in% names(bio_all))) {
    return(finish("NO_ELIGIBLE_BIOMECH"))
  }

  bio_live <- bio_all |>
    select(-any_of("ts_chk")) |>
    mutate(game_date = as.Date(game_date),
           sp_mlbam = as.integer(sp_mlbam),
           half_inning = tolower(as.character(half_inning))) |>
    filter(game_date == d_today) |>
    inner_join(fresh_chks |> select(game_pk, half_inning, inning, sp_mlbam, sp_name, ts_chk),
               by = c("game_pk", "half_inning", "inning", "sp_mlbam")) |>
    inner_join(live_inn_outs |> select(game_pk, half_inning, sp_mlbam, inning, outs_so_far),
               by = c("game_pk", "half_inning", "sp_mlbam", "inning")) |>
    left_join(sp_prior_df |> select(sp_mlbam, dyn_outs_mu), by = "sp_mlbam") |>
    left_join(bp_df |> mutate(half_inning = tolower(as.character(half_inning))) |>
                select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d),
              by = c("game_pk", "half_inning")) |>
    mutate(
      dyn_outs_mu    = coalesce(dyn_outs_mu, 15.5),
      bp_pitches_3d  = coalesce(bp_pitches_3d, 0.0),
      bp_pitches_7d  = coalesce(bp_pitches_7d, 0.0),
      dv_ff          = coalesce(dv_ff, 0.0),
      dv_ff_in_game  = coalesce(dv_ff_in_game, 0.0),
      dext_ff        = coalesce(dext_ff, 0.0),
      drel_drift     = coalesce(drel_drift, 0.0),
      score_diff     = coalesce(score_diff, 0.0),
      abs_score_diff = coalesce(abs_score_diff, 0.0)
    )

  if (nrow(bio_live) == 0L) {
    return(finish("NO_ELIGIBLE_BIOMECH"))
  }

  open_mkts <- fetch_kalshi_open_kprop_markets("KXMLBOUTS", status = "open", http_get = http_get)
  if (nrow(open_mkts) == 0L) {
    return(finish("NO_OPEN_MARKETS"))
  }

  sc_u <- bio_live |>
    mutate(name_key = mlbr::normalize_pitcher_key(sp_name)) |>
    group_by(name_key) |>
    filter(n_distinct(sp_mlbam) == 1L, n_distinct(game_pk) == 1L) |>
    ungroup()

  kalshi_to_mlb_id <- c(
    ARI = 109L, AZ = 109L, ATL = 144L, ATH = 133L, OAK = 133L, BAL = 110L, BOS = 111L,
    CHC = 112L, CIN = 113L, CLE = 114L, COL = 115L, CWS = 145L, CHW = 145L, DET = 116L,
    HOU = 117L, KC = 118L, KCR = 118L, LAA = 108L, LAD = 119L, MIA = 146L, MIL = 158L,
    MIN = 142L, NYM = 121L, NYY = 147L, PHI = 143L, PIT = 134L, SD = 135L, SDP = 135L,
    SEA = 136L, SF = 137L, SFG = 137L, STL = 138L, TB = 139L, TBR = 139L, TEX = 140L,
    TOR = 141L, WSH = 120L, WSN = 120L
  )
  ev_parsed <- mlbr::parse_kalshi_event_ticker(open_mkts$event_ticker)
  ev_suf <- sub("^KXMLBOUTS-", "", open_mkts$event_ticker)
  mkts_u <- open_mkts |>
    mutate(
      event_date = suppressWarnings(as.Date(substr(ev_suf, 1, 7), format = "%y%b%d")),
      name_key   = mlbr::normalize_pitcher_key(trimws(sub(":.*$", "", yes_sub_title))),
      ev_away_id = unname(kalshi_to_mlb_id[ev_parsed$away_code]),
      ev_home_id = unname(kalshi_to_mlb_id[ev_parsed$home_code])
    ) |>
    filter(!is.na(event_date), event_date == d_today) |>
    group_by(name_key) |>
    filter(n_distinct(event_ticker) == 1L) |>
    ungroup()

  quotes <- sc_u |>
    left_join(live_games |> select(game_pk, away_team_id, home_team_id), by = "game_pk") |>
    inner_join(mkts_u, by = "name_key", relationship = "many-to-many") |>
    filter(
      is.na(ev_away_id) | is.na(ev_home_id) | is.na(away_team_id) | is.na(home_team_id) |
      (ev_away_id == away_team_id & ev_home_id == home_team_id)
    )

  if (nrow(quotes) == 0L) {
    return(finish("NO_MATCHED_QUOTES"))
  }

  preds <- predict_live_outs_prob(fit_obj, quotes)
  quotes$p_hook_next <- preds$p_hook_next
  quotes$p_cond      <- preds$p_cond
  quotes$p_model     <- preds$p_model

  sel <- score_and_select_outs_orders(quotes, cfg)
  if (nrow(sel) == 0L) {
    return(finish("NO_QUALIFYING_EDGES"))
  }

  sod_bankroll <- if (is.null(cfg$sod_bankroll)) cfg$bankroll_init else cfg$sod_bankroll
  rem_risk_frac <- max(cfg$max_daily_risk - cum_stake_today / sod_bankroll, 0.0)
  cfg_cycle <- cfg
  cfg_cycle$bankroll_init <- sod_bankroll
  cfg_cycle$max_daily_risk <- rem_risk_frac
  sized <- size_and_settle_paper_orders(sel, cfg_cycle)
  new_ord <- sized$orders |>
    filter(contracts > 0L) |>
    mutate(
      prop_type     = "outs",
      series_ticker = "KXMLBOUTS",
      model_name    = fit_obj$model_name %||% "M3_Hook_Spline_GAM",
      logged_utc    = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      paper_only    = TRUE
    )

  if (nrow(new_ord) > 0L) {
    dir.create(dirname(ledger_path), recursive = TRUE, showWarnings = FALSE)
    out_ledger <- if (nrow(existing_ledger) > 0L) bind_rows(existing_ledger, new_ord) else new_ord
    tmp_ledger <- sprintf("%s.tmp.%d", ledger_path, Sys.getpid())
    arrow::write_parquet(out_ledger, tmp_ledger, compression = "zstd")
    if (!file.rename(tmp_ledger, ledger_path)) {
      unlink(tmp_ledger)
      stop(sprintf("Atomic rename failed writing KXMLBOUTS paper ledger: %s", ledger_path), call. = FALSE)
    }
  }

  finish("OK", new_ord)
}

run_live_outs_paper_daemon <- function(cfg,
                                       lake = mlbr::default_lake(),
                                       http_get = default_http_get) {
  t_daemon_start <- proc.time()[["elapsed"]]
  d_today <- as.Date(cfg$live_date)
  out_dir_full <- resolve_outs_safe_out_dir(lake, cfg$out_dir)

  if (!isTRUE(cfg$ignore_circuit_breaker)) {
    cb <- check_outs_circuit_breaker(out_dir_full, bankroll_init = cfg$bankroll_init)
    if (identical(cb$status, "HALT")) {
      cat(sprintf("[%s] KXMLBOUTS CIRCUIT BREAKER HALT: %s — refusing to poll or log new paper orders.\n",
                  format(Sys.time(), "%H:%M:%S"), cb$reason))
      return(invisible(list(status = "CIRCUIT_BREAKER_HALT", reason = cb$reason,
                            n_live_games = 0L, n_new_orders = 0L, orders = tibble())))
    } else if (identical(cb$status, "WARN")) {
      cat(sprintf("[%s] KXMLBOUTS CIRCUIT BREAKER WARN: %s — continuing in dry-run paper mode.\n",
                  format(Sys.time(), "%H:%M:%S"), cb$reason))
    }
  }

  cfg$sod_bankroll <- resolve_outs_sod_bankroll(out_dir_full, cfg$bankroll_init, d_today)
  cat(sprintf("Start-of-day KXMLBOUTS paper bankroll: $%.2f\n", cfg$sod_bankroll))
  cat(sprintf("=== LIVE KXMLBOUTS PAPER DAEMON [Date=%s | Tier=%s | Side=%s | Once=%s | Poll=%ds | DRY-RUN ONLY] ===\n",
              d_today, cfg$tier, cfg$side, cfg$once, as.integer(cfg$poll_sec)))

  seasons <- resolve_trader_seasons(lake, d_today, pool_prior = TRUE)
  sched <- load_trader_schedule(lake, seasons$sched_seasons, use_snapshots = TRUE)
  live_ts <- load_trader_live_ts(lake, seasons$ts_seasons) |>
    mutate(game_date = as.Date(game_date)) |>
    filter(game_date < d_today)
  check_live_inputs(d_today, sched, live_ts, http_get = http_get)

  loaded <- load_or_fit_outs_model(live_ts, sched, d_today, out_dir_full, n_folds = 5L)
  fit_obj <- loaded$fit_obj
  sp_prior_latest <- loaded$sp_prior_latest
  cat(sprintf("%s %s on %d checkpoints (%d expanded returning rows).\n",
              if (isTRUE(loaded$from_cache)) "Loaded cached" else "Fitted",
              fit_obj$model_name, fit_obj$n_train, fit_obj$n_ret))

  today_sched <- sched |> filter(game_date == d_today)
  bp_today <- if (nrow(today_sched) > 0L) {
    stub_rows <- bind_rows(
      today_sched |> transmute(game_pk, game_date = d_today, half_inning = "top",
                               pitcher_id = -1L, at_bat_index = 0L, pitch_number = 1L),
      today_sched |> transmute(game_pk, game_date = d_today, half_inning = "bottom",
                               pitcher_id = -2L, at_bat_index = 0L, pitch_number = 1L)
    )
    bp_in <- bind_rows(
      live_ts |> select(game_pk, game_date, half_inning, pitcher_id, at_bat_index, pitch_number),
      stub_rows
    )
    mlbr::bullpen_workload_features(bp_in, sched) |>
      filter(game_date == d_today) |>
      select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d)
  } else {
    tibble(game_pk = integer(), half_inning = character(), bp_pitches_3d = numeric(), bp_pitches_7d = numeric())
  }

  ledger_path <- file.path(out_dir_full, sprintf("live_outs_paper_ledger_%s.parquet", format(d_today, "%Y-%m-%d")))
  seen_path   <- paste0(ledger_path, ".seen.rds")

  repeat {
    res <- tryCatch(
      run_live_outs_poll_cycle(
        cfg, fit_obj, sp_prior_latest, bp_today, ledger_path,
        game_date = d_today, http_get = http_get,
        hist_pitches_df = live_ts, seen_path = seen_path
      ),
      error = function(e) {
        warning(sprintf("[%s] Transient KXMLBOUTS poll error (will retry): %s",
                        format(Sys.time(), "%H:%M:%S"), conditionMessage(e)), call. = FALSE)
        list(status = "ERROR_RETRY", n_live_games = 0L, n_new_orders = 0L, orders = tibble())
      }
    )
    cat(sprintf("[%s] KXMLBOUTS Poll status=%s | live_games=%d | new_paper_orders=%d\n",
                format(Sys.time(), "%H:%M:%S"), res$status, res$n_live_games, res$n_new_orders))
    if (isTRUE(cfg$once)) return(invisible(res))
    if (!is.null(cfg$max_runtime_sec) && !is.na(cfg$max_runtime_sec)) {
      elapsed_sec <- proc.time()[["elapsed"]] - t_daemon_start
      rem_sec <- cfg$max_runtime_sec - elapsed_sec
      if (rem_sec <= 0.0) {
        cat(sprintf("[%s] KXMLBOUTS end-of-slate clean exit (elapsed=%.0fs >= max_runtime_sec=%.0fs).\n",
                    format(Sys.time(), "%H:%M:%S"), elapsed_sec, cfg$max_runtime_sec))
        return(invisible(list(status = "SLATE_COMPLETE_EXIT", n_live_games = res$n_live_games,
                              n_new_orders = 0L, orders = tibble())))
      }
      Sys.sleep(min(cfg$poll_sec, rem_sec))
    } else {
      Sys.sleep(cfg$poll_sec)
    }
  }
}

if (sys.nframe() == 0L) {
  cfg <- parse_outs_cli_args(commandArgs(trailingOnly = TRUE))
  run_live_outs_paper_daemon(cfg)
}
