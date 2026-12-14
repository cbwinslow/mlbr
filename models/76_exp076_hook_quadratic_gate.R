#!/usr/bin/env Rscript
# ==============================================================================
# EXP-076: Gated Evaluation of AUD-065 Quadratic Pitch-Count Hook Hazard
#          `I((pitches_so_far - 60)^2)` on Locked 2026 H2 KXMLBKS
#
# Motivation: AUD-065 found that M4 treats `pitches_so_far` linearly in the
# hook-hazard logit, whereas real managerial hook probability bends upward
# sharply past ~75-85 pitches (hook LL -27.6 bps, NB NLL -8.9 bps on Aug-Sep
# confirm checkpoints). Here we evaluate `extra_terms = "I((pitches_so_far - 60)^2)"`
# across M4, unified-v21 (K4), and the production K5 (50/50) ensemble on locked
# 2026 H2 KXMLBKS quotes and paper-trader replays (T5 & T6 NO_Only, 0c..3c
# slippage), with both date-clustered and pitcher-game-clustered 4,000-rep
# bootstrap 95% CIs and `mlbr::gate_promotion()`.
#
# Pre-registered Promotion Rule:
#   Promote `I((pitches_so_far - 60)^2)` into `R/live_kprop_paper_trader.R` ONLY
#   IF on locked 2026 H2 KXMLBKS:
#     (1) Production K5 achieves a statistically significant LogLoss reduction
#         (95% date-bootstrap CI strictly < 0) on both `frozen` and `rolling`;
#     (2) Neither T5 NO_Only +1c nor T6 NO_Only +1c ROI degrades by > 0.50 pp,
#         and MaxDD does not worsen by > 2.0 pp.
#
# Usage:
#   Rscript models/76_exp076_hook_quadratic_gate.R --smoke
#   Rscript models/76_exp076_hook_quadratic_gate.R --full
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(DBI)
  library(ggplot2)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args

repo <- normalizePath(".")
stopifnot(file.exists(file.path(repo, "R/live_kprop_paper_trader.R")))
source(file.path(repo, "R/live_kprop_paper_trader.R"))
source(file.path(repo, "R/live_kprop_research.R"))

lake <- mlbr::default_lake()
setwd(lake)

out_dir <- if (is_smoke) file.path(tempdir(), "exp076_smoke") else file.path(lake, "data", "processed")
fig_dir <- if (is_smoke) out_dir else file.path(repo, "models")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

HOOK_QUAD_TERM <- "I((pitches_so_far - 60)^2)"
N_BOOT <- if (is_smoke) 400L else 4000L

cat(sprintf("=== EXP-076 Hook-Quadratic Gate (%s) ===\n", if (is_smoke) "SMOKE" else "FULL"))

sched26 <- open_dataset("data/raw/mlbmeta/schedule-2026.parquet") |>
  select(game_pk, game_date = official_date, teams_home_team_id, teams_away_team_id) |>
  mutate(game_date = as.Date(game_date)) |>
  distinct(game_pk, .keep_all = TRUE) |>
  collect()

live_ts <- open_dataset("data/raw/mlbmeta/live_pitch_timestamps/season=2026") |>
  collect() |>
  mutate(
    game_date = as.Date(game_date),
    ts_epoch = if (inherits(pitch_end_ts, "POSIXt")) {
      as.numeric(pitch_end_ts)
    } else {
      suppressWarnings(as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")))
    }
  ) |>
  filter(!is.na(ts_epoch))

chk_base <- build_live_kprop_checkpoints(live_ts, sched26, load_prior_season_batter_seed(lake))
ctx <- load_unified_v21_training_context(lake, 2026L)
chk <- attach_unified_v21_features(chk_base, ctx$pn21_inn, c99_k = ctx$c99_k)

cat(sprintf("-> Built %d checkpoints (PN21_PRIOR_WH=%.3f, mean pn21_wh_post=%.4f)\n",
            nrow(chk), PN21_PRIOR_WH, mean(chk$pn21_wh_post)))

key <- c("game_pk", "sp_mlbam", "half_inning", "inning")

fit_window <- function(from, to) {
  tr <- filter(chk, game_date < from)
  te <- filter(chk, game_date >= from, game_date <= to)

  m4_base <- mlbr::fit_live_hook_survival(tr, newdata = te, cross_fit = TRUE)
  m4_quad <- mlbr::fit_live_hook_survival(tr, newdata = te, cross_fit = TRUE,
                                          extra_terms = HOOK_QUAD_TERM)

  k4_base <- mlbr::fit_live_hook_survival(tr, newdata = te, cross_fit = TRUE,
                                          stage2_extra_terms = UNIFIED_V21_TERMS)
  k4_quad <- mlbr::fit_live_hook_survival(tr, newdata = te, cross_fit = TRUE,
                                          extra_terms = HOOK_QUAD_TERM,
                                          stage2_extra_terms = UNIFIED_V21_TERMS)

  te |>
    select(all_of(key), game_date, hooked_before_next, k_rem) |>
    mutate(
      p_hook_base = m4_base$predictions$p_hook_next,
      p_hook_quad = m4_quad$predictions$p_hook_next,
      mu_m4_base  = m4_base$predictions$mu_rem,
      a_m4_base   = 1 / pmax(m4_base$predictions$theta_rem, 0.25),
      mu_m4_quad  = m4_quad$predictions$mu_rem,
      a_m4_quad   = 1 / pmax(m4_quad$predictions$theta_rem, 0.25),
      mu_k4_base  = k4_base$predictions$mu_rem,
      a_k4_base   = 1 / pmax(k4_base$predictions$theta_rem, 0.25),
      mu_k4_quad  = k4_quad$predictions$mu_rem,
      a_k4_quad   = 1 / pmax(k4_quad$predictions$theta_rem, 0.25)
    )
}

d <- as.Date
windows <- if (is_smoke) {
  list(frozen = list(c("2026-07-01", "2026-07-21")))
} else {
  list(
    frozen  = list(c("2026-07-01", "2026-12-31")),
    rolling = list(
      c("2026-07-01", "2026-07-31"),
      c("2026-08-01", "2026-08-31"),
      c("2026-09-01", "2026-12-31")
    )
  )
}

ll_vec <- function(p, y) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  -(y * log(p) + (1 - y) * log(1 - p))
}

nb_nll_vec <- function(mu, alpha, y) {
  size <- 1 / pmax(alpha, 1e-6)
  -stats::dnbinom(as.integer(y), size = size, mu = pmax(mu, 1e-6), log = TRUE)
}

cluster_boot_bps <- function(df, delta_col, cluster_col, n_boot = N_BOOT, seed = 76L) {
  agg <- df |>
    group_by(.data[[cluster_col]]) |>
    summarise(s = sum(.data[[delta_col]]), n = n(), .groups = "drop")
  set.seed(seed)
  boot <- replicate(n_boot, {
    idx <- sample.int(nrow(agg), replace = TRUE)
    1e4 * sum(agg$s[idx]) / sum(agg$n[idx])
  })
  tibble(
    cluster = cluster_col,
    n_clusters = nrow(agg),
    delta_bps = 1e4 * sum(agg$s) / sum(agg$n),
    lo = unname(stats::quantile(boot, 0.025)),
    hi = unname(stats::quantile(boot, 0.975)),
    p_improve = mean(boot < 0)
  )
}

te_h2 <- if (is_smoke) {
  filter(chk, game_date >= d("2026-07-01"), game_date <= d("2026-07-21"))
} else {
  filter(chk, game_date >= d("2026-07-01"))
}

pred_cols <- c(
  "mu_m4_base", "a_m4_base", "mu_m4_quad", "a_m4_quad",
  "mu_k4_base", "a_k4_base", "mu_k4_quad", "a_k4_quad"
)

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))

chk_eval_list <- list()
quote_list <- list()

for (w in names(windows)) {
  preds <- bind_rows(lapply(windows[[w]], function(x) fit_window(d(x[1]), d(x[2]))))
  preds$pg_id <- paste(preds$game_pk, preds$sp_mlbam, sep = "_")

  # Checkpoint-level Stage 1a hook LogLoss & Stage 2 remaining-K NB NLL
  preds$d_hook_ll  <- ll_vec(preds$p_hook_quad, preds$hooked_before_next) -
    ll_vec(preds$p_hook_base, preds$hooked_before_next)
  preds$d_m4_nb    <- nb_nll_vec(preds$mu_m4_quad, preds$a_m4_quad, preds$k_rem) -
    nb_nll_vec(preds$mu_m4_base, preds$a_m4_base, preds$k_rem)
  preds$d_k4_nb    <- nb_nll_vec(preds$mu_k4_quad, preds$a_k4_quad, preds$k_rem) -
    nb_nll_vec(preds$mu_k4_base, preds$a_k4_base, preds$k_rem)

  chk_eval_list[[w]] <- bind_rows(
    cluster_boot_bps(preds, "d_hook_ll", "game_date", seed = 761L) |> mutate(metric = "Stage1a_Hook_LL"),
    cluster_boot_bps(preds, "d_hook_ll", "pg_id",     seed = 762L) |> mutate(metric = "Stage1a_Hook_LL"),
    cluster_boot_bps(preds, "d_m4_nb",   "game_date", seed = 763L) |> mutate(metric = "Stage2_M4_NB_NLL"),
    cluster_boot_bps(preds, "d_m4_nb",   "pg_id",     seed = 764L) |> mutate(metric = "Stage2_M4_NB_NLL"),
    cluster_boot_bps(preds, "d_k4_nb",   "game_date", seed = 765L) |> mutate(metric = "Stage2_K4_NB_NLL"),
    cluster_boot_bps(preds, "d_k4_nb",   "pg_id",     seed = 766L) |> mutate(metric = "Stage2_K4_NB_NLL")
  ) |> mutate(window = w, n_checkpoints = nrow(preds), .before = 1L)

  # Real-tape KXMLBKS contract quotes
  q <- kxmlbks_first_quotes(
    con, lake,
    left_join(te_h2, select(preds, all_of(key), all_of(pred_cols)), by = key),
    from_date = "2026-07-01",
    keep = pred_cols,
    window_sec = 300L
  )
  prob_fn <- function(mu, a) {
    mlbr::live_count_prop_prob(q$k_so_far, q[[mu]], q$strike, overdispersion = q[[a]])
  }
  q$p_m4_base <- prob_fn("mu_m4_base", "a_m4_base")
  q$p_m4_quad <- prob_fn("mu_m4_quad", "a_m4_quad")
  q$p_k4_base <- prob_fn("mu_k4_base", "a_k4_base")
  q$p_k4_quad <- prob_fn("mu_k4_quad", "a_k4_quad")
  q$p_k5_base <- 0.5 * q$p_m4_base + 0.5 * q$p_k4_base
  q$p_k5_quad <- 0.5 * q$p_m4_quad + 0.5 * q$p_k4_quad
  q$pg_id     <- paste(q$game_pk, q$sp_mlbam, sep = "_")
  q$window    <- w
  quote_list[[w]] <- q
}

chk_eval <- bind_rows(chk_eval_list)
quotes   <- bind_rows(quote_list)

cat("\n--- Checkpoint-Level Hook & Remaining-K Diagnostics ---\n")
print(as.data.frame(chk_eval), digits = 4)

replay_tier <- function(q, p_col, tier, slip_c) {
  q$p_model <- q[[p_col]]
  cfg <- parse_cli_args(c(
    "--tier", tier, "--kelly", "0.02", "--cap", "0.005",
    "--max-daily-risk", "0.25", "--slippage-c", as.character(slip_c),
    "--bankroll", "10000", "--side", "no_only"
  ))
  sel <- filter(score_and_select_orders(q, cfg), side == "NO")
  sim <- size_and_settle_paper_orders(sel, cfg)
  ord <- sim$orders
  if (nrow(ord) == 0L) {
    return(tibble(n_orders = 0L, pnl_usd = 0, roi_pct = NA_real_, max_dd_pct = 0))
  }
  ord <- filter(ord, contracts > 0L)
  daily <- sim$daily
  max_dd <- if (!is.null(daily) && nrow(daily) > 0L && "drawdown_pct" %in% names(daily)) {
    min(daily$drawdown_pct, na.rm = TRUE)
  } else {
    NA_real_
  }
  tibble(
    n_orders = nrow(ord),
    pnl_usd = sum(ord$pnl_usd),
    roi_pct = 100 * sum(ord$pnl_usd) / sum(ord$stake_usd),
    max_dd_pct = max_dd
  )
}

arms <- c("p_m4_base", "p_m4_quad", "p_k4_base", "p_k4_quad", "p_k5_base", "p_k5_quad")
summary_tbl <- bind_rows(lapply(names(windows), function(w) {
  q <- filter(quotes, window == w)
  bind_rows(lapply(arms, function(a) {
    bind_cols(
      tibble(
        window = w,
        arm = a,
        n_quotes = nrow(q),
        logloss = binary_logloss(q[[a]], q$y_out),
        brier = mean((q[[a]] - q$y_out)^2),
        mkt_logloss = binary_logloss(q$mid, q$y_out)
      ),
      rename_with(replay_tier(q, a, "T5", 0L), ~ paste0("t5_", .x, "_0c")),
      rename_with(replay_tier(q, a, "T5", 1L), ~ paste0("t5_", .x, "_1c")),
      rename_with(replay_tier(q, a, "T5", 2L), ~ paste0("t5_", .x, "_2c")),
      rename_with(replay_tier(q, a, "T6", 1L), ~ paste0("t6_", .x, "_1c"))
    )
  }))
}))

cat("\n--- Real-Tape KXMLBKS Summary & Paper-Trader Replay ---\n")
print(as.data.frame(summary_tbl), digits = 5)

# Paired quad - base LogLoss differences (negative = quad better)
ci_rows <- list()
for (w in names(windows)) {
  q <- filter(quotes, window == w)
  for (fam in c("m4", "k4", "k5")) {
    q$d_ll <- ll_vec(q[[paste0("p_", fam, "_quad")]], q$y_out) -
      ll_vec(q[[paste0("p_", fam, "_base")]], q$y_out)
    for (cl in c("game_date", "pg_id")) {
      res <- cluster_boot_bps(q, "d_ll", cl, seed = if (cl == "game_date") 7601L else 7602L)
      ci_rows[[length(ci_rows) + 1L]] <- mutate(res, window = w, arm = toupper(fam), .before = 1L)
    }
  }
}
ci_tbl <- bind_rows(ci_rows)

cat("\n--- Paired KXMLBKS LogLoss Differences (quad - base, bps; negative = quad better) ---\n")
print(as.data.frame(ci_tbl), digits = 4)

# Formal mlbr::gate_promotion() on K5 (H2 overall vs late-H2 Sep-Oct)
for (w in names(windows)) {
  q <- filter(quotes, window == w)
  q_late <- filter(q, as.Date(game_date) >= as.Date("2026-09-01"))
  if (nrow(q_late) == 0L) q_late <- q
  gp <- mlbr::gate_promotion(
    incumbent_logloss     = binary_logloss(q$p_k5_base, q$y_out),
    challenger_logloss    = binary_logloss(q$p_k5_quad, q$y_out),
    incumbent_logloss_2h  = binary_logloss(q_late$p_k5_base, q_late$y_out),
    challenger_logloss_2h = binary_logloss(q_late$p_k5_quad, q_late$y_out)
  )
  cat(sprintf("gate_promotion [K5, %s]: decision=%s | overall=%+.2f bps | late_H2=%+.2f bps\n",
              w, gp$decision, gp$metrics$delta_logloss_bps, gp$metrics$delta_logloss_2h_bps))
}

# Save ZSTD Parquet outputs
write_parquet(chk_eval,    file.path(out_dir, "exp076_hook_quad_checkpoints_2026.parquet"), compression = "zstd")
write_parquet(summary_tbl, file.path(out_dir, "exp076_hook_quad_summary_2026.parquet"),     compression = "zstd")
write_parquet(ci_tbl,      file.path(out_dir, "exp076_hook_quad_ci_2026.parquet"),          compression = "zstd")
if (!is_smoke) {
  write_parquet(quotes, file.path(out_dir, "exp076_hook_quad_quotes_2026.parquet"), compression = "zstd")
}

# Top-level Dark Cyber plotting function (lean RDS < 5 MB via force())
build_exp076_plot <- function(plot_df) {
  force(plot_df)
  ggplot2::ggplot(plot_df, ggplot2::aes(x = delta_bps, y = arm, colour = window, shape = cluster)) +
    ggplot2::geom_vline(xintercept = 0, colour = "#f59e0b", linetype = "dashed", linewidth = 0.7) +
    ggplot2::geom_pointrange(
      ggplot2::aes(xmin = lo, xmax = hi),
      position = ggplot2::position_dodge(width = 0.55),
      linewidth = 0.75,
      size = 0.6
    ) +
    ggplot2::scale_colour_manual(values = c(frozen = "#38bdf8", rolling = "#10b981")) +
    ggplot2::labs(
      title = "EXP-076: Quadratic Pitch-Count Hook Hazard I((pitches - 60)^2)",
      subtitle = "Locked 2026 H2 KXMLBKS LogLoss delta (quad - base, bps; negative = improvement)",
      x = "LogLoss delta (bps, 95% clustered bootstrap CI)",
      y = NULL,
      colour = "Window",
      shape = "Cluster"
    ) +
    mlbr::theme_cyber()
}

fig_df <- ci_tbl |>
  mutate(
    arm = factor(arm, levels = c("M4", "K4", "K5")),
    cluster = recode(cluster, game_date = "Date-clustered", pg_id = "Pitcher-game")
  )
fig <- build_exp076_plot(fig_df)
stem <- file.path(fig_dir, "exp076_hook_quadratic_logloss")
ggplot2::ggsave(paste0(stem, ".png"), fig, width = 8.5, height = 4.5, dpi = 300)
saveRDS(fig, paste0(stem, ".rds"))
write.csv(fig_df, paste0(stem, ".csv"), row.names = FALSE)
write_parquet(fig_df, paste0(stem, ".parquet"), compression = "zstd")

cat(sprintf("-> Saved artifacts to %s and %s\n", out_dir, stem))
