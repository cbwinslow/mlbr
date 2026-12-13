#!/usr/bin/env Rscript
# ==============================================================================
# EXP-075: unified-v21 K-prop with the whiff prior on the scale of the feature it
# shrinks, P(whiff | swing) = 0.389, vs the marginal SwStr% value 0.115 used by
# EXP-071/072/074. Same pipeline as models/74 (marginal CSW in both arms).
# Rule set before running: keep 0.389 unless its logloss is measurably worse
# (95% date-bootstrap interval of new - old entirely above zero).
#   MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr Rscript models/75_exp075_whiff_prior_refit.R
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(tidyr); library(tibble); library(DBI)
})

repo <- normalizePath(".")
stopifnot(file.exists(file.path(repo, "R/live_kprop_paper_trader.R")))
source(file.path(repo, "R/live_kprop_paper_trader.R"))
source(file.path(repo, "R/live_kprop_research.R"))
lake <- default_lake()
setwd(lake)
out_dir <- file.path(lake, "data", "processed")

sched26 <- open_dataset("data/raw/mlbmeta/schedule-2026.parquet") |>
  select(game_pk, game_date = official_date, teams_home_team_id, teams_away_team_id) |>
  mutate(game_date = as.Date(game_date)) |>
  distinct(game_pk, .keep_all = TRUE) |>
  collect()
live_ts <- open_dataset("data/raw/mlbmeta/live_pitch_timestamps/season=2026") |>
  collect() |>
  mutate(
    game_date = as.Date(game_date),
    ts_epoch = if (inherits(pitch_end_ts, "POSIXt")) as.numeric(pitch_end_ts)
               else suppressWarnings(as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")))
  ) |>
  filter(!is.na(ts_epoch))
chk_base <- build_live_kprop_checkpoints(live_ts, sched26, load_prior_season_batter_seed(lake))

PRIOR <- c(old = 0.115, new = 0.389)
data_for <- function(arm) {
  PN21_PRIOR_WH <<- PRIOR[[arm]]
  ctx <- load_unified_v21_training_context(lake, 2026L)
  attach_unified_v21_features(chk_base, ctx$pn21_inn, c99_k = ctx$c99_k)
}
chk <- lapply(setNames(names(PRIOR), names(PRIOR)), data_for)
cat(sprintf("mean pn21_wh_post: old=%.4f new=%.4f\n",
            mean(chk$old$pn21_wh_post), mean(chk$new$pn21_wh_post)))

key <- c("game_pk", "sp_mlbam", "half_inning", "inning")
# Train strictly before `from`, score [from, to].
fit_window <- function(from, to) {
  split <- function(d) list(tr = filter(d, game_date < from), te = filter(d, game_date >= from, game_date <= to))
  s <- split(chk$old)
  m0 <- mlbr::fit_live_hook_survival(s$tr, newdata = s$te, cross_fit = TRUE)$predictions
  out <- s$te |> select(all_of(key)) |> mutate(mu_m4 = m0$mu_rem, a_m4 = 1 / pmax(m0$theta_rem, 0.25))
  for (def in names(PRIOR)) {
    d <- split(chk[[def]])
    stopifnot(identical(d$te$game_pk, out$game_pk), identical(d$te$inning, out$inning))
    fit <- mlbr::fit_live_hook_survival(d$tr, newdata = d$te, cross_fit = TRUE, stage2_extra_terms = UNIFIED_V21_TERMS)
    out[[paste0("mu_", def)]] <- fit$predictions$mu_rem
    out[[paste0("a_", def)]]  <- 1 / pmax(fit$predictions$theta_rem, 0.25)
  }
  out
}

d <- as.Date
windows <- list(
  frozen  = list(c("2026-07-01", "2026-12-31")),
  rolling = list(c("2026-07-01", "2026-07-31"), c("2026-08-01", "2026-08-31"), c("2026-09-01", "2026-12-31"))
)
te_h2 <- filter(chk$old, game_date >= d("2026-07-01"))
pred_cols <- c("mu_m4", "a_m4", "mu_old", "a_old", "mu_new", "a_new")

con <- lake_duckdb(lake)
results <- lapply(names(windows), function(w) {
  preds <- bind_rows(lapply(windows[[w]], function(x) fit_window(d(x[1]), d(x[2]))))
  q <- kxmlbks_first_quotes(con, lake, left_join(te_h2, preds, by = key),
                            from_date = "2026-07-01", keep = pred_cols, window_sec = 300L)
  p <- function(mu, a) mlbr::live_count_prop_prob(q$k_so_far, q[[mu]], q$strike, overdispersion = q[[a]])
  q$p_m4 <- p("mu_m4", "a_m4")
  for (def in names(PRIOR)) {
    q[[paste0("p_k4_", def)]] <- p(paste0("mu_", def), paste0("a_", def))
    q[[paste0("p_k5_", def)]] <- 0.5 * q$p_m4 + 0.5 * q[[paste0("p_k4_", def)]]
  }
  mutate(q, window = w)
})
DBI::dbDisconnect(con, shutdown = TRUE)
quotes <- bind_rows(results)
write_parquet(quotes, file.path(out_dir, "exp075_prior_quotes_2026.parquet"), compression = "zstd")

replay <- function(q, p_col, slip_c) {
  q$p_model <- q[[p_col]]
  cfg <- parse_cli_args(c("--tier", "T5", "--kelly", "0.02", "--cap", "0.005", "--max-daily-risk", "0.25",
                          "--slippage-c", as.character(slip_c), "--bankroll", "10000", "--side", "no_only"))
  ord <- size_and_settle_paper_orders(filter(score_and_select_orders(q, cfg), side == "NO"), cfg)$orders
  if (nrow(ord) == 0L) return(tibble(n_orders = 0L, pnl_usd = 0, roi_pct = NA_real_))
  ord <- filter(ord, contracts > 0L)
  tibble(n_orders = nrow(ord), pnl_usd = sum(ord$pnl_usd), roi_pct = 100 * sum(ord$pnl_usd) / sum(ord$stake_usd))
}

arms <- c("p_m4", "p_k4_old", "p_k4_new", "p_k5_old", "p_k5_new")
summary_tbl <- bind_rows(lapply(names(windows), function(w) {
  q <- filter(quotes, window == w)
  bind_rows(lapply(arms, function(a) {
    bind_cols(
      tibble(window = w, arm = a, n_quotes = nrow(q), logloss = binary_logloss(q[[a]], q$y_out),
             brier = mean((q[[a]] - q$y_out)^2), mkt_logloss = binary_logloss(q$mid, q$y_out)),
      bind_cols(lapply(0:3, function(s) rename_with(replay(q, a, s), ~ paste0(.x, "_", s, "c"))))
    )
  }))
}))
print(as.data.frame(summary_tbl), digits = 5)
write_parquet(summary_tbl, file.path(out_dir, "exp075_prior_summary_2026.parquet"), compression = "zstd")

# Paired new - old difference, bootstrapped over game dates (quotes within a date are dependent).
set.seed(75)
ll <- function(p, y) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -(y * log(p) + (1 - y) * log(1 - p)) }
ci <- list()
for (w in names(windows)) for (k in c("k4", "k5")) {
  q <- filter(quotes, window == w)
  by_day <- q |>
    mutate(d_ll = ll(.data[[paste0("p_", k, "_new")]], y_out) - ll(.data[[paste0("p_", k, "_old")]], y_out)) |>
    group_by(game_date) |> summarise(s = sum(d_ll), n = n(), .groups = "drop")
  boot <- replicate(4000, { i <- sample(nrow(by_day), replace = TRUE); 1e4 * sum(by_day$s[i]) / sum(by_day$n[i]) })
  cat(sprintf("%-7s %s new - old logloss: %+.2f bps [95%% CI %+.2f, %+.2f] (%d dates)\n",
              w, k, 1e4 * sum(by_day$s) / sum(by_day$n), quantile(boot, 0.025), quantile(boot, 0.975), nrow(by_day)))
  ci[[paste(w, k)]] <- tibble(window = w, arm = toupper(k), delta_bps = 1e4 * sum(by_day$s) / sum(by_day$n),
                              lo = quantile(boot, 0.025), hi = quantile(boot, 0.975))
}
ci <- bind_rows(ci)
fig <- ggplot2::ggplot(ci, ggplot2::aes(delta_bps, arm, colour = window)) +
  ggplot2::geom_vline(xintercept = 0, colour = "#f59e0b", linetype = "dashed") +
  ggplot2::geom_pointrange(ggplot2::aes(xmin = lo, xmax = hi), position = ggplot2::position_dodge(width = 0.5)) +
  ggplot2::scale_colour_manual(values = c(frozen = "#38bdf8", rolling = "#10b981")) +
  ggplot2::labs(title = "EXP-075: whiff prior 0.389 vs 0.115", subtitle = "2026 H2, date-bootstrap 95% intervals",
                x = "Log loss difference, bps (positive = 0.389 worse)", y = NULL, colour = NULL) +
  mlbr::theme_cyber()
stem <- file.path(repo, "models", "exp075_whiff_prior_logloss")
ggplot2::ggsave(paste0(stem, ".png"), fig, width = 8, height = 4, dpi = 300)
saveRDS(fig, paste0(stem, ".rds"))
write.csv(ci, paste0(stem, ".csv"), row.names = FALSE)
