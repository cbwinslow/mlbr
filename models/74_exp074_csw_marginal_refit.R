#!/usr/bin/env Rscript
# ==============================================================================
# EXP-074: unified-v21 K-prop with marginal CSW (ADR-074) vs the legacy sum of
# conditional heads (EXP-071/072). Same checkpoints, quotes, fits and staking;
# only the CSW SQL differs. Run from the checkout under test:
#   MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr Rscript models/74_exp074_csw_marginal_refit.R
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(tidyr); library(tibble); library(DBI)
})

repo <- normalizePath(".")
stopifnot(file.exists(file.path(repo, "R/live_kprop_paper_trader.R")))
source(file.path(repo, "R/live_kprop_paper_trader.R"))
source(file.path(repo, "R/live_kprop_research.R"))
PN21_PRIOR_WH <- 0.115  # EXP-074 ran with this prior; EXP-075 tests 0.389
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

SQL <- c(
  sum      = "p.pn21_p_cs + p.pn21_p_whiff",
  marginal = PN21_CSW_SQL
)
data_for <- function(def) {
  PN21_CSW_SQL <<- SQL[[def]]
  ctx <- load_unified_v21_training_context(lake, 2026L)
  attach_unified_v21_features(chk_base, ctx$pn21_inn, c99_k = ctx$c99_k)
}
chk <- lapply(setNames(names(SQL), names(SQL)), data_for)
PN21_CSW_SQL <<- SQL[["marginal"]]
cat(sprintf("mean pn21_csw_post: sum=%.4f marginal=%.4f\n",
            mean(chk$sum$pn21_csw_post), mean(chk$marginal$pn21_csw_post)))

key <- c("game_pk", "sp_mlbam", "half_inning", "inning")
# Train strictly before `from`, score [from, to].
fit_window <- function(from, to) {
  split <- function(d) list(tr = filter(d, game_date < from), te = filter(d, game_date >= from, game_date <= to))
  s <- split(chk$sum)
  m0 <- mlbr::fit_live_hook_survival(s$tr, newdata = s$te, cross_fit = TRUE)$predictions
  out <- s$te |> select(all_of(key)) |> mutate(mu_m4 = m0$mu_rem, a_m4 = 1 / pmax(m0$theta_rem, 0.25))
  for (def in names(SQL)) {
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
te_h2 <- filter(chk$sum, game_date >= d("2026-07-01"))
pred_cols <- c("mu_m4", "a_m4", "mu_sum", "a_sum", "mu_marginal", "a_marginal")

con <- lake_duckdb(lake)
results <- lapply(names(windows), function(w) {
  preds <- bind_rows(lapply(windows[[w]], function(x) fit_window(d(x[1]), d(x[2]))))
  q <- kxmlbks_first_quotes(con, lake, left_join(te_h2, preds, by = key),
                            from_date = "2026-07-01", keep = pred_cols, window_sec = 300L)
  p <- function(mu, a) mlbr::live_count_prop_prob(q$k_so_far, q[[mu]], q$strike, overdispersion = q[[a]])
  q$p_m4 <- p("mu_m4", "a_m4")
  for (def in names(SQL)) {
    q[[paste0("p_k4_", def)]] <- p(paste0("mu_", def), paste0("a_", def))
    q[[paste0("p_k5_", def)]] <- 0.5 * q$p_m4 + 0.5 * q[[paste0("p_k4_", def)]]
  }
  mutate(q, window = w)
})
DBI::dbDisconnect(con, shutdown = TRUE)
quotes <- bind_rows(results)
write_parquet(quotes, file.path(out_dir, "exp074_csw_quotes_2026.parquet"), compression = "zstd")

replay <- function(q, p_col, slip_c) {
  q$p_model <- q[[p_col]]
  cfg <- parse_cli_args(c("--tier", "T5", "--kelly", "0.02", "--cap", "0.005", "--max-daily-risk", "0.25",
                          "--slippage-c", as.character(slip_c), "--bankroll", "10000", "--side", "no_only"))
  ord <- size_and_settle_paper_orders(filter(score_and_select_orders(q, cfg), side == "NO"), cfg)$orders
  if (nrow(ord) == 0L) return(tibble(n_orders = 0L, pnl_usd = 0, roi_pct = NA_real_))
  ord <- filter(ord, contracts > 0L)
  tibble(n_orders = nrow(ord), pnl_usd = sum(ord$pnl_usd), roi_pct = 100 * sum(ord$pnl_usd) / sum(ord$stake_usd))
}

arms <- c("p_m4", "p_k4_sum", "p_k4_marginal", "p_k5_sum", "p_k5_marginal")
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
write_parquet(summary_tbl, file.path(out_dir, "exp074_csw_summary_2026.parquet"), compression = "zstd")

# Paired marginal - sum difference, bootstrapped over game dates (quotes within a date are dependent).
set.seed(74)
ll <- function(p, y) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -(y * log(p) + (1 - y) * log(1 - p)) }
for (w in names(windows)) for (k in c("k4", "k5")) {
  q <- filter(quotes, window == w)
  by_day <- q |>
    mutate(d_ll = ll(.data[[paste0("p_", k, "_marginal")]], y_out) - ll(.data[[paste0("p_", k, "_sum")]], y_out)) |>
    group_by(game_date) |> summarise(s = sum(d_ll), n = n(), .groups = "drop")
  boot <- replicate(4000, { i <- sample(nrow(by_day), replace = TRUE); 1e4 * sum(by_day$s[i]) / sum(by_day$n[i]) })
  cat(sprintf("%-7s %s marginal - sum logloss: %+.2f bps [95%% CI %+.2f, %+.2f] (%d dates)\n",
              w, k, 1e4 * sum(by_day$s) / sum(by_day$n), quantile(boot, 0.025), quantile(boot, 0.975), nrow(by_day)))
}
