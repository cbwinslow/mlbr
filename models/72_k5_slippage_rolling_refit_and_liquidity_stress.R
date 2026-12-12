#!/usr/bin/env Rscript
# ==============================================================================
# EXP-072: Production Stress Testing of K5_Blend50_M4_Unified (ADR-070):
#   Track A: Multi-Slippage Break-Even Sweep (0c, 1c, 2c, 3c)
#   Track B: Strictly Causal Monthly Expanding-Window Rolling Refit (Jul/Aug/Sep+)
#   Track C: Liquidity-Capped Execution Stress (min_vol_20m = 0, 10, 50, 100)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(DBI)
})

t0 <- proc.time()
lake <- default_lake()
setwd(lake)
out_dir <- file.path(lake, "data", "processed")
source("R/live_kprop_paper_trader.R")
source("R/live_kprop_research.R")

cat("=== EXP-072: K5_Blend50_M4_Unified Slippage, Rolling-Refit & Liquidity Stress ===\n")

con <- lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

# ------------------------------------------------------------------------------
# 1. Build Full 2026 Checkpoint Spine + Silver PitchNet v2.1 + C99 Priors
# ------------------------------------------------------------------------------
bat_seed <- load_prior_season_batter_seed(lake)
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

chk_base <- build_live_kprop_checkpoints(live_ts, sched26, bat_seed)

pn21_inn <- DBI::dbGetQuery(con, "
  WITH p_inn AS (
    SELECT CAST(p.game_pk AS INTEGER) AS game_pk, CAST(p.pitcher AS INTEGER) AS sp_mlbam,
           CASE WHEN s.inning_topbot = 'Top' THEN 'top' ELSE 'bottom' END AS half_inning,
           CAST(s.inning AS INTEGER) AS inning, COUNT(*) AS n_p,
           SUM(p.pn21_p_cs + p.pn21_p_whiff) AS sum_csw, SUM(p.pn21_p_whiff) AS sum_whiff,
           SUM(p.pn21_p_k) AS sum_k, SUM(p.pn21_ewoba_bip) AS sum_ewoba, SUM(p.pn21_next_entropy) AS sum_ent
    FROM v_statcast_pitchnet_v21 p
    INNER JOIN v_statcast s ON p.game_year = s.game_year AND p.game_pk = s.game_pk
      AND p.at_bat_number = s.at_bat_number AND p.pitch_number = s.pitch_number
    WHERE p.game_year = 2026 AND p.game_type = 'R' AND s.inning BETWEEN 1 AND 5
    GROUP BY p.game_pk, p.pitcher, s.inning_topbot, s.inning
  )
  SELECT game_pk, sp_mlbam, half_inning, inning,
    SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_n_cum,
    SUM(sum_csw) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) / SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_csw_cum,
    SUM(sum_whiff) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) / SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_whiff_cum,
    SUM(sum_k) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) / SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_k_cum,
    SUM(sum_ewoba) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) / SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_ewoba_cum,
    SUM(sum_ent) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) / SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_ent_cum
  FROM p_inn
") |> as_tibble()

c99_raw <- read_parquet(file.path(out_dir, "exp069_arm_preds_2026.parquet")) |> filter(arm == "D2_Orthogonal_OAA")
c99_k <- bind_rows(
  c99_raw |> transmute(game_pk = as.integer(game_id), half_inning = "top", c99_mu_k = mean_home_sp_k),
  c99_raw |> transmute(game_pk = as.integer(game_id), half_inning = "bottom", c99_mu_k = mean_away_sp_k)
)

chk_j <- chk_base |>
  left_join(pn21_inn, by = c("game_pk", "sp_mlbam", "half_inning", "inning")) |>
  left_join(c99_k, by = c("game_pk", "half_inning"))

pr_u <- chk_j |> filter(!is.na(pn21_n_cum)) |>
  group_by(sp_mlbam, game_date, game_pk) |>
  summarise(p_e = max(pn21_n_cum), csw_e = pn21_csw_cum[which.max(inning)] * max(pn21_n_cum),
            wh_e = pn21_whiff_cum[which.max(inning)] * max(pn21_n_cum),
            ew_e = pn21_ewoba_cum[which.max(inning)] * max(pn21_n_cum), .groups = "drop") |>
  group_by(sp_mlbam, game_date) |>
  summarise(p = sum(p_e), csw = sum(csw_e), wh = sum(wh_e), ew = sum(ew_e), .groups = "drop") |>
  arrange(sp_mlbam, game_date) |> group_by(sp_mlbam) |>
  mutate(cp = cumsum(p) - p, cc = cumsum(csw) - csw, cw = cumsum(wh) - wh, ce = cumsum(ew) - ew,
         pn21_dyn_csw = (cc + 150 * 0.285) / (cp + 150),
         pn21_dyn_wh  = (cw + 150 * 0.115) / (cp + 150),
         pn21_dyn_ew  = (ce + 150 * 0.315) / (cp + 150)) |>
  ungroup() |> select(sp_mlbam, game_date, pn21_dyn_csw, pn21_dyn_wh, pn21_dyn_ew)

chk_all <- chk_j |> left_join(pr_u, by = c("sp_mlbam", "game_date")) |>
  mutate(
    pn21_n = coalesce(pn21_n_cum, 0),
    pn21_dyn_csw = coalesce(pn21_dyn_csw, 0.285), pn21_dyn_wh = coalesce(pn21_dyn_wh, 0.115), pn21_dyn_ew = coalesce(pn21_dyn_ew, 0.315),
    pn21_csw_post = (pn21_n * coalesce(pn21_csw_cum, pn21_dyn_csw) + 40 * pn21_dyn_csw) / (pn21_n + 40),
    pn21_wh_post  = (pn21_n * coalesce(pn21_whiff_cum, pn21_dyn_wh) + 40 * pn21_dyn_wh) / (pn21_n + 40),
    pn21_k_p      = coalesce(pn21_k_cum, 0.055),
    pn21_ew_post  = (pn21_n * coalesce(pn21_ewoba_cum, pn21_dyn_ew) + 40 * pn21_dyn_ew) / (pn21_n + 40),
    pn21_ent_post = (pn21_n * coalesce(pn21_ent_cum, 1.35) + 40 * 1.35) / (pn21_n + 40),
    c99_mu_k      = coalesce(c99_mu_k, mu_so)
  )

u21_terms <- c("pn21_csw_post", "pn21_wh_post", "pn21_k_p", "pn21_ew_post", "pn21_ent_post", "c99_mu_k")

fit_k0_k4 <- function(tr_dat, te_dat) {
  bf <- mlbr::fit_live_hook_survival(tr_dat, newdata = te_dat, cross_fit = TRUE)
  tr_f <- as.data.frame(bf$fit_k_rem$model)
  te_f <- mlbr:::prepare_live_survival_features(
    te_dat, train_inns = bf$train_inns,
    m_csw = if (!is.null(bf$m_csw)) bf$m_csw else 60.0,
    m_k   = if (!is.null(bf$m_k)) bf$m_k else 12.0,
    m_whiff = if (!is.null(bf$m_whiff)) bf$m_whiff else 40.0,
    use_bp = isTRUE(bf$used_bullpen) || isTRUE(bf$used_bp), use_whiff = TRUE, use_next3 = TRUE
  )
  te_f$e_rem_bf <- pmax(bf$predictions$e_rem_bf, 0.25)
  te_f$log_e_rem_bf <- log(te_f$e_rem_bf)
  te_f$p_hook_next <- bf$predictions$p_hook_next
  for (v in u21_terms) { tr_f[[v]] <- tr_dat[[v]]; te_f[[v]] <- te_dat[[v]] }
  fml <- stats::update(stats::formula(bf$fit_k_rem), stats::as.formula(paste("~ . +", paste(u21_terms, collapse = " + "))))
  fit_nb <- MASS::glm.nb(fml, data = tr_f)
  list(
    mu_k0 = bf$predictions$mu_rem, a_k0 = 1.0 / bf$theta_rem,
    mu_k4 = pmax(as.numeric(stats::predict(fit_nb, newdata = te_f, type = "response")), 0.05),
    a_k4  = 1.0 / fit_nb$theta
  )
}

# Frozen H1 fit (<= 2026-06-30) -> H2 (>= 2026-07-01)
tr_h1 <- chk_all |> filter(game_date <= as.Date("2026-06-30"))
te_h2 <- chk_all |> filter(game_date >= as.Date("2026-07-01"))
f_frozen <- fit_k0_k4(tr_h1, te_h2)
te_h2$mu_k0_frz <- f_frozen$mu_k0; te_h2$a_k0_frz <- f_frozen$a_k0
te_h2$mu_k4_frz <- f_frozen$mu_k4; te_h2$a_k4_frz <- f_frozen$a_k4

# Strictly Causal Monthly Expanding-Window Rolling Refits (Jul / Aug / Sep+)
cat("-> Fitting strictly causal monthly expanding-window rolling refits (Jul / Aug / Sep+)...\n")
months_cfg <- list(
  list(name = "Jul", tr_end = as.Date("2026-06-30"), te_lo = as.Date("2026-07-01"), te_hi = as.Date("2026-07-31")),
  list(name = "Aug", tr_end = as.Date("2026-07-31"), te_lo = as.Date("2026-08-01"), te_hi = as.Date("2026-08-31")),
  list(name = "Sep", tr_end = as.Date("2026-08-31"), te_lo = as.Date("2026-09-01"), te_hi = as.Date("2026-12-31"))
)

roll_parts <- lapply(months_cfg, function(mc) {
  tr_m <- chk_all |> filter(game_date <= mc$tr_end)
  te_m <- chk_all |> filter(game_date >= mc$te_lo, game_date <= mc$te_hi)
  fm <- fit_k0_k4(tr_m, te_m)
  te_m |> transmute(
    game_pk, sp_mlbam, half_inning, inning,
    month_bin = mc$name,
    mu_k0_rol = fm$mu_k0, a_k0_rol = fm$a_k0,
    mu_k4_rol = fm$mu_k4, a_k4_rol = fm$a_k4
  )
}) |> bind_rows()

te_h2 <- te_h2 |> left_join(roll_parts, by = c("game_pk", "sp_mlbam", "half_inning", "inning"))

quotes <- kxmlbks_first_quotes(
  con, lake, te_h2, from_date = "2026-07-01",
  keep = c("month_bin", "mu_k0_frz", "a_k0_frz", "mu_k4_frz", "a_k4_frz",
           "mu_k0_rol", "a_k0_rol", "mu_k4_rol", "a_k4_rol"),
  window_sec = 300L
)
cat(sprintf("   Matched locked H2 quotes: %d across %d dates\n", nrow(quotes), n_distinct(quotes$game_date)))

quotes$p_k0_frz <- mlbr::live_count_prop_prob(quotes$k_so_far, quotes$mu_k0_frz, quotes$strike, overdispersion = quotes$a_k0_frz)
quotes$p_k4_frz <- mlbr::live_count_prop_prob(quotes$k_so_far, quotes$mu_k4_frz, quotes$strike, overdispersion = quotes$a_k4_frz)
quotes$p_k5_frz <- 0.50 * quotes$p_k0_frz + 0.50 * quotes$p_k4_frz

quotes$p_k0_rol <- mlbr::live_count_prop_prob(quotes$k_so_far, quotes$mu_k0_rol, quotes$strike, overdispersion = quotes$a_k0_rol)
quotes$p_k4_rol <- mlbr::live_count_prop_prob(quotes$k_so_far, quotes$mu_k4_rol, quotes$strike, overdispersion = quotes$a_k4_rol)
quotes$p_k5_rol <- 0.50 * quotes$p_k0_rol + 0.50 * quotes$p_k4_rol

run_replay <- function(q_df, p_col, slip_c = 1, min_vol = 0) {
  q_tmp <- q_df
  q_tmp$p_model <- q_tmp[[p_col]]
  cfg <- parse_cli_args(c("--tier", "T5", "--kelly", "0.02", "--cap", "0.005", "--max-daily-risk", "0.25",
                          "--slippage-c", as.character(slip_c), "--min-vol-20m", as.character(min_vol),
                          "--bankroll", "10000", "--side", "no_only"))
  sel <- score_and_select_orders(q_tmp, cfg) |> filter(side == "NO")
  res <- size_and_settle_paper_orders(sel, cfg)
  ord <- res$orders |> filter(contracts > 0L)
  tibble(
    n_orders = nrow(ord),
    stake_usd = sum(ord$stake_usd),
    net_pnl_usd = sum(ord$pnl_usd),
    roi_pct = if (sum(ord$stake_usd) > 0) 100 * sum(ord$pnl_usd) / sum(ord$stake_usd) else NA_real_,
    end_bankroll = res$end_bankroll,
    max_dd_pct = 100 * min(res$daily$drawdown_pct, 0)
  )
}

# ------------------------------------------------------------------------------
# TRACK A: Multi-Slippage Break-Even Sweep (0c, 1c, 2c, 3c)
# ------------------------------------------------------------------------------
cat("\n=== TRACK A: Multi-Slippage Stress Sweep (0c, 1c, 2c, 3c, T5 NO-Only) ===\n")
slip_grid <- expand.grid(
  arm = c("K0_M4_Frozen", "K4_Unified_Frozen", "K5_Blend50_Frozen", "K5_Blend50_MonthlyRoll"),
  slippage_c = c(0, 1, 2, 3),
  stringsAsFactors = FALSE
)
p_map <- c(K0_M4_Frozen = "p_k0_frz", K4_Unified_Frozen = "p_k4_frz",
           K5_Blend50_Frozen = "p_k5_frz", K5_Blend50_MonthlyRoll = "p_k5_rol")

slip_tbl <- bind_rows(lapply(seq_len(nrow(slip_grid)), function(i) {
  a <- slip_grid$arm[i]; sc <- slip_grid$slippage_c[i]
  bind_cols(tibble(arm = a, slippage_c = sc), run_replay(quotes, p_map[[a]], slip_c = sc, min_vol = 0))
}))
print(as.data.frame(slip_tbl))
write_parquet(slip_tbl, file.path(out_dir, "exp072_slippage_stress_2026.parquet"), compression = "zstd")

# ------------------------------------------------------------------------------
# TRACK B: Monthly Breakdown (Jul / Aug / Sep+) Frozen H1 vs Monthly Rolling Refit
# ------------------------------------------------------------------------------
cat("\n=== TRACK B: Monthly Breakdown (Jul / Aug / Sep+) Frozen H1 vs Monthly Rolling Refit ===\n")
month_tbl <- bind_rows(lapply(c("Jul", "Aug", "Sep", "ALL_H2"), function(mb) {
  sub_q <- if (mb == "ALL_H2") quotes else quotes |> filter(month_bin == mb)
  r_frz <- run_replay(sub_q, "p_k5_frz", slip_c = 1, min_vol = 0)
  r_rol <- run_replay(sub_q, "p_k5_rol", slip_c = 1, min_vol = 0)
  tibble(
    month = mb,
    n_quotes = nrow(sub_q),
    mkt_ll = binary_logloss(sub_q$mid, sub_q$y_out),
    k0_frz_ll = binary_logloss(sub_q$p_k0_frz, sub_q$y_out),
    k5_frz_ll = binary_logloss(sub_q$p_k5_frz, sub_q$y_out),
    k5_rol_ll = binary_logloss(sub_q$p_k5_rol, sub_q$y_out),
    delta_rol_vs_frz_bps = 10000 * (binary_logloss(sub_q$p_k5_rol, sub_q$y_out) - binary_logloss(sub_q$p_k5_frz, sub_q$y_out)),
    k5_frz_roi_1c = r_frz$roi_pct,
    k5_rol_roi_1c = r_rol$roi_pct,
    k5_frz_pnl_1c = r_frz$net_pnl_usd,
    k5_rol_pnl_1c = r_rol$net_pnl_usd
  )
}))
print(as.data.frame(month_tbl))
write_parquet(month_tbl, file.path(out_dir, "exp072_monthly_rolling_refit_2026.parquet"), compression = "zstd")

# ------------------------------------------------------------------------------
# TRACK C: Liquidity-Capped Execution Stress (min_vol_20m = 0, 10, 50, 100)
# ------------------------------------------------------------------------------
cat("\n=== TRACK C: Liquidity-Capped Execution Stress (1c Slippage, K5 Frozen vs Rolling) ===\n")
liq_grid <- expand.grid(
  arm = c("K5_Blend50_Frozen", "K5_Blend50_MonthlyRoll"),
  min_vol_20m = c(0, 10, 50, 100),
  stringsAsFactors = FALSE
)
liq_tbl <- bind_rows(lapply(seq_len(nrow(liq_grid)), function(i) {
  a <- liq_grid$arm[i]; mv <- liq_grid$min_vol_20m[i]
  bind_cols(tibble(arm = a, min_vol_20m = mv), run_replay(quotes, p_map[[a]], slip_c = 1, min_vol = mv))
}))
print(as.data.frame(liq_tbl))
write_parquet(liq_tbl, file.path(out_dir, "exp072_liquidity_stress_2026.parquet"), compression = "zstd")

cat(sprintf("\nTotal EXP-072 runtime: %.1fs\n", (proc.time() - t0)[["elapsed"]]))
