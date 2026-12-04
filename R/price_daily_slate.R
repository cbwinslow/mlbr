#!/usr/bin/env Rscript
# ==============================================================================
# mlbr Unified Daily Pre-Game Pricing & Slate Runner CLI (v4.0 — EXP-038/040/042 PIT-Causal & CLV Ledger)
# Unifies:
#   - EXP-014 / EXP-026 v2 / EXP-034 v2 (Dynamic In-Season Team RD + Daily Lineup ML & F5 v2)
#   - EXP-018 / EXP-033 / EXP-034 (Frozen-rho Gaussian Copula SGP with Matched v2/v3 Marginals)
#   - EXP-019 / EXP-032 v2 (Causal Bat-Tracking, Pull-Air% & Opp SP Batter HR/TB Props v2)
#   - EXP-020 / EXP-022 / EXP-026 v2 / EXP-029 / EXP-030 (Online-Drift + Hetero-Disp
#     Multi-Threshold 4+ to 9+ K Strikeout Ladders & Nested-Covariance Sizing)
#   - EXP-027 / EXP-031 (Kalshi Taker/Maker Breakeven Quotes + Append-Only Paper Ledger)
#
# CLI:
#   Rscript R/price_daily_slate.R --date 2025-07-04
#   Rscript R/price_daily_slate.R --date 2025-07-04 --log-paper-ledger
#   Rscript R/price_daily_slate.R --smoke
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(DBI); library(arrow); library(dplyr); library(tidyr)
})

args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(flag, default = NULL) {
  idx <- which(args == flag)
  if (length(idx) == 0L || idx[1] >= length(args)) return(default)
  args[idx[1] + 1L]
}

is_smoke    <- "--smoke" %in% args
log_ledger  <- "--log-paper-ledger" %in% args
target_date <- get_arg("--date", "2025-07-04")
kelly_mode    <- get_arg("--kelly-mode", "onesided")
horizon_hours <- as.numeric(get_arg("--horizon", "0.5"))
stopifnot(kelly_mode %in% c("onesided", "full_mv", "indep"), is.finite(horizon_hours), horizon_hours >= 0)
# Enforce true point-in-time feature causality on the loaded slate artifacts (ADR-040/041)
# Current pre-computed slate Parquets include confirmed lineups, catchers, and umpires (valid only for horizon_hours <= 2.0)
loaded_slate_feats <- c("prior_exp_so", "opp_lineup_k", "lineup_woba_diff", "cat_csaa_1k", "ump_k_eb")
mlbr::assert_pit_causal(loaded_slate_feats, horizon_hours = horizon_hours)

lake <- mlbr::default_lake()
con  <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))

# Helpers: Fair American Odds + Exact 16-pt Plackett 2D Gaussian Copula
prob_to_american <- function(p) {
  p <- pmin(pmax(p, 1e-4), 1 - 1e-4)
  ifelse(p >= 0.5, sprintf("-%.0f", 100 * p / (1 - p)), sprintf("+%.0f", 100 * (1 - p) / p))
}

GL16_NODES <- c(
  -0.9894009349916499, -0.9445750230732326, -0.8656312023878318, -0.7554044083550030,
  -0.6178762444026438, -0.4580167776572274, -0.2816035507792589, -0.0950125098376374,
   0.0950125098376374,  0.2816035507792589,  0.4580167776572274,  0.6178762444026438,
   0.7554044083550030,  0.8656312023878318,  0.9445750230732326,  0.9894009349916499
)
GL16_WEIGHTS <- c(
  0.0271524594117541, 0.0622535239386479, 0.0951585116824928, 0.1246289712555339,
  0.1495959888165767, 0.1691565193950025, 0.1826034150449236, 0.1894506104550685,
  0.1894506104550685, 0.1826034150449236, 0.1691565193950025, 0.1495959888165767,
  0.1246289712555339, 0.0951585116824928, 0.0622535239386479, 0.0271524594117541
)

gauss_copula_2d <- function(u, v, rho) {
  u <- pmin(pmax(u, 1e-9), 1 - 1e-9); v <- pmin(pmax(v, 1e-9), 1 - 1e-9)
  if (abs(rho) < 1e-9) return(u * v)
  z1 <- qnorm(u); z2 <- qnorm(v)
  r_pts <- 0.5 * rho * (GL16_NODES + 1.0); w_pts <- 0.5 * rho * GL16_WEIGHTS
  z1_sq <- z1 * z1; z2_sq <- z2 * z2; z12 <- z1 * z2
  acc <- numeric(length(u)); inv_2pi <- 1.0 / (2.0 * pi)
  for (k in seq_along(r_pts)) {
    rk <- r_pts[k]; omr2 <- 1.0 - rk * rk
    acc <- acc + w_pts[k] * (inv_2pi / sqrt(omr2)) * exp(-(z1_sq - 2.0 * rk * z12 + z2_sq) / (2.0 * omr2))
  }
  pmin(pmax(u * v + acc, pmax(0.0, u + v - 1.0)), pmin(u, v))
}

# Load validated 2024 MLE Copula correlations from EXP-018 Gold ablation
p_ab18 <- file.path(lake, "data/processed/sgp_copula_ablation_metrics_2025.parquet")
ab18   <- arrow::read_parquet(p_ab18) |> filter(model == "M1_Gaussian_Copula")
get_rho <- function(sid) ab18$rho_gauss_2024[ab18$sgp_id == sid][1]
rho_ml_f5   <- get_rho("SGP1_HomeML_F5Home")
rho_hsp_o85 <- get_rho("SGP2_HomeSP_O55K_Over85")
rho_ml_hsp  <- get_rho("SGP3_HomeML_HomeSP_O55K")
rho_hr_ml   <- get_rho("SGP4_BatterHR_TeamML")
rho_tb_o85  <- get_rho("SGP5_BatterTB2_Over85")

# Gold tables: v1 base + EXP-026/027 v2 + EXP-030 v3 + EXP-032 Batter Props v2
p_games  <- file.path(lake, "data/processed/unified_pro_game_f5_totals_2024_2025.parquet")
p_kprop  <- file.path(lake, "data/processed/dynamic_statespace_negbin_kprops_2024_2025.parquet")
p_tb19   <- file.path(lake, "data/processed/ordered_tb_ladder_backtest_2024_2025.parquet")
p_ml_v2  <- file.path(lake, "data/processed/slate_v2_ml_preds_2025.parquet")
p_kp_v2  <- file.path(lake, "data/processed/slate_v2_kprop_preds_2025.parquet")
p_kp_v3  <- file.path(lake, "data/processed/slate_v3_kprop_ladder_2025.parquet")
p_bat_v2 <- file.path(lake, "data/processed/slate_v2_batter_props_2025.parquet")
p_f5_v2  <- file.path(lake, "data/processed/slate_v2_f5_totals_2025.parquet")

# Fit Over 8.5 calibration strictly on 2024
g24_cal <- DBI::dbGetQuery(con, sprintf("
  SELECT CASE WHEN actual_total_runs >= 9 THEN 1 ELSE 0 END AS y_over85, exp_total_m6
  FROM read_parquet('%s') WHERE season = 2024
", p_games))
fit_o85 <- glm(y_over85 ~ exp_total_m6, data = g24_cal, family = binomial())

slate <- DBI::dbGetQuery(con, sprintf("
  SELECT
    g.game_id, CAST(g.game_date AS VARCHAR) AS game_date, g.away_team, g.home_team,
    g.home_sp_mlbam, g.away_sp_mlbam,
    g.p_m6_ml, g.p_m6_f5, g.exp_total_m6,
    kh.player_name AS home_sp, kh.mu_m4 AS home_sp_exp_so_v1, kh.p_m4_o55 AS p_hsp_o55_v1,
    ka.player_name AS away_sp, ka.mu_m4 AS away_sp_exp_so_v1, ka.p_m4_o55 AS p_asp_o55_v1
  FROM read_parquet('%s') g
  LEFT JOIN read_parquet('%s') kh ON g.game_id = kh.game_id AND kh.is_home_sp = 1
  LEFT JOIN read_parquet('%s') ka ON g.game_id = ka.game_id AND ka.is_home_sp = 0
  WHERE CAST(g.game_date AS DATE) = DATE '%s'
  ORDER BY g.game_id
", p_games, p_kprop, p_kprop, target_date))

if (nrow(slate) == 0L) {
  stop(sprintf("No MLB games found for target_date = %s in Gold slate tables.", target_date))
}

# Overlay EXP-026/027 v2 and EXP-029/030 v3 predictions when available for target_date
has_v2 <- file.exists(p_ml_v2) && file.exists(p_kp_v2)
has_v3 <- file.exists(p_kp_v3)
kp3_day <- NULL
if (has_v2) {
  ml2 <- DBI::dbGetQuery(con, sprintf("
    SELECT game_id, p_m7b_v2, rd_diff_inf, lineup_woba_diff
    FROM read_parquet('%s') WHERE CAST(game_date AS DATE) = DATE '%s'
  ", p_ml_v2, target_date))
  kp2 <- DBI::dbGetQuery(con, sprintf("
    SELECT game_id, is_home_sp, mu_m7, theta_m7, p55_m7, is_il_1, is_il_2, is_opener_prior
    FROM read_parquet('%s') WHERE CAST(gdate AS DATE) = DATE '%s'
  ", p_kp_v2, target_date))
  slate <- slate |>
    left_join(ml2, by = "game_id") |>
    left_join(kp2 |> filter(is_home_sp == 1L) |>
                transmute(game_id, home_sp_exp_so_v2 = mu_m7, p_hsp_o55_v2 = p55_m7,
                          home_is_il1 = is_il_1, home_is_il2 = is_il_2, home_is_opener = is_opener_prior),
              by = "game_id") |>
    left_join(kp2 |> filter(is_home_sp == 0L) |>
                transmute(game_id, away_sp_exp_so_v2 = mu_m7, p_asp_o55_v2 = p55_m7,
                          away_is_il1 = is_il_1, away_is_il2 = is_il_2, away_is_opener = is_opener_prior),
              by = "game_id")
} else {
  slate <- slate |>
    mutate(p_m7b_v2 = NA_real_, rd_diff_inf = NA_real_, lineup_woba_diff = NA_real_,
           home_sp_exp_so_v2 = NA_real_, p_hsp_o55_v2 = NA_real_,
           home_is_il1 = 0L, home_is_il2 = 0L, home_is_opener = 0L,
           away_sp_exp_so_v2 = NA_real_, p_asp_o55_v2 = NA_real_,
           away_is_il1 = 0L, away_is_il2 = 0L, away_is_opener = 0L)
}

if (has_v3) {
  kp3_day <- DBI::dbGetQuery(con, sprintf("
    SELECT game_id, player_name, is_home_sp, mu_m8_drift, theta_m3,
           is_il_1, is_il_2, is_opener_prior,
           p_ge_4, p_ge_5, p_ge_6, p_ge_7, p_ge_8, p_ge_9
    FROM read_parquet('%s') WHERE CAST(gdate AS DATE) = DATE '%s'
    ORDER BY mu_m8_drift DESC
  ", p_kp_v3, target_date))
  if (nrow(kp3_day) > 0L) {
    slate <- slate |>
      left_join(kp3_day |> filter(is_home_sp == 1L) |>
                  transmute(game_id, home_sp_exp_so_v3 = mu_m8_drift, p_hsp_o55_v3 = p_ge_6),
                by = "game_id") |>
      left_join(kp3_day |> filter(is_home_sp == 0L) |>
                  transmute(game_id, away_sp_exp_so_v3 = mu_m8_drift, p_asp_o55_v3 = p_ge_6),
                by = "game_id")
  } else {
    slate <- slate |> mutate(home_sp_exp_so_v3 = NA_real_, p_hsp_o55_v3 = NA_real_,
                             away_sp_exp_so_v3 = NA_real_, p_asp_o55_v3 = NA_real_)
  }
} else {
  slate <- slate |> mutate(home_sp_exp_so_v3 = NA_real_, p_hsp_o55_v3 = NA_real_,
                           away_sp_exp_so_v3 = NA_real_, p_asp_o55_v3 = NA_real_)
}

has_bat_v2 <- file.exists(p_bat_v2)
bat2_day <- NULL
if (has_bat_v2) {
  bat2_day <- DBI::dbGetQuery(con, sprintf("
    SELECT game_id, player_name, slot, opp_sp_mlbam,
           dyn_bat_speed, dyn_pull_air_rate, opp_dyn_barrel_rate,
           p_hr_v1, p_hr_v2, p_tb2_v1, p_tb2_v2
    FROM read_parquet('%s')
    WHERE CAST(gdate AS DATE) = DATE '%s'
    ORDER BY p_hr_v2 DESC
  ", p_bat_v2, target_date))
}
use_bat_v2 <- !is.null(bat2_day) && nrow(bat2_day) > 0L

has_f5_v2 <- file.exists(p_f5_v2)
if (has_f5_v2) {
  f5_day <- DBI::dbGetQuery(con, sprintf("
    SELECT game_id, p_f5_v2
    FROM read_parquet('%s')
    WHERE CAST(game_date AS DATE) = DATE '%s'
  ", p_f5_v2, target_date))
  slate <- slate |> left_join(f5_day, by = "game_id")
} else {
  slate <- slate |> mutate(p_f5_v2 = NA_real_)
}

slate <- slate |>
  mutate(
    slate_engine   = case_when(
      !is.na(p_hsp_o55_v3) & !is.na(p_m7b_v2) & use_bat_v2 & !is.na(p_f5_v2) ~ "v3.2_EXP026_EXP030_EXP032_EXP034",
      !is.na(p_hsp_o55_v3) & !is.na(p_m7b_v2) & use_bat_v2                   ~ "v3.1_EXP026_EXP030_EXP032",
      !is.na(p_hsp_o55_v3) & !is.na(p_m7b_v2)                                ~ "v3_EXP026_EXP030",
      !is.na(p_m7b_v2)                                                       ~ "v2_EXP026_EXP027",
      TRUE                                                                   ~ "v1_EXP014_EXP020"
    ),
    p_home_ml      = coalesce(p_m7b_v2, p_m6_ml),
    p_home_f5      = coalesce(p_f5_v2, p_m6_f5),
    home_sp_exp_so = coalesce(home_sp_exp_so_v3, home_sp_exp_so_v2, home_sp_exp_so_v1),
    away_sp_exp_so = coalesce(away_sp_exp_so_v3, away_sp_exp_so_v2, away_sp_exp_so_v1),
    p_hsp_o55      = coalesce(p_hsp_o55_v3, p_hsp_o55_v2, p_hsp_o55_v1),
    p_asp_o55      = coalesce(p_asp_o55_v3, p_asp_o55_v2, p_asp_o55_v1),
    home_sp_badge  = case_when(
      coalesce(home_is_il1, 0L) == 1L    ~ " [IL1]",
      coalesce(home_is_il2, 0L) == 1L    ~ " [IL2]",
      coalesce(home_is_opener, 0L) == 1L ~ " [OPN]",
      TRUE ~ ""
    ),
    away_sp_badge  = case_when(
      coalesce(away_is_il1, 0L) == 1L    ~ " [IL1]",
      coalesce(away_is_il2, 0L) == 1L    ~ " [IL2]",
      coalesce(away_is_opener, 0L) == 1L ~ " [OPN]",
      TRUE ~ ""
    ),
    p_over85         = as.numeric(predict(fit_o85, newdata = slate, type = "response")),
    home_ml_fair     = prob_to_american(p_home_ml),
    f5_home_fair     = prob_to_american(p_home_f5),
    hsp_o55_fair     = prob_to_american(p_hsp_o55),
    over85_fair      = prob_to_american(p_over85),
    # Exact Kalshi Taker & Maker Max-Pay Breakeven Quotes (100 contracts)
    kalshi_ml_taker_max_c = round(100.0 * (p_home_ml - mlbr::kalshi_taker_fee(p_home_ml, multiplier = 0.5, contracts = 100L) / 100.0), 1),
    kalshi_ml_maker_max_c = round(100.0 * (p_home_ml - mlbr::kalshi_maker_fee(p_home_ml, multiplier = 0.5, maker_ratio = 0.25, contracts = 100L) / 100.0), 1),
    kalshi_k_taker_max_c  = round(100.0 * (p_hsp_o55 - mlbr::kalshi_taker_fee(p_hsp_o55, multiplier = 0.5, contracts = 100L) / 100.0), 1),
    kalshi_k_maker_max_c  = round(100.0 * (p_hsp_o55 - mlbr::kalshi_maker_fee(p_hsp_o55, multiplier = 0.5, maker_ratio = 0.00, contracts = 100L) / 100.0), 1),
    # Exact Gaussian Copula SGP Fair Probabilities & American Odds
    p_sgp_ml_f5      = gauss_copula_2d(p_home_ml, p_home_f5, rho_ml_f5),
    sgp_ml_f5_fair   = prob_to_american(p_sgp_ml_f5),
    p_sgp_ml_hsp     = gauss_copula_2d(p_home_ml, p_hsp_o55, rho_ml_hsp),
    sgp_ml_hsp_fair  = prob_to_american(p_sgp_ml_hsp),
    p_sgp_hsp_o85    = gauss_copula_2d(p_hsp_o55, p_over85, rho_hsp_o85),
    sgp_hsp_o85_fair = prob_to_american(p_sgp_hsp_o85)
  )

if (use_bat_v2) {
  top_batters <- head(bat2_day, 12L) |>
    left_join(slate |> select(game_id, away_sp_mlbam, p_home_ml, p_over85), by = "game_id") |>
    mutate(
      p_team_ml        = ifelse(opp_sp_mlbam == away_sp_mlbam, p_home_ml, 1.0 - p_home_ml),
      hr_fair          = prob_to_american(p_hr_v2),
      tb2_fair         = prob_to_american(p_tb2_v2),
      p_sgp_hr_ml      = gauss_copula_2d(p_hr_v2, p_team_ml, rho_hr_ml),
      sgp_hr_ml_fair   = prob_to_american(p_sgp_hr_ml),
      p_sgp_tb2_o85    = gauss_copula_2d(p_tb2_v2, p_over85, rho_tb_o85),
      sgp_tb2_o85_fair = prob_to_american(p_sgp_tb2_o85)
    )
} else {
  top_batters <- DBI::dbGetQuery(con, sprintf("
    SELECT t.game_id, t.player_name, t.slot, t.exp_tb_mn,
           t.p_mn_ge1, t.p_mn_ge2, t.p_mn_ge3, t.p_mn_ge4
    FROM read_parquet('%s') t
    INNER JOIN (SELECT game_id FROM read_parquet('%s') WHERE CAST(game_date AS DATE) = DATE '%s') g
      ON t.game_id = g.game_id
    ORDER BY t.exp_tb_mn DESC
    LIMIT 10
  ", p_tb19, p_games, target_date)) |>
    left_join(slate |> select(game_id, p_over85), by = "game_id") |>
    mutate(
      tb2_fair         = prob_to_american(p_mn_ge2),
      tb4_fair         = prob_to_american(p_mn_ge4),
      p_sgp_tb2_o85    = gauss_copula_2d(p_mn_ge2, p_over85, rho_tb_o85),
      sgp_tb2_o85_fair = prob_to_american(p_sgp_tb2_o85)
    )
}

eng_lbl <- paste(unique(slate$slate_engine), collapse = ",")
cat(sprintf("\n=== mlbr Unified Pre-Game Slate Card: %s (%d games | Engine: %s | Kelly: %s) ===\n",
            target_date, nrow(slate), eng_lbl, kelly_mode))
print(
  as_tibble(slate) |> transmute(
    Matchup    = paste0(away_team, "@", home_team),
    HomeML     = home_ml_fair,
    `K_ML_Tk`  = sprintf("%.1fc", kalshi_ml_taker_max_c),
    `K_ML_Mk`  = sprintf("%.1fc", kalshi_ml_maker_max_c),
    ExpTot     = round(exp_total_m6, 2),
    HomeSP     = paste0(home_sp, home_sp_badge),
    `HSP_O5.5` = hsp_o55_fair,
    `K_K_Mk`   = sprintf("%.1fc", kalshi_k_maker_max_c),
    `SGP(ML+K)` = sgp_ml_hsp_fair
  ),
  n = 20, width = 150
)

if (!is.null(kp3_day) && nrow(kp3_day) > 0L) {
  cat("\n=== Top 12 Starter Strikeout Ladders (4+ to 9+ K | M4 Online Drift + M3 Hetero-Disp | Kalshi Maker Fair c) ===\n")
  print(
    as_tibble(head(kp3_day, 12L)) |> transmute(
      Starter = paste0(player_name, case_when(
        coalesce(is_il_1, 0L) == 1L ~ " [IL1]",
        coalesce(is_il_2, 0L) == 1L ~ " [IL2]",
        coalesce(is_opener_prior, 0L) == 1L ~ " [OPN]",
        TRUE ~ ""
      )),
      ExpSO = round(mu_m8_drift, 2),
      Theta = round(theta_m3, 1),
      `4+K` = sprintf("%.1fc", 100 * p_ge_4),
      `5+K` = sprintf("%.1fc", 100 * p_ge_5),
      `6+K` = sprintf("%.1fc", 100 * p_ge_6),
      `7+K` = sprintf("%.1fc", 100 * p_ge_7),
      `8+K` = sprintf("%.1fc", 100 * p_ge_8),
      `9+K` = sprintf("%.1fc", 100 * p_ge_9)
    ),
    n = 12, width = 140
  )
}

if (use_bat_v2) {
  cat("\n=== Top 12 Batter HR & TB Props v2 (EXP-032 Bat-Tracking + Pull-Air% + Opp SP) & Copula SGPs ===\n")
  print(
    as_tibble(top_batters) |> transmute(
      Batter     = player_name,
      Slot       = slot,
      BatSpd     = round(dyn_bat_speed, 1),
      `PullAir%` = sprintf("%.1f%%", 100 * dyn_pull_air_rate),
      `P(1+HR)`  = sprintf("%.1f%%", 100 * p_hr_v2),
      HR_Fair    = hr_fair,
      `P(2+TB)`  = sprintf("%.1f%%", 100 * p_tb2_v2),
      TB2_Fair   = tb2_fair,
      `SGP(HR+ML)`    = sgp_hr_ml_fair,
      `SGP(TB2+O8.5)` = sgp_tb2_o85_fair
    ),
    n = 12, width = 150
  )
} else {
  cat("\n=== Top 10 Monotonic Batter TB Ladders & Copula SGP (TB 2+ & Over 8.5) ===\n")
  print(
    as_tibble(top_batters) |> transmute(
      Batter = player_name, Slot = slot, ExpTB = round(exp_tb_mn, 2),
      `P(1+)` = round(100*p_mn_ge1, 1), `P(2+)` = round(100*p_mn_ge2, 1),
      `P(3+)` = round(100*p_mn_ge3, 1), `P(4+)` = round(100*p_mn_ge4, 1),
      TB2_Fair = tb2_fair, `SGP(TB2+O8.5)` = sgp_tb2_o85_fair
    ),
    n = 10, width = 140
  )
}

if (log_ledger && !is_smoke) {
  yr_cur <- substr(target_date, 1, 4)
  led_dir <- file.path(lake, "data/processed/paper_ledger")
  dir.create(led_dir, showWarnings = FALSE, recursive = TRUE)
  led_file <- file.path(led_dir, sprintf("paper_ledger_%s.parquet", yr_cur))

  new_rows <- slate |>
    transmute(
      logged_at_utc         = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      model_version         = slate_engine,
      game_id               = game_id,
      game_date             = game_date,
      away_team             = away_team,
      home_team             = home_team,
      p_home_ml_v2          = p_home_ml,
      p_home_ml_v1          = p_m6_ml,
      kalshi_ml_taker_max_c = kalshi_ml_taker_max_c,
      kalshi_ml_maker_max_c = kalshi_ml_maker_max_c,
      home_sp               = home_sp,
      home_sp_exp_so_v2     = home_sp_exp_so,
      p_hsp_o55_v2          = p_hsp_o55,
      kalshi_k_taker_max_c  = kalshi_k_taker_max_c,
      kalshi_k_maker_max_c  = kalshi_k_maker_max_c,
      away_sp               = away_sp,
      away_sp_exp_so_v2     = away_sp_exp_so,
      p_asp_o55_v2          = p_asp_o55,
      horizon_hours         = horizon_hours,
      q_entry_ml            = NA_real_,
      q_close_ml            = NA_real_,
      q_entry_k             = NA_real_,
      q_close_k             = NA_real_,
      fill_status           = "PENDING"
    )

  if (file.exists(led_file)) {
    prev <- arrow::read_parquet(led_file)
    combined <- bind_rows(prev, new_rows) |>
      distinct(game_id, model_version, horizon_hours, .keep_all = TRUE)
  } else {
    combined <- new_rows
  }
  arrow::write_parquet(combined, led_file, compression = "zstd")
  cat(sprintf("\nLogged %d pre-game rows to append-only paper ledger: %s (total rows: %d)\n",
              nrow(new_rows), led_file, nrow(combined)))
}

if (!is_smoke) {
  out_dir <- file.path(lake, "data/processed/daily_slate_cards")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  out_file <- file.path(out_dir, sprintf("slate_%s.parquet", target_date))
  arrow::write_parquet(slate, out_file, compression = "zstd")
  cat(sprintf("\nSaved ZSTD Parquet slate card: %s\n", out_file))
} else {
  cat("\nSMOKE PASS: Unified Daily Pre-Game Slate Pricer v4.0 (PIT-causal + CLV ledger schema) verified cleanly.\n")
}
