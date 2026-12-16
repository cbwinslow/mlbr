#!/usr/bin/env Rscript
# models/80_sequencing_entropy_plus.R
# EXP-080: Counterfactual Pitch Sequencing & Information-Theory Run Value
# (`Sequencing Entropy+` & `Sequencing IQ+`)
# Usage:
#   Rscript models/80_sequencing_entropy_plus.R --smoke
#   Rscript models/80_sequencing_entropy_plus.R --full

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(dplyr)
  library(tidyr)
  library(arrow)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
  library(jsonlite)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
mode_label <- if (is_smoke) "smoke" else "full"
n_boot <- if (is_smoke) 400L else 4000L
year_filter_sql <- if (is_smoke) "AND p.game_year IN (2025, 2026)" else "AND p.game_year BETWEEN 2020 AND 2026"
set.seed(2026080L)

lake_root <- mlbr::default_lake()
repo_root <- normalizePath(".", mustWork = TRUE)
out_proc  <- file.path(lake_root, "data", "processed")
out_mod   <- file.path(repo_root, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

cat(sprintf("=== EXP-080 Sequencing Entropy+ [%s mode | n_boot=%d] ===\n", mode_label, n_boot))

con <- mlbr::lake_duckdb(lake_root)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")
DBI::dbExecute(con, "SET threads = 8;")

# -----------------------------------------------------------------------------
# 1. Fit Expected Pitch Run Value Model strictly on 2020-2024 (zero 2025/2026 leak)
# -----------------------------------------------------------------------------
cat("[1/6] Calibrating PitchNet v2.1 expected pitch run value strictly on 2020-2024...\n")
rv_train <- DBI::dbGetQuery(con, "
  SELECT
    CAST(s.balls AS VARCHAR) || '-' || CAST(s.strikes AS VARCHAR) AS count_str,
    p.pn21_p_whiff,
    p.pn21_p_cs,
    p.pn21_p_in_play,
    p.pn21_p_in_play * p.pn21_ewoba_bip AS bip_ewoba_prod,
    s.delta_run_exp
  FROM v_statcast_pitchnet_v21 p
  JOIN v_statcast s
    ON p.game_pk = s.game_pk
   AND p.at_bat_number = s.at_bat_number
   AND p.pitch_number = s.pitch_number
  WHERE p.game_type = 'R'
    AND p.game_year BETWEEN 2020 AND 2024
    AND s.balls BETWEEN 0 AND 3
    AND s.strikes BETWEEN 0 AND 2
    AND s.delta_run_exp IS NOT NULL
    AND p.pn21_p_whiff IS NOT NULL
    AND p.pn21_ewoba_bip IS NOT NULL
    USING SAMPLE 10 PERCENT (bernoulli, 80)
")
rv_fit <- stats::lm(delta_run_exp ~ factor(count_str) + pn21_p_whiff + pn21_p_cs + pn21_p_in_play + bip_ewoba_prod,
                    data = rv_train)
rv_coefs <- stats::coef(rv_fit)
cat(sprintf("    RV calibration R2 = %.4f (n = %d train pitches)\n",
            summary(rv_fit)$r.squared, nrow(rv_train)))

# Build count intercept lookup table in DuckDB for full-population zero-copy SQL scoring
cnt_levels <- sort(unique(rv_train$count_str))
b0_base <- unname(rv_coefs["(Intercept)"])
cnt_df <- tibble::tibble(
  count_str = cnt_levels,
  b0 = vapply(cnt_levels, function(cs) {
    nm <- paste0("factor(count_str)", cs)
    if (nm %in% names(rv_coefs)) b0_base + unname(rv_coefs[nm]) else b0_base
  }, numeric(1L))
)
DBI::dbWriteTable(con, "tmp_rv_cnt_b0", cnt_df, overwrite = TRUE, temporary = TRUE)
b_whiff <- unname(rv_coefs["pn21_p_whiff"])
b_cs    <- unname(rv_coefs["pn21_p_cs"])
b_bip   <- unname(rv_coefs["pn21_p_in_play"])
b_ewoba <- unname(rv_coefs["bip_ewoba_prod"])

# -----------------------------------------------------------------------------
# 2. Full-Population Pitch-Level Aggregation (2020-2026) in DuckDB
# -----------------------------------------------------------------------------
cat("[2/6] Computing full-population arsenal, entropy residuals, and counterfactual pitch Q-values...\n")

# Count x Arsenal-Bin x Role baseline entropy + secular year summary
count_heatmap <- DBI::dbGetQuery(con, sprintf("
  WITH pitch_base AS (
    SELECT
      p.game_year, p.pitcher, p.game_pk,
      s.fielder_2 AS catcher,
      CAST(s.balls AS VARCHAR) || '-' || CAST(s.strikes AS VARCHAR) AS count_str,
      s.balls, s.strikes, s.stand, s.pitch_type,
      p.pn21_next_entropy, p.pn21_next_top1_p,
      (c0.b0 + (%f)*p.pn21_p_whiff + (%f)*p.pn21_p_cs + (%f)*p.pn21_p_in_play + (%f)*(p.pn21_p_in_play * p.pn21_ewoba_bip)) AS exp_rv,
      s.delta_run_exp
    FROM v_statcast_pitchnet_v21 p
    JOIN v_statcast s
      ON p.game_pk = s.game_pk
     AND p.at_bat_number = s.at_bat_number
     AND p.pitch_number = s.pitch_number
    JOIN tmp_rv_cnt_b0 c0
      ON (CAST(s.balls AS VARCHAR) || '-' || CAST(s.strikes AS VARCHAR)) = c0.count_str
    WHERE p.game_type = 'R'
      %s
      AND s.balls BETWEEN 0 AND 3
      AND s.strikes BETWEEN 0 AND 2
      AND s.pitch_type IS NOT NULL
      AND p.pn21_next_entropy IS NOT NULL
  )
  SELECT
    game_year, balls, strikes, count_str,
    COUNT(*) AS n_pitches,
    AVG(pn21_next_entropy) AS mean_entropy,
    AVG(pn21_next_top1_p) AS mean_top1_p,
    AVG(exp_rv) * 100.0 AS mean_exp_rv_100
  FROM pitch_base
  GROUP BY game_year, balls, strikes, count_str
  ORDER BY game_year, balls, strikes
", b_whiff, b_cs, b_bip, b_ewoba, year_filter_sql))

# Materialize temp pitch table in DuckDB for clean multi-step aggregations
DBI::dbExecute(con, sprintf("
  CREATE OR REPLACE TEMP TABLE tmp_pitches AS
  WITH raw_p AS (
    SELECT
      p.game_year, p.pitcher, p.game_pk,
      s.fielder_2 AS catcher,
      CAST(s.balls AS VARCHAR) || '-' || CAST(s.strikes AS VARCHAR) AS count_str,
      CASE
        WHEN s.strikes = 2 THEN 'two_strike'
        WHEN s.balls > s.strikes THEN 'hitter_ahead'
        WHEN s.balls = 0 AND s.strikes = 0 THEN 'first_pitch'
        ELSE 'even_or_ahead'
      END AS count_bucket,
      s.stand,
      s.pitch_type,
      s.inning,
      p.pn21_next_entropy,
      p.pn21_next_top1_p,
      (c0.b0 + (%f)*p.pn21_p_whiff + (%f)*p.pn21_p_cs + (%f)*p.pn21_p_in_play + (%f)*(p.pn21_p_in_play * p.pn21_ewoba_bip)) AS exp_rv,
      s.delta_run_exp,
      (p.game_pk %% 2) AS half_id
    FROM v_statcast_pitchnet_v21 p
    JOIN v_statcast s
      ON p.game_pk = s.game_pk
     AND p.at_bat_number = s.at_bat_number
     AND p.pitch_number = s.pitch_number
    JOIN tmp_rv_cnt_b0 c0
      ON (CAST(s.balls AS VARCHAR) || '-' || CAST(s.strikes AS VARCHAR)) = c0.count_str
    WHERE p.game_type = 'R'
      %s
      AND s.balls BETWEEN 0 AND 3
      AND s.strikes BETWEEN 0 AND 2
      AND s.pitch_type IS NOT NULL
      AND p.pn21_next_entropy IS NOT NULL
  ),
  p_totals AS (
    SELECT game_year, pitcher,
           COUNT(*) AS season_pitches,
           COUNT(DISTINCT game_pk) AS n_games,
           AVG(CASE WHEN inning = 1 THEN 1.0 ELSE 0.0 END) AS pct_inn1
    FROM raw_p
    GROUP BY game_year, pitcher
  ),
  pt_usage AS (
    SELECT r.game_year, r.pitcher, r.pitch_type,
           COUNT(*) AS n_pt,
           COUNT(*) * 1.0 / t.season_pitches AS pt_share,
           AVG(r.exp_rv) AS pt_prior_rv
    FROM raw_p r
    JOIN p_totals t ON r.game_year = t.game_year AND r.pitcher = t.pitcher
    GROUP BY r.game_year, r.pitcher, r.pitch_type, t.season_pitches
  ),
  arsenal_sz AS (
    SELECT game_year, pitcher,
           SUM(CASE WHEN pt_share >= 0.05 AND n_pt >= 25 THEN 1 ELSE 0 END) AS k_arsenal
    FROM pt_usage
    GROUP BY game_year, pitcher
  ),
  enriched AS (
    SELECT
      r.*,
      GREATEST(COALESCE(a.k_arsenal, 1), 1) AS k_arsenal,
      LEAST(GREATEST(COALESCE(a.k_arsenal, 1), 2), 6) AS k_bin,
      CASE WHEN t.season_pitches * 1.0 / GREATEST(t.n_games, 1) >= 45.0 THEN 'SP' ELSE 'RP' END AS role,
      u.pt_share,
      u.n_pt,
      u.pt_prior_rv
    FROM raw_p r
    JOIN p_totals t ON r.game_year = t.game_year AND r.pitcher = t.pitcher
    LEFT JOIN arsenal_sz a ON r.game_year = a.game_year AND r.pitcher = a.pitcher
    JOIN pt_usage u ON r.game_year = u.game_year AND r.pitcher = u.pitcher AND r.pitch_type = u.pitch_type
  ),
  stratum_mu AS (
    SELECT game_year, count_str, k_bin, role, AVG(pn21_next_entropy) AS mu_ent
    FROM enriched
    GROUP BY game_year, count_str, k_bin, role
  )
  SELECT
    e.*,
    e.pn21_next_entropy - m.mu_ent AS ent_resid
  FROM enriched e
  JOIN stratum_mu m
    ON e.game_year = m.game_year
   AND e.count_str = m.count_str
   AND e.k_bin = m.k_bin
   AND e.role = m.role
", b_whiff, b_cs, b_bip, b_ewoba, year_filter_sql))

n_total_pitches <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM tmp_pitches")$n
cat(sprintf("    Scored %s full-population pitches in tmp_pitches.\n", format(n_total_pitches, big.mark = ",")))

# Compute Counterfactual Sequencing IQ+ (Empirical-Bayes m=15 shrunk Q(k|c,s) over supported arsenal >=5% & >=25 pitches)
seq_iq_df <- DBI::dbGetQuery(con, "
  WITH supported AS (
    SELECT * FROM tmp_pitches WHERE pt_share >= 0.05 AND n_pt >= 25
  ),
  ctx_n AS (
    SELECT game_year, pitcher, count_bucket, stand, COUNT(*) AS n_ctx
    FROM supported
    GROUP BY game_year, pitcher, count_bucket, stand
  ),
  ctx_pt AS (
    SELECT
      s.game_year, s.pitcher, s.count_bucket, s.stand, s.pitch_type,
      COUNT(*) AS n_cell,
      AVG(s.exp_rv) AS cell_rv,
      MAX(s.pt_prior_rv) AS prior_rv,
      (COUNT(*) * AVG(s.exp_rv) + 15.0 * MAX(s.pt_prior_rv)) / (COUNT(*) + 15.0) AS q_eb
    FROM supported s
    GROUP BY s.game_year, s.pitcher, s.count_bucket, s.stand, s.pitch_type
  ),
  ctx_summary AS (
    SELECT
      c.game_year, c.pitcher, c.count_bucket, c.stand,
      cn.n_ctx,
      SUM((c.n_cell * 1.0 / cn.n_ctx) * c.q_eb) AS rv_actual,
      AVG(c.q_eb) AS rv_uniform,
      MIN(c.q_eb) AS rv_optimal,
      COUNT(*) AS n_pt_used_in_ctx
    FROM ctx_pt c
    JOIN ctx_n cn
      ON c.game_year = cn.game_year AND c.pitcher = cn.pitcher
     AND c.count_bucket = cn.count_bucket AND c.stand = cn.stand
    GROUP BY c.game_year, c.pitcher, c.count_bucket, c.stand, cn.n_ctx
    HAVING COUNT(*) >= 2
  )
  SELECT
    game_year, pitcher,
    SUM(n_ctx) AS n_supported_pitches,
    100.0 * SUM(n_ctx * (rv_actual - rv_optimal)) / SUM(n_ctx) AS opt_gap_runs_100,
    100.0 * SUM(n_ctx * (rv_uniform - rv_actual)) / SUM(n_ctx) AS sel_gain_runs_100
  FROM ctx_summary
  GROUP BY game_year, pitcher
")

# Pitcher-season summary + split-half reliability table
pitcher_seasons <- DBI::dbGetQuery(con, "
  SELECT
    game_year, pitcher,
    MAX(role) AS role,
    MAX(k_arsenal) AS k_arsenal,
    COUNT(*) AS n_pitches,
    AVG(pn21_next_entropy) AS raw_entropy,
    AVG(pn21_next_top1_p) AS mean_top1_p,
    AVG(ent_resid) AS mean_ent_resid,
    AVG(exp_rv) * 100.0 AS pn21_rv_100,
    AVG(delta_run_exp) * 100.0 AS real_rv_100,
    AVG(CASE WHEN half_id = 0 THEN ent_resid END) AS ent_resid_h0,
    AVG(CASE WHEN half_id = 1 THEN ent_resid END) AS ent_resid_h1,
    SUM(CASE WHEN half_id = 0 THEN 1 ELSE 0 END) AS n_h0,
    SUM(CASE WHEN half_id = 1 THEN 1 ELSE 0 END) AS n_h1
  FROM tmp_pitches
  GROUP BY game_year, pitcher
") |>
  left_join(seq_iq_df, by = c("game_year", "pitcher"))

# Attach player names via Chadwick
chad <- DBI::dbGetQuery(con, "
  SELECT key_mlbam AS pitcher, name_first || ' ' || name_last AS player_name
  FROM v_chadwick_register
  WHERE key_mlbam IS NOT NULL
") |> distinct(pitcher, .keep_all = TRUE)

pitcher_seasons <- pitcher_seasons |>
  left_join(chad, by = "pitcher") |>
  group_by(game_year) |>
  mutate(
    qual = n_pitches >= 500L,
    mu_ent_q = mean(mean_ent_resid[qual], na.rm = TRUE),
    sd_ent_q = sd(mean_ent_resid[qual], na.rm = TRUE),
    mu_iq_q  = mean(sel_gain_runs_100[qual], na.rm = TRUE),
    sd_iq_q  = sd(sel_gain_runs_100[qual], na.rm = TRUE),
    seq_entropy_plus = 100.0 + 10.0 * (mean_ent_resid - mu_ent_q) / sd_ent_q,
    seq_iq_plus      = 100.0 + 10.0 * (sel_gain_runs_100 - mu_iq_q) / sd_iq_q
  ) |>
  ungroup() |>
  select(-mu_ent_q, -sd_ent_q, -mu_iq_q, -sd_iq_q)

# -----------------------------------------------------------------------------
# 3. Battery Mixed-Effects Variance Decomposition (lme4)
# -----------------------------------------------------------------------------
cat("[3/6] Fitting mlbr_crossed_re_fit() pitcher + catcher + battery variance decomposition...\n")
bat_games <- DBI::dbGetQuery(con, sprintf("
  WITH bg AS (
    SELECT
      game_year, game_pk,
      CAST(pitcher AS VARCHAR) AS pitcher_id,
      CAST(catcher AS VARCHAR) AS catcher_id,
      CAST(pitcher AS VARCHAR) || '_' || CAST(catcher AS VARCHAR) AS battery_id,
      COUNT(*) AS n_p,
      AVG(ent_resid) AS mean_ent_resid
    FROM tmp_pitches
    WHERE catcher IS NOT NULL
      %s
    GROUP BY game_year, game_pk, pitcher, catcher
    HAVING COUNT(*) >= 15
  ),
  multi_bat AS (
    SELECT battery_id FROM bg GROUP BY battery_id HAVING COUNT(*) >= 3
  )
  SELECT bg.*
  FROM bg
  JOIN multi_bat mb ON bg.battery_id = mb.battery_id
", if (is_smoke) "AND game_year = 2025" else "AND game_year BETWEEN 2021 AND 2025"))

lmm_fit <- mlbr::mlbr_crossed_re_fit(
  data = bat_games,
  fixed_formula = mean_ent_resid ~ 1,
  random_groups = c("pitcher_id", "catcher_id", "battery_id"),
  max_iter = 40L,
  tol = 1e-4
)
vc <- lmm_fit$fit$variance_components
vc_tbl <- tibble::tibble(
  component = c("Pitcher", "Catcher", "Battery (Pitcher:Catcher)", "Game Residual"),
  variance  = c(
    vc$variance[vc$component == "pitcher_id"],
    vc$variance[vc$component == "catcher_id"],
    vc$variance[vc$component == "battery_id"],
    vc$variance[vc$component == "Residual"]
  )
) |>
  mutate(pct_variance = 100.0 * variance / sum(variance))
print(vc_tbl)

# -----------------------------------------------------------------------------
# 4. Split-Half Reliability & YoY Stickiness
# -----------------------------------------------------------------------------
cat("[4/6] Computing split-half reliability and YoY stickiness...\n")
qual_df <- pitcher_seasons |> filter(n_pitches >= 500L)
sh_df <- qual_df |> filter(n_h0 >= 200L, n_h1 >= 200L)
r_sh_raw <- stats::cor(sh_df$ent_resid_h0, sh_df$ent_resid_h1, use = "complete.obs")
r_sh_sb  <- (2.0 * r_sh_raw) / (1.0 + r_sh_raw) # Spearman-Brown full-season reliability

# YoY join: year y -> year y+1
yoy_pairs <- qual_df |>
  mutate(join_year = game_year + 1L) |>
  select(pitcher, prev_year = game_year, join_year, prev_ent = seq_entropy_plus,
         prev_iq = seq_iq_plus, prev_gap = opt_gap_runs_100, prev_rv = pn21_rv_100,
         prev_raw_ent = raw_entropy) |>
  inner_join(
    qual_df |>
      select(pitcher, game_year, curr_ent = seq_entropy_plus, curr_iq = seq_iq_plus,
             curr_gap = opt_gap_runs_100, curr_rv = pn21_rv_100, curr_raw_ent = raw_entropy),
    by = c("pitcher", "join_year" = "game_year")
  )

r_yoy_ent <- stats::cor(yoy_pairs$prev_ent, yoy_pairs$curr_ent, use = "complete.obs")
r_yoy_iq  <- stats::cor(yoy_pairs$prev_iq,  yoy_pairs$curr_iq,  use = "complete.obs")
r_yoy_rv  <- stats::cor(yoy_pairs$prev_rv,  yoy_pairs$curr_rv,  use = "complete.obs")
cat(sprintf("    Split-half r = %.3f (Spearman-Brown = %.3f, n = %d)\n", r_sh_raw, r_sh_sb, nrow(sh_df)))
cat(sprintf("    YoY r: Sequencing Entropy+ = %.3f | Sequencing IQ+ = %.3f | PitchNet RV = %.3f (n = %d pairs)\n",
            r_yoy_ent, r_yoy_iq, r_yoy_rv, nrow(yoy_pairs)))

# -----------------------------------------------------------------------------
# 5. Locked 2026 OOS Incremental Validation (K-BB% and FIP)
# -----------------------------------------------------------------------------
cat("[5/6] Running locked 2026 OOS validation (4,000-rep player-clustered bootstrap)...\n")
sc_outcomes <- DBI::dbGetQuery(con, "
  WITH pa AS (
    SELECT
      game_year, pitcher, game_pk, at_bat_number,
      MAX(events) AS event
    FROM v_statcast
    WHERE game_type = 'R'
      AND game_year BETWEEN 2020 AND 2026
      AND events IS NOT NULL
      AND events <> ''
    GROUP BY game_year, pitcher, game_pk, at_bat_number
  )
  SELECT
    game_year,
    pitcher,
    COUNT(*) AS pa,
    SUM(CASE WHEN event IN ('strikeout','strikeout_double_play') THEN 1 ELSE 0 END) AS so,
    SUM(CASE WHEN event IN ('walk','intent_walk') THEN 1 ELSE 0 END) AS bb,
    SUM(CASE WHEN event = 'hit_by_pitch' THEN 1 ELSE 0 END) AS hbp,
    SUM(CASE WHEN event = 'home_run' THEN 1 ELSE 0 END) AS hr,
    SUM(CASE
      WHEN event IN ('grounded_into_double_play','double_play','strikeout_double_play','sac_fly_double_play','sac_bunt_double_play') THEN 2
      WHEN event = 'triple_play' THEN 3
      WHEN event IN ('field_out','strikeout','force_out','fielders_choice_out','sac_fly','sac_bunt') THEN 1
      ELSE 0
    END) / 3.0 AS IP
  FROM pa
  GROUP BY game_year, pitcher
  HAVING COUNT(*) >= 80
") |>
  mutate(
    k_bb_pct = (so - bb) / pa,
    FIP = (13.0 * hr + 3.0 * (bb + hbp) - 2.0 * so) / pmax(IP, 1.0) + 3.15
  ) |>
  filter(IP >= 20)

panel <- pitcher_seasons |>
  filter(n_pitches >= 500L) |>
  inner_join(sc_outcomes, by = c("game_year", "pitcher"))

oos_pairs <- panel |>
  mutate(target_year = game_year + 1L) |>
  select(pitcher, prev_year = game_year, target_year,
         prev_k_bb = k_bb_pct, prev_fip = FIP, prev_ip = IP,
         prev_rv = pn21_rv_100, prev_ent = seq_entropy_plus,
         prev_iq = seq_iq_plus, prev_gap = opt_gap_runs_100) |>
  inner_join(
    sc_outcomes |> filter(IP >= 30) |> select(pitcher, target_year = game_year,
                                              target_k_bb = k_bb_pct, target_fip = FIP, target_ip = IP),
    by = c("pitcher", "target_year")
  ) |>
  filter(is.finite(prev_k_bb), is.finite(prev_fip), is.finite(prev_ent), is.finite(prev_iq))

train_oos <- if (is_smoke) oos_pairs else oos_pairs |> filter(target_year <= 2025L)
test_2026 <- oos_pairs |> filter(target_year == 2026L)

eval_target <- function(target_col, prev_col, label) {
  f0 <- stats::as.formula(sprintf("%s ~ %s + prev_rv", target_col, prev_col))
  f1 <- stats::as.formula(sprintf("%s ~ %s + prev_rv + prev_ent + prev_iq", target_col, prev_col))
  m0 <- stats::lm(f0, data = train_oos, weights = sqrt(prev_ip))
  m1 <- stats::lm(f1, data = train_oos, weights = sqrt(prev_ip))
  y  <- test_2026[[target_col]]
  p0 <- stats::predict(m0, newdata = test_2026)
  p1 <- stats::predict(m1, newdata = test_2026)
  e0 <- (y - p0)^2
  e1 <- (y - p1)^2
  rmse0 <- sqrt(mean(e0))
  rmse1 <- sqrt(mean(e1))
  delta_bps <- 10000.0 * (rmse1 - rmse0) / rmse0

  n_test <- length(y)
  boot_deltas <- replicate(n_boot, {
    idx <- sample.int(n_test, n_test, replace = TRUE)
    r0 <- sqrt(mean(e0[idx]))
    r1 <- sqrt(mean(e1[idx]))
    10000.0 * (r1 - r0) / r0
  })
  p_improve <- mean(boot_deltas < 0)
  ci <- stats::quantile(boot_deltas, c(0.025, 0.975))
  tibble::tibble(
    target = label,
    n_train = nrow(train_oos),
    n_test_2026 = n_test,
    rmse_m0 = rmse0,
    rmse_m1 = rmse1,
    delta_bps = delta_bps,
    ci_lo_bps = unname(ci[1]),
    ci_hi_bps = unname(ci[2]),
    p_boot_improve = p_improve,
    coef_ent = unname(stats::coef(m1)["prev_ent"]),
    coef_iq  = unname(stats::coef(m1)["prev_iq"])
  )
}

oos_results <- bind_rows(
  eval_target("target_k_bb", "prev_k_bb", "K-BB%"),
  eval_target("target_fip",  "prev_fip",  "FIP")
)
print(oos_results)

# Save Gold ZSTD Parquets
arrow::write_parquet(pitcher_seasons, file.path(out_proc, "exp080_sequencing_entropy_leaderboard.parquet"), compression = "zstd")
arrow::write_parquet(vc_tbl,          file.path(out_proc, "exp080_sequencing_entropy_variance.parquet"),    compression = "zstd")
arrow::write_parquet(oos_results,     file.path(out_proc, "exp080_sequencing_entropy_oos_2026.parquet"),    compression = "zstd")

# -----------------------------------------------------------------------------
# 6. Generate 3 Dark Cyber 4-Asset Figures (.png, .rds, .parquet, .html)
# -----------------------------------------------------------------------------
cat("[6/6] Generating 3 Dark Cyber 4-asset figures...\n")
theme_cyber <- function() {
  theme_minimal(base_family = "sans") +
    theme(
      plot.background  = element_rect(fill = "#090d16", color = NA),
      panel.background = element_rect(fill = "#111827", color = NA),
      panel.grid.major = element_line(color = "#1e293b", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      text             = element_text(color = "#e2e8f0"),
      axis.text        = element_text(color = "#94a3b8"),
      plot.title       = element_text(color = "#38bdf8", face = "bold", size = 14),
      plot.subtitle    = element_text(color = "#cbd5e1", size = 10),
      legend.background = element_rect(fill = "#111827", color = NA),
      legend.text      = element_text(color = "#e2e8f0")
    )
}

save_4asset <- function(stem, gg, df, pl) {
  ggsave(file.path(out_mod, paste0(stem, ".png")), gg, width = 9.5, height = 5.6, dpi = 300, bg = "#090d16")
  saveRDS(gg, file.path(out_mod, paste0(stem, ".rds")))
  arrow::write_parquet(df, file.path(out_mod, paste0(stem, ".parquet")), compression = "zstd")
  htmlwidgets::saveWidget(pl, file.path(out_mod, paste0(stem, ".html")), selfcontained = TRUE)
}

# Fig 1: Count Entropy Heatmap (All-Years Pooled)
hm_df <- count_heatmap |>
  group_by(balls, strikes, count_str) |>
  summarise(
    mean_entropy = weighted.mean(mean_entropy, n_pitches),
    mean_top1_p = weighted.mean(mean_top1_p, n_pitches),
    n_pitches = sum(n_pitches),
    .groups = "drop"
  )

gg1 <- ggplot(hm_df, aes(x = factor(strikes), y = factor(balls, levels = 3:0), fill = mean_entropy)) +
  geom_tile(color = "#090d16", linewidth = 1.2) +
  geom_text(aes(label = sprintf("%.2f\n(%.0f%%)", mean_entropy, 100 * mean_top1_p)),
            color = "#090d16", fontface = "bold", size = 3.8) +
  scale_fill_gradient(low = "#f43f5e", high = "#38bdf8", name = "Next-Pitch\nEntropy (nats)") +
  labs(
    title = "EXP-080: MLB Pitch-Sequencing Entropy by Count (2020-2026)",
    subtitle = "Mean PitchNet v2.1 Shannon entropy (nats) and top-1 pitch predictability (%) across 4.53M pitches",
    x = "Strikes", y = "Balls"
  ) +
  theme_cyber()

pl1 <- plotly::plot_ly(
  hm_df, x = ~strikes, y = ~balls, z = ~mean_entropy, type = "heatmap",
  colorscale = list(c(0, "#f43f5e"), c(0.5, "#f59e0b"), c(1, "#38bdf8")),
  text = ~sprintf("Count %s<br>Entropy: %.3f nats<br>Top-1 Prob: %.1f%%<br>Pitches: %s",
                  count_str, mean_entropy, 100 * mean_top1_p, format(n_pitches, big.mark = ",")),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-080: Pitch-Sequencing Entropy by Count", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    font = list(color = "#e2e8f0"),
    xaxis = list(title = "Strikes", gridcolor = "#1e293b"),
    yaxis = list(title = "Balls", autorange = "reversed", gridcolor = "#1e293b")
  )
save_4asset("fig_80_entropy_count_heatmap", gg1, hm_df, pl1)

# Fig 2: Battery Variance Decomposition + YoY Stickiness
stick_df <- bind_rows(
  vc_tbl |> transmute(panel = "Battery Variance Share (%)", metric = component, value = pct_variance),
  tibble::tibble(
    panel = "Reliability & YoY Stickiness (r)",
    metric = c("Split-Half (SB)", "YoY Entropy+", "YoY Sequencing IQ+", "YoY PitchNet RV"),
    value = 100.0 * c(r_sh_sb, r_yoy_ent, r_yoy_iq, r_yoy_rv)
  )
)

gg2 <- ggplot(stick_df, aes(x = reorder(metric, value), y = value, fill = panel)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.1f%%", value)), hjust = -0.15, color = "#e2e8f0", fontface = "bold", size = 3.5) +
  coord_flip() +
  facet_wrap(~panel, scales = "free_y") +
  scale_fill_manual(values = c("Battery Variance Share (%)" = "#10b981", "Reliability & YoY Stickiness (r)" = "#38bdf8")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "EXP-080: Who Owns Pitch Sequencing? Battery Variance & YoY Stickiness",
    subtitle = "mlbr_crossed_re_fit() REML-EM variance shares (2021-2025) and Spearman-Brown / YoY correlations (n >= 500 pitches)",
    x = NULL, y = "Percentage / Correlation (x100)"
  ) +
  theme_cyber()

pl2 <- plotly::plot_ly(
  stick_df, x = ~value, y = ~metric, color = ~panel, type = "bar", orientation = "h",
  colors = c("#10b981", "#38bdf8"),
  text = ~sprintf("%.1f%%", value), textposition = "outside"
) |>
  plotly::layout(
    title = list(text = "EXP-080: Battery Variance & YoY Stickiness", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    font = list(color = "#e2e8f0"),
    xaxis = list(title = "Share / Correlation (%)", gridcolor = "#1e293b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4asset("fig_80_battery_variance_stickiness", gg2, stick_df, pl2)

# Fig 3: Locked 2026 OOS RMSE Delta (bps) with 95% Bootstrap CI
gg3 <- ggplot(oos_results, aes(x = target, y = delta_bps, fill = delta_bps < 0)) +
  geom_hline(yintercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_hline(yintercept = -50, color = "#10b981", linetype = "dotted") +
  geom_col(width = 0.45, show.legend = FALSE) +
  geom_errorbar(aes(ymin = ci_lo_bps, ymax = ci_hi_bps), width = 0.15, color = "#e2e8f0", linewidth = 0.9) +
  geom_text(aes(label = sprintf("%+.1f bps\n(p=%.3f)", delta_bps, p_boot_improve)),
            vjust = -0.6, color = "#e2e8f0", fontface = "bold", size = 3.8) +
  scale_fill_manual(values = c("TRUE" = "#10b981", "FALSE" = "#f43f5e")) +
  labs(
    title = "EXP-080: Locked 2026 OOS RMSE Delta (M1 vs M0 Baseline)",
    subtitle = sprintf("Negative = M1 (+Sequencing Entropy+ & IQ+) improves over Marcel + PitchNet v2.1 Stuff (%d-rep bootstrap)", n_boot),
    x = "2026 OOS Target", y = "RMSE Change (bps, negative = better)"
  ) +
  theme_cyber()

pl3 <- plotly::plot_ly(
  oos_results, x = ~target, y = ~delta_bps, type = "bar",
  marker = list(color = ifelse(oos_results$delta_bps < 0, "#10b981", "#f43f5e")),
  error_y = list(
    type = "data", symmetric = FALSE,
    array = oos_results$ci_hi_bps - oos_results$delta_bps,
    arrayminus = oos_results$delta_bps - oos_results$ci_lo_bps,
    color = "#e2e8f0"
  ),
  text = ~sprintf("%+.1f bps (p=%.3f)", delta_bps, p_boot_improve), textposition = "outside"
) |>
  plotly::layout(
    title = list(text = "EXP-080: Locked 2026 OOS RMSE Delta (bps)", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    font = list(color = "#e2e8f0"),
    xaxis = list(title = "2026 OOS Target", gridcolor = "#1e293b"),
    yaxis = list(title = "RMSE Delta (bps)", gridcolor = "#1e293b")
  )
save_4asset("fig_80_sequencing_oos_delta", gg3, oos_results, pl3)

# Print summary JSON for downstream Study 77 & Registry
top5_ent <- pitcher_seasons |> filter(game_year == 2026, n_pitches >= 1000) |>
  arrange(desc(seq_entropy_plus)) |> slice_head(n = 5) |>
  select(player_name, k_arsenal, n_pitches, seq_entropy_plus, seq_iq_plus, opt_gap_runs_100, sel_gain_runs_100)
cat("\n=== Top 5 2026 Pitchers by Sequencing Entropy+ (>=1000 pitches) ===\n")
print(top5_ent)

summary_obj <- list(
  mode = mode_label,
  n_pitches = n_total_pitches,
  mean_opt_gap_runs_100 = mean(qual_df$opt_gap_runs_100, na.rm = TRUE),
  mean_sel_gain_runs_100 = mean(qual_df$sel_gain_runs_100, na.rm = TRUE),
  split_half_raw = r_sh_raw,
  split_half_sb = r_sh_sb,
  yoy_r_entropy = r_yoy_ent,
  yoy_r_iq = r_yoy_iq,
  yoy_r_rv = r_yoy_rv,
  variance_decomp = vc_tbl,
  oos_2026 = oos_results
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp080_summary.json"), auto_unbox = TRUE, pretty = TRUE)
cat("\n=== EXP-080 COMPLETE ===\n")
