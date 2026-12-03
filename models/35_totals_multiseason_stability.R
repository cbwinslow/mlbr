#!/usr/bin/env Rscript
# ==============================================================================
# EXP-035: Multi-Season Totals v2 Retraining & Second-Half Stability Audit
# Spec: specs/35_totals_multiseason_stability.md (ADR-033)
#
# Pre-registered BEFORE any locked-2025 evaluation:
#   H1  training on 2021-2024 removes the EXP-034 2nd-half degradation
#   H2  beta(rpg_sum_inf) > 0 in all four leave-one-season-out fits
#   H3  deployment decision routed through mlbr::gate_promotion()
#
# CLI:
#   Rscript models/35_totals_multiseason_stability.R --smoke
#   Rscript models/35_totals_multiseason_stability.R --full
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(DBI); library(arrow); library(data.table)
  library(dplyr); library(ggplot2); library(plotly); library(htmlwidgets)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
if (!is_smoke && !"--full" %in% args) is_smoke <- TRUE
t0 <- proc.time()[3]

lake <- mlbr::default_lake()
proc_dir   <- file.path(lake, "data/processed")
models_dir <- file.path(lake, "models")
assets_dir <- file.path(lake, "site/assets")
dir.create(assets_dir, showWarnings = FALSE, recursive = TRUE)

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))

TRAIN_SEASONS <- 2021:2024
TEST_SEASON   <- 2025L
ALL_SEASONS   <- c(TRAIN_SEASONS, TEST_SEASON)
HALF_DATE     <- "-07-01"

# ------------------------------------------------------------------------------
# 1. Metrics
# ------------------------------------------------------------------------------
calc_ll <- function(y, p) {
  p <- pmin(pmax(p, 1e-7), 1 - 1e-7)
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
calc_brier <- function(y, p) mean((y - p)^2)
calc_auc <- function(y, p) {
  r <- rank(p); n1 <- sum(y == 1L); n0 <- sum(y == 0L)
  if (n1 == 0L || n0 == 0L) return(NA_real_)
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# ------------------------------------------------------------------------------
# 2. Regular-Season Spine (Retrosheet scores, classified by mlbmeta game_type='R')
# ------------------------------------------------------------------------------
cat("-> [1/9] Building regular-season spine 2021-2025...\n")
rs <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT GAME_ID AS game_id,
         CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) AS season,
         CAST(strptime(SUBSTR(GAME_ID, 4, 8), '%%Y%%m%%d') AS DATE) AS game_date,
         HOME_TEAM_ID AS home_retro, AWAY_TEAM_ID AS away_retro,
         CAST(HOME_SCORE_CT AS DOUBLE) AS home_runs,
         CAST(AWAY_SCORE_CT AS DOUBLE) AS away_runs,
         PARK_ID AS park_id, BASE4_UMP_ID AS hp_ump_id,
         SUBSTR(GAME_ID, 12, 1) AS dh_digit
  FROM v_retrosheet_games
  WHERE CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) BETWEEN %d AND %d
    AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
", min(ALL_SEASONS), max(ALL_SEASONS))))

meta <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT CAST(season AS INTEGER) AS season, official_date, game_number,
         teams_home_team_id AS home_id, teams_away_team_id AS away_id
  FROM v_mlbmeta_schedule
  WHERE game_type = 'R' AND TRY_CAST(season AS INTEGER) BETWEEN %d AND %d
", min(ALL_SEASONS), max(ALL_SEASONS))))
meta[, `:=`(official_date = as.Date(official_date), game_number = as.integer(game_number))]

tc  <- as.data.table(mlbr::team_crosswalk())
mk  <- unique(tc[, .(retro = team_retro, code = team_statcast)], by = "retro")
kmap <- mlbr:::KALSHI_TEAM_IDS
rs[home_retro == "ATH", home_retro := "OAK"]
rs[away_retro == "ATH", away_retro := "OAK"]
rs <- merge(rs, mk, by.x = "home_retro", by.y = "retro", all.x = TRUE); setnames(rs, "code", "home_code")
rs <- merge(rs, mk, by.x = "away_retro", by.y = "retro", all.x = TRUE); setnames(rs, "code", "away_code")
rs[, `:=`(home_id = as.integer(kmap[home_code]), away_id = as.integer(kmap[away_code]))]
rs <- rs[!is.na(home_id) & !is.na(away_id)]
rs[, game_number := fifelse(dh_digit %in% c("1", "2"), as.integer(dh_digit), 1L)]
rs <- unique(rs, by = "game_id")

key <- c("season", "official_date", "home_id", "away_id", "game_number")
rs[, official_date := game_date]
meta_u <- unique(meta, by = key)[, .(season, official_date, home_id, away_id, game_number, in_R = TRUE)]
gm <- merge(rs, meta_u, by = key, all.x = TRUE)
gm <- gm[in_R %in% TRUE]
gm[, `:=`(actual_total_runs = home_runs + away_runs,
          y_over85 = as.integer(home_runs + away_runs >= 9L),
          is_2h = as.integer(game_date >= as.Date(paste0(season, HALF_DATE))))]

cat("   regular-season games by season:", paste(sprintf("%d=%d", gm[, .N, by = season]$season,
                                                        gm[, .N, by = season]$N), collapse = ", "), "\n")
stopifnot(gm[, .N, by = season][season == TEST_SEASON, N] == 2430L)

# ------------------------------------------------------------------------------
# 3. Strictly Causal In-Season Team Environment (d < t, EB N0 = 20)
# ------------------------------------------------------------------------------
cat("-> [2/9] Causal team run differential & scoring environment (d < t)...\n")
team_dyn <- as.data.table(DBI::dbGetQuery(con, sprintf("
  WITH tg AS (
    SELECT CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) AS season,
           CAST(strptime(SUBSTR(GAME_ID, 4, 8), '%%Y%%m%%d') AS DATE) AS gdate,
           HOME_TEAM_ID AS team_id,
           CAST(HOME_SCORE_CT AS DOUBLE) AS rs, CAST(AWAY_SCORE_CT AS DOUBLE) AS ra
    FROM v_retrosheet_games
    WHERE SUBSTR(GAME_ID, 4, 4) IN (%s)
      AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
    UNION ALL
    SELECT CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER),
           CAST(strptime(SUBSTR(GAME_ID, 4, 8), '%%Y%%m%%d') AS DATE),
           AWAY_TEAM_ID,
           CAST(AWAY_SCORE_CT AS DOUBLE), CAST(HOME_SCORE_CT AS DOUBLE)
    FROM v_retrosheet_games
    WHERE SUBSTR(GAME_ID, 4, 4) IN (%s)
      AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
  ),
  daily AS (
    SELECT season, gdate, team_id, COUNT(*) AS ng, SUM(rs - ra) AS sum_rd, SUM(rs + ra) AS sum_tot
    FROM tg GROUP BY 1, 2, 3
  )
  SELECT a.season, a.gdate AS game_date, a.team_id,
         COALESCE(SUM(b.sum_rd), 0.0) / (COALESCE(SUM(b.ng), 0.0) + 20.0) AS rd_inf,
         (COALESCE(SUM(b.sum_tot), 0.0) + 20.0 * 8.80) / (COALESCE(SUM(b.ng), 0.0) + 20.0) AS tot_inf
  FROM (SELECT DISTINCT season, gdate, team_id FROM tg) a
  LEFT JOIN daily b ON a.season = b.season AND a.team_id = b.team_id AND b.gdate < a.gdate
  GROUP BY 1, 2, 3
", paste(sprintf("'%d'", ALL_SEASONS), collapse = ","),
   paste(sprintf("'%d'", ALL_SEASONS), collapse = ","))))
team_dyn[, game_date := as.Date(game_date)]

gm <- merge(gm, team_dyn[, .(season, game_date, home_retro = team_id, h_rd = rd_inf, h_tot = tot_inf)],
            by = c("season", "game_date", "home_retro"), all.x = TRUE)
gm <- merge(gm, team_dyn[, .(season, game_date, away_retro = team_id, a_rd = rd_inf, a_tot = tot_inf)],
            by = c("season", "game_date", "away_retro"), all.x = TRUE)

# League runs per game, strictly prior season. 2021's prior is 2020, which is
# outside the modelling window but still a valid pre-season reference point.
lg <- gm[, .(lg_rpg = mean(actual_total_runs)), by = season][order(season)]
lg[, lg_rpg_prior := shift(lg_rpg)]
lg2020 <- as.numeric(DBI::dbGetQuery(con, "
  SELECT AVG(CAST(HOME_SCORE_CT AS DOUBLE) + CAST(AWAY_SCORE_CT AS DOUBLE)) AS rpg
  FROM v_retrosheet_games
  WHERE SUBSTR(GAME_ID, 4, 4) = '2020'
    AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL")$rpg)
lg[season == min(ALL_SEASONS), lg_rpg_prior := lg2020]
stopifnot(!anyNA(lg$lg_rpg_prior))
gm <- merge(gm, lg[, .(season, lg_rpg_prior)], by = "season", all.x = TRUE)

gm[, `:=`(
  rd_diff_inf = coalesce(h_rd, 0.0) - coalesce(a_rd, 0.0),
  rpg_sum_inf = 0.5 * (coalesce(h_tot, 8.80) + coalesce(a_tot, 8.80))
)]
gm[, rpg_sum_inf := rpg_sum_inf - mean(rpg_sum_inf), by = season]

# ------------------------------------------------------------------------------
# 4. Lineups (EXP-015 methodology, rebuilt 2021-2025)
# ------------------------------------------------------------------------------
cat("-> [3/9] Rebuilding starting lineups & EB batter skills...\n")
lim_sql <- if (is_smoke) "AND CAST(SUBSTR(p.GAME_ID, 4, 8) AS INTEGER) % 5 = 0" else ""
lu_raw <- as.data.table(DBI::dbGetQuery(con, sprintf("
  WITH first_pa AS (
    SELECT p.GAME_ID AS game_id,
           CAST(SUBSTR(p.GAME_ID, 4, 4) AS INTEGER) AS season,
           CAST(p.BAT_HOME_ID AS INTEGER) AS bat_home,
           CAST(p.BAT_LINEUP_ID AS INTEGER) AS slot,
           p.BAT_ID AS bat_retro, p.BAT_HAND_CD AS bat_hand, p.PIT_HAND_CD AS opp_pit_hand,
           ROW_NUMBER() OVER (PARTITION BY p.GAME_ID, p.BAT_HOME_ID, p.BAT_LINEUP_ID
                              ORDER BY CAST(p.EVENT_ID AS INTEGER)) AS rn
    FROM v_retrosheet_plays p
    WHERE CAST(SUBSTR(p.GAME_ID, 4, 4) AS INTEGER) BETWEEN %d AND %d
      AND p.BAT_EVENT_FL = 'T'
      AND CAST(p.BAT_LINEUP_ID AS INTEGER) BETWEEN 1 AND 9
      %s
  )
  SELECT f.game_id, f.season, f.bat_home, f.slot, f.bat_hand, f.opp_pit_hand,
         CAST(c.key_mlbam AS INTEGER) AS bat_mlbam
  FROM first_pa f
  LEFT JOIN (SELECT key_retro, MAX(key_mlbam) AS key_mlbam FROM v_chadwick_register
             WHERE key_retro IS NOT NULL AND key_mlbam IS NOT NULL GROUP BY key_retro) c
    ON f.bat_retro = c.key_retro
  WHERE f.rn = 1
", min(ALL_SEASONS), max(ALL_SEASONS), lim_sql)))

fg_b <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT CAST(xMLBAMID AS INTEGER) AS bat_mlbam,
         CAST(Season AS INTEGER) + 1 AS season,
         CAST(PA AS DOUBLE) AS prior_pa,
         CAST(wOBA AS DOUBLE) AS prior_woba,
         CAST(K_pct AS DOUBLE) AS prior_k_pct
  FROM v_fangraphs_bat
  WHERE CAST(Season AS INTEGER) BETWEEN %d AND %d
    AND xMLBAMID IS NOT NULL AND CAST(PA AS DOUBLE) > 0
", min(ALL_SEASONS) - 1L, max(ALL_SEASONS) - 1L)))
setorder(fg_b, bat_mlbam, season, -prior_pa)
fg_b <- fg_b[!duplicated(fg_b, by = c("bat_mlbam", "season"))]
lg_b_woba <- 0.315; lg_b_k <- 0.224
fg_b[, `:=`(
  eb_woba  = (prior_pa * prior_woba + 150.0 * lg_b_woba) / (prior_pa + 150.0),
  eb_k_pct = (prior_pa * prior_k_pct + 150.0 * lg_b_k)   / (prior_pa + 150.0)
)]

lu <- merge(lu_raw, fg_b[, .(bat_mlbam, season, eb_woba, eb_k_pct)], by = c("bat_mlbam", "season"), all.x = TRUE)
lu[is.na(eb_woba), eb_woba := lg_b_woba]
lu[is.na(eb_k_pct), eb_k_pct := lg_b_k]

pf <- as.data.table(arrow::read_parquet(file.path(proc_dir, "ballpark_factors_2002_2025.parquet")))
pf_p <- pf[season %in% (min(ALL_SEASONS) - 1L):(max(ALL_SEASONS) - 1L),
           .(park_id, season = as.integer(season) + 1L, pf_hr_lhb, pf_hr_rhb, pf_runs)]
pf_p <- pf_p[!duplicated(pf_p, by = c("park_id", "season"))]
lu <- merge(lu, unique(gm[, .(game_id, park_id)]), by = "game_id", all.x = TRUE)
lu <- merge(lu, pf_p[, .(park_id, season, pf_hr_lhb, pf_hr_rhb)], by = c("park_id", "season"), all.x = TRUE)
lu[is.na(pf_hr_lhb), pf_hr_lhb := 100.0]
lu[is.na(pf_hr_rhb), pf_hr_rhb := 100.0]

slot_w <- seq(1.10, 0.90, length.out = 9L)
lu[, w_slot := slot_w[slot]]
lu[, plat_adj := fifelse(bat_hand != opp_pit_hand & bat_hand %in% c("L", "R") &
                           opp_pit_hand %in% c("L", "R"), 0.012, -0.012)]
lu[, eff_woba := eb_woba + plat_adj]

lu_team <- lu[, .(lineup_woba = sum(w_slot * eff_woba) / sum(w_slot),
                  lineup_k = sum(w_slot * eb_k_pct) / sum(w_slot)),
              by = .(game_id, season, bat_home)]
lu_game <- merge(
  lu_team[bat_home == 1L, .(game_id, lineup_woba_home = lineup_woba, lineup_k_home = lineup_k)],
  lu_team[bat_home == 0L, .(game_id, lineup_woba_away = lineup_woba, lineup_k_away = lineup_k)],
  by = "game_id")

gm <- merge(gm, lu_game, by = "game_id", all.x = TRUE)
woba_med <- median(c(gm$lineup_woba_home, gm$lineup_woba_away), na.rm = TRUE)
k_med    <- median(c(gm$lineup_k_home, gm$lineup_k_away), na.rm = TRUE)
gm[, `:=`(
  lineup_woba_sum = (coalesce(lineup_woba_home, woba_med) + coalesce(lineup_woba_away, woba_med)) - 2.0 * woba_med,
  lineup_k_sum    = (coalesce(lineup_k_home, k_med) + coalesce(lineup_k_away, k_med)) - 2.0 * k_med,
  has_lineup      = !is.na(lineup_woba_home) & !is.na(lineup_woba_away)
)]
cat(sprintf("   lineup coverage: %.2f%% of games\n", 100 * mean(gm$has_lineup)))

# ------------------------------------------------------------------------------
# 5. Weather / Umpire / Park Environment
# ------------------------------------------------------------------------------
cat("-> [4/9] Joining weather, umpire & park environment...\n")
wx <- as.data.table(arrow::read_parquet(file.path(proc_dir, "game_weather_umpire_environment_2015_2025.parquet")))
wx <- unique(wx[, .(game_id, weather_runs_adj, ump_rpg_eb)], by = "game_id")
gm <- merge(gm, wx, by = "game_id", all.x = TRUE)
gm[is.na(weather_runs_adj), weather_runs_adj := 0.0]
gm[is.na(ump_rpg_eb), ump_rpg_eb := 0.0]

pf_runs_map <- pf_p[, .(park_id, season, pf_runs)]
gm <- merge(gm, pf_runs_map, by = c("park_id", "season"), all.x = TRUE)
gm[is.na(pf_runs), pf_runs := 100.0]
gm[, pf_runs_c := pf_runs - 100.0]

cat(sprintf("   weather coverage: %.2f%%\n", 100 * mean(gm$game_id %in% wx$game_id)))

# ------------------------------------------------------------------------------
# 6. Models: 2024-only (EXP-034 analogue) vs multi-season 2021-2024
# ------------------------------------------------------------------------------
cat("-> [5/9] Fitting pre-registered model family...\n")
BASE_TERMS <- c("pf_runs_c", "weather_runs_adj", "ump_rpg_eb", "lg_rpg_prior")
T1_TERMS   <- c("lineup_woba_sum", "lineup_k_sum")
T2_TERMS   <- c("rpg_sum_inf")

# A term that is constant within the training window (e.g. prior-season league RPG
# when fitting a single season) is exactly collinear with the intercept. Drop it
# explicitly and report it rather than emitting a rank-deficient fit.
usable <- function(dt, terms) {
  keep <- vapply(terms, function(tm) {
    v <- dt[[tm]]
    is.numeric(v) && is.finite(stats::sd(v, na.rm = TRUE)) && stats::sd(v, na.rm = TRUE) > 0
  }, logical(1))
  list(keep = terms[keep], dropped = terms[!keep])
}

fit_family <- function(dt, label = "") {
  b <- usable(dt, BASE_TERMS)
  if (length(b$dropped)) {
    cat(sprintf("   [%s] dropped zero-variance baseline term(s): %s\n",
                label, paste(b$dropped, collapse = ", ")))
  }
  f0 <- paste("actual_total_runs ~", paste(b$keep, collapse = " + "))
  f1 <- paste(f0, "+", paste(T1_TERMS, collapse = " + "))
  f2 <- paste(f1, "+", paste(T2_TERMS, collapse = " + "))

  m0 <- stats::lm(stats::as.formula(f0), data = dt)
  m1 <- stats::lm(stats::as.formula(f1), data = dt)
  m2 <- stats::lm(stats::as.formula(f2), data = dt)
  dt <- copy(dt)
  dt[, `:=`(exp_total_base = stats::predict(m0, newdata = dt),
            exp_total_t1   = stats::predict(m1, newdata = dt),
            exp_total_t2   = stats::predict(m2, newdata = dt))]
  cl <- function(f, d) stats::glm(stats::as.formula(f), data = d, family = stats::binomial())
  list(
    lms = list(T0 = m0, T1 = m1, T2 = m2),
    glms = list(
      T0 = cl("y_over85 ~ exp_total_base", dt),
      T1 = cl("y_over85 ~ exp_total_t1",   dt),
      T2 = cl("y_over85 ~ exp_total_t2",   dt)
    ), dt = dt, dropped = b$dropped
  )
}

TOTAL_COL <- c(T0 = "exp_total_base", T1 = "exp_total_t1", T2 = "exp_total_t2")

score_fit <- function(fit, test) {
  te <- copy(test)
  te[, `:=`(exp_total_base = stats::predict(fit$lms$T0, newdata = te),
            exp_total_t1   = stats::predict(fit$lms$T1, newdata = te),
            exp_total_t2   = stats::predict(fit$lms$T2, newdata = te))]
  out <- rbindlist(lapply(c("T0", "T1", "T2"), function(k) {
    p <- as.numeric(stats::predict(fit$glms[[k]], newdata = te, type = "response"))
    y <- te$y_over85; i2 <- te$is_2h == 1L
    rhat <- te[[TOTAL_COL[[k]]]]
    data.table(model = k, n_oos = length(y),
               logloss = calc_ll(y, p), brier = calc_brier(y, p), auc = calc_auc(y, p),
               logloss_2h = calc_ll(y[i2], p[i2]),
               bias_pp = 100 * (mean(p) - mean(y)),
               rmse = sqrt(mean((te$actual_total_runs - rhat)^2)),
               pred = list(p))
  }))
  list(scores = out, test = te)
}

tr_ms  <- gm[season %in% TRAIN_SEASONS & has_lineup]
tr_24  <- gm[season == 2024L & has_lineup]
te_25  <- gm[season == TEST_SEASON & has_lineup]
if (is_smoke) {
  tr_ms <- tr_ms[seq(1L, .N, by = 4L)]
  tr_24 <- tr_24[seq(1L, .N, by = 4L)]
  te_25 <- te_25[seq(1L, .N, by = 4L)]
}
cat(sprintf("   training rows: ms=%d, 2024-only=%d | locked test=%d\n",
            nrow(tr_ms), nrow(tr_24), nrow(te_25)))

fit_ms <- fit_family(tr_ms, "2021-2024")
fit_24 <- fit_family(tr_24, "2024 only")
# Guard against silent NA-driven row loss inside lm()/glm().
stopifnot(stats::nobs(fit_ms$lms$T2) == nrow(tr_ms),
          stats::nobs(fit_24$lms$T2) == nrow(tr_24))
cat(sprintf("   nobs check passed: ms=%d, 2024-only=%d\n",
            stats::nobs(fit_ms$lms$T2), stats::nobs(fit_24$lms$T2)))
res_ms <- score_fit(fit_ms, te_25)
res_24 <- score_fit(fit_24, te_25)

ab <- rbind(
  res_24$scores[, `:=`(train_window = "2024 only", spec = paste0("2024_", model))],
  res_ms$scores[, `:=`(train_window = "2021-2024", spec = paste0("ms_", model))]
)
setcolorder(ab, c("spec", "train_window", "model"))

aic_ms <- c(T0 = AIC(fit_ms$glms$T0), T1 = AIC(fit_ms$glms$T1), T2 = AIC(fit_ms$glms$T2))
aic_24 <- c(T0 = AIC(fit_24$glms$T0), T1 = AIC(fit_24$glms$T1), T2 = AIC(fit_24$glms$T2))
sel_ms <- names(which.min(aic_ms[c("T1", "T2")]))
cat(sprintf("   2021-2024 AIC selection among v2 candidates: %s (AIC=%.2f)\n", sel_ms, min(aic_ms[c("T1","T2")])))

# ------------------------------------------------------------------------------
# 7. Leave-One-Season-Out Coefficient Stability (H2)
# ------------------------------------------------------------------------------
cat("-> [6/9] Leave-one-season-out stability audit...\n")
# Each fold refits the ENTIRE family on the remaining seasons; the held-out season
# never contributes to the linear predictor, so the coefficient is genuinely out-of-fold.
loso <- rbindlist(lapply(TRAIN_SEASONS, function(s) {
  d <- tr_ms[season != s]
  f <- fit_family(d, paste0("LOSO-", s))
  # The in-season coefficient lives in the expected-total regression: the logistic
  # stage consumes only its fitted prediction (identical structure to EXP-034).
  cf_lm   <- stats::coef(f$lms$T2)
  cf_glm  <- stats::coef(f$glms$T2)
  rbind(
    data.table(held_out_season = s, stage = "lm_expected_total",
               term = names(cf_lm), beta = as.numeric(cf_lm)),
    data.table(held_out_season = s, stage = "glm_over85",
               term = names(cf_glm), beta = as.numeric(cf_glm))
  )
}))
loso_rpg <- loso[stage == "lm_expected_total" & term == "rpg_sum_inf"]
h2_pass <- nrow(loso_rpg) == 4L && all(loso_rpg$beta > 0)
cat(sprintf("   beta(rpg_sum_inf) LOSO: %s | H2=%s\n",
            paste(sprintf("%d:%+.4f", loso_rpg$held_out_season, loso_rpg$beta), collapse = ", "),
            if (h2_pass) "PASS" else "FAIL"))

# ------------------------------------------------------------------------------
# 8. Pre-Registered Promotion Gates (AC1 & AC3)
# ------------------------------------------------------------------------------
cat("-> [7/9] Pre-registered promotion gates...\n")

getm <- function(spec_id, m, col) ab[spec == spec_id & model == m][[col]]

# AC1: multi-season challenger vs its own baseline and vs the 2024-only T2 on the 2nd half
ac1_ll  <- getm(paste0("ms_", sel_ms), sel_ms, "logloss") < getm("ms_T0", "T0", "logloss")
ac1_2h  <- getm(paste0("ms_", sel_ms), sel_ms, "logloss_2h") <= getm("2024_T2", "T2", "logloss_2h")

# AC3: gate against the LIVE EXP-014 production prediction on the same locked 2025 games
prod <- as.data.table(arrow::read_parquet(file.path(proc_dir, "slate_v2_f5_totals_2025.parquet")))
prod <- unique(prod[, .(game_id, p_over85_v1)], by = "game_id")
te_key <- res_ms$test[, .(game_id, y_over85, is_2h)]
gate_dt <- merge(te_key, prod, by = "game_id")
stopifnot(nrow(gate_dt) > 0L)

p_chal_vec <- as.numeric(ab[spec == paste0("ms_", sel_ms) & model == sel_ms]$pred[[1]])
names(p_chal_vec) <- res_ms$test$game_id
p_prod <- gate_dt$p_over85_v1
p_chal <- p_chal_vec[gate_dt$game_id]
y_g    <- gate_dt$y_over85
i2_g   <- gate_dt$is_2h == 1L

gate <- mlbr::gate_promotion(
  incumbent_logloss     = calc_ll(y_g, p_prod),
  challenger_logloss    = calc_ll(y_g, p_chal),
  incumbent_logloss_2h  = calc_ll(y_g[i2_g], p_prod[i2_g]),
  challenger_logloss_2h = calc_ll(y_g[i2_g], p_chal[i2_g]),
  incumbent_auc         = calc_auc(y_g, p_prod),
  challenger_auc        = calc_auc(y_g, p_chal)
)
promote <- ac1_ll && ac1_2h && h2_pass && gate$promote

cat(sprintf("   AC1 detail: ms_%s 2H %.6f vs 2024_T2 2H %.6f (%+.2f bps, needs <= 0)\n",
            sel_ms, getm(paste0("ms_", sel_ms), sel_ms, "logloss_2h"),
            getm("2024_T2", "T2", "logloss_2h"),
            1e4 * (getm(paste0("ms_", sel_ms), sel_ms, "logloss_2h") -
                     getm("2024_T2", "T2", "logloss_2h"))))
cat(sprintf("   AC1 LL=%s 2H=%s | AC2 H2=%s | AC3 gate=%s | PROMOTE=%s\n",
            ac1_ll, ac1_2h, h2_pass, gate$decision, promote))
print(gate$checks)
print(ab[, .(spec, logloss, logloss_2h, auc, rmse, bias_pp)])

cat("\n--- leave-one-season-out coefficients (expected-total stage) ---\n")
loso_wide <- dcast(loso[stage == "lm_expected_total"], held_out_season ~ term, value.var = "beta")
print(loso_wide, digits = 4)

# ------------------------------------------------------------------------------
cat("-> [8/9] Paired bootstrap sanity check...\n")
# 9. Paired Bootstrap: is the training-window gap real?
#
# POST-HOC DIAGNOSTIC, disclosed in Study 35 section 7. It was not part of the
# pre-registered acceptance criteria (section 5 of SPEC-35); it was added during
# execution because the point-estimate gate passed on a single season. It does
# not change any promotion decision and is reported separately.
# ------------------------------------------------------------------------------
p_24_t2 <- as.numeric(ab[spec == "2024_T2" & model == "T2"]$pred[[1]])
p_ms_t2 <- as.numeric(ab[spec == "ms_T2" & model == "T2"]$pred[[1]])
y_te <- res_ms$test$y_over85
stopifnot(length(p_24_t2) == length(p_ms_t2), length(y_te) == length(p_ms_t2))

# The production frame is a merge, so its row order differs from the te frame.
# Align every candidate to gate_dt by game_id before differencing.
stopifnot(identical(res_ms$test$game_id, res_24$test$game_id))
p_ms_aligned <- p_ms_t2[match(gate_dt$game_id, res_ms$test$game_id)]
p_24_aligned <- p_24_t2[match(gate_dt$game_id, res_24$test$game_id)]
stopifnot(!anyNA(p_ms_aligned), !anyNA(p_24_aligned))

boot_row <- function(label, y, p_first, p_second) {
  b <- mlbr::gate_bootstrap(y, p_incumbent = p_second, p_challenger = p_first)
  data.table(comparison = label, delta_bps = b$delta_bps, lo_bps = b$lo_bps,
             hi_bps = b$hi_bps, p_challenger_worse = b$p_challenger_worse,
             significant = b$significant)
}
cmp <- rbind(
  boot_row("Multi-season ms_T2 vs 2024-only T2", y_te, p_ms_t2, p_24_t2),
  boot_row("Multi-season ms_T2 vs production T0_v1", y_g, p_ms_aligned, p_prod),
  boot_row("2024-only T2 vs production T0_v1", y_g, p_24_aligned, p_prod),
  boot_row("2024-only causal T0_base vs production T0_v1", y_g,
           as.numeric(ab[spec == "2024_T0" & model == "T0"]$pred[[1]])[
             match(gate_dt$game_id, res_24$test$game_id)], p_prod)
)
cat("\n--- paired bootstrap of OOS log-loss differences (negative = first model better) ---\n")
print(cmp, digits = 3)

# ------------------------------------------------------------------------------
# 10. Persist Gold Tables & 4-Asset Dark Cyber Figures
# ------------------------------------------------------------------------------
cat("-> [9/9] Persisting gold tables & figures...\n")
score_tbl <- ab[, .(spec, train_window, model, n_oos, logloss, brier, auc,
                    logloss_2h, bias_pp, rmse)]
arrow::write_parquet(score_tbl, file.path(proc_dir, "totals_v2_multiseason_ablation_2025.parquet"),
                     compression = "zstd")
arrow::write_parquet(loso, file.path(proc_dir, "totals_v2_loso_coefficients.parquet"),
                     compression = "zstd")
arrow::write_parquet(cmp, file.path(proc_dir, "totals_v2_bootstrap_comparisons_2025.parquet"),
                     compression = "zstd")

games_out <- gm[, .(game_id, season, game_date, home_retro, away_retro, park_id,
                    actual_total_runs, y_over85, is_2h, rd_diff_inf, rpg_sum_inf,
                    lineup_woba_sum, lineup_k_sum, weather_runs_adj, ump_rpg_eb,
                    pf_runs_c, lg_rpg_prior)]
games_out <- merge(games_out,
                   res_ms$test[, .(game_id, p_over85_ms_t2 = p_ms_t2)],
                   by = "game_id", all.x = TRUE)
games_out <- merge(games_out,
                   res_24$test[, .(game_id, p_over85_2024_t2 = p_24_t2)],
                   by = "game_id", all.x = TRUE)
games_out <- merge(games_out, unique(prod[, .(game_id, p_over85_prod = p_over85_v1)]),
                   by = "game_id", all.x = TRUE)
arrow::write_parquet(games_out, file.path(proc_dir, "totals_v2_multiseason_games_2021_2025.parquet"),
                     compression = "zstd")

# --- Figure 1: sample-size stability as a difference-from-production plot ---
# Absolute log-loss bars all looked identical because the whole contest lives
# inside ~40 bps. Plot the paired difference and its bootstrap interval instead,
# so "is any candidate separable from production?" is the actual visual question.
prod_ll   <- calc_ll(y_g, p_prod)
prod_ll2h <- calc_ll(y_g[i2_g], p_prod[i2_g])
prod_row <- data.table(spec = "prod_T0_v1", train_window = "Production (EXP-014)",
                       model = "T0_v1", n_oos = length(y_g), logloss = prod_ll,
                       brier = calc_brier(y_g, p_prod), auc = calc_auc(y_g, p_prod),
                       logloss_2h = prod_ll2h,
                       bias_pp = 100 * (mean(p_prod) - mean(y_g)),
                       rmse = NA_real_)
score_all <- rbind(score_tbl, prod_row[, names(score_tbl), with = FALSE])

cand_defs <- data.table(
  spec  = c("2024_T0", "2024_T1", "2024_T2", "ms_T0", "ms_T1", "ms_T2"),
  label = c("T0 | 2024", "T1 | 2024", "T2 | 2024",
            "T0 | 2021-24", "T1 | 2021-24", "T2 | 2021-24")
)
cand_defs[, p_full := lapply(spec, function(s) {
  v <- as.numeric(ab[spec == s]$pred[[1]])
  v[match(gate_dt$game_id, res_ms$test$game_id)]
})]

f1_long <- rbindlist(lapply(seq_len(nrow(cand_defs)), function(i) {
  pv <- cand_defs$p_full[[i]]
  stopifnot(!anyNA(pv))
  bf <- mlbr::gate_bootstrap(y_g, p_prod, pv)
  bh <- mlbr::gate_bootstrap(y_g[i2_g], p_prod[i2_g], pv[i2_g])
  rbind(
    data.table(label = cand_defs$label[i], metric = "Full season",
               delta_bps = bf$delta_bps, lo_bps = bf$lo_bps, hi_bps = bf$hi_bps,
               significant = bf$significant),
    data.table(label = cand_defs$label[i], metric = "2nd half",
               delta_bps = bh$delta_bps, lo_bps = bh$lo_bps, hi_bps = bh$hi_bps,
               significant = bh$significant)
  )
}))
f1_long[, metric := factor(metric, levels = c("Full season", "2nd half"))]
f1_long[, label := factor(label, levels = rev(cand_defs$label))]
f1_long[, window := factor(ifelse(grepl("2024", label), "2024 only", "2021-2024"),
                           levels = c("2024 only", "2021-2024"))]

p1 <- ggplot(f1_long, aes(x = delta_bps, y = label, colour = window)) +
  geom_vline(xintercept = 0, colour = "#f43f5e", linewidth = 0.6) +
  geom_errorbar(aes(xmin = lo_bps, xmax = hi_bps), orientation = "y",
                width = 0.18, linewidth = 0.7) +
  geom_point(aes(shape = significant), size = 2.9, fill = "#090d16", stroke = 1.1) +
  facet_wrap(~metric, ncol = 1, scales = "free_x") +
  scale_colour_manual(values = c("2024 only" = "#f59e0b", "2021-2024" = "#38bdf8")) +
  scale_shape_manual(values = c(`FALSE` = 21, `TRUE` = 16), guide = "none") +
  labs(title = "EXP-035: Is Any Candidate Separable From Production?",
       subtitle = "Locked 2025 OOS. Point = paired log-loss difference vs EXP-014 T0_v1 (bps, negative is better);\nbar = 95% paired bootstrap interval over games. Only T1 (2024) separates, and only on the 2nd half.",
       x = "Delta log-loss vs production (bps)", y = NULL, colour = "Training window") +
  mlbr::theme_cyber() +
  theme(legend.position = "top")
ggsave(file.path(models_dir, "ms35_01_sample_size_stability.png"), p1,
       width = 10.4, height = 6.0, dpi = 300, bg = "#090d16")
saveRDS(p1, file.path(models_dir, "ms35_01_sample_size_stability.rds"))
arrow::write_parquet(as.data.frame(f1_long), file.path(models_dir, "ms35_01_sample_size_stability.parquet"))
htmlwidgets::saveWidget(
  local({
    d <- as.data.frame(f1_long)
    plotly::plot_ly(d, x = ~delta_bps, y = ~label, color = ~window, symbol = ~metric,
                    type = "scatter", mode = "markers",
                    colors = c("#f59e0b", "#38bdf8"),
                    error_x = list(type = "data", symmetric = FALSE,
                                   array = ~(hi_bps - delta_bps),
                                   arrayminus = ~(delta_bps - lo_bps)),
                    hovertemplate = "%{y}<br>%{x:.2f} bps<extra>%{fullData.name}</extra>") |>
      plotly::layout(title = "Delta log-loss vs production (negative is better)",
                     xaxis = list(title = "Delta log-loss vs production (bps)"),
                     yaxis = list(title = ""),
                     shapes = list(list(type = "line", x0 = 0, x1 = 0, y0 = -0.5, y1 = 5.5,
                                        line = list(color = "#f43f5e"))))
  }),
  file.path(models_dir, "ms35_01_sample_size_stability.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "ms35_01_sample_size_stability.png"),
          file.path(assets_dir, "ms35_01_sample_size_stability.png"), overwrite = TRUE)
file.copy(file.path(models_dir, "ms35_01_sample_size_stability.html"),
          file.path(assets_dir, "ms35_01_sample_size_stability.html"), overwrite = TRUE)

# --- Figure 2: leave-one-season-out coefficient stability -------------------
coef_terms <- c("rpg_sum_inf", "lineup_woba_sum", "lineup_k_sum", "lg_rpg_prior")
coef_dat <- loso[stage == "lm_expected_total" & term %in% coef_terms]
coef_lab <- c(rpg_sum_inf      = "Causal team RPG\n(rpg_sum_inf)",
              lineup_woba_sum  = "Lineup wOBA sum",
              lineup_k_sum     = "Lineup K-rate sum",
              lg_rpg_prior     = "Prior-season league RPG\n(lg_rpg_prior)")
coef_dat[, term_lab := factor(coef_lab[term], levels = unname(coef_lab[coef_terms]))]

p2 <- ggplot(coef_dat, aes(x = factor(held_out_season), y = beta)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "#94a3b8") +
  geom_line(aes(group = 1), linewidth = 0.7, colour = "#38bdf8", alpha = 0.6) +
  geom_point(size = 2.8, colour = "#38bdf8") +
  facet_wrap(~term_lab, scales = "free_y", nrow = 1) +
  labs(title = "EXP-035: Leave-One-Season-Out Coefficient Stability",
       subtitle = "Whole family refit on the other three seasons. rpg_sum_inf keeps its sign; lg_rpg_prior flips.",
       x = "Held-out season", y = "Coefficient (expected-total stage)") +
  mlbr::theme_cyber() +
  theme(strip.text = element_text(size = 9))
ggsave(file.path(models_dir, "ms35_02_causal_rpg_coefficient_audit.png"), p2,
       width = 11.0, height = 4.6, dpi = 300, bg = "#090d16")
saveRDS(p2, file.path(models_dir, "ms35_02_causal_rpg_coefficient_audit.rds"))
arrow::write_parquet(as.data.frame(coef_dat), file.path(models_dir, "ms35_02_causal_rpg_coefficient_audit.parquet"))
htmlwidgets::saveWidget(
  local({
    d <- as.data.frame(coef_dat)
    plotly::plot_ly(d, x = ~factor(held_out_season), y = ~beta, color = ~term_lab,
                    type = "scatter", mode = "lines+markers",
                    colors = c("#f43f5e", "#38bdf8", "#10b981", "#f59e0b"),
                    hovertemplate = "held-out %{x}<br>beta %{y:.4f}<extra>%{fullData.name}</extra>") |>
      plotly::layout(title = "Leave-one-season-out coefficients (expected-total stage)",
                     xaxis = list(title = "Held-out season"),
                     yaxis = list(title = "Coefficient"))
  }),
  file.path(models_dir, "ms35_02_causal_rpg_coefficient_audit.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "ms35_02_causal_rpg_coefficient_audit.png"),
          file.path(assets_dir, "ms35_02_causal_rpg_coefficient_audit.png"), overwrite = TRUE)
file.copy(file.path(models_dir, "ms35_02_causal_rpg_coefficient_audit.html"),
          file.path(assets_dir, "ms35_02_causal_rpg_coefficient_audit.html"), overwrite = TRUE)

cat(sprintf("\nElapsed: %.1fs\n", proc.time()[3] - t0))
