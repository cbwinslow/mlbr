#!/usr/bin/env Rscript
# ==============================================================================
# Spec 25 (EXP-025) Phase 2: 2025 Model Reproduction & 2026 Pre-Game Input Pipeline
# ==============================================================================
# 1. Refits frozen 2024 models (models/14 fit_ml & models/20 M6_DynWorkload_H180_BFInf)
#    and verifies exact reproduction of saved 2025 Gold metrics.
# 2. Reconciles 2025 Statcast bullpen fatigue against EXP-013 Gold table.
# 3. Builds strictly causal 2026 pre-game inputs & model predictions for:
#    - KXMLBGAME (p_m3, p_m4, p_m6_ml)
#    - KXMLBKS   (mu_so, theta_2024, mu_so_no_ump)
# Never touches 2026 Kalshi prices or locked test-window evaluations.
#
# CLI Usage:
#   Rscript models/25_build_2026_inputs.R --smoke   # Fast (<25s) verification slice
#   Rscript models/25_build_2026_inputs.R --full    # Full 2026 season (R/F/D/L/W)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(duckdb)
  library(arrow)
  library(data.table)
  library(dplyr)
  library(MASS)
  library(pROC)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
is_full  <- "--full"  %in% args
if (!is_smoke && !is_full) is_smoke <- TRUE

t0 <- proc.time()[["elapsed"]]
cat(sprintf("=== EXP-025 Phase 2: 2025 Reproduction & 2026 Pre-Game Inputs [%s] ===\n",
            if (is_smoke) "SMOKE" else "FULL"))

assert_true <- function(cond, msg) {
  if (!isTRUE(cond)) stop(paste0("[EXP-025-INPUTS FAILED] ", msg), call. = FALSE)
}

calc_brier <- function(y, p) mean((y - p)^2)
calc_logloss <- function(y, p) {
  pc <- pmin(pmax(p, 1e-6), 1.0 - 1e-6)
  -mean(y * log(pc) + (1.0 - y) * log(1.0 - pc))
}
calc_auc <- function(y, p) {
  r <- rank(p); n1 <- as.numeric(sum(y == 1L)); n0 <- as.numeric(sum(y == 0L))
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# --- Exact EXP-009 Markov Half-Inning Convolution Helpers ---------------------
log5_event_probs <- function(p_bat, p_pit, p_lg, pf_mult = rep(1.0, 7L)) {
  raw <- (p_bat * p_pit) / pmax(p_lg, 1e-6)
  raw <- pmax(raw * pf_mult, 1e-6)
  raw / sum(raw)
}

solve_half_inning_runs <- function(ev_probs, emp_trans_list, start_bases = 0L, max_r = 12L) {
  T_stay <- array(0.0, dim = c(24L, 24L, 5L))
  T_end  <- matrix(0.0, nrow = 24L, ncol = 5L)
  for (e in 1L:7L) {
    pe <- ev_probs[e]
    T_stay <- T_stay + pe * emp_trans_list$stay[[e]]
    T_end  <- T_end  + pe * emp_trans_list$end[[e]]
  }
  M <- matrix(0.0, nrow = 24L, ncol = max_r + 1L)
  M[start_bases + 1L, 1L] <- 1.0
  run_dist <- numeric(max_r + 1L)
  for (step in 1L:18L) {
    if (sum(M) < 1e-7) break
    for (dr in 0L:4L) {
      e_vec <- T_end[, dr + 1L]
      if (any(e_vec > 0)) {
        add_r <- as.numeric(crossprod(e_vec, M))
        if (dr == 0L) {
          run_dist <- run_dist + add_r
        } else {
          k_len <- max_r + 1L - dr
          run_dist[(dr + 1L):(max_r + 1L)] <- run_dist[(dr + 1L):(max_r + 1L)] + add_r[1L:k_len]
          run_dist[max_r + 1L] <- run_dist[max_r + 1L] + sum(add_r[(k_len + 1L):(max_r + 1L)])
        }
      }
    }
    M_next <- matrix(0.0, nrow = 24L, ncol = max_r + 1L)
    for (dr in 0L:4L) {
      Tm <- T_stay[, , dr + 1L]
      if (any(Tm > 0)) {
        shifted <- crossprod(Tm, M)
        if (dr == 0L) {
          M_next <- M_next + shifted
        } else {
          k_len <- max_r + 1L - dr
          M_next[, (dr + 1L):(max_r + 1L)] <- M_next[, (dr + 1L):(max_r + 1L)] + shifted[, 1L:k_len, drop = FALSE]
          M_next[, max_r + 1L] <- M_next[, max_r + 1L] + rowSums(shifted[, (k_len + 1L):(max_r + 1L), drop = FALSE])
        }
      }
    }
    M <- M_next
  }
  if (sum(M) > 0) run_dist <- run_dist + colSums(M)
  run_dist / sum(run_dist)
}

convolve_runs <- function(d1, d2, max_tot = 22L) {
  out <- stats::convolve(d1, rev(d2), type = "open")
  if (length(out) > max_tot + 1L) {
    out[max_tot + 1L] <- sum(out[(max_tot + 1L):length(out)])
    out <- out[seq_len(max_tot + 1L)]
  }
  pmax(out, 0.0) / sum(pmax(out, 0.0))
}

price_game_markov <- function(h_inn_dists, a_inn_dists, h_extra, a_extra, hfa_logit = 0.14) {
  h_tot_8 <- h_inn_dists[[1L]]
  for (inn in 2L:8L) h_tot_8 <- convolve_runs(h_tot_8, h_inn_dists[[inn]], max_tot = 24L)
  a_tot_9 <- a_inn_dists[[1L]]
  for (inn in 2L:9L) a_tot_9 <- convolve_runs(a_tot_9, a_inn_dists[[inn]], max_tot = 24L)

  J8 <- outer(h_tot_8, a_tot_9)
  r8 <- row(J8) - 1L; c9 <- col(J8) - 1L
  p_home_skip <- sum(J8[r8 > c9])
  d_b9 <- h_inn_dists[[9L]]
  p_def <- numeric(25L)
  for (d in 0L:24L) p_def[d + 1L] <- sum(J8[(c9 - r8) == d])

  p_tie_9 <- 0.0; p_walkoff <- 0.0
  for (d in 0L:24L) {
    pd <- p_def[d + 1L]
    if (pd <= 1e-12) next
    if (d < length(d_b9)) p_tie_9 <- p_tie_9 + pd * d_b9[d + 1L]
    if (d + 1L < length(d_b9)) p_walkoff <- p_walkoff + pd * sum(d_b9[(d + 2L):length(d_b9)])
  }

  Je <- outer(h_extra, a_extra)
  re <- row(Je) - 1L; ce <- col(Je) - 1L
  pe_h <- sum(Je[re > ce]); pe_a <- sum(Je[re < ce])
  p_home_extra_win <- pe_h / pmax(pe_h + pe_a, 1e-9)

  p_home_raw <- p_home_skip + p_walkoff + p_tie_9 * p_home_extra_win
  plogis(qlogis(pmin(pmax(p_home_raw, 1e-4), 1 - 1e-4)) + hfa_logit)
}

calc_log5 <- function(ph, pa, hfa = 0.535) {
  n1 <- ph * (1 - pa); p1 <- n1 / (n1 + pa * (1 - ph))
  n2 <- p1 * hfa; n2 / (n2 + (1 - p1) * (1 - hfa))
}

# ==============================================================================
# 0. CONNECT TO LAKE
# ==============================================================================
lake <- mlbr::default_lake()
proc_dir <- file.path(lake, "data/processed")
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))
q <- function(sql) DBI::dbGetQuery(con, sql)

# ==============================================================================
# 1. REPRODUCE FROZEN 2024 MODELS & VERIFY SAVED 2025 METRICS (SPEC 25 §2)
# ==============================================================================
cat("\n--- [1/5] Refitting frozen 2024 models & verifying 2025 reproduction ---\n")

# 1A. models/14 fit_ml (Full-Game ML)
gm14 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "unified_pro_game_f5_totals_2024_2025.parquet")))
gm14[, `:=`(
  lp_m3 = qlogis(pmin(pmax(p_m3, 1e-4), 1 - 1e-4)),
  lp_m4 = qlogis(pmin(pmax(p_m4, 1e-4), 1 - 1e-4))
)]
fit_ml_24 <- stats::glm(
  home_win ~ lp_m3 + lp_m4 + sp_ivb_slot_diff + bp_fatigue_adv_home,
  data = gm14[season == 2024L], family = stats::binomial()
)
p_ml_25_refit <- as.numeric(stats::predict(fit_ml_24, newdata = gm14[season == 2025L], type = "response"))
max_diff_ml <- max(abs(p_ml_25_refit - gm14[season == 2025L]$p_m6_ml))
brier_ml_25 <- calc_brier(gm14[season == 2025L]$home_win, p_ml_25_refit)
saved_ml_m  <- as.data.table(arrow::read_parquet(file.path(proc_dir, "unified_pro_multi_market_metrics.parquet")))
saved_brier_ml <- saved_ml_m[model == "M6_Pro_Unified" & grepl("Full-Game ML", market_metric)]$metric_val[1]
assert_true(max_diff_ml < 1e-10, sprintf("fit_ml 2025 prediction drift: %.2e", max_diff_ml))
assert_true(abs(brier_ml_25 - saved_brier_ml) < 1e-6,
            sprintf("fit_ml 2025 Brier mismatch: %.6f vs %.6f", brier_ml_25, saved_brier_ml))
cat(sprintf("PASS: models/14 fit_ml reproduced exactly (2025 Brier = %.6f | max |p diff| = %.2e)\n",
            brier_ml_25, max_diff_ml))

# 1B. models/20 M6_DynWorkload_H180_BFInf (Starter Strikeouts NegBin)
p_kprop <- file.path(proc_dir, "dynamic_statespace_negbin_kprops_2024_2025.parquet")
kp_2425 <- q(sprintf("
  WITH daily_pit AS (
    SELECT pitcher AS sp_mlbam, game_year AS season, CAST(game_date AS DATE) AS gdate,
           COUNT(*) AS n_pitches,
           SUM(CASE WHEN is_csw = 1 THEN 1 ELSE 0 END) AS n_csw,
           SUM(CASE WHEN events IS NOT NULL THEN 1 ELSE 0 END) AS n_pa,
           SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS n_so
    FROM v_statcast_features
    WHERE game_year IN (2024, 2025) AND game_type = 'R'
    GROUP BY 1, 2, 3
  ),
  starts AS (
    SELECT sp_mlbam, game_id, season, CAST(game_date AS DATE) AS gdate, is_home_sp,
           sp_bf, sp_actual_so, eb_sp_k, eb_bf_gs, prior_exp_so,
           opp_lineup_k, sp_ivb_slot, pf_so, ump_k_eb, cat_csaa_1k, y_over_5_5
    FROM read_parquet('%s')
  ),
  dk AS (
    SELECT s.game_id, s.sp_mlbam,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_csw)     AS w180_csw,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_pitches) AS w180_p,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_so)      AS w180_so,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_pa)      AS w180_pa
    FROM starts s
    LEFT JOIN daily_pit d ON s.sp_mlbam = d.sp_mlbam AND s.season = d.season
      AND d.gdate < s.gdate AND DATEDIFF('day', d.gdate, s.gdate) BETWEEN 1 AND 180
    GROUP BY 1, 2
  ),
  db AS (
    SELECT s.game_id, s.sp_mlbam,
           SUM(p.sp_bf) AS winf_bf, COUNT(p.sp_bf) AS winf_gs
    FROM starts s
    LEFT JOIN starts p ON s.sp_mlbam = p.sp_mlbam AND s.season = p.season
      AND p.gdate < s.gdate AND DATEDIFF('day', p.gdate, s.gdate) BETWEEN 1 AND 180
    GROUP BY 1, 2
  )
  SELECT s.*,
         (COALESCE(k.w180_csw, 0) + 150.0 * 0.290) / (COALESCE(k.w180_p, 0)  + 150.0) AS dyn_csw,
         (COALESCE(k.w180_so, 0)  +  60.0 * 0.224) / (COALESCE(k.w180_pa, 0) +  60.0) AS dyn_k,
         (COALESCE(b.winf_bf, 0)  +   4.0 * s.eb_bf_gs) / (COALESCE(b.winf_gs, 0) + 4.0) AS dyn_bf
  FROM starts s
  LEFT JOIN dk k ON s.game_id = k.game_id AND s.sp_mlbam = k.sp_mlbam
  LEFT JOIN db b ON s.game_id = b.game_id AND s.sp_mlbam = b.sp_mlbam
", p_kprop))

kp_tr24 <- kp_2425[kp_2425$season == 2024L, ]
kp_te25 <- kp_2425[kp_2425$season == 2025L, ]
fit_nb_24 <- MASS::glm.nb(
  sp_actual_so ~ log(prior_exp_so) + log(dyn_bf) + opp_lineup_k + sp_ivb_slot +
    pf_so + ump_k_eb + cat_csaa_1k + dyn_csw + dyn_k,
  data = kp_tr24
)
th_24 <- fit_nb_24$theta
mu_25 <- as.numeric(stats::predict(fit_nb_24, newdata = kp_te25, type = "response"))
nll_25 <- -mean(stats::dnbinom(kp_te25$sp_actual_so, size = th_24, mu = mu_25, log = TRUE))
rmse_25 <- sqrt(mean((mu_25 - kp_te25$sp_actual_so)^2))
auc_o55_25 <- calc_auc(kp_te25$y_over_5_5, 1.0 - stats::pnbinom(5L, size = th_24, mu = mu_25))

saved_kp <- as.data.table(arrow::read_parquet(file.path(proc_dir, "dynamic_workload_kprop_ablation_2025.parquet")))
ref_kp <- saved_kp[model == "M6_DynWorkload_H180_BFInf"][1]
assert_true(abs(nll_25 - ref_kp$oos_2025_nll) < 1e-5,
            sprintf("M6_DynWorkload_H180_BFInf NLL mismatch: %.6f vs %.6f", nll_25, ref_kp$oos_2025_nll))
assert_true(abs(rmse_25 - ref_kp$oos_2025_rmse) < 1e-5,
            sprintf("M6_DynWorkload_H180_BFInf RMSE mismatch: %.6f vs %.6f", rmse_25, ref_kp$oos_2025_rmse))
assert_true(abs(auc_o55_25 - ref_kp$oos_2025_auc_o55) < 1e-5,
            sprintf("M6_DynWorkload_H180_BFInf AUC mismatch: %.6f vs %.6f", auc_o55_25, ref_kp$oos_2025_auc_o55))
cat(sprintf("PASS: models/20 M6_DynWorkload_H180_BFInf reproduced (theta=%.3f | 2025 NLL=%.5f | RMSE=%.4f | O5.5 AUC=%.5f)\n",
            th_24, nll_25, rmse_25, auc_o55_25))

# 1C. EXP-013 Frozen <=2023 Bullpen Fatigue Model + 2025 Reconciliation
bp_hist <- as.data.table(arrow::read_parquet(file.path(proc_dir, "team_bullpen_fatigue_daily_2018_2025.parquet")))
bp_tr23 <- bp_hist[season <= 2023L]
fit_bp_23 <- stats::lm(late_runs_allowed ~ I(bp_pitches_3d / 100.0) + I(bp_pitches_1d / 100.0), data = bp_tr23)
b_3d <- unname(stats::coef(fit_bp_23)["I(bp_pitches_3d/100)"])
b_1d <- unname(stats::coef(fit_bp_23)["I(bp_pitches_1d/100)"])
m_3d <- mean(bp_tr23$bp_pitches_3d)
m_1d <- mean(bp_tr23$bp_pitches_1d)

bp_25_sc <- as.data.table(statcast_bullpen_fatigue(con, 2025L, game_types = "R"))
bp_25_sc[, bp_fat_sc := b_3d * ((bp_pitches_3d - m_3d) / 100.0) + b_1d * ((bp_pitches_1d - m_1d) / 100.0)]
bp_25_chk <- merge(
  bp_hist[season == 2025L, .(game_pk, team_statcast, bp_pitches_3d_gold = bp_pitches_3d, bp_fat_gold = bp_fatigue_runs_adj)],
  bp_25_sc[, .(game_pk, team_statcast, bp_pitches_3d_sc = bp_pitches_3d, bp_fat_sc)],
  by = c("game_pk", "team_statcast")
)
bp_exact_rate <- mean(bp_25_chk$bp_pitches_3d_gold == bp_25_chk$bp_pitches_3d_sc)
bp_max_diff <- max(abs(bp_25_chk$bp_fat_gold - bp_25_chk$bp_fat_sc))
assert_true(nrow(bp_25_chk) >= 4800L && bp_exact_rate > 0.995,
            sprintf("2025 bullpen reconciliation failed: n=%d, exact=%.4f", nrow(bp_25_chk), bp_exact_rate))
cat(sprintf("PASS: 2025 bullpen fatigue reconciled (%d team-games | exact 3d match = %.3f%% | max |adj diff| = %.5f)\n",
            nrow(bp_25_chk), 100 * bp_exact_rate, bp_max_diff))

# ==============================================================================
# 2. 2026 GAME UNIVERSE, VENUE -> PARK MAP & PRE-TEST UMPIRE K-FACTORS
# ==============================================================================
cat("\n--- [2/5] Building 2026 game universe, venue->park & umpire K-factors ---\n")

starts_26 <- as.data.table(statcast_game_starts(con, 2026L, game_types = c("R", "F", "D", "L", "W")))
if (is_smoke) {
  keep_gpks <- head(unique(starts_26[game_type == "R"]$game_pk), 120L)
  starts_26 <- starts_26[game_pk %in% keep_gpks]
}

sched_26 <- as.data.table(q("
  SELECT game_pk,
         MIN(CAST(official_date AS DATE)) AS game_date,
         any_value(game_type) AS game_type,
         any_value(venue_id) AS venue_id,
         any_value(venue_name) AS venue_name
  FROM v_mlbmeta_schedule
  WHERE season = '2026'
    AND game_type IN ('R', 'F', 'D', 'L', 'W')
    AND status_detailed_state NOT IN ('Postponed', 'Cancelled')
  GROUP BY game_pk
"))

# Venue -> Retrosheet park_id learned from 2024-2025 games + Tropicana Field (venue 12 -> STP01)
tcw <- as.data.table(mlbr::team_crosswalk())
tmap_retro <- unique(tcw[!is.na(team_retro) & !is.na(team_statcast), .(team_retro, team_statcast)], by = "team_retro")
retro_2425 <- as.data.table(q("
  SELECT GAME_ID AS game_id, substr(GAME_ID, 1, 3) AS team_retro,
         strptime(substr(GAME_ID, 4, 8), '%Y%m%d')::DATE AS game_date,
         greatest(CAST(substr(GAME_ID, 12, 1) AS INTEGER), 1) AS game_number,
         PARK_ID AS park_id
  FROM v_retrosheet_games
  WHERE substr(GAME_ID, 4, 4) IN ('2024', '2025')
"))
retro_2425 <- merge(retro_2425, tmap_retro, by = "team_retro", all.x = TRUE)
retro_2425[is.na(team_statcast), team_statcast := team_retro]
sc_2425_h <- as.data.table(statcast_game_starts(con, c(2024L, 2025L), game_types = "R"))[is_home_sp == 1L, .(game_pk, team_statcast = home_team)]
sched_2425 <- as.data.table(q("
  SELECT game_pk, MIN(CAST(official_date AS DATE)) AS game_date,
         MIN(game_number) AS game_number, any_value(venue_id) AS venue_id
  FROM v_mlbmeta_schedule
  WHERE season IN ('2024', '2025') AND game_type = 'R'
    AND status_detailed_state NOT IN ('Postponed', 'Cancelled')
  GROUP BY game_pk
"))
v_join <- merge(merge(sc_2425_h, sched_2425, by = "game_pk"), retro_2425,
                by = c("team_statcast", "game_date", "game_number"))
venue_park_map <- v_join[, .N, by = .(venue_id, park_id)][order(venue_id, -N)][!duplicated(venue_id), .(venue_id, park_id)]
if (!12L %in% venue_park_map$venue_id) {
  venue_park_map <- rbind(venue_park_map, data.table(venue_id = 12L, park_id = "STP01"))
}

# Pre-test (2015-2023) Home-Plate Umpire K-factor + MLB umpire_id crosswalk via 2015-2022 overlap
ump_k_tr <- as.data.table(q("
  WITH g_k AS (
    SELECT p.GAME_ID AS game_id, g.BASE4_UMP_ID AS hp_ump_id,
           COUNT(*) AS n_pa,
           SUM(CASE WHEN p.EVENT_CD = 3 THEN 1.0 ELSE 0.0 END) AS n_k
    FROM v_retrosheet_plays p
    INNER JOIN v_retrosheet_games g ON p.GAME_ID = g.GAME_ID
    WHERE CAST(SUBSTR(p.GAME_ID, 4, 4) AS INTEGER) BETWEEN 2015 AND 2023
      AND p.BAT_EVENT_FL = 'T'
      AND g.BASE4_UMP_ID IS NOT NULL AND g.BASE4_UMP_ID <> ''
    GROUP BY 1, 2
  )
  SELECT hp_ump_id, COUNT(*) AS n_games_tr, SUM(n_k) / NULLIF(SUM(n_pa), 0) AS raw_k_rate
  FROM g_k GROUP BY 1
"))
lg_ump_k <- sum(ump_k_tr$n_games_tr * ump_k_tr$raw_k_rate) / sum(ump_k_tr$n_games_tr)
ump_k_tr[, ump_k_eb := (n_games_tr / (n_games_tr + 80.0)) * (raw_k_rate - lg_ump_k)]

u_old <- as.data.table(arrow::read_parquet(file.path(lake, "data/raw/mlbmeta/umpires.parquet")))[
  position == "HP", .(game_pk, umpire_id = as.integer(id))
]
sched_1522 <- as.data.table(q("
  SELECT DISTINCT s.game_pk, CAST(s.official_date AS DATE) AS game_date, s.game_number,
         sc.home_team AS team_statcast
  FROM v_mlbmeta_schedule s
  INNER JOIN (
    SELECT game_pk, any_value(home_team) AS home_team
    FROM v_statcast
    WHERE game_year BETWEEN 2015 AND 2022 AND game_type = 'R'
    GROUP BY game_pk
  ) sc ON s.game_pk = sc.game_pk
  WHERE CAST(s.season AS INTEGER) BETWEEN 2015 AND 2022
    AND s.game_type = 'R' AND s.status_detailed_state NOT IN ('Postponed', 'Cancelled')
"))
tmap_sc_to_retro <- unique(tcw[!is.na(team_retro) & !is.na(team_statcast), .(team_statcast, team_retro)], by = "team_statcast")
sched_1522 <- merge(sched_1522, tmap_sc_to_retro, by = "team_statcast", all.x = TRUE)
sched_1522[is.na(team_retro), team_retro := team_statcast]
retro_1522_u <- as.data.table(q("
  SELECT substr(GAME_ID, 1, 3) AS team_retro,
         strptime(substr(GAME_ID, 4, 8), '%Y%m%d')::DATE AS game_date,
         greatest(CAST(substr(GAME_ID, 12, 1) AS INTEGER), 1) AS game_number,
         BASE4_UMP_ID AS hp_ump_id
  FROM v_retrosheet_games
  WHERE CAST(substr(GAME_ID, 4, 4) AS INTEGER) BETWEEN 2015 AND 2022
    AND BASE4_UMP_ID IS NOT NULL AND BASE4_UMP_ID <> ''
"))
ump_cw <- merge(merge(u_old, sched_1522, by = "game_pk"), retro_1522_u,
                by = c("team_retro", "game_date", "game_number"))[
  , .N, by = .(umpire_id, hp_ump_id)
][order(umpire_id, -N)][!duplicated(umpire_id), .(umpire_id, hp_ump_id)]

u26 <- as.data.table(arrow::read_parquet(file.path(lake, "data/raw/mlbmeta/umpires-2026.parquet")))[
  , .(game_pk = as.integer(game_pk), umpire_id = as.integer(umpire_id), umpire_name)
]
u26 <- unique(u26, by = "game_pk")
u26 <- merge(u26, ump_cw, by = "umpire_id", all.x = TRUE)
u26 <- merge(u26, ump_k_tr[, .(hp_ump_id, ump_k_eb)], by = "hp_ump_id", all.x = TRUE)
u26[is.na(ump_k_eb), ump_k_eb := 0.0]
cat(sprintf("2026 HP umpires loaded: %d games | %.1f%% mapped to 2015-2023 Retrosheet K-factors\n",
            nrow(u26), 100 * mean(!is.na(u26$hp_ump_id))))

# ==============================================================================
# 3. 2026 GAME-WINNER INPUTS & FROZEN p_m6_ml (EXP-009 + EXP-014)
# ==============================================================================
cat("\n--- [3/5] Computing 2026 EXP-009 (p_m3, p_m4) & frozen EXP-014 (p_m6_ml) ---\n")

# Empirical 2015-2023 24 base-out transition tensors (identical to models/09)
trans_dt <- as.data.table(q("
  SELECT
    CASE
      WHEN EVENT_CD = '3' THEN 1
      WHEN EVENT_CD IN ('14','15','16') THEN 2
      WHEN EVENT_CD = '23' THEN 3
      WHEN EVENT_CD = '20' THEN 4
      WHEN EVENT_CD = '21' THEN 5
      WHEN EVENT_CD = '22' THEN 6
      ELSE 7
    END AS ev_id,
    CAST(OUTS_CT AS INTEGER) AS start_outs,
    CAST(START_BASES_CD AS INTEGER) AS start_bases,
    CAST(OUTS_CT AS INTEGER) + COALESCE(CAST(EVENT_OUTS_CT AS INTEGER), 0) AS end_outs,
    CAST(END_BASES_CD AS INTEGER) AS end_bases,
    LEAST(COALESCE(CAST(EVENT_RUNS_CT AS INTEGER), 0), 4) AS runs_scored,
    COUNT(*) AS n
  FROM v_retrosheet_plays
  WHERE TRY_CAST(SUBSTRING(GAME_ID, 4, 4) AS INTEGER) BETWEEN 2015 AND 2023
    AND BAT_EVENT_FL = 'T'
    AND CAST(OUTS_CT AS INTEGER) BETWEEN 0 AND 2
    AND CAST(START_BASES_CD AS INTEGER) BETWEEN 0 AND 7
    AND CAST(END_BASES_CD AS INTEGER) BETWEEN 0 AND 7
  GROUP BY 1, 2, 3, 4, 5, 6
"))
emp_trans <- list(stay = vector("list", 7L), end = vector("list", 7L))
for (e in 1L:7L) {
  T_stay <- array(0.0, dim = c(24L, 24L, 5L))
  T_end  <- matrix(0.0, nrow = 24L, ncol = 5L)
  sub_e  <- trans_dt[ev_id == e]
  sub_e[, tot := sum(n), by = .(start_outs, start_bases)]
  sub_e[, prob := n / tot]
  for (r in seq_len(nrow(sub_e))) {
    s_from <- sub_e$start_outs[r] * 8L + sub_e$start_bases[r] + 1L
    dr     <- sub_e$runs_scored[r] + 1L
    if (sub_e$end_outs[r] >= 3L) {
      T_end[s_from, dr] <- T_end[s_from, dr] + sub_e$prob[r]
    } else {
      s_to <- sub_e$end_outs[r] * 8L + sub_e$end_bases[r] + 1L
      T_stay[s_from, s_to, dr] <- T_stay[s_from, s_to, dr] + sub_e$prob[r]
    }
  }
  for (s in 1L:24L) {
    row_s <- sum(T_stay[s, , ]) + sum(T_end[s, ])
    if (row_s > 0) {
      T_stay[s, , ] <- T_stay[s, , ] / row_s
      T_end[s, ]    <- T_end[s, ] / row_s
    } else {
      o0 <- (s - 1L) %/% 8L; b0 <- (s - 1L) %% 8L
      if (o0 >= 2L) T_end[s, 1L] <- 1.0 else T_stay[s, (o0 + 1L) * 8L + b0 + 1L, 1L] <- 1.0
    }
  }
  emp_trans$stay[[e]] <- T_stay; emp_trans$end[[e]] <- T_end
}
lg_ev_cnt <- trans_dt[, .(n = sum(n)), by = ev_id][order(ev_id)]
p_lg_7 <- lg_ev_cnt$n / sum(lg_ev_cnt$n)

make_bat_7 <- function(k, bb, iso, woba) {
  hr <- pmin(pmax(p_lg_7[3] * (iso / 0.155)^1.15, 0.008), 0.065)
  bip <- pmax(1.0 - k - bb - hr, 0.40)
  babip_adj <- pmin(pmax(1.0 + 1.8 * (woba - 0.312), 0.85), 1.18)
  s1 <- p_lg_7[4] / sum(p_lg_7[4:7]) * bip * babip_adj
  s2 <- p_lg_7[5] / sum(p_lg_7[4:7]) * bip * (iso / 0.155)^0.5
  s3 <- p_lg_7[6] / sum(p_lg_7[4:7]) * bip
  out_ip <- pmax(bip - s1 - s2 - s3, 0.25)
  v <- c(k, bb, hr, s1, s2, s3, out_ip); v / sum(v)
}

make_pit_7 <- function(k, bb, hr9, fip, tto_mult = 1.0) {
  hr <- pmin(pmax((hr9 / 38.5) * tto_mult, 0.008), 0.070)
  k_adj <- pmin(pmax(k / (tto_mult^0.6), 0.08), 0.42)
  bb_adj <- pmin(pmax(bb * (tto_mult^0.4), 0.03), 0.18)
  bip <- pmax(1.0 - k_adj - bb_adj - hr, 0.40)
  fip_adj <- pmin(pmax((1.0 + 0.035 * (fip - 4.15)) * (1.0 + 0.50 * (tto_mult - 1.0)), 0.88), 1.15)
  s1 <- p_lg_7[4] / sum(p_lg_7[4:7]) * bip * fip_adj
  s2 <- p_lg_7[5] / sum(p_lg_7[4:7]) * bip * fip_adj
  s3 <- p_lg_7[6] / sum(p_lg_7[4:7]) * bip * fip_adj
  out_ip <- pmax(bip - s1 - s2 - s3, 0.25)
  v <- c(k_adj, bb_adj, hr, s1, s2, s3, out_ip); v / sum(v)
}

# Strictly pre-2026 team & player priors (2025 BaseRuns, 2026 EXP-004 projections, 2025 Park Factors)
fg_to_retro <- data.table(
  fg = c("ARI","ATL","BAL","BOS","CHC","CHW","CIN","CLE","COL","DET",
         "HOU","KCR","LAA","LAD","MIA","MIL","MIN","NYM","NYY","ATH","OAK",
         "PHI","PIT","SDP","SEA","SFG","STL","TBR","TEX","TOR","WSN",
         "AZ","CWS","KC","SD","SF","TB","WSH"),
  t_key = c("ARI","ATL","BAL","BOS","CHN","CHA","CIN","CLE","COL","DET",
            "HOU","KCA","ANA","LAN","MIA","MIL","MIN","NYN","NYA","OAK","OAK",
            "PHI","PIT","SDN","SEA","SFN","SLN","TBA","TEX","TOR","WAS",
            "ARI","CHA","KCA","SDN","SFN","TBA","WAS")
)
norm_t <- function(x) fifelse(x == "ATH", "OAK", x)

br_25 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "team_baseruns_pythagenpat_2002_2025.parquet")))[
  season == 2025L, .(t_key = norm_t(team_id), prior_wpct_reg = 0.500 + 0.55 * (pyth_bsr_wpct - 0.500))
]
exp04_b26 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "batter_projections_true_talent.parquet")))[projection_year == 2026L]
exp04_p26 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "pitcher_projections_true_talent.parquet")))[projection_year == 2026L]
sc_end_bat25 <- as.data.table(q("
  SELECT CAST(batter AS INTEGER) AS mlbam,
         CASE WHEN inning_topbot = 'Bot' THEN home_team ELSE away_team END AS sc_team
  FROM v_statcast WHERE game_year = 2025 AND game_type = 'R' AND batter IS NOT NULL
  QUALIFY ROW_NUMBER() OVER (PARTITION BY batter ORDER BY game_date DESC, game_pk DESC, at_bat_number DESC) = 1
"))
sc_end_pit25 <- as.data.table(q("
  SELECT CAST(pitcher AS INTEGER) AS mlbam,
         CASE WHEN inning_topbot = 'Top' THEN home_team ELSE away_team END AS sc_team
  FROM v_statcast WHERE game_year = 2025 AND game_type = 'R' AND pitcher IS NOT NULL
  QUALIFY ROW_NUMBER() OVER (PARTITION BY pitcher ORDER BY game_date DESC, game_pk DESC, at_bat_number DESC) = 1
"))

b26 <- merge(exp04_b26, sc_end_bat25, by.x = "batter_mlbam", by.y = "mlbam", all.x = TRUE)
b26[, t_code := fifelse(grepl("Tms|- - -", team_prev) & !is.na(sc_team), sc_team, team_prev)]
b26 <- merge(b26, fg_to_retro, by.x = "t_code", by.y = "fg", all.x = TRUE)[!is.na(t_key)]
team_off26 <- b26[, .(
  k_pct = weighted.mean(proj_k_pct, proj_pa, na.rm = TRUE),
  bb_pct = weighted.mean(proj_bb_pct, proj_pa, na.rm = TRUE),
  iso = weighted.mean(proj_iso, proj_pa, na.rm = TRUE),
  woba = weighted.mean(proj_woba, proj_pa, na.rm = TRUE)
), by = t_key]

p26 <- merge(exp04_p26, sc_end_pit25, by.x = "pitcher_mlbam", by.y = "mlbam", all.x = TRUE)
p26[, t_code := fifelse(grepl("Tms|- - -", team_prev) & !is.na(sc_team), sc_team, team_prev)]
p26 <- merge(p26, fg_to_retro, by.x = "t_code", by.y = "fg", all.x = TRUE)[!is.na(t_key)]
team_bp26 <- p26[proj_role == "RP", .(
  bp_k = weighted.mean(proj_k_pct, proj_tbf, na.rm = TRUE),
  bp_bb = weighted.mean(proj_bb_pct, proj_tbf, na.rm = TRUE),
  bp_hr9 = weighted.mean(proj_hr9, proj_ip, na.rm = TRUE),
  bp_fip = weighted.mean(proj_fip, proj_ip, na.rm = TRUE)
), by = t_key]

sp_proj26 <- exp04_p26[, .(sp_mlbam = pitcher_mlbam, sp_k = proj_k_pct, sp_bb = proj_bb_pct, sp_hr9 = proj_hr9, sp_fip = proj_fip)]
pf_25 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "ballpark_factors_2002_2025.parquet")))[
  season == 2025L, .(park_id, pf_hr = pf_hr / 100.0, pf_so_m = pf_so / 100.0, pf_so = pf_so, pf_bb = pf_bb / 100.0, pf_babip = pf_babip / 100.0)
]
pf_25 <- pf_25[!duplicated(park_id)]

# Assemble 2026 game table (one row per game_pk)
g26_h <- starts_26[is_home_sp == 1L, .(game_pk, season, game_date, game_type, home_team, away_team, home_sp_mlbam = sp_mlbam)]
g26_a <- starts_26[is_home_sp == 0L, .(game_pk, away_sp_mlbam = sp_mlbam)]
g26 <- merge(g26_h, g26_a, by = "game_pk")
g26 <- merge(g26, sched_26[, .(game_pk, venue_id, venue_name)], by = "game_pk", all.x = TRUE)
g26 <- merge(g26, venue_park_map, by = "venue_id", all.x = TRUE)
g26 <- merge(g26, fg_to_retro[, .(home_team = fg, h_key = t_key)], by = "home_team", all.x = TRUE)
g26 <- merge(g26, fg_to_retro[, .(away_team = fg, a_key = t_key)], by = "away_team", all.x = TRUE)
assert_true(all(!is.na(g26$h_key) & !is.na(g26$a_key)), "Unmapped 2026 team code in fg_to_retro")

g26 <- merge(g26, br_25[, .(h_key = t_key, h_pyth = prior_wpct_reg)], by = "h_key", all.x = TRUE)
g26 <- merge(g26, br_25[, .(a_key = t_key, a_pyth = prior_wpct_reg)], by = "a_key", all.x = TRUE)
g26 <- merge(g26, team_off26[, .(h_key = t_key, h_k = k_pct, h_bb = bb_pct, h_iso = iso, h_woba = woba)], by = "h_key", all.x = TRUE)
g26 <- merge(g26, team_off26[, .(a_key = t_key, a_k = k_pct, a_bb = bb_pct, a_iso = iso, a_woba = woba)], by = "a_key", all.x = TRUE)
g26 <- merge(g26, team_bp26[, .(h_key = t_key, h_bpk = bp_k, h_bpbb = bp_bb, h_bphr9 = bp_hr9, h_bpfip = bp_fip)], by = "h_key", all.x = TRUE)
g26 <- merge(g26, team_bp26[, .(a_key = t_key, a_bpk = bp_k, a_bpbb = bp_bb, a_bphr9 = bp_hr9, a_bpfip = bp_fip)], by = "a_key", all.x = TRUE)
g26 <- merge(g26, sp_proj26[, .(home_sp_mlbam = sp_mlbam, h_spk = sp_k, h_spbb = sp_bb, h_sphr9 = sp_hr9, h_spfip = sp_fip)], by = "home_sp_mlbam", all.x = TRUE)
g26 <- merge(g26, sp_proj26[, .(away_sp_mlbam = sp_mlbam, a_spk = sp_k, a_spbb = sp_bb, a_sphr9 = sp_hr9, a_spfip = sp_fip)], by = "away_sp_mlbam", all.x = TRUE)
g26 <- merge(g26, pf_25[, .(park_id, pf_hr, pf_so_m, pf_bb, pf_babip)], by = "park_id", all.x = TRUE)

g26[, `:=`(
  h_spk   = fifelse(is.finite(h_spk),   h_spk,   0.205), h_spbb  = fifelse(is.finite(h_spbb),  h_spbb,  0.088),
  h_sphr9 = fifelse(is.finite(h_sphr9), h_sphr9, 1.32),  h_spfip = fifelse(is.finite(h_spfip), h_spfip, 4.45),
  a_spk   = fifelse(is.finite(a_spk),   a_spk,   0.205), a_spbb  = fifelse(is.finite(a_spbb),  a_spbb,  0.088),
  a_sphr9 = fifelse(is.finite(a_sphr9), a_sphr9, 1.32),  a_spfip = fifelse(is.finite(a_spfip), a_spfip, 4.45),
  pf_hr   = fifelse(is.finite(pf_hr),   pf_hr,   1.0),   pf_so_m = fifelse(is.finite(pf_so_m), pf_so_m, 1.0),
  pf_bb   = fifelse(is.finite(pf_bb),   pf_bb,   1.0),   pf_babip = fifelse(is.finite(pf_babip), pf_babip, 1.0)
)]

price_one_26 <- function(i) {
  pf_m <- c(g26$pf_so_m[i], g26$pf_bb[i], g26$pf_hr[i], g26$pf_babip[i], g26$pf_babip[i], g26$pf_babip[i], 1.0)
  h_bat7 <- make_bat_7(g26$h_k[i], g26$h_bb[i], g26$h_iso[i], g26$h_woba[i])
  a_bat7 <- make_bat_7(g26$a_k[i], g26$a_bb[i], g26$a_iso[i], g26$a_woba[i])

  d_h_tto1 <- solve_half_inning_runs(log5_event_probs(h_bat7, make_pit_7(g26$a_spk[i], g26$a_spbb[i], g26$a_sphr9[i], g26$a_spfip[i], 1.00), p_lg_7, pf_m), emp_trans, 0L)
  d_h_tto2 <- solve_half_inning_runs(log5_event_probs(h_bat7, make_pit_7(g26$a_spk[i], g26$a_spbb[i], g26$a_sphr9[i], g26$a_spfip[i], 1.04), p_lg_7, pf_m), emp_trans, 0L)
  d_h_tto3 <- solve_half_inning_runs(log5_event_probs(h_bat7, make_pit_7(g26$a_spk[i], g26$a_spbb[i], g26$a_sphr9[i], g26$a_spfip[i], 1.10), p_lg_7, pf_m), emp_trans, 0L)
  p_h_bp   <- log5_event_probs(h_bat7, make_pit_7(g26$a_bpk[i], g26$a_bpbb[i], g26$a_bphr9[i], g26$a_bpfip[i], 1.00), p_lg_7, pf_m)
  d_h_bp   <- solve_half_inning_runs(p_h_bp, emp_trans, 0L)
  d_h_ex   <- solve_half_inning_runs(p_h_bp, emp_trans, 2L)

  d_a_tto1 <- solve_half_inning_runs(log5_event_probs(a_bat7, make_pit_7(g26$h_spk[i], g26$h_spbb[i], g26$h_sphr9[i], g26$h_spfip[i], 1.00), p_lg_7, pf_m), emp_trans, 0L)
  d_a_tto2 <- solve_half_inning_runs(log5_event_probs(a_bat7, make_pit_7(g26$h_spk[i], g26$h_spbb[i], g26$h_sphr9[i], g26$h_spfip[i], 1.04), p_lg_7, pf_m), emp_trans, 0L)
  d_a_tto3 <- solve_half_inning_runs(log5_event_probs(a_bat7, make_pit_7(g26$h_spk[i], g26$h_spbb[i], g26$h_sphr9[i], g26$h_spfip[i], 1.10), p_lg_7, pf_m), emp_trans, 0L)
  p_a_bp   <- log5_event_probs(a_bat7, make_pit_7(g26$h_bpk[i], g26$h_bpbb[i], g26$h_bphr9[i], g26$h_bpfip[i], 1.00), p_lg_7, pf_m)
  d_a_bp   <- solve_half_inning_runs(p_a_bp, emp_trans, 0L)
  d_a_ex   <- solve_half_inning_runs(p_a_bp, emp_trans, 2L)

  price_game_markov(
    list(d_h_tto1, d_h_tto1, d_h_tto2, d_h_tto2, d_h_tto3, d_h_bp, d_h_bp, d_h_bp, d_h_bp),
    list(d_a_tto1, d_a_tto1, d_a_tto2, d_a_tto2, d_a_tto3, d_a_bp, d_a_bp, d_a_bp, d_a_bp),
    d_h_ex, d_a_ex, hfa_logit = 0.14
  )
}

n_cores <- if (is_smoke) 4L else 8L
p_m4_26 <- unlist(parallel::mclapply(seq_len(nrow(g26)), price_one_26, mc.cores = n_cores))
assert_true(length(p_m4_26) == nrow(g26) && all(is.finite(p_m4_26)), "Non-finite 2026 p_m4")
g26[, `:=`(
  p_m3 = plogis(qlogis(calc_log5(h_pyth, a_pyth, 0.535)) + 0.18 * (a_spfip - h_spfip)),
  p_m4 = p_m4_26
)]

# Attach 2025 arm-slot IVB+ & 2026 causal bullpen fatigue
pit11_25 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "pitcher_arm_angle_biomechanics_2020_2026.parquet")))[
  season == 2025L, .(sp_mlbam = pitcher_mlbam, sp_ivb_slot = ivb_above_slot)
][!duplicated(sp_mlbam)]
g26 <- merge(g26, pit11_25[, .(home_sp_mlbam = sp_mlbam, home_ivb_slot = sp_ivb_slot)], by = "home_sp_mlbam", all.x = TRUE)
g26 <- merge(g26, pit11_25[, .(away_sp_mlbam = sp_mlbam, away_ivb_slot = sp_ivb_slot)], by = "away_sp_mlbam", all.x = TRUE)
g26[is.na(home_ivb_slot), home_ivb_slot := 0.0]
g26[is.na(away_ivb_slot), away_ivb_slot := 0.0]
g26[, sp_ivb_slot_diff := home_ivb_slot - away_ivb_slot]

bp_26 <- as.data.table(statcast_bullpen_fatigue(con, 2026L, game_types = c("R", "F", "D", "L", "W")))
bp_26[, bp_fat := b_3d * ((bp_pitches_3d - m_3d) / 100.0) + b_1d * ((bp_pitches_1d - m_1d) / 100.0)]
bp_26_d <- bp_26[, .(bp_pitches_3d = mean(bp_pitches_3d), bp_fat = mean(bp_fat)), by = .(team_statcast, game_date)]
g26 <- merge(g26, bp_26_d[, .(home_team = team_statcast, game_date, home_bp_3d = bp_pitches_3d, home_bp_fat = bp_fat)],
             by = c("home_team", "game_date"), all.x = TRUE)
g26 <- merge(g26, bp_26_d[, .(away_team = team_statcast, game_date, away_bp_3d = bp_pitches_3d, away_bp_fat = bp_fat)],
             by = c("away_team", "game_date"), all.x = TRUE)
g26[is.na(home_bp_fat), home_bp_fat := 0.0]
g26[is.na(away_bp_fat), away_bp_fat := 0.0]
g26[, `:=`(
  bp_fatigue_adv_home = away_bp_fat - home_bp_fat,
  lp_m3 = qlogis(pmin(pmax(p_m3, 1e-4), 1 - 1e-4)),
  lp_m4 = qlogis(pmin(pmax(p_m4, 1e-4), 1 - 1e-4))
)]
g26[, p_m6_ml := as.numeric(stats::predict(fit_ml_24, newdata = g26, type = "response"))]
assert_true(all(is.finite(g26$p_m6_ml) & g26$p_m6_ml > 0.05 & g26$p_m6_ml < 0.95), "Invalid 2026 p_m6_ml")
cat(sprintf("Built 2026 game predictions: %d games | mean p_m6_ml = %.4f [%.3f, %.3f]\n",
            nrow(g26), mean(g26$p_m6_ml), min(g26$p_m6_ml), max(g26$p_m6_ml)))

# ==============================================================================
# 4. 2026 STARTER STRIKEOUT INPUTS & FROZEN M6_DynWorkload_H180_BFInf (EXP-020)
# ==============================================================================
cat("\n--- [4/5] Building 2026 K-Prop inputs & frozen M6_DynWorkload_H180_BFInf ---\n")

# Prior-season (2025) batter K% & starter K% / BF/GS from FanGraphs
fg_b25 <- as.data.table(q("
  SELECT CAST(xMLBAMID AS INTEGER) AS bat_mlbam, CAST(PA AS DOUBLE) AS pa, CAST(K_pct AS DOUBLE) AS k
  FROM v_fangraphs_bat WHERE CAST(Season AS INTEGER) = 2025 AND xMLBAMID IS NOT NULL AND CAST(PA AS DOUBLE) > 0
"))[order(bat_mlbam, -pa)][!duplicated(bat_mlbam)]
fg_b25[, eb_k := (pa * k + 150.0 * 0.224) / (pa + 150.0)]

lu_26 <- as.data.table(statcast_starting_lineups(con, 2026L, game_types = c("R", "F", "D", "L", "W")))
if (is_smoke) lu_26 <- lu_26[game_pk %in% unique(starts_26$game_pk)]
lu_26 <- merge(lu_26, fg_b25[, .(bat_mlbam, eb_k)], by = "bat_mlbam", all.x = TRUE)
lu_26[is.na(eb_k), eb_k := 0.224]
slot_w <- seq(1.10, 0.90, length.out = 9L)
lu_26[, w := slot_w[slot]]
opp_k26 <- lu_26[, .(opp_lineup_k = sum(w * eb_k) / sum(w)), by = .(game_pk, bat_home)][
  , .(game_pk, is_home_sp = 1L - bat_home, opp_lineup_k)
]

fg_p25 <- as.data.table(q("
  SELECT CAST(xMLBAMID AS INTEGER) AS sp_mlbam, CAST(G AS DOUBLE) AS prior_g,
         CAST(GS AS DOUBLE) AS prior_gs, CAST(TBF AS DOUBLE) AS prior_tbf, CAST(K_pct AS DOUBLE) AS prior_sp_k
  FROM v_fangraphs_pitch WHERE CAST(Season AS INTEGER) = 2025 AND xMLBAMID IS NOT NULL AND CAST(TBF AS DOUBLE) > 0
"))[order(sp_mlbam, -prior_tbf)][!duplicated(sp_mlbam)]
fg_p25[, `:=`(
  eb_sp_k  = (prior_tbf * prior_sp_k + 150.0 * 0.224) / (prior_tbf + 150.0),
  eb_bf_gs = pmin(pmax(ifelse(prior_gs >= 5 & (prior_gs / pmax(prior_g, 1.0)) >= 0.50,
                              (prior_gs * (prior_tbf / prior_gs) + 8.0 * 22.0) / (prior_gs + 8.0),
                              22.0), 16.0), 26.0)
)]

cat12_25 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "catcher_framing_csaa_2021_2025.parquet")))[
  season == 2025L, .(cat_mlbam = catcher_mlbam, cat_csaa_1k = csaa_per_1000)
][!duplicated(cat_mlbam)]

# Strictly causal (d.gdate < s.gdate) 2026 exponential decay CSW%/K% (H=180d) & undecayed prior-start BF/GS
starts_26_all <- statcast_game_starts(con, 2026L, game_types = c("R", "F", "D", "L", "W"))
duckdb::duckdb_register(con, "starts_26_reg", starts_26_all)
dyn_26 <- as.data.table(q("
  WITH daily_pit AS (
    SELECT CAST(pitcher AS INTEGER) AS sp_mlbam, CAST(game_date AS DATE) AS gdate,
           COUNT(*) AS n_pitches,
           SUM(CASE WHEN is_csw = 1 THEN 1 ELSE 0 END) AS n_csw,
           SUM(CASE WHEN events IS NOT NULL THEN 1 ELSE 0 END) AS n_pa,
           SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS n_so
    FROM v_statcast_features
    WHERE game_year = 2026 AND game_type IN ('R', 'F', 'D', 'L', 'W')
    GROUP BY 1, 2
  ),
  dk AS (
    SELECT s.game_pk, s.is_home_sp,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.game_date) / 180.0) * d.n_csw)     AS w180_csw,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.game_date) / 180.0) * d.n_pitches) AS w180_p,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.game_date) / 180.0) * d.n_so)      AS w180_so,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.game_date) / 180.0) * d.n_pa)      AS w180_pa
    FROM starts_26_reg s
    LEFT JOIN daily_pit d ON s.sp_mlbam = d.sp_mlbam
      AND d.gdate < s.game_date AND DATEDIFF('day', d.gdate, s.game_date) BETWEEN 1 AND 180
    GROUP BY 1, 2
  ),
  db AS (
    SELECT s.game_pk, s.is_home_sp,
           SUM(p.sp_bf) AS winf_bf, COUNT(p.sp_bf) AS winf_gs
    FROM starts_26_reg s
    LEFT JOIN starts_26_reg p ON s.sp_mlbam = p.sp_mlbam
      AND p.game_date < s.game_date AND DATEDIFF('day', p.game_date, s.game_date) BETWEEN 1 AND 180
    GROUP BY 1, 2
  )
  SELECT s.game_pk, s.is_home_sp,
         (COALESCE(k.w180_csw, 0) + 150.0 * 0.290) / (COALESCE(k.w180_p, 0)  + 150.0) AS dyn_csw,
         (COALESCE(k.w180_so, 0)  +  60.0 * 0.224) / (COALESCE(k.w180_pa, 0) +  60.0) AS dyn_k,
         COALESCE(b.winf_bf, 0) AS winf_bf,
         COALESCE(b.winf_gs, 0) AS winf_gs
  FROM starts_26_reg s
  LEFT JOIN dk k ON s.game_pk = k.game_pk AND s.is_home_sp = k.is_home_sp
  LEFT JOIN db b ON s.game_pk = b.game_pk AND s.is_home_sp = b.is_home_sp
"))

kp26 <- copy(starts_26)
kp26 <- merge(kp26, fg_p25[, .(sp_mlbam, eb_sp_k, eb_bf_gs)], by = "sp_mlbam", all.x = TRUE)
kp26[is.na(eb_sp_k),  eb_sp_k  := 0.224]
kp26[is.na(eb_bf_gs), eb_bf_gs := 22.0]
kp26[, prior_exp_so := eb_sp_k * eb_bf_gs]
kp26 <- merge(kp26, opp_k26, by = c("game_pk", "is_home_sp"), all.x = TRUE)
kp26[is.na(opp_lineup_k), opp_lineup_k := 0.224]
kp26 <- merge(kp26, pit11_25, by = "sp_mlbam", all.x = TRUE)
kp26[is.na(sp_ivb_slot), sp_ivb_slot := 0.0]
kp26 <- merge(kp26, cat12_25, by = "cat_mlbam", all.x = TRUE)
kp26[is.na(cat_csaa_1k), cat_csaa_1k := 0.0]
kp26 <- merge(kp26, g26[, .(game_pk, park_id)], by = "game_pk", all.x = TRUE)
kp26 <- merge(kp26, pf_25[, .(park_id, pf_so)], by = "park_id", all.x = TRUE)
kp26[is.na(pf_so), pf_so := 100.0]
kp26 <- merge(kp26, u26[, .(game_pk, umpire_id, ump_k_eb)], by = "game_pk", all.x = TRUE)
kp26[is.na(ump_k_eb), ump_k_eb := 0.0]
kp26 <- merge(kp26, dyn_26, by = c("game_pk", "is_home_sp"), all.x = TRUE)
kp26[, dyn_bf := (winf_bf + 4.0 * eb_bf_gs) / (winf_gs + 4.0)]

kp26[, `:=`(
  mu_so = as.numeric(stats::predict(fit_nb_24, newdata = kp26, type = "response")),
  theta_2024 = th_24
)]
kp26_noump <- copy(kp26)[, ump_k_eb := 0.0]
kp26[, mu_so_no_ump := as.numeric(stats::predict(fit_nb_24, newdata = kp26_noump, type = "response"))]
assert_true(all(is.finite(kp26$mu_so) & kp26$mu_so > 0.5 & kp26$mu_so < 15.0), "Invalid 2026 mu_so")
cat(sprintf("Built 2026 K-Prop predictions: %d starts | mean mu_so = %.3f | theta_2024 = %.3f\n",
            nrow(kp26), mean(kp26$mu_so), th_24))

# ==============================================================================
# 5. SAVE GOLD OUTPUTS (FULL MODE ONLY)
# ==============================================================================
if (is_smoke) {
  cat(sprintf("\n*** EXP-025 PHASE 2 SMOKE TEST PASSED IN %.1f SECONDS ***\n",
              proc.time()[["elapsed"]] - t0))
} else {
  out_game <- g26[, .(
    game_pk, season, game_date, game_type, home_team, away_team, venue_id, park_id,
    home_sp_mlbam, away_sp_mlbam, p_m3, p_m4, sp_ivb_slot_diff,
    home_bp_3d, away_bp_3d, bp_fatigue_adv_home, p_m6_ml
  )]
  out_kprop <- kp26[, .(
    game_pk, season, game_date, game_type, home_team, away_team, is_home_sp,
    sp_mlbam, sp_throws, cat_mlbam, park_id, umpire_id,
    eb_sp_k, eb_bf_gs, prior_exp_so, opp_lineup_k, sp_ivb_slot, pf_so,
    ump_k_eb, cat_csaa_1k, dyn_csw, dyn_k, dyn_bf,
    mu_so, mu_so_no_ump, theta_2024
  )]
  p_g <- file.path(proc_dir, "market_benchmark_game_preds_2026.parquet")
  p_k <- file.path(proc_dir, "market_benchmark_kprop_preds_2026.parquet")
  arrow::write_parquet(out_game,  p_g, compression = "zstd")
  arrow::write_parquet(out_kprop, p_k, compression = "zstd")
  cat(sprintf("\nSaved %d game preds -> %s\n", nrow(out_game), p_g))
  cat(sprintf("Saved %d K-prop preds -> %s\n", nrow(out_kprop), p_k))
  cat(sprintf("*** EXP-025 PHASE 2 FULL BUILD COMPLETE IN %.1f SECONDS ***\n",
              proc.time()[["elapsed"]] - t0))
}
