#!/usr/bin/env Rscript
# 65_hierarchical_pitch_markov_and_inference.R
# EXP-065 / SPEC-65:
#   1. Hierarchical Dirichlet-Multinomial Next-Pitch Markov Chain (10-class + 16-state Joint Family x Zone)
#   2. Formal lme4 Crossed Mixed-Effects Variance Decomposition (2024-2026, Pitcher/Batter/Catcher/Park + ABS check)
#   3. Doubly-Robust AIPW Counterfactual Pitch-Mix Policy Evaluation (2-Strike Secondary vs. Fastball)
#
# Usage:
#   MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr Rscript models/65_hierarchical_pitch_markov_and_inference.R --smoke
#   MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr Rscript models/65_hierarchical_pitch_markov_and_inference.R --full

suppressPackageStartupMessages({
  library(DBI)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(arrow)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
})

# Load local worktree pkg/mlbr cleanly if present, else installed package
if (file.exists("pkg/mlbr/DESCRIPTION")) {
  pkgload::load_all("pkg/mlbr", quiet = TRUE)
} else {
  library(mlbr)
}

args <- commandArgs(trailingOnly = TRUE)
mode <- if ("--full" %in% args) "full" else "smoke"
cat(sprintf("=== EXP-065: Hierarchical Pitch Markov & Mixed-Effects / AIPW Inference [%s] ===\n", toupper(mode)))
t0 <- proc.time()

lake <- default_lake()
out_dir <- file.path(lake, "data", "processed")
fig_dir <- "models"
site_assets <- file.path("site", "assets")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(site_assets, showWarnings = FALSE, recursive = TRUE)

CANON_CLASSES <- c("FF", "SI", "FC", "SL", "ST", "CU", "KC", "CH", "FS", "OTHER")
FASTBALLS <- c("FF", "SI", "FC")

pitch_family <- function(pc) {
  dplyr::case_when(
    pc %in% c("FF", "SI", "FC") ~ "FB",
    pc %in% c("SL", "ST", "CU", "KC") ~ "BRK",
    pc %in% c("CH", "FS") ~ "OFF",
    TRUE ~ "OTH"
  )
}

# Date-clustered paired bootstrap for delta metric (m_b - m_a)
date_cluster_boot_diff <- function(loss_a, loss_b, dates, B = 1000L, seed = 2026065L) {
  stopifnot(length(loss_a) == length(loss_b), length(loss_a) == length(dates))
  diff_vec <- loss_b - loss_a
  u_dates <- sort(unique(as.character(dates)))
  # Pre-aggregate sum & n per date for O(B * n_dates) speed
  d_idx <- match(as.character(dates), u_dates)
  sum_by_d <- as.numeric(tapply(diff_vec, d_idx, sum))
  n_by_d <- as.numeric(tabulate(d_idx, nbins = length(u_dates)))
  n_d <- length(u_dates)
  set.seed(seed)
  draws <- numeric(B)
  for (b in seq_len(B)) {
    samp <- sample.int(n_d, size = n_d, replace = TRUE)
    draws[b] <- sum(sum_by_d[samp]) / sum(n_by_d[samp])
  }
  list(
    point = mean(diff_vec),
    se = stats::sd(draws),
    ci_lo = unname(stats::quantile(draws, 0.025)),
    ci_hi = unname(stats::quantile(draws, 0.975)),
    p_lt_0 = mean(draws < 0)
  )
}

# Helper to compute per-row negative log-likelihood for multi-class matrix
row_multiclass_nll <- function(y, prob_mat, eps = 1e-9) {
  col_idx <- match(as.character(y), colnames(prob_mat))
  p_true <- prob_mat[cbind(seq_along(y), col_idx)]
  -log(pmin(pmax(p_true, eps), 1 - eps))
}

eval_multiclass <- function(y, prob_mat, label) {
  cls <- colnames(prob_mat)
  ord1 <- max.col(prob_mat, ties.method = "first")
  top1 <- mean(cls[ord1] == y)
  # Top-2: zero out top-1 and take second max
  p2 <- prob_mat
  p2[cbind(seq_along(y), ord1)] <- -1
  ord2 <- max.col(p2, ties.method = "first")
  top2 <- mean(cls[ord1] == y | cls[ord2] == y)
  tibble(
    model = label,
    n = length(y),
    logloss = mlbr_multiclass_logloss(y, prob_mat),
    brier = mlbr_multiclass_brier(y, prob_mat),
    top1_acc = top1,
    top2_acc = top2
  )
}

# ------------------------------------------------------------------------------
# 1. Load Full-Population Hawk-Eye Statcast (2020-2026 Regular Season) via DuckDB
# ------------------------------------------------------------------------------
con <- lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

smoke_clause <- if (mode == "smoke") {
  "AND f.game_year >= 2024 AND MOD(CAST(f.game_pk AS BIGINT), 8) = 0"
} else {
  "AND f.game_year BETWEEN 2020 AND 2026"
}

sql_pitches <- sprintf("
  WITH base AS (
    SELECT
      f.game_year,
      CAST(f.game_date AS VARCHAR) AS game_date,
      f.game_pk,
      f.at_bat_number,
      f.pitch_number,
      CAST(f.pitcher AS VARCHAR) AS pitcher,
      CAST(f.batter AS VARCHAR) AS batter,
      CAST(s.fielder_2 AS VARCHAR) AS catcher,
      f.p_throws,
      f.stand,
      f.balls,
      f.strikes,
      f.pitch_type,
      COALESCE(f.attack_zone, 'unknown') AS attack_zone,
      f.home_team,
      f.inning,
      COALESCE(f.n_thruorder_pitcher, 1) AS n_thruorder_pitcher,
      COALESCE(f.is_swing, 0) AS is_swing,
      COALESCE(f.is_whiff, 0) AS is_whiff,
      COALESCE(f.is_called_strike, 0) AS is_called_strike,
      COALESCE(f.delta_run_exp, 0.0) AS delta_run_exp
    FROM v_statcast_features f
    LEFT JOIN v_statcast s
      ON f.game_pk = s.game_pk
     AND f.at_bat_number = s.at_bat_number
     AND f.pitch_number = s.pitch_number
    WHERE f.game_type = 'R'
      AND f.pitch_type IS NOT NULL
      AND f.balls BETWEEN 0 AND 3
      AND f.strikes BETWEEN 0 AND 2
      AND f.p_throws IN ('R', 'L')
      AND f.stand IN ('R', 'L')
      %s
  )
  SELECT
    *,
    LAG(pitch_type) OVER (
      PARTITION BY game_pk, at_bat_number
      ORDER BY pitch_number
    ) AS raw_prev_pitch,
    LAG(attack_zone) OVER (
      PARTITION BY game_pk, at_bat_number
      ORDER BY pitch_number
    ) AS raw_prev_zone
  FROM base
  ORDER BY game_date, game_pk, at_bat_number, pitch_number
", smoke_clause)

cat("Querying Statcast via DuckDB...\n")
df <- DBI::dbGetQuery(con, sql_pitches)
cat(sprintf("Loaded %s pitches across years %s.\n",
            format(nrow(df), big.mark = ","),
            paste(sort(unique(df$game_year)), collapse = ",")))

# Construct canonical features
df$pitch_class <- mlbr_canonical_pitch_class(df$pitch_type)
df$prev_pitch <- ifelse(
  df$pitch_number == 1L | is.na(df$raw_prev_pitch),
  "START",
  mlbr_canonical_pitch_class(df$raw_prev_pitch)
)
df$platoon <- paste0(df$p_throws, "_", df$stand)
df$count <- paste0(df$balls, "-", df$strikes)
df$same_hand <- as.integer(df$p_throws == df$stand)
df$is_secondary <- as.integer(!(df$pitch_class %in% FASTBALLS))

# Clean attack zone for 16-state joint kernel
clean_zone <- function(z) {
  z <- tolower(trimws(as.character(z)))
  ifelse(z %in% c("heart", "shadow", "chase", "waste"), z, "waste")
}
df$az <- clean_zone(df$attack_zone)
df$joint_state <- paste0(pitch_family(df$pitch_class), "_", df$az)
df$prev_joint <- ifelse(
  df$pitch_number == 1L | is.na(df$raw_prev_pitch),
  "START",
  paste0(pitch_family(df$prev_pitch), "_", clean_zone(df$raw_prev_zone))
)

# Splits: train <= 2024, val = 2025, locked test = 2026
tr_idx <- which(df$game_year <= 2024L)
va_idx <- which(df$game_year == 2025L)
te_idx <- which(df$game_year == 2026L)
tr_va_idx <- which(df$game_year <= 2025L)

cat(sprintf("Splits -> Train (<=2024): %s | Val (2025): %s | Locked OOS (2026): %s\n",
            format(length(tr_idx), big.mark = ","),
            format(length(va_idx), big.mark = ","),
            format(length(te_idx), big.mark = ",")))

# ------------------------------------------------------------------------------
# 2. PART A: Hyperparameter Tuning on 2025 Val (Zero Peeking at 2026)
# ------------------------------------------------------------------------------
cat("\n--- Part A: Tuning Hierarchical Markov Hyperparameters on 2025 Val ---\n")
grid <- expand.grid(
  alpha_seq = c(5, 15, 30),
  alpha_cnt = c(10, 25, 50),
  alpha_arsenal = c(8, 20),
  alpha_new = c(0.5, 2.0),
  stringsAsFactors = FALSE
)
if (mode == "smoke") {
  grid <- grid[c(1, 5, 11, 14), , drop = FALSE]
}

tr_df <- df[tr_idx, c("pitcher", "platoon", "count", "prev_pitch", "pitch_class")]
va_df <- df[va_idx, c("pitcher", "platoon", "count", "prev_pitch", "pitch_class")]
te_df <- df[te_idx, c("pitcher", "platoon", "count", "prev_pitch", "pitch_class")]
tr_va_df <- df[tr_va_idx, c("pitcher", "platoon", "count", "prev_pitch", "pitch_class")]

# Fit base count/sequence tables once? Even full fit takes ~1-2s; run clean grid
val_res <- vector("list", nrow(grid))
for (g in seq_len(nrow(grid))) {
  m_g <- mlbr_pitch_markov_fit(
    tr_df,
    alpha_seq = grid$alpha_seq[g],
    alpha_cnt = grid$alpha_cnt[g],
    alpha_arsenal = grid$alpha_arsenal[g],
    alpha_new = grid$alpha_new[g],
    classes = CANON_CLASSES
  )
  p_va <- mlbr_predict(m_g, va_df)
  ll_va <- mlbr_multiclass_logloss(va_df$pitch_class, p_va)
  val_res[[g]] <- tibble(
    alpha_seq = grid$alpha_seq[g],
    alpha_cnt = grid$alpha_cnt[g],
    alpha_arsenal = grid$alpha_arsenal[g],
    alpha_new = grid$alpha_new[g],
    val_logloss = ll_va
  )
}
val_tbl <- bind_rows(val_res) %>% arrange(val_logloss)
best_hp <- val_tbl[1, ]
cat(sprintf("Best 2025 Val HP: alpha_seq=%.1f, alpha_cnt=%.1f, alpha_arsenal=%.1f, alpha_new=%.1f (Val LL=%.5f)\n",
            best_hp$alpha_seq, best_hp$alpha_cnt, best_hp$alpha_arsenal, best_hp$alpha_new, best_hp$val_logloss))

# ------------------------------------------------------------------------------
# 3. Locked 2026 OOS Model Ladder (Causal 2020-2025 Fit with 2025-Locked HPs)
# ------------------------------------------------------------------------------
cat("\n--- Evaluating Locked 2026 OOS Model Ladder ---\n")

# M0: League marginal prior
lg_tbl <- table(factor(tr_va_df$pitch_class, levels = CANON_CLASSES))
lg_p <- as.numeric(lg_tbl + 1) / sum(lg_tbl + 1)
P_m0 <- matrix(rep(lg_p, each = nrow(te_df)), nrow = nrow(te_df), ncol = length(CANON_CLASSES),
               dimnames = list(NULL, CANON_CLASSES))

# M1: League (platoon, count, prev_pitch) Markov (pool all pitchers into "LEAGUE")
tr_lg <- tr_va_df; tr_lg$pitcher <- "LEAGUE"
te_lg <- te_df; te_lg$pitcher <- "LEAGUE"
m1_fit <- mlbr_pitch_markov_fit(tr_lg, alpha_seq = 5, alpha_cnt = 5, alpha_arsenal = 5,
                                alpha_new = 0.5, classes = CANON_CLASSES)
P_m1 <- mlbr_predict(m1_fit, te_lg)

# M2: Pitcher static arsenal prior
m2_fit <- mlbr_pitch_markov_fit(tr_va_df, alpha_new = best_hp$alpha_new,
                                classes = CANON_CLASSES, use_count = FALSE)
P_m2 <- mlbr_predict(m2_fit, te_df)

# M3: Pitcher (platoon, count) Dirichlet-Multinomial (memoryless)
m3_fit <- mlbr_pitch_markov_fit(tr_va_df, alpha_arsenal = best_hp$alpha_arsenal,
                                alpha_new = best_hp$alpha_new,
                                classes = CANON_CLASSES, use_sequence = FALSE)
P_m3 <- mlbr_predict(m3_fit, te_df)

# M4: Full Hierarchical Arsenal-Modulated Markov Chain (pitcher, platoon, count, prev_pitch)
m4_fit <- mlbr_pitch_markov_fit(tr_va_df,
                                alpha_seq = best_hp$alpha_seq,
                                alpha_cnt = best_hp$alpha_cnt,
                                alpha_arsenal = best_hp$alpha_arsenal,
                                alpha_new = best_hp$alpha_new,
                                classes = CANON_CLASSES, use_sequence = TRUE)
P_m4 <- mlbr_predict(m4_fit, te_df)

# Also check M4_2024 (strictly 2020-2024 fit evaluated on 2026) for 2-year horizon robustness
m4_24_fit <- mlbr_pitch_markov_fit(tr_df,
                                   alpha_seq = best_hp$alpha_seq,
                                   alpha_cnt = best_hp$alpha_cnt,
                                   alpha_arsenal = best_hp$alpha_arsenal,
                                   alpha_new = best_hp$alpha_new,
                                   classes = CANON_CLASSES, use_sequence = TRUE)
P_m4_24 <- mlbr_predict(m4_24_fit, te_df)

bench_tbl <- bind_rows(
  eval_multiclass(te_df$pitch_class, P_m0, "M0_League_Marginal"),
  eval_multiclass(te_df$pitch_class, P_m1, "M1_League_Markov"),
  eval_multiclass(te_df$pitch_class, P_m2, "M2_Pitcher_Arsenal"),
  eval_multiclass(te_df$pitch_class, P_m3, "M3_Pitcher_Count_DM"),
  eval_multiclass(te_df$pitch_class, P_m4_24, "M4_Hier_Markov_2024Fit"),
  eval_multiclass(te_df$pitch_class, P_m4, "M4_Hier_Markov_2025Fit")
)
print(bench_tbl)

# Date-clustered bootstrap on locked 2026
B_boot <- if (mode == "smoke") 200L else 1000L
te_dates <- df$game_date[te_idx]
nll_m2 <- row_multiclass_nll(te_df$pitch_class, P_m2)
nll_m3 <- row_multiclass_nll(te_df$pitch_class, P_m3)
nll_m4 <- row_multiclass_nll(te_df$pitch_class, P_m4)

boot_m4_vs_m3 <- date_cluster_boot_diff(nll_m3, nll_m4, te_dates, B = B_boot, seed = 2026065L)
boot_m4_vs_m2 <- date_cluster_boot_diff(nll_m2, nll_m4, te_dates, B = B_boot, seed = 2026066L)
cat(sprintf("2026 Date-Clustered Bootstrap M4 - M3 dLL: %+.5f (95%% CI [%+.5f, %+.5f], P<0=%.4f)\n",
            boot_m4_vs_m3$point, boot_m4_vs_m3$ci_lo, boot_m4_vs_m3$ci_hi, boot_m4_vs_m3$p_lt_0))
cat(sprintf("2026 Date-Clustered Bootstrap M4 - M2 dLL: %+.5f (95%% CI [%+.5f, %+.5f], P<0=%.4f)\n",
            boot_m4_vs_m2$point, boot_m4_vs_m2$ci_lo, boot_m4_vs_m2$ci_hi, boot_m4_vs_m2$p_lt_0))

# Count-level breakdown on 2026
count_lift <- tibble(
  count = te_df$count,
  nll_m2 = nll_m2,
  nll_m3 = nll_m3,
  nll_m4 = nll_m4
) %>%
  group_by(count) %>%
  summarise(
    n = n(),
    ll_m2 = mean(nll_m2),
    ll_m3 = mean(nll_m3),
    ll_m4 = mean(nll_m4),
    dll_m4_m3 = mean(nll_m4 - nll_m3),
    dll_m4_m2 = mean(nll_m4 - nll_m2),
    .groups = "drop"
  ) %>%
  arrange(dll_m4_m3)

# Pitcher Sequencing Predictability (Mutual Information / Entropy Reduction) on 2026
row_entropy <- function(P) -rowSums(P * log(pmax(P, 1e-12)))
H_ars <- row_entropy(P_m2)
H_seq <- row_entropy(P_m4)

pitcher_pred <- tibble(
  pitcher = te_df$pitcher,
  h_arsenal = H_ars,
  h_markov = H_seq,
  info_gain = H_ars - H_seq,
  nll_m4 = nll_m4,
  is_swing = df$is_swing[te_idx],
  is_whiff = df$is_whiff[te_idx],
  delta_run_exp = df$delta_run_exp[te_idx]
) %>%
  group_by(pitcher) %>%
  summarise(
    n_pitches = n(),
    mean_h_arsenal = mean(h_arsenal),
    mean_h_markov = mean(h_markov),
    mean_info_gain = mean(info_gain),
    mean_nll_m4 = mean(nll_m4),
    whiff_on_swing = sum(is_whiff) / pmax(sum(is_swing), 1),
    rv_per_100 = mean(delta_run_exp) * 100,
    .groups = "drop"
  ) %>%
  filter(n_pitches >= ifelse(mode == "smoke", 50L, 500L))

cor_whiff <- stats::cor(pitcher_pred$mean_info_gain, pitcher_pred$whiff_on_swing, use = "complete.obs")
cor_rv <- stats::cor(pitcher_pred$mean_info_gain, pitcher_pred$rv_per_100, use = "complete.obs")
cat(sprintf("Pitcher Sequencing Info Gain (n=%d): r(InfoGain, Whiff|Swing)=%+.4f, r(InfoGain, RV/100)=%+.4f\n",
            nrow(pitcher_pred), cor_whiff, cor_rv))

# ------------------------------------------------------------------------------
# 4. Joint 16-State (Pitch Family x Attack Zone) Markov Kernel (2026 OOS)
# ------------------------------------------------------------------------------
cat("\n--- Joint 16-State (Pitch Family x Attack Zone) Transition Kernel ---\n")
JOINT_CLASSES <- sort(unique(df$joint_state))
tr_j <- df[tr_va_idx, c("pitcher", "platoon", "count", "prev_joint", "joint_state")]
names(tr_j)[4:5] <- c("prev_pitch", "pitch_class")
te_j <- df[te_idx, c("pitcher", "platoon", "count", "prev_joint", "joint_state")]
names(te_j)[4:5] <- c("prev_pitch", "pitch_class")

j_m2 <- mlbr_pitch_markov_fit(tr_j, alpha_new = 1.0, classes = JOINT_CLASSES, use_count = FALSE)
j_m3 <- mlbr_pitch_markov_fit(tr_j, alpha_arsenal = 20, alpha_new = 1.0, classes = JOINT_CLASSES, use_sequence = FALSE)
j_m4 <- mlbr_pitch_markov_fit(tr_j, alpha_seq = 20, alpha_cnt = 30, alpha_arsenal = 20,
                              alpha_new = 1.0, classes = JOINT_CLASSES, use_sequence = TRUE)

joint_bench <- bind_rows(
  eval_multiclass(te_j$pitch_class, mlbr_predict(j_m2, te_j), "Joint16_M2_Arsenal"),
  eval_multiclass(te_j$pitch_class, mlbr_predict(j_m3, te_j), "Joint16_M3_Count"),
  eval_multiclass(te_j$pitch_class, mlbr_predict(j_m4, te_j), "Joint16_M4_Markov")
)
print(joint_bench)

# ------------------------------------------------------------------------------
# 5. PART B: Henderson MME REML-EM Crossed Mixed-Effects Decomposition (2024-2026)
# ------------------------------------------------------------------------------
cat("\n--- Part B: Crossed Mixed-Effects Variance Decomposition (2024-2026) ---\n")
lme_seasons <- c(2024L, 2025L, 2026L)
vc_rows <- list()
se_rows <- list()

for (yr in lme_seasons) {
  sub <- df[df$game_year == yr & !is.na(df$catcher), ]
  swings <- sub[sub$is_swing == 1L, ]
  takes <- sub[sub$is_swing == 0L, ]
  shadow_takes <- takes[takes$az == "shadow", ]

  cat(sprintf("  [%d] Fitting mlbr_crossed_re_fit on %s swings, %s takes & %s shadow takes...\n",
              yr, format(nrow(swings), big.mark = ","),
              format(nrow(takes), big.mark = ","),
              format(nrow(shadow_takes), big.mark = ",")))

  fit_whiff <- mlbr_crossed_re_fit(
    swings,
    is_whiff ~ balls + strikes + same_hand,
    random_groups = c("pitcher", "batter", "catcher", "home_team"),
    max_iter = 60L, tol = 1e-4
  )
  fit_cs <- mlbr_crossed_re_fit(
    takes,
    is_called_strike ~ balls + strikes + same_hand,
    random_groups = c("pitcher", "batter", "catcher", "home_team"),
    max_iter = 60L, tol = 1e-4
  )
  fit_cs_sh <- mlbr_crossed_re_fit(
    shadow_takes,
    is_called_strike ~ balls + strikes + same_hand,
    random_groups = c("pitcher", "batter", "catcher", "home_team"),
    max_iter = 60L, tol = 1e-4
  )
  cat(sprintf("    whiff conv=%s (%d it) | cs conv=%s (%d it) | shadow_cs conv=%s (%d it)\n",
              fit_whiff$fit$converged, fit_whiff$fit$iterations,
              fit_cs$fit$converged, fit_cs$fit$iterations,
              fit_cs_sh$fit$converged, fit_cs_sh$fit$iterations))

  vc_rows[[length(vc_rows) + 1L]] <- fit_whiff$fit$variance_components %>%
    mutate(season = yr, outcome = "whiff_given_swing", n_obs = nrow(swings)) %>%
    select(season, outcome, n_obs, component, variance, sd, icc)
  vc_rows[[length(vc_rows) + 1L]] <- fit_cs$fit$variance_components %>%
    mutate(season = yr, outcome = "called_strike_given_take", n_obs = nrow(takes)) %>%
    select(season, outcome, n_obs, component, variance, sd, icc)
  vc_rows[[length(vc_rows) + 1L]] <- fit_cs_sh$fit$variance_components %>%
    mutate(season = yr, outcome = "called_strike_given_shadow_take", n_obs = nrow(shadow_takes)) %>%
    select(season, outcome, n_obs, component, variance, sd, icc)

  se_rows[[length(se_rows) + 1L]] <- fit_whiff$fit$random_effects %>%
    filter(entity_type %in% c("pitcher", "batter", "catcher")) %>%
    mutate(season = yr, outcome = "whiff_given_swing") %>%
    select(season, outcome, entity_type, entity_id, blup, post_se)
  se_rows[[length(se_rows) + 1L]] <- fit_cs$fit$random_effects %>%
    filter(entity_type %in% c("pitcher", "batter", "catcher")) %>%
    mutate(season = yr, outcome = "called_strike_given_take") %>%
    select(season, outcome, entity_type, entity_id, blup, post_se)
  se_rows[[length(se_rows) + 1L]] <- fit_cs_sh$fit$random_effects %>%
    filter(entity_type %in% c("pitcher", "batter", "catcher")) %>%
    mutate(season = yr, outcome = "called_strike_given_shadow_take") %>%
    select(season, outcome, entity_type, entity_id, blup, post_se)
}

lme_vc_tbl <- bind_rows(vc_rows)
lme_se_tbl <- bind_rows(se_rows)

cat("\nVariance Components Summary (ICC %):\n")
print(lme_vc_tbl %>%
        filter(component != "Residual") %>%
        mutate(icc_pct = round(icc * 100, 3)) %>%
        select(season, outcome, component, sd, icc_pct), n = 30)

# ------------------------------------------------------------------------------
# 6. PART C: Doubly-Robust AIPW Counterfactual Pitch-Mix Policy (2-Strike, 2026)
# ------------------------------------------------------------------------------
cat("\n--- Part C: Doubly-Robust AIPW Counterfactual 2-Strike Secondary Usage (2026 OOS) ---\n")
# Out-of-sample propensity from M4 (trained strictly on 2020-2025)
sec_cols <- setdiff(CANON_CLASSES, FASTBALLS)
e_hat_raw <- rowSums(P_m4[, sec_cols, drop = FALSE])

# Build 2-strike training (2020-2025) and OOS test (2026) datasets
tr_2s <- df[tr_va_idx, ] %>% filter(strikes == 2L)
te_2s_mask <- df$strikes[te_idx] == 2L
te_2s <- df[te_idx[te_2s_mask], ]
te_2s$e_hat <- pmin(pmax(e_hat_raw[te_2s_mask], 0.05), 0.95)
te_2s$A <- te_2s$is_secondary

# Causal pitcher historical whiff & RV rates from 2020-2025 (shrunk toward league mean)
lg_whiff_2s <- mean(tr_2s$is_whiff)
lg_rv_2s <- mean(tr_2s$delta_run_exp)
p_hist_2s <- tr_2s %>%
  group_by(pitcher) %>%
  summarise(
    p_n = n(),
    p_whiff_rate = (sum(is_whiff) + 50 * lg_whiff_2s) / (n() + 50),
    p_rv_rate = (sum(delta_run_exp) + 50 * lg_rv_2s) / (n() + 50),
    .groups = "drop"
  )

tr_2s <- tr_2s %>%
  left_join(p_hist_2s, by = "pitcher") %>%
  mutate(
    p_whiff_rate = coalesce(p_whiff_rate, lg_whiff_2s),
    p_rv_rate = coalesce(p_rv_rate, lg_rv_2s),
    prev_fb = as.integer(prev_pitch %in% FASTBALLS)
  )
te_2s <- te_2s %>%
  left_join(p_hist_2s, by = "pitcher") %>%
  mutate(
    p_whiff_rate = coalesce(p_whiff_rate, lg_whiff_2s),
    p_rv_rate = coalesce(p_rv_rate, lg_rv_2s),
    prev_fb = as.integer(prev_pitch %in% FASTBALLS)
  )

# Fit strictly out-of-sample outcome models mu_1(X) and mu_0(X) on 2020-2025
fit_mu <- function(y_col) {
  fml <- stats::as.formula(paste(y_col, "~ platoon + count + prev_fb + n_thruorder_pitcher + inning + p_whiff_rate + p_rv_rate"))
  m1 <- stats::lm(fml, data = tr_2s[tr_2s$is_secondary == 1L, ])
  m0 <- stats::lm(fml, data = tr_2s[tr_2s$is_secondary == 0L, ])
  list(
    mu1 = as.numeric(stats::predict(m1, newdata = te_2s)),
    mu0 = as.numeric(stats::predict(m0, newdata = te_2s))
  )
}

mu_whiff <- fit_mu("is_whiff")
mu_rv <- fit_mu("delta_run_exp")

# AIPW pseudo-outcomes psi_i
aipw_psi <- function(Y, A, e, mu1, mu0) {
  (mu1 - mu0) + (A * (Y - mu1)) / e - ((1 - A) * (Y - mu0)) / (1 - e)
}

te_2s$psi_whiff <- aipw_psi(te_2s$is_whiff, te_2s$A, te_2s$e_hat, mu_whiff$mu1, mu_whiff$mu0)
# Negative delta_run_exp favors pitcher; report pitcher RV/100 gain = -100 * delta_run_exp
te_2s$psi_rv100 <- -100 * aipw_psi(te_2s$delta_run_exp, te_2s$A, te_2s$e_hat, mu_rv$mu1, mu_rv$mu0)

boot_aipw_vec <- function(psi, dates, B = B_boot, seed = 2026067L) {
  u_d <- sort(unique(as.character(dates)))
  d_idx <- match(as.character(dates), u_d)
  s_d <- as.numeric(tapply(psi, d_idx, sum))
  n_d <- as.numeric(tabulate(d_idx, nbins = length(u_d)))
  k_d <- length(u_d)
  set.seed(seed)
  draws <- numeric(B)
  for (b in seq_len(B)) {
    samp <- sample.int(k_d, size = k_d, replace = TRUE)
    draws[b] <- sum(s_d[samp]) / sum(n_d[samp])
  }
  tibble(
    ate = mean(psi),
    se = stats::sd(draws),
    ci_lo = unname(stats::quantile(draws, 0.025)),
    ci_hi = unname(stats::quantile(draws, 0.975))
  )
}

strata <- c("ALL_2STRIKE", "0-2", "1-2", "2-2", "3-2")
aipw_rows <- lapply(seq_along(strata), function(i) {
  st <- strata[i]
  sub <- if (st == "ALL_2STRIKE") te_2s else te_2s[te_2s$count == st, ]
  bw <- boot_aipw_vec(sub$psi_whiff, sub$game_date, B = B_boot, seed = 2026070L + i)
  br <- boot_aipw_vec(sub$psi_rv100, sub$game_date, B = B_boot, seed = 2026080L + i)
  tibble(
    stratum = st,
    n_pitches = nrow(sub),
    obs_sec_rate = mean(sub$A),
    naive_whiff_diff = mean(sub$is_whiff[sub$A == 1L]) - mean(sub$is_whiff[sub$A == 0L]),
    aipw_whiff_ate = bw$ate,
    aipw_whiff_ci_lo = bw$ci_lo,
    aipw_whiff_ci_hi = bw$ci_hi,
    aipw_rv100_ate = br$ate,
    aipw_rv100_ci_lo = br$ci_lo,
    aipw_rv100_ci_hi = br$ci_hi
  )
})
aipw_tbl <- bind_rows(aipw_rows)
print(aipw_tbl)

# ------------------------------------------------------------------------------
# 7. Save Gold Parquet Outputs (only in --full mode or prefixed in --smoke)
# ------------------------------------------------------------------------------
suffix <- if (mode == "full") "" else "_smoke"
arrow::write_parquet(bench_tbl, file.path(out_dir, paste0("exp065_markov_benchmark", suffix, ".parquet")), compression = "zstd")
arrow::write_parquet(count_lift, file.path(out_dir, paste0("exp065_markov_count_lift", suffix, ".parquet")), compression = "zstd")
arrow::write_parquet(joint_bench, file.path(out_dir, paste0("exp065_joint16_benchmark", suffix, ".parquet")), compression = "zstd")
arrow::write_parquet(pitcher_pred, file.path(out_dir, paste0("exp065_pitcher_predictability", suffix, ".parquet")), compression = "zstd")
arrow::write_parquet(lme_vc_tbl, file.path(out_dir, paste0("exp065_lme4_variance_components", suffix, ".parquet")), compression = "zstd")
arrow::write_parquet(lme_se_tbl, file.path(out_dir, paste0("exp065_lme4_posterior_se", suffix, ".parquet")), compression = "zstd")
arrow::write_parquet(aipw_tbl, file.path(out_dir, paste0("exp065_aipw_two_strike", suffix, ".parquet")), compression = "zstd")

# ------------------------------------------------------------------------------
# 8. Generate 4-Asset Dark Cyber Figures (using mlbr_clean_plot -> compact .rds)
# ------------------------------------------------------------------------------
if (mode == "full") {
  cat("\n--- Generating 4-Asset Dark Cyber Figures ---\n")

  # Figure 1: Markov Model Ladder + Count-by-Count LogLoss Lift
  fig1_df <- bench_tbl %>%
    mutate(
      label = dplyr::recode(
        model,
        M0_League_Marginal = "M0: League Marginal",
        M1_League_Markov = "M1: League Markov",
        M2_Pitcher_Arsenal = "M2: Pitcher Arsenal",
        M3_Pitcher_Count_DM = "M3: Pitcher Count DM",
        M4_Hier_Markov_2024Fit = "M4: Hier Markov (2024 Fit)",
        M4_Hier_Markov_2025Fit = "M4: Hier Markov (2025 Fit)"
      ),
      label = factor(label, levels = rev(label)),
      is_best = model == "M4_Hier_Markov_2025Fit"
    )

  p1 <- mlbr_clean_plot(function(d) {
    ggplot2::ggplot(d, ggplot2::aes(x = label, y = logloss, fill = is_best)) +
      ggplot2::geom_col(width = 0.65, show.legend = FALSE) +
      ggplot2::geom_text(
        ggplot2::aes(label = sprintf("LL %.4f | Top-1 %.1f%% | Top-2 %.1f%%",
                                     logloss, top1_acc * 100, top2_acc * 100)),
        hjust = -0.05, color = "#e2e8f0", size = 3.5, family = "sans"
      ) +
      ggplot2::coord_flip(ylim = c(0, max(d$logloss) * 1.42)) +
      ggplot2::scale_fill_manual(values = c("FALSE" = "#38bdf8", "TRUE" = "#10b981")) +
      ggplot2::labs(
        title = "Locked 2026 Out-of-Sample Next-Pitch Prediction Ladder (10 Classes)",
        subtitle = "Hierarchical Arsenal-Modulated Dirichlet-Multinomial Markov Chain vs. Baselines",
        x = NULL, y = "Multi-Class Log-Loss (Lower is Better)"
      ) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        plot.background = ggplot2::element_rect(fill = "#090d16", color = NA),
        panel.background = ggplot2::element_rect(fill = "#111827", color = NA),
        panel.grid.major = ggplot2::element_line(color = "#1e293b"),
        panel.grid.minor = ggplot2::element_blank(),
        text = ggplot2::element_text(color = "#e2e8f0"),
        axis.text = ggplot2::element_text(color = "#cbd5e1"),
        plot.title = ggplot2::element_text(color = "#38bdf8", face = "bold"),
        plot.subtitle = ggplot2::element_text(color = "#94a3b8")
      )
  }, d = fig1_df)

  w1 <- plotly::plot_ly(
    fig1_df,
    x = ~logloss, y = ~label, type = "bar", orientation = "h",
    marker = list(color = ifelse(fig1_df$is_best, "#10b981", "#38bdf8")),
    text = ~sprintf("LL: %.4f<br>Brier: %.4f<br>Top-1: %.2f%%<br>Top-2: %.2f%%",
                    logloss, brier, top1_acc * 100, top2_acc * 100),
    hoverinfo = "text"
  ) %>%
    plotly::layout(
      title = list(text = "EXP-065: Locked 2026 Next-Pitch Markov Ladder", font = list(color = "#38bdf8")),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
      font = list(color = "#e2e8f0"),
      xaxis = list(title = "Multi-Class Log-Loss", gridcolor = "#1e293b"),
      yaxis = list(title = "", gridcolor = "#1e293b")
    )

  save_plot_assets(p1, "fig_65_markov_model_ladder", dir = fig_dir, data = fig1_df,
                   width = 11, height = 5.5, dpi = 300)
  htmlwidgets::saveWidget(w1, file.path(fig_dir, "fig_65_markov_model_ladder.html"), selfcontained = TRUE)
  file.copy(file.path(fig_dir, "fig_65_markov_model_ladder.png"),
            file.path(site_assets, "fig_65_markov_model_ladder.png"), overwrite = TRUE)

  # Figure 2: Crossed Variance Decomposition (2024-2026) & ABS Catcher Collapse
  fig2_df <- lme_vc_tbl %>%
    filter(component != "Residual", outcome %in% c("whiff_given_swing", "called_strike_given_shadow_take")) %>%
    mutate(
      icc_pct = icc * 100,
      outcome_label = ifelse(outcome == "whiff_given_swing",
                             "Whiff | Swing (Swinging Strikes)",
                             "Called Strike | Shadow Take (ABS Framing)"),
      component = factor(component, levels = c("pitcher", "batter", "catcher", "home_team"),
                         labels = c("Pitcher", "Batter", "Catcher", "Park")),
      season_f = factor(season)
    )

  p2 <- mlbr_clean_plot(function(d) {
    ggplot2::ggplot(d, ggplot2::aes(x = component, y = icc_pct, fill = season_f)) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.72), width = 0.65) +
      ggplot2::geom_text(
        ggplot2::aes(label = sprintf("%.2f%%", icc_pct)),
        position = ggplot2::position_dodge(width = 0.72),
        vjust = -0.35, color = "#e2e8f0", size = 3.0
      ) +
      ggplot2::facet_wrap(~outcome_label, scales = "free_y") +
      ggplot2::scale_fill_manual(values = c("2024" = "#38bdf8", "2025" = "#f59e0b", "2026" = "#f43f5e")) +
      ggplot2::labs(
        title = "Crossed REML Variance Decomposition (2024-2026): Pitcher, Batter, Catcher & Park",
        subtitle = "Intraclass Correlation Coefficient (ICC %) across full regular-season swings and takes",
        x = "Random Effect Component", y = "Share of Total Variance (ICC %)", fill = "Season"
      ) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        plot.background = ggplot2::element_rect(fill = "#090d16", color = NA),
        panel.background = ggplot2::element_rect(fill = "#111827", color = NA),
        panel.grid.major = ggplot2::element_line(color = "#1e293b"),
        panel.grid.minor = ggplot2::element_blank(),
        strip.background = ggplot2::element_rect(fill = "#1e293b", color = NA),
        strip.text = ggplot2::element_text(color = "#38bdf8", face = "bold"),
        text = ggplot2::element_text(color = "#e2e8f0"),
        axis.text = ggplot2::element_text(color = "#cbd5e1"),
        plot.title = ggplot2::element_text(color = "#38bdf8", face = "bold"),
        plot.subtitle = ggplot2::element_text(color = "#94a3b8")
      )
  }, d = fig2_df)

  w2 <- plotly::plot_ly(
    fig2_df %>% filter(outcome == "called_strike_given_shadow_take"),
    x = ~component, y = ~icc_pct, color = ~season_f,
    colors = c("#38bdf8", "#f59e0b", "#f43f5e"),
    type = "bar"
  ) %>%
    plotly::layout(
      barmode = "group",
      title = list(text = "EXP-065: Called Strike | Shadow Take ICC % (2024-2026 ABS Check)", font = list(color = "#38bdf8")),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
      font = list(color = "#e2e8f0"),
      xaxis = list(title = "Random Effect", gridcolor = "#1e293b"),
      yaxis = list(title = "ICC (%)", gridcolor = "#1e293b")
    )

  save_plot_assets(p2, "fig_65_lme4_variance_abs", dir = fig_dir, data = fig2_df,
                   width = 11, height = 5.5, dpi = 300)
  htmlwidgets::saveWidget(w2, file.path(fig_dir, "fig_65_lme4_variance_abs.html"), selfcontained = TRUE)
  file.copy(file.path(fig_dir, "fig_65_lme4_variance_abs.png"),
            file.path(site_assets, "fig_65_lme4_variance_abs.png"), overwrite = TRUE)

  # Figure 3: Doubly-Robust AIPW 2-Strike Secondary Pitch CATE by Count
  fig3_df <- aipw_tbl %>%
    mutate(
      stratum = factor(stratum, levels = c("ALL_2STRIKE", "0-2", "1-2", "2-2", "3-2"),
                       labels = c("All 2-Strike", "0-2", "1-2", "2-2", "3-2")),
      whiff_pp = aipw_whiff_ate * 100,
      whiff_lo = aipw_whiff_ci_lo * 100,
      whiff_hi = aipw_whiff_ci_hi * 100
    )

  p3 <- mlbr_clean_plot(function(d) {
    ggplot2::ggplot(d, ggplot2::aes(x = stratum, y = whiff_pp)) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8") +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = whiff_lo, ymax = whiff_hi),
                             width = 0.2, linewidth = 0.9, color = "#38bdf8") +
      ggplot2::geom_point(size = 4, color = "#10b981") +
      ggplot2::geom_text(
        ggplot2::aes(label = sprintf("%+.2f pp\n(RV %+.2f/100)", whiff_pp, aipw_rv100_ate)),
        vjust = -0.9, color = "#e2e8f0", size = 3.2
      ) +
      ggplot2::expand_limits(y = c(min(d$whiff_lo) - 0.5, max(d$whiff_hi) + 1.8)) +
      ggplot2::labs(
        title = "Doubly-Robust AIPW Counterfactual Effect: 2-Strike Secondary vs. Fastball (2026 OOS)",
        subtitle = "Out-of-sample Markov propensity e(X) + cross-season outcome models; 95% date-clustered bootstrap CIs",
        x = "2-Strike Count Stratum", y = "Causal Whiff Rate Lift (Percentage Points)"
      ) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        plot.background = ggplot2::element_rect(fill = "#090d16", color = NA),
        panel.background = ggplot2::element_rect(fill = "#111827", color = NA),
        panel.grid.major = ggplot2::element_line(color = "#1e293b"),
        panel.grid.minor = ggplot2::element_blank(),
        text = ggplot2::element_text(color = "#e2e8f0"),
        axis.text = ggplot2::element_text(color = "#cbd5e1"),
        plot.title = ggplot2::element_text(color = "#38bdf8", face = "bold"),
        plot.subtitle = ggplot2::element_text(color = "#94a3b8")
      )
  }, d = fig3_df)

  w3 <- plotly::plot_ly(
    fig3_df,
    x = ~stratum, y = ~whiff_pp, type = "scatter", mode = "markers",
    marker = list(size = 12, color = "#10b981"),
    error_y = list(
      type = "data", symmetric = FALSE,
      array = ~(whiff_hi - whiff_pp),
      arrayminus = ~(whiff_pp - whiff_lo),
      color = "#38bdf8"
    ),
    text = ~sprintf("Stratum: %s<br>Whiff ATE: %+.2f pp [%+.2f, %+.2f]<br>Pitcher RV/100 ATE: %+.2f [%+.2f, %+.2f]",
                    stratum, whiff_pp, whiff_lo, whiff_hi, aipw_rv100_ate, aipw_rv100_ci_lo, aipw_rv100_ci_hi),
    hoverinfo = "text"
  ) %>%
    plotly::layout(
      title = list(text = "EXP-065: AIPW 2-Strike Secondary Pitch Causal Lift (2026 OOS)", font = list(color = "#38bdf8")),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
      font = list(color = "#e2e8f0"),
      xaxis = list(title = "Count Stratum", gridcolor = "#1e293b"),
      yaxis = list(title = "Causal Whiff Rate Lift (pp)", gridcolor = "#1e293b")
    )

  save_plot_assets(p3, "fig_65_aipw_two_strike_counterfactual", dir = fig_dir, data = fig3_df,
                   width = 11, height = 5.5, dpi = 300)
  htmlwidgets::saveWidget(w3, file.path(fig_dir, "fig_65_aipw_two_strike_counterfactual.html"), selfcontained = TRUE)
  file.copy(file.path(fig_dir, "fig_65_aipw_two_strike_counterfactual.png"),
            file.path(site_assets, "fig_65_aipw_two_strike_counterfactual.png"), overwrite = TRUE)
}

elapsed <- (proc.time() - t0)[["elapsed"]]
cat(sprintf("\n=== EXP-065 [%s] COMPLETE in %.1f sec ===\n", toupper(mode), elapsed))
