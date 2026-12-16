#!/usr/bin/env Rscript
# models/83_ssw_non_magnus_physics.R
# EXP-083: Seam-Shifted Wake (SSW) Non-Magnus Physics Residuals (4.52M Hawk-Eye Pitches, 2020-2026)
# Grounded in Smith et al. (2024), Issakhanian (2025), Healey (2021), Watts & Ferrer (1987).
#
# Usage:
#   Rscript models/83_ssw_non_magnus_physics.R --smoke
#   Rscript models/83_ssw_non_magnus_physics.R --full

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(dplyr)
  library(tidyr)
  library(tibble)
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
train_sample_sql <- if (is_smoke) "USING SAMPLE 10 PERCENT (bernoulli, 83)" else ""
set.seed(2026083L)

lake <- mlbr::default_lake()
repo <- normalizePath(".", mustWork = TRUE)
out_proc <- file.path(lake, "data", "processed")
out_mod  <- file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

cat(sprintf("=== EXP-083 Seam-Shifted Wake Non-Magnus Physics [%s mode | n_boot=%d] ===\n", mode_label, n_boot))

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")
DBI::dbExecute(con, "SET threads = 8;")

# -----------------------------------------------------------------------------
# 1. Verify Statcast spin_axis vs Movement Angle Convention on 4-Seam Fastballs
# -----------------------------------------------------------------------------
cat("[1/6] Verifying Hawk-Eye spin_axis vs movement-angle clock convention...\n")
conv_check <- DBI::dbGetQuery(con, "
  WITH ff AS (
    SELECT
      spin_axis,
      pfx_x,
      pfx_z,
      MOD(DEGREES(ATAN2(-pfx_x, pfx_z)) + 180.0 + 360.0, 360.0) AS theta_mov_a,
      MOD(DEGREES(ATAN2(pfx_x, pfx_z)) + 180.0 + 360.0, 360.0) AS theta_mov_b
    FROM v_statcast
    WHERE game_type = 'R' AND game_year = 2024
      AND pitch_type = 'FF'
      AND spin_axis IS NOT NULL AND pfx_x IS NOT NULL AND pfx_z IS NOT NULL
  )
  SELECT
    MEDIAN(ABS(MOD(theta_mov_a - spin_axis + 540.0, 360.0) - 180.0)) AS med_err_a,
    MEDIAN(ABS(MOD(theta_mov_b - spin_axis + 540.0, 360.0) - 180.0)) AS med_err_b
  FROM ff
")
print(conv_check)
use_neg_x <- conv_check$med_err_a <= conv_check$med_err_b
atan_expr <- if (use_neg_x) "ATAN2(-pfx_x, pfx_z)" else "ATAN2(pfx_x, pfx_z)"
cat(sprintf("    Selected movement-angle formula: %s (median 4-seam FF error = %.2f deg)\n",
            atan_expr, min(conv_check$med_err_a, conv_check$med_err_b)))

# -----------------------------------------------------------------------------
# 2. Full-Population SSW Summary by Pitch Type & Pitcher YoY Stickiness (2020-2026)
# -----------------------------------------------------------------------------
cat("[2/6] Computing full-population SSW non-Magnus break by pitch type & YoY stickiness...\n")
ssw_by_pt <- DBI::dbGetQuery(con, sprintf("
  WITH p AS (
    SELECT
      game_year, pitch_type,
      (MOD(MOD(DEGREES(%s) + 180.0 + 360.0, 360.0) - spin_axis + 540.0, 360.0) - 180.0) AS ssw_deg,
      12.0 * SQRT(pfx_x * pfx_x + pfx_z * pfx_z) *
        SIN(RADIANS(MOD(MOD(DEGREES(%s) + 180.0 + 360.0, 360.0) - spin_axis + 540.0, 360.0) - 180.0)) AS ssw_in
    FROM v_statcast
    WHERE game_type = 'R' AND game_year BETWEEN 2020 AND 2026
      AND spin_axis IS NOT NULL AND pfx_x IS NOT NULL AND pfx_z IS NOT NULL
      AND pitch_type IN ('FF','SI','FC','SL','ST','CU','CH','FS')
  )
  SELECT
    pitch_type,
    COUNT(*) AS n_pitches,
    AVG(ABS(ssw_deg)) AS mean_abs_ssw_deg,
    AVG(ABS(ssw_in)) AS mean_abs_ssw_in,
    AVG(ssw_in) AS mean_signed_ssw_in
  FROM p
  GROUP BY pitch_type
  ORDER BY mean_abs_ssw_in DESC
", atan_expr, atan_expr)) |> as_tibble()
print(ssw_by_pt)

pitcher_ssw <- DBI::dbGetQuery(con, sprintf("
  WITH p AS (
    SELECT
      game_year, pitcher,
      ABS(12.0 * SQRT(pfx_x * pfx_x + pfx_z * pfx_z) *
        SIN(RADIANS(MOD(MOD(DEGREES(%s) + 180.0 + 360.0, 360.0) - spin_axis + 540.0, 360.0) - 180.0))) AS abs_ssw_in,
      ABS(MOD(MOD(DEGREES(%s) + 180.0 + 360.0, 360.0) - spin_axis + 540.0, 360.0) - 180.0) AS abs_ssw_deg
    FROM v_statcast
    WHERE game_type = 'R' AND game_year BETWEEN 2020 AND 2026
      AND spin_axis IS NOT NULL AND pfx_x IS NOT NULL AND pfx_z IS NOT NULL
      AND pitch_type IN ('FF','SI','FC','SL','ST','CU','CH','FS')
  )
  SELECT game_year, pitcher, COUNT(*) AS n_pitches,
         AVG(abs_ssw_in) AS mean_abs_ssw_in,
         AVG(abs_ssw_deg) AS mean_abs_ssw_deg
  FROM p
  GROUP BY game_year, pitcher
  HAVING COUNT(*) >= 500
", atan_expr, atan_expr)) |> as_tibble()

yoy_ssw <- pitcher_ssw |>
  mutate(next_year = game_year + 1L) |>
  inner_join(pitcher_ssw |> select(pitcher, game_year, next_in = mean_abs_ssw_in, next_deg = mean_abs_ssw_deg),
             by = c("pitcher", "next_year" = "game_year"))
r_yoy_ssw_in  <- stats::cor(yoy_ssw$mean_abs_ssw_in,  yoy_ssw$next_in)
r_yoy_ssw_deg <- stats::cor(yoy_ssw$mean_abs_ssw_deg, yoy_ssw$next_deg)
# Compute de-confounded residualized SSW YoY stickiness (controlling for |pfx|, pitch_type, p_throws)
ssw_resid_yoy <- DBI::dbGetQuery(con, sprintf("
  WITH p AS (
    SELECT
      game_year, pitcher, pitch_type, p_throws,
      SQRT(pfx_x * pfx_x + pfx_z * pfx_z) AS tot_mov_ft,
      ABS(12.0 * SQRT(pfx_x * pfx_x + pfx_z * pfx_z) *
        SIN(RADIANS(MOD(MOD(DEGREES(%s) + 180.0 + 360.0, 360.0) - spin_axis + 540.0, 360.0) - 180.0))) AS abs_ssw_in
    FROM v_statcast
    WHERE game_type = 'R' AND game_year BETWEEN 2020 AND 2026
      AND spin_axis IS NOT NULL AND pfx_x IS NOT NULL AND pfx_z IS NOT NULL
      AND pitch_type IN ('FF','SI','FC','SL','ST','CU','CH','FS')
  ),
  pt_mu AS (
    SELECT pitch_type, p_throws, AVG(abs_ssw_in) AS mu_ssw, AVG(tot_mov_ft) AS mu_mov
    FROM p WHERE game_year BETWEEN 2020 AND 2024
    GROUP BY pitch_type, p_throws
  ),
  resid AS (
    SELECT p.game_year, p.pitcher,
           (p.abs_ssw_in - m.mu_ssw) - 3.0 * (p.tot_mov_ft - m.mu_mov) AS ssw_resid_in
    FROM p JOIN pt_mu m ON p.pitch_type = m.pitch_type AND p.p_throws = m.p_throws
  )
  SELECT game_year, pitcher, COUNT(*) AS n_p, AVG(ssw_resid_in) AS mean_ssw_resid_in
  FROM resid
  GROUP BY game_year, pitcher
  HAVING COUNT(*) >= 500
", atan_expr)) |> as_tibble()

yoy_resid <- ssw_resid_yoy |>
  mutate(next_year = game_year + 1L) |>
  inner_join(ssw_resid_yoy |> select(pitcher, game_year, next_resid = mean_ssw_resid_in),
             by = c("pitcher", "next_year" = "game_year"))
r_yoy_ssw_resid <- stats::cor(yoy_resid$mean_ssw_resid_in, yoy_resid$next_resid)
cat(sprintf("    Pitcher YoY SSW stickiness: raw abs_ssw_in r = %.3f | de-confounded ssw_resid_in r = %.3f | abs_ssw_deg r = %.3f (n = %d pairs)\n",
            r_yoy_ssw_in, r_yoy_ssw_resid, r_yoy_ssw_deg, nrow(yoy_ssw)))

# -----------------------------------------------------------------------------
# 3. Load Strictly Chronological Train (2020-2024) & Locked 2026 Test Pitches
# -----------------------------------------------------------------------------
cat("[3/6] Loading 2020-2024 train and locked 2026 test pitch datasets...\n")
build_pitch_query <- function(yr_clause, sample_clause = "") {
  sprintf("
    SELECT
      game_year, pitcher, pitch_type, p_throws, stand, balls, strikes,
      release_speed, pfx_x, pfx_z, release_spin_rate, release_extension,
      (MOD(MOD(DEGREES(%s) + 180.0 + 360.0, 360.0) - spin_axis + 540.0, 360.0) - 180.0) AS ssw_deg,
      12.0 * SQRT(pfx_x * pfx_x + pfx_z * pfx_z) *
        SIN(RADIANS(MOD(MOD(DEGREES(%s) + 180.0 + 360.0, 360.0) - spin_axis + 540.0, 360.0) - 180.0)) AS ssw_in,
      CASE WHEN description IN ('swinging_strike','swinging_strike_blocked','foul','foul_tip','hit_into_play','foul_bunt','missed_bunt','bunt_foul_tip') THEN 1 ELSE 0 END AS is_swing,
      CASE WHEN description IN ('swinging_strike','swinging_strike_blocked','foul_tip','missed_bunt') THEN 1 ELSE 0 END AS is_whiff,
      CASE WHEN description = 'hit_into_play' AND bb_type IS NOT NULL THEN 1 ELSE 0 END AS is_bip,
      CASE WHEN description = 'hit_into_play' AND bb_type = 'ground_ball' THEN 1 ELSE 0 END AS is_gb,
      delta_run_exp
    FROM v_statcast
    WHERE game_type = 'R'
      AND %s
      AND spin_axis IS NOT NULL AND pfx_x IS NOT NULL AND pfx_z IS NOT NULL
      AND release_speed IS NOT NULL AND release_spin_rate IS NOT NULL AND release_extension IS NOT NULL
      AND balls BETWEEN 0 AND 3 AND strikes BETWEEN 0 AND 2
      AND pitch_type IN ('FF','SI','FC','SL','ST','CU','CH','FS')
      AND delta_run_exp IS NOT NULL
      %s
  ", atan_expr, atan_expr, yr_clause, sample_clause)
}

tr_df <- DBI::dbGetQuery(con, build_pitch_query("game_year BETWEEN 2020 AND 2024", train_sample_sql)) |>
  as_tibble() |>
  mutate(
    abs_ssw_deg = abs(ssw_deg),
    abs_ssw_in  = abs(ssw_in),
    pitch_type = factor(pitch_type),
    p_throws   = factor(p_throws),
    stand      = factor(stand)
  )

te_df <- DBI::dbGetQuery(con, build_pitch_query("game_year = 2026")) |>
  as_tibble() |>
  mutate(
    abs_ssw_deg = abs(ssw_deg),
    abs_ssw_in  = abs(ssw_in),
    pitch_type = factor(pitch_type, levels = levels(tr_df$pitch_type)),
    p_throws   = factor(p_throws, levels = levels(tr_df$p_throws)),
    stand      = factor(stand, levels = levels(tr_df$stand))
  )
cat(sprintf("    Train (2020-2024): %s pitches | Locked 2026 Test: %s pitches (%d pitchers)\n",
            format(nrow(tr_df), big.mark = ","), format(nrow(te_df), big.mark = ","), n_distinct(te_df$pitcher)))

# -----------------------------------------------------------------------------
# 4. Fit Magnus-Only (M0) vs +SSW Physics (M1) & Pitcher-Clustered 4,000-Rep Boot
# -----------------------------------------------------------------------------
cat("[4/6] Fitting M0 (Magnus) vs M1 (+SSW Non-Magnus) & running pitcher-clustered bootstrap...\n")
rhs_m0 <- "release_speed + pfx_x + pfx_z + release_spin_rate + release_extension + pitch_type + p_throws + stand + balls + strikes"
rhs_m1 <- paste(rhs_m0, "+ abs_ssw_deg + ssw_in + abs_ssw_in + pitch_type:abs_ssw_in")

boot_pitcher_delta <- function(loss0, loss1, pitchers, is_rmse = FALSE, n_b = n_boot) {
  by_p <- split(seq_along(pitchers), pitchers)
  n_p <- length(by_p)
  s0 <- vapply(by_p, function(ii) sum(loss0[ii]), numeric(1L))
  s1 <- vapply(by_p, function(ii) sum(loss1[ii]), numeric(1L))
  nn <- vapply(by_p, length, integer(1L))
  if (is_rmse) {
    m0_val <- sqrt(sum(s0) / sum(nn))
    m1_val <- sqrt(sum(s1) / sum(nn))
    delta_bps <- 10000.0 * (m1_val - m0_val) / m0_val
    boots <- replicate(n_b, {
      idx <- sample.int(n_p, n_p, replace = TRUE)
      r0 <- sqrt(sum(s0[idx]) / sum(nn[idx]))
      r1 <- sqrt(sum(s1[idx]) / sum(nn[idx]))
      10000.0 * (r1 - r0) / r0
    })
  } else {
    m0_val <- sum(s0) / sum(nn)
    m1_val <- sum(s1) / sum(nn)
    delta_bps <- 10000.0 * (m1_val - m0_val)
    boots <- replicate(n_b, {
      idx <- sample.int(n_p, n_p, replace = TRUE)
      10000.0 * (sum(s1[idx]) - sum(s0[idx])) / sum(nn[idx])
    })
  }
  tibble(
    n_test = length(pitchers),
    n_pitchers = n_p,
    metric_m0 = m0_val,
    metric_m1 = m1_val,
    delta_bps = delta_bps,
    ci_lo_bps = unname(stats::quantile(boots, 0.025)),
    ci_hi_bps = unname(stats::quantile(boots, 0.975)),
    p_improve = mean(boots < 0)
  )
}

ll_fn <- function(p, y) {
  pc <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  -(y * log(pc) + (1 - y) * log(1 - pc))
}

# Target 1: Ground-Ball | BIP
tr_bip <- tr_df |> filter(is_bip == 1L)
te_bip <- te_df |> filter(is_bip == 1L)
gb_m0 <- stats::glm(stats::as.formula(paste("is_gb ~", rhs_m0)), data = tr_bip, family = stats::binomial())
gb_m1 <- stats::glm(stats::as.formula(paste("is_gb ~", rhs_m1)), data = tr_bip, family = stats::binomial())
res_gb <- boot_pitcher_delta(
  ll_fn(stats::predict(gb_m0, newdata = te_bip, type = "response"), te_bip$is_gb),
  ll_fn(stats::predict(gb_m1, newdata = te_bip, type = "response"), te_bip$is_gb),
  te_bip$pitcher, is_rmse = FALSE
) |> mutate(target = "Ground-Ball | BIP (LogLoss)", .before = 1)

# Target 2: Whiff | Swing
tr_sw <- tr_df |> filter(is_swing == 1L)
te_sw <- te_df |> filter(is_swing == 1L)
wh_m0 <- stats::glm(stats::as.formula(paste("is_whiff ~", rhs_m0)), data = tr_sw, family = stats::binomial())
wh_m1 <- stats::glm(stats::as.formula(paste("is_whiff ~", rhs_m1)), data = tr_sw, family = stats::binomial())
res_wh <- boot_pitcher_delta(
  ll_fn(stats::predict(wh_m0, newdata = te_sw, type = "response"), te_sw$is_whiff),
  ll_fn(stats::predict(wh_m1, newdata = te_sw, type = "response"), te_sw$is_whiff),
  te_sw$pitcher, is_rmse = FALSE
) |> mutate(target = "Whiff | Swing (LogLoss)", .before = 1)

# Target 3: Pitch Run Value (delta_run_exp)
rv_m0 <- stats::lm(stats::as.formula(paste("delta_run_exp ~", rhs_m0)), data = tr_df)
rv_m1 <- stats::lm(stats::as.formula(paste("delta_run_exp ~", rhs_m1)), data = tr_df)
res_rv <- boot_pitcher_delta(
  (te_df$delta_run_exp - stats::predict(rv_m0, newdata = te_df))^2,
  (te_df$delta_run_exp - stats::predict(rv_m1, newdata = te_df))^2,
  te_df$pitcher, is_rmse = TRUE
) |> mutate(target = "Run Value (RMSE rel bps)", .before = 1)

oos_tbl <- bind_rows(res_gb, res_wh, res_rv)
print(oos_tbl)

# Attach Chadwick names for 2026 Top SSW Leaders
chad <- DBI::dbGetQuery(con, "SELECT key_mlbam AS pitcher, name_first || ' ' || name_last AS player_name FROM v_chadwick_register WHERE key_mlbam IS NOT NULL") |>
  distinct(pitcher, .keep_all = TRUE)
ssw_leaders_2026 <- pitcher_ssw |>
  filter(game_year == 2026L, n_pitches >= 1000L) |>
  left_join(chad, by = "pitcher") |>
  arrange(desc(mean_abs_ssw_in))

cat("\n=== Top 5 2026 SSW Non-Magnus Break Leaders (>= 1,000 pitches) ===\n")
print(ssw_leaders_2026 |> slice_head(n = 5))

# Save Gold ZSTD Parquets
arrow::write_parquet(oos_tbl,          file.path(out_proc, "exp083_ssw_oos_2026.parquet"),          compression = "zstd")
arrow::write_parquet(ssw_by_pt,        file.path(out_proc, "exp083_ssw_by_pitch_type.parquet"),     compression = "zstd")
arrow::write_parquet(ssw_leaders_2026, file.path(out_proc, "exp083_ssw_leaders_2026.parquet"),      compression = "zstd")

# -----------------------------------------------------------------------------
# 5. Generate 3 Dark Cyber 4-Asset Figures (.png, .rds, .parquet, .html)
# -----------------------------------------------------------------------------
cat("[5/6] Generating 3 Dark Cyber 4-asset figures...\n")
theme_cyber <- function() {
  theme_minimal(base_family = "sans") +
    theme(
      plot.background   = element_rect(fill = "#090d16", color = NA),
      panel.background  = element_rect(fill = "#111827", color = NA),
      panel.grid.major  = element_line(color = "#1e293b", linewidth = 0.4),
      panel.grid.minor  = element_blank(),
      text              = element_text(color = "#e2e8f0"),
      axis.text         = element_text(color = "#94a3b8"),
      plot.title        = element_text(color = "#38bdf8", face = "bold", size = 14),
      plot.subtitle     = element_text(color = "#cbd5e1", size = 10),
      legend.background = element_rect(fill = "#111827", color = NA),
      legend.text       = element_text(color = "#e2e8f0")
    )
}

save_4asset <- function(stem, gg, df, pl) {
  ggsave(file.path(out_mod, paste0(stem, ".png")), gg, width = 9.5, height = 5.6, dpi = 300, bg = "#090d16")
  saveRDS(gg, file.path(out_mod, paste0(stem, ".rds")))
  arrow::write_parquet(df, file.path(out_mod, paste0(stem, ".parquet")), compression = "zstd")
  htmlwidgets::saveWidget(pl, file.path(out_mod, paste0(stem, ".html")), selfcontained = TRUE)
}

# Fig 1: Mean Absolute Non-Magnus SSW Break (inches) by Pitch Type
gg1 <- ggplot(ssw_by_pt, aes(x = reorder(pitch_type, mean_abs_ssw_in), y = mean_abs_ssw_in, fill = mean_abs_ssw_deg)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = sprintf("%.2f in (%.1f°)", mean_abs_ssw_in, mean_abs_ssw_deg)),
            hjust = -0.1, color = "#e2e8f0", fontface = "bold", size = 3.5) +
  coord_flip() +
  scale_fill_gradient(low = "#38bdf8", high = "#f43f5e", name = "Axis Dev (°)") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(
    title = "EXP-083: Seam-Shifted Wake Non-Magnus Break by Pitch Type (2020-2026)",
    subtitle = "Mean |M_perp| (inches perpendicular to Magnus vector) across 4.52M Hawk-Eye pitches",
    x = "Pitch Type", y = "Mean |Non-Magnus SSW Break| (inches)"
  ) +
  theme_cyber()

pl1 <- plotly::plot_ly(
  ssw_by_pt, x = ~mean_abs_ssw_in, y = ~pitch_type, type = "bar", orientation = "h",
  marker = list(color = "#38bdf8"),
  text = ~sprintf("%.2f in | %.1f deg | n=%s", mean_abs_ssw_in, mean_abs_ssw_deg, format(n_pitches, big.mark = ",")),
  textposition = "outside"
) |>
  plotly::layout(
    title = list(text = "EXP-083: Non-Magnus SSW Break by Pitch Type", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Mean |Non-Magnus Break| (in)", gridcolor = "#1e293b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4asset("fig_83_ssw_by_pitch_type", gg1, ssw_by_pt, pl1)

# Fig 2: Locked 2026 OOS Delta (M1 +SSW vs M0 Magnus-Only)
gg2 <- ggplot(oos_tbl, aes(x = target, y = delta_bps, fill = delta_bps < 0)) +
  geom_hline(yintercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_col(width = 0.5, show.legend = FALSE) +
  geom_errorbar(aes(ymin = ci_lo_bps, ymax = ci_hi_bps), width = 0.16, color = "#e2e8f0", linewidth = 0.9) +
  geom_text(aes(label = sprintf("%+.2f bps\nP(imp)=%.3f", delta_bps, p_improve)),
            vjust = ifelse(oos_tbl$delta_bps < 0, 1.35, -0.4),
            color = "#e2e8f0", fontface = "bold", size = 3.6) +
  scale_fill_manual(values = c("TRUE" = "#10b981", "FALSE" = "#f43f5e")) +
  labs(
    title = "EXP-083: Locked 2026 OOS Improvement (+SSW Non-Magnus vs. Magnus-Only)",
    subtitle = sprintf("Negative = M1 (+SSW) beats M0 Magnus Stuff baseline (%d-rep pitcher-clustered 95%% CI)", n_boot),
    x = NULL, y = "OOS Loss Delta (bps, negative = better)"
  ) +
  theme_cyber()

pl2 <- plotly::plot_ly(
  oos_tbl, x = ~target, y = ~delta_bps, type = "bar",
  marker = list(color = ifelse(oos_tbl$delta_bps < 0, "#10b981", "#f43f5e")),
  error_y = list(type = "data", symmetric = FALSE,
                 array = oos_tbl$ci_hi_bps - oos_tbl$delta_bps,
                 arrayminus = oos_tbl$delta_bps - oos_tbl$ci_lo_bps, color = "#e2e8f0"),
  text = ~sprintf("%s<br>Delta: %+.2f bps [%.2f, %.2f]<br>P(improve)=%.3f",
                  target, delta_bps, ci_lo_bps, ci_hi_bps, p_improve),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-083: Locked 2026 OOS Delta (+SSW vs Magnus)", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "", gridcolor = "#1e293b"),
    yaxis = list(title = "OOS Loss Delta (bps)", gridcolor = "#1e293b")
  )
save_4asset("fig_83_ssw_oos_2026_delta", gg2, oos_tbl, pl2)

# Fig 3: Pitcher-Level YoY Stickiness of SSW Non-Magnus Break
gg3 <- ggplot(yoy_ssw, aes(x = mean_abs_ssw_in, y = next_in)) +
  geom_abline(slope = 1, intercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_point(color = "#38bdf8", alpha = 0.45, size = 1.8) +
  geom_smooth(method = "lm", color = "#10b981", se = FALSE, linewidth = 1.1) +
  labs(
    title = sprintf("EXP-083: Pitcher YoY Stickiness of Seam-Shifted Wake Break (r = %.3f)", r_yoy_ssw_in),
    subtitle = sprintf("Season y vs. y+1 mean |non-Magnus break| (inches, n = %d qualified pitcher-year pairs >= 500 pitches)", nrow(yoy_ssw)),
    x = "Season y Mean |SSW Break| (inches)", y = "Season y+1 Mean |SSW Break| (inches)"
  ) +
  theme_cyber()

pl3 <- plotly::plot_ly(
  yoy_ssw, x = ~mean_abs_ssw_in, y = ~next_in, type = "scatter", mode = "markers",
  marker = list(color = "#38bdf8", opacity = 0.5, size = 5),
  text = ~sprintf("Year %d->%d<br>y: %.2f in | y+1: %.2f in", game_year, next_year, mean_abs_ssw_in, next_in),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = sprintf("EXP-083: SSW Break YoY Stickiness (r=%.3f)", r_yoy_ssw_in), font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Season y |SSW Break| (in)", gridcolor = "#1e293b"),
    yaxis = list(title = "Season y+1 |SSW Break| (in)", gridcolor = "#1e293b")
  )
save_4asset("fig_83_ssw_yoy_stickiness", gg3, yoy_ssw, pl3)

summary_obj <- list(
  mode = mode_label,
  clock_convention = atan_expr,
  ff_median_axis_err_deg = min(conv_check$med_err_a, conv_check$med_err_b),
  yoy_r_ssw_in = r_yoy_ssw_in,
  yoy_r_ssw_resid = r_yoy_ssw_resid,
  yoy_r_ssw_deg = r_yoy_ssw_deg,
  n_yoy_pairs = nrow(yoy_ssw),
  ssw_by_pitch_type = ssw_by_pt,
  oos_2026 = oos_tbl,
  top5_2026 = ssw_leaders_2026 |> slice_head(n = 5)
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp083_summary.json"), auto_unbox = TRUE, pretty = TRUE)
cat("\n=== EXP-083 COMPLETE ===\n")
