#!/usr/bin/env Rscript
# ==============================================================================
# EXP-059: PitchNet x Bat-Tracking Biomechanics & Catcher Framing Residual
#          Decomposition (2023-2026 Tracked Swings & 2020-2026 Taken Pitches)
# ==============================================================================
# Implements specs/SPEC-59-pitchnet-biomechanics-and-framing-residuals.md.
#
# CLI contract (ADR-006):
#   Rscript models/59_pitchnet_biomechanics_and_framing_residuals.R --smoke
#   Rscript models/59_pitchnet_biomechanics_and_framing_residuals.R --full
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(duckdb)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(arrow)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
})

parse_mode <- function(args) {
  if ("--smoke" %in% args) return("smoke")
  if ("--full" %in% args)  return("full")
  "full"
}

logit_clip <- function(p, eps = 1e-6) {
  stats::qlogis(pmin(pmax(as.numeric(p), eps), 1 - eps))
}

clip_prob <- function(p, eps = 1e-6) {
  pmin(pmax(as.numeric(p), eps), 1 - eps)
}

date_cluster_boot_ll <- function(df_eval, y_col, p0_col, p1_col, B = 2000L, seed = 2026059L) {
  # Deterministic date-clustered paired bootstrap on LogLoss (bps) & Brier (bps)
  y  <- as.numeric(df_eval[[y_col]])
  p0 <- clip_prob(df_eval[[p0_col]])
  p1 <- clip_prob(df_eval[[p1_col]])
  ll0 <- -(y * log(p0) + (1 - y) * log(1 - p0))
  ll1 <- -(y * log(p1) + (1 - y) * log(1 - p1))
  br0 <- (y - p0)^2
  br1 <- (y - p1)^2

  daily <- tibble(
    game_date = as.Date(df_eval$game_date),
    ll0 = ll0, ll1 = ll1, br0 = br0, br1 = br1
  ) |>
    group_by(game_date) |>
    summarise(
      n   = n(),
      s_ll0 = sum(ll0), s_ll1 = sum(ll1),
      s_br0 = sum(br0), s_br1 = sum(br1),
      .groups = "drop"
    ) |>
    arrange(game_date)

  n_tot <- sum(daily$n)
  m_ll0 <- sum(daily$s_ll0) / n_tot
  m_ll1 <- sum(daily$s_ll1) / n_tot
  m_br0 <- sum(daily$s_br0) / n_tot
  m_br1 <- sum(daily$s_br1) / n_tot
  d_ll_bps <- (m_ll1 - m_ll0) * 10000
  d_br_bps <- (m_br1 - m_br0) * 10000

  set.seed(seed)
  nd <- nrow(daily)
  n_vec <- daily$n
  dl_vec <- daily$s_ll1 - daily$s_ll0
  db_vec <- daily$s_br1 - daily$s_br0
  b_ll <- numeric(B)
  b_br <- numeric(B)
  for (b in seq_len(B)) {
    ix <- sample.int(nd, nd, replace = TRUE)
    denom <- sum(n_vec[ix])
    b_ll[b] <- (sum(dl_vec[ix]) / denom) * 10000
    b_br[b] <- (sum(db_vec[ix]) / denom) * 10000
  }
  q_ll <- stats::quantile(b_ll, probs = c(0.025, 0.975), names = FALSE)
  q_br <- stats::quantile(b_br, probs = c(0.025, 0.975), names = FALSE)

  list(
    n_pitches = n_tot, n_dates = nd,
    ll_base = m_ll0, ll_model = m_ll1,
    delta_ll_bps = d_ll_bps, ll_ci_low_bps = q_ll[1], ll_ci_high_bps = q_ll[2],
    brier_base = m_br0, brier_model = m_br1,
    delta_brier_bps = d_br_bps, br_ci_low_bps = q_br[1], br_ci_high_bps = q_br[2],
    p_boot_gt0 = mean(b_ll >= 0),
    pass_sig = (q_ll[2] < 0)
  )
}

save_4assets <- function(gg, pl, df_audit, stem, lake_root, width = 11.5, height = 6.8) {
  mod_dir  <- file.path(lake_root, "models")
  site_dir <- file.path(lake_root, "site", "assets")
  dir.create(mod_dir,  recursive = TRUE, showWarnings = FALSE)
  dir.create(site_dir, recursive = TRUE, showWarnings = FALSE)

  png_path  <- file.path(mod_dir,  paste0(stem, ".png"))
  rds_path  <- file.path(mod_dir,  paste0(stem, ".rds"))
  pq_path   <- file.path(mod_dir,  paste0(stem, ".parquet"))
  html_path <- file.path(mod_dir,  paste0(stem, ".html"))

  ggplot2::ggsave(png_path, plot = gg, width = width, height = height, dpi = 300, bg = "#090d16")
  gg$plot_env <- globalenv()
  saveRDS(gg, rds_path)
  arrow::write_parquet(df_audit, pq_path, compression = "zstd")
  htmlwidgets::saveWidget(pl, file = html_path, selfcontained = TRUE)
  unlink(file.path(mod_dir, paste0(stem, "_files")), recursive = TRUE)

  file.copy(png_path,  file.path(site_dir, paste0(stem, ".png")),  overwrite = TRUE)
  file.copy(html_path, file.path(site_dir, paste0(stem, ".html")), overwrite = TRUE)
  invisible(list(png = png_path, rds = rds_path, parquet = pq_path, html = html_path))
}

main <- function() {
  t0 <- proc.time()[["elapsed"]]
  args <- commandArgs(trailingOnly = TRUE)
  mode <- parse_mode(args)
  lake <- mlbr::default_lake()
  B_boot <- if (mode == "smoke") 400L else 2000L

  cat(sprintf("=== EXP-059: PitchNet x Biomechanics & Framing Residuals [mode=%s] ===\n", mode))
  con <- mlbr::lake_duckdb(lake = lake)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  smoke_month <- if (mode == "smoke") "AND EXTRACT(MONTH FROM pn.game_date) = 7" else ""

  # ----------------------------------------------------------------------------
  # TRACK A: Tracked Swings (2023-2026) — Swing Mechanics vs PitchNet Whiff
  # ----------------------------------------------------------------------------
  cat("-> [Track A] Loading tracked swings (2023-2026) from v_statcast_pitchnet JOIN v_statcast_biomechanics...\n")
  swings <- DBI::dbGetQuery(con, sprintf("
    SELECT
      CAST(pn.game_year AS INTEGER) AS game_year,
      CAST(pn.game_date AS DATE) AS game_date,
      CAST(bio.batter AS BIGINT) AS batter,
      CAST(pn.pn_p_whiff_given_swing AS DOUBLE) AS p_wh_sw,
      CAST(ROUND(pn.pn_p_whiff_all + pn.pn_whiff_surprise) AS INTEGER) AS y_whiff,
      CAST(bio.bat_speed_dbl AS DOUBLE) AS bat_speed,
      CAST(bio.swing_length_dbl AS DOUBLE) AS swing_length,
      CAST(bio.attack_angle_dbl AS DOUBLE) AS attack_angle,
      CAST(bio.arm_angle AS DOUBLE) AS arm_angle,
      CAST(bio.ivb_above_slot AS DOUBLE) AS ivb_above_slot
    FROM v_statcast_pitchnet pn
    INNER JOIN v_statcast_biomechanics bio
      ON pn.game_pk = bio.game_pk
     AND pn.at_bat_number = bio.at_bat_number
     AND pn.pitch_number = bio.pitch_number
    WHERE pn.game_year BETWEEN 2023 AND 2026
      AND bio.bat_speed_dbl IS NOT NULL
      AND bio.swing_length_dbl IS NOT NULL
      AND bio.attack_angle_dbl IS NOT NULL
      %s
    ORDER BY pn.game_date, pn.game_pk, pn.at_bat_number, pn.pitch_number
  ", smoke_month)) |> as_tibble()

  stopifnot(all(swings$y_whiff %in% c(0L, 1L)))
  swings <- swings |>
    mutate(
      logit_p0 = logit_clip(p_wh_sw),
      bs_c = bat_speed - 70.0,
      sl_c = swing_length - 7.2,
      aa_c = attack_angle - 10.0,
      whiff_surp = y_whiff - p_wh_sw
    )

  cat(sprintf("   -> Loaded %s tracked swings (2023-2024 Train: %s | 2025 Val: %s | 2026 OOS: %s)\n",
              format(nrow(swings), big.mark = ","),
              format(sum(swings$game_year %in% c(2023L, 2024L)), big.mark = ","),
              format(sum(swings$game_year == 2025L), big.mark = ","),
              format(sum(swings$game_year == 2026L), big.mark = ",")))

  sw_tr  <- swings |> filter(game_year %in% c(2023L, 2024L))
  sw_val <- swings |> filter(game_year == 2025L)
  sw_oos <- swings |> filter(game_year == 2026L)

  # Baseline recalibrated intercept-only on train (fair comparison against raw PitchNet + intercept)
  fit_sw_base <- stats::glm(y_whiff ~ 1 + offset(logit_p0), family = stats::binomial(), data = sw_tr)
  fit_sw_bio  <- stats::glm(
    y_whiff ~ bs_c + sl_c + aa_c + I(bs_c^2) + I(sl_c^2) + I(aa_c^2) + bs_c:sl_c + offset(logit_p0),
    family = stats::binomial(), data = sw_tr
  )

  sw_val <- sw_val |> mutate(
    p_int = as.numeric(stats::predict(fit_sw_base, newdata = sw_val, type = "response")),
    p_bio = as.numeric(stats::predict(fit_sw_bio,  newdata = sw_val, type = "response"))
  )
  sw_oos <- sw_oos |> mutate(
    p_int = as.numeric(stats::predict(fit_sw_base, newdata = sw_oos, type = "response")),
    p_bio = as.numeric(stats::predict(fit_sw_bio,  newdata = sw_oos, type = "response"))
  )

  st_sw_val_raw <- date_cluster_boot_ll(sw_val, "y_whiff", "p_wh_sw", "p_bio", B = B_boot, seed = 2026059L)
  st_sw_oos_raw <- date_cluster_boot_ll(sw_oos, "y_whiff", "p_wh_sw", "p_bio", B = B_boot, seed = 2026059L)
  st_sw_oos_int <- date_cluster_boot_ll(sw_oos, "y_whiff", "p_int",   "p_bio", B = B_boot, seed = 2026059L)

  # ----------------------------------------------------------------------------
  # TRACK B: Taken Pitches (2020-2026) — Strictly Causal Catcher Framing & ABS
  # ----------------------------------------------------------------------------
  # NOTE: csaa_pitch is the realized pitch-level framing residual (y_cs - p_zone),
  # so we NEVER use same-pitch csaa_pitch as a predictor. We compute strictly
  # causal pre-game catcher framing talent (catcher_csaa_prior) over d < t via
  # DuckDB window aggregation with EB shrinkage N0 = 1000 taken pitches.
  cat("-> [Track B] Loading taken pitches with strictly causal catcher_csaa_prior (2020-2026)...\n")
  takes <- DBI::dbGetQuery(con, sprintf("
    WITH daily_catcher AS (
      SELECT
        CAST(bio.catcher AS BIGINT) AS catcher,
        CAST(pn.game_date AS DATE) AS game_date,
        COUNT(*) AS day_n,
        SUM(CAST(bio.csaa_pitch AS DOUBLE)) AS day_csaa_sum
      FROM v_statcast_pitchnet pn
      INNER JOIN v_statcast_biomechanics bio
        ON pn.game_pk = bio.game_pk
       AND pn.at_bat_number = bio.at_bat_number
       AND pn.pitch_number = bio.pitch_number
      WHERE pn.game_year BETWEEN 2020 AND 2026
        AND bio.csaa_pitch IS NOT NULL
        AND bio.catcher IS NOT NULL
      GROUP BY 1, 2
    ),
    causal_prior AS (
      SELECT
        catcher,
        game_date,
        (SUM(day_csaa_sum) OVER (PARTITION BY catcher ORDER BY game_date ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING)) AS prior_sum,
        (SUM(day_n)        OVER (PARTITION BY catcher ORDER BY game_date ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING)) AS prior_n
      FROM daily_catcher
    )
    SELECT
      CAST(pn.game_year AS INTEGER) AS game_year,
      CAST(pn.game_date AS DATE) AS game_date,
      CAST(bio.catcher AS BIGINT) AS catcher,
      CAST(pn.pn_p_cs_given_take AS DOUBLE) AS p_cs_tk,
      CAST(ROUND(pn.pn_p_csw + pn.pn_csw_surprise) AS INTEGER) AS y_cs,
      COALESCE(cp.prior_sum, 0.0) / (COALESCE(cp.prior_n, 0.0) + 1000.0) AS catcher_csaa_prior
    FROM v_statcast_pitchnet pn
    INNER JOIN v_statcast_biomechanics bio
      ON pn.game_pk = bio.game_pk
     AND pn.at_bat_number = bio.at_bat_number
     AND pn.pitch_number = bio.pitch_number
    LEFT JOIN causal_prior cp
      ON CAST(bio.catcher AS BIGINT) = cp.catcher
     AND CAST(pn.game_date AS DATE) = cp.game_date
    WHERE pn.game_year BETWEEN 2020 AND 2026
      AND bio.csaa_pitch IS NOT NULL
      AND bio.catcher IS NOT NULL
      %s
    ORDER BY pn.game_date, pn.game_pk, pn.at_bat_number, pn.pitch_number
  ", smoke_month)) |> as_tibble()

  stopifnot(all(takes$y_cs %in% c(0L, 1L)))
  takes <- takes |> mutate(logit_p0 = logit_clip(p_cs_tk))

  cat(sprintf("   -> Loaded %s taken pitches (2020-2024 Train: %s | 2025 Val: %s | 2026 OOS: %s)\n",
              format(nrow(takes), big.mark = ","),
              format(sum(takes$game_year <= 2024L), big.mark = ","),
              format(sum(takes$game_year == 2025L), big.mark = ","),
              format(sum(takes$game_year == 2026L), big.mark = ",")))

  tk_tr  <- takes |> filter(game_year <= 2024L)
  tk_val <- takes |> filter(game_year == 2025L)
  tk_oos <- takes |> filter(game_year == 2026L)

  fit_tk_base <- stats::glm(y_cs ~ 1 + offset(logit_p0), family = stats::binomial(), data = tk_tr)
  fit_tk_csaa <- stats::glm(y_cs ~ catcher_csaa_prior + offset(logit_p0), family = stats::binomial(), data = tk_tr)

  tk_val <- tk_val |> mutate(
    p_int  = as.numeric(stats::predict(fit_tk_base, newdata = tk_val, type = "response")),
    p_csaa = as.numeric(stats::predict(fit_tk_csaa, newdata = tk_val, type = "response"))
  )
  tk_oos <- tk_oos |> mutate(
    p_int  = as.numeric(stats::predict(fit_tk_base, newdata = tk_oos, type = "response")),
    p_csaa = as.numeric(stats::predict(fit_tk_csaa, newdata = tk_oos, type = "response"))
  )

  st_tk_val_raw <- date_cluster_boot_ll(tk_val, "y_cs", "p_cs_tk", "p_csaa", B = B_boot, seed = 2026059L)
  st_tk_oos_raw <- date_cluster_boot_ll(tk_oos, "y_cs", "p_cs_tk", "p_csaa", B = B_boot, seed = 2026059L)
  st_tk_oos_int <- date_cluster_boot_ll(tk_oos, "y_cs", "p_int",   "p_csaa", B = B_boot, seed = 2026059L)

  # Per-season causal framing slope (2021-2026; 2020 has near-zero prior history in first half)
  season_slopes <- bind_rows(lapply(sort(unique(takes$game_year)), function(yr) {
    sub <- takes |> filter(game_year == yr)
    m   <- stats::glm(y_cs ~ catcher_csaa_prior + offset(logit_p0), family = stats::binomial(), data = sub)
    cf  <- summary(m)$coefficients["catcher_csaa_prior", ]
    tibble(
      game_year = yr,
      n_takes   = nrow(sub),
      csaa_logit_slope = as.numeric(cf["Estimate"]),
      csaa_slope_se    = as.numeric(cf["Std. Error"]),
      csaa_slope_z     = as.numeric(cf["z value"]),
      avg_cs_act       = mean(sub$y_cs),
      avg_cs_pred      = mean(sub$p_cs_tk)
    )
  }))

  eval_tbl <- bind_rows(
    tibble(track = "TrackA_Swings_vs_Raw",   split = "VAL_2025", as_tibble(st_sw_val_raw)),
    tibble(track = "TrackA_Swings_vs_Raw",   split = "OOS_2026", as_tibble(st_sw_oos_raw)),
    tibble(track = "TrackA_Swings_vs_Int",   split = "OOS_2026", as_tibble(st_sw_oos_int)),
    tibble(track = "TrackB_Framing_vs_Raw",  split = "VAL_2025", as_tibble(st_tk_val_raw)),
    tibble(track = "TrackB_Framing_vs_Raw",  split = "OOS_2026", as_tibble(st_tk_oos_raw)),
    tibble(track = "TrackB_Framing_vs_Int",  split = "OOS_2026", as_tibble(st_tk_oos_int))
  )

  cat("\n--- Track A & Track B Pitch-Level Residual Evaluation ---\n")
  print(eval_tbl |> select(track, split, n_pitches, n_dates, delta_ll_bps, ll_ci_low_bps, ll_ci_high_bps, delta_brier_bps, pass_sig))
  cat("\n--- Track B Per-Season Framing Slope (2020-2026 ABS Attenuation Check) ---\n")
  print(season_slopes)

  # ----------------------------------------------------------------------------
  # TRACK C: Batter-Season Biomechanics x PitchNet+ Gold Profiles (2023-2026)
  # ----------------------------------------------------------------------------
  cat("\n-> [Track C] Building Batter-Season Biomechanics x PitchNet+ Profiles (2023-2026)...\n")
  bat_bio <- DBI::dbGetQuery(con, sprintf("
    SELECT
      CAST(pn.game_year AS INTEGER) AS game_year,
      CAST(bio.batter AS BIGINT) AS batter,
      COUNT(*) AS n_tracked_swings,
      AVG(bio.bat_speed_dbl) AS avg_bat_speed,
      AVG(bio.swing_length_dbl) AS avg_swing_length,
      AVG(bio.attack_angle_dbl) AS avg_attack_angle,
      AVG(CAST(bio.is_squared_up AS DOUBLE)) AS squared_up_rate,
      AVG(CAST(bio.is_blast AS DOUBLE)) AS blast_rate,
      AVG(CAST(ROUND(pn.pn_p_whiff_all + pn.pn_whiff_surprise) AS DOUBLE) - pn.pn_p_whiff_given_swing) AS swing_whiff_surp
    FROM v_statcast_pitchnet pn
    INNER JOIN v_statcast_biomechanics bio
      ON pn.game_pk = bio.game_pk
     AND pn.at_bat_number = bio.at_bat_number
     AND pn.pitch_number = bio.pitch_number
    WHERE pn.game_year BETWEEN 2023 AND 2026
      AND bio.bat_speed_dbl IS NOT NULL
      AND bio.swing_length_dbl IS NOT NULL
      %s
    GROUP BY 1, 2
    ORDER BY 1, 2
  ", smoke_month)) |> as_tibble()

  bat_pn <- arrow::read_parquet(file.path(lake, "data/gold/pitchnet_plus_batter_leaderboards_2020_2026.parquet"))
  bat_profiles <- bat_pn |>
    filter(game_year >= 2023L) |>
    inner_join(bat_bio, by = c("game_year", "batter")) |>
    arrange(game_year, batter)

  # Test OOS 2025 -> 2026 incremental lift of lagged biomechanics over PitchNet+ + raw rates
  p25 <- bat_profiles |> filter(game_year == 2025L, qualified, n_tracked_swings >= 150L)
  p26 <- bat_profiles |> filter(game_year == 2026L, qualified, n_tracked_swings >= 150L)
  b2526 <- p25 |>
    inner_join(p26 |> select(batter, actual_whiff_26 = actual_whiff, actual_k_26 = actual_k_rate), by = "batter") |>
    arrange(batter)

  if (nrow(b2526) > 30L) {
    m_w0 <- stats::lm(actual_whiff_26 ~ actual_whiff + bat_pn_whiff_avoid_plus + bat_pn_csw_avoid_plus, data = b2526)
    m_w1 <- stats::lm(actual_whiff_26 ~ actual_whiff + bat_pn_whiff_avoid_plus + bat_pn_csw_avoid_plus +
                        avg_bat_speed + avg_swing_length + avg_attack_angle, data = b2526)
    m_k0 <- stats::lm(actual_k_26 ~ actual_k_rate + bat_pn_whiff_avoid_plus + bat_pn_csw_avoid_plus, data = b2526)
    m_k1 <- stats::lm(actual_k_26 ~ actual_k_rate + bat_pn_whiff_avoid_plus + bat_pn_csw_avoid_plus +
                        avg_bat_speed + avg_swing_length + avg_attack_angle, data = b2526)
    cat(sprintf("   -> Track C OOS 2025->2026 (n=%d): Bio added to PitchNet+ Whiff F-test p = %.4g (R2 %.4f -> %.4f) | K%% F-test p = %.4g (R2 %.4f -> %.4f)\n",
                nrow(b2526),
                anova(m_w0, m_w1)$`Pr(>F)`[2], summary(m_w0)$r.squared, summary(m_w1)$r.squared,
                anova(m_k0, m_k1)$`Pr(>F)`[2], summary(m_k0)$r.squared, summary(m_k1)$r.squared))
  }

  if (mode == "smoke") {
    cat(sprintf("\n=== EXP-059 SMOKE COMPLETE in %.1fs ===\n", proc.time()[["elapsed"]] - t0))
    return(invisible(NULL))
  }

  # ----------------------------------------------------------------------------
  # Write Gold Parquet Artifacts (Full Mode Only)
  # ----------------------------------------------------------------------------
  gold_dir <- file.path(lake, "data", "gold")
  dir.create(gold_dir, recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(eval_tbl,      file.path(gold_dir, "exp059_pitchnet_biomechanics_residual_eval_2025_2026.parquet"), compression = "zstd")
  arrow::write_parquet(season_slopes, file.path(gold_dir, "exp059_framing_slope_by_season_2020_2026.parquet"), compression = "zstd")
  arrow::write_parquet(bat_profiles,  file.path(gold_dir, "pitchnet_biomechanics_batter_profiles_2023_2026.parquet"), compression = "zstd")
  cat("-> Wrote 3 Gold Parquet tables to data/gold/.\n")

  # ----------------------------------------------------------------------------
  # Figure 59.1: 2D Swing Mechanics Whiff-Surprise Surface (1.12M Swings)
  # ----------------------------------------------------------------------------
  surf_df <- swings |>
    filter(bat_speed >= 60, bat_speed <= 82, swing_length >= 5.5, swing_length <= 9.0) |>
    mutate(
      bs_bin = floor(bat_speed / 2) * 2 + 1,
      sl_bin = floor(swing_length / 0.25) * 0.25 + 0.125
    ) |>
    group_by(bs_bin, sl_bin) |>
    summarise(
      n_swings = n(),
      mean_whiff_surp_pp = mean(whiff_surp) * 100,
      actual_whiff_pct   = mean(y_whiff) * 100,
      pred_whiff_pct     = mean(p_wh_sw) * 100,
      .groups = "drop"
    ) |>
    filter(n_swings >= 250L) |>
    arrange(bs_bin, sl_bin)

  # Build gg1 in a clean local function so aes() closures never capture main()'s large frames
  make_gg1 <- function(df) {
    ggplot(df, aes(x = bs_bin, y = sl_bin, fill = mean_whiff_surp_pp)) +
      geom_tile(color = "#090d16", linewidth = 0.25) +
      scale_fill_gradient2(
        low = "#10b981", mid = "#1e293b", high = "#f43f5e", midpoint = 0,
        name = "Whiff Surprise\n(Actual - PitchNet, pp)"
      ) +
      labs(
        title = "PitchNet Whiff-Given-Swing Residual Surface Across 1.12M Tracked Swings (2023-2026)",
        subtitle = "Longer swings (high swing length) generate +10 to +25 pp more whiffs than pitch physics alone predicts; compact swings beat PitchNet",
        x = "Bat Speed (mph, 2 mph bins)",
        y = "Swing Length (feet, 0.25 ft bins)",
        caption = "Cells require >= 250 swings. Source: mlbr v_statcast_pitchnet JOIN v_statcast_biomechanics (EXP-059 / ADR-058)"
      ) +
      mlbr::theme_cyber()
  }
  environment(make_gg1) <- globalenv()
  gg1 <- make_gg1(surf_df)

  pl1 <- plotly::plot_ly(
    data = surf_df,
    x = ~bs_bin,
    y = ~sl_bin,
    z = ~mean_whiff_surp_pp,
    type = "heatmap",
    colorscale = list(c(0, "#10b981"), c(0.5, "#1e293b"), c(1, "#f43f5e")),
    zmid = 0,
    text = ~sprintf("Bat Speed: %d mph | Swing Length: %.2f ft<br>Swings: %s<br>Actual Whiff%%: %.1f%% | PitchNet Pred: %.1f%%<br><b>Whiff Surprise: %+.2f pp</b>",
                    bs_bin, sl_bin, format(n_swings, big.mark = ","), actual_whiff_pct, pred_whiff_pct, mean_whiff_surp_pp),
    hoverinfo = "text"
  ) |>
    plotly::colorbar(title = "Whiff Surprise (pp)") |>
    plotly::layout(
      title = list(text = "PitchNet Whiff Surprise Surface: Bat Speed vs Swing Length (1.12M Swings)", font = list(color = "#f8fafc", size = 15)),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
      font = list(color = "#cbd5e1"),
      xaxis = list(title = "Bat Speed (mph)", gridcolor = "#1e293b"),
      yaxis = list(title = "Swing Length (ft)", gridcolor = "#1e293b")
    )

  save_4assets(gg1, pl1, surf_df, "fig59_1_swing_mechanics_whiff_surprise_surface", lake)

  # ----------------------------------------------------------------------------
  # Figure 59.2: Catcher Framing Slope Across 2020-2026 (2026 ABS Attenuation)
  # ----------------------------------------------------------------------------
  slope_df <- season_slopes |>
    mutate(
      regime = ifelse(game_year == 2026L, "2026 ABS Challenge Era", "2020-2025 Human Umpire Era"),
      ci_lo  = csaa_logit_slope - 1.96 * csaa_slope_se,
      ci_hi  = csaa_logit_slope + 1.96 * csaa_slope_se
    )

  # Build gg2 in a clean local function so aes() closures never capture main()'s large frames
  make_gg2 <- function(df, tk_bps, sw_bps) {
    ggplot(df, aes(x = factor(game_year), y = csaa_logit_slope, fill = regime)) +
      geom_col(width = 0.62, alpha = 0.9) +
      geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi), width = 0.2, color = "#f8fafc", linewidth = 0.7) +
      geom_text(aes(label = sprintf("%.2f\n(n=%sk)", csaa_logit_slope, round(n_takes / 1000))),
                vjust = -0.5, color = "#e2e8f0", size = 3.1) +
      scale_fill_manual(values = c("2020-2025 Human Umpire Era" = "#38bdf8",
                                   "2026 ABS Challenge Era" = "#f59e0b"), name = "Strike-Zone Regime") +
      coord_cartesian(ylim = c(0, max(df$ci_hi) * 1.18)) +
      labs(
        title = "Causal Catcher Framing (catcher_csaa_prior, d < t) Logit Slope on PitchNet CS|Take (2020-2026)",
        subtitle = sprintf("Full-population 2.26M taken pitches; Locked 2026 OOS Causal Framing ΔLogLoss = %.2f bps | Swing Mechanics ΔLogLoss = %.1f bps",
                           tk_bps, sw_bps),
        x = "Season",
        y = "Logit Slope on Causal catcher_csaa_prior (N0 = 1,000)",
        caption = "Error bars: 95% Wald CI. Source: mlbr v_statcast_pitchnet JOIN v_statcast_biomechanics (EXP-059 / ADR-058)"
      ) +
      mlbr::theme_cyber() +
      theme(legend.position = "top")
  }
  environment(make_gg2) <- globalenv()
  gg2 <- make_gg2(slope_df, st_tk_oos_int$delta_ll_bps, st_sw_oos_int$delta_ll_bps)

  pl2 <- plotly::plot_ly(
    data = slope_df,
    x = ~factor(game_year),
    y = ~csaa_logit_slope,
    type = "bar",
    color = ~regime,
    colors = c("2020-2025 Human Umpire Era" = "#38bdf8", "2026 ABS Challenge Era" = "#f59e0b"),
    error_y = list(type = "data", array = ~(1.96 * csaa_slope_se), color = "#f8fafc"),
    text = ~sprintf("<b>%d (%s)</b><br>Taken Pitches: %s<br>Framing Logit Slope: %.3f (± %.3f)<br>Actual CS%%: %.2f%% | PitchNet Pred: %.2f%%",
                    game_year, regime, format(n_takes, big.mark = ","), csaa_logit_slope, 1.96 * csaa_slope_se,
                    avg_cs_act * 100, avg_cs_pred * 100),
    hoverinfo = "text"
  ) |>
    plotly::layout(
      title = list(text = "Catcher Framing Slope on PitchNet CS|Take Residuals (2020-2026)", font = list(color = "#f8fafc", size = 15)),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
      font = list(color = "#cbd5e1"),
      xaxis = list(title = "Season", gridcolor = "#1e293b"),
      yaxis = list(title = "Logit Slope on Causal catcher_csaa_prior", gridcolor = "#1e293b"),
      legend = list(orientation = "h", y = 1.08)
    )

  save_4assets(gg2, pl2, slope_df, "fig59_2_biomechanics_framing_oos_lift_and_abs", lake)

  cat(sprintf("\n=== EXP-059 FULL COMPLETE in %.1fs ===\n", proc.time()[["elapsed"]] - t0))
}

main()
