#!/usr/bin/env Rscript
# ==============================================================================
# EXP-060: Unified Multi-Modal Level 2 Projection Ensemble
#          (Marcel + Age + PitchNet+ + Biomechanics + Tunneling) & 2027 Projections
# ==============================================================================
# Implements specs/SPEC-60-unified-level2-multimodal-ensemble-and-2027-projections.md.
#
# CLI contract (ADR-006):
#   Rscript models/60_unified_level2_multimodal_ensemble.R --smoke
#   Rscript models/60_unified_level2_multimodal_ensemble.R --full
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

build_marcel_preds <- function(df, id_col, num_col, den_col, n0, target_years = NULL) {
  lg_by_yr <- df |>
    group_by(game_year) |>
    summarise(lg_rate = sum(.data[[num_col]], na.rm = TRUE) / sum(.data[[den_col]], na.rm = TRUE),
              .groups = "drop")

  base <- df |>
    select(all_of(c(id_col, "game_year", num_col, den_col))) |>
    rename(pid = all_of(id_col), num = all_of(num_col), den = all_of(den_col))

  l1 <- base |> mutate(target_year = game_year + 1L) |> select(pid, target_year, n1 = num, d1 = den)
  l2 <- base |> mutate(target_year = game_year + 2L) |> select(pid, target_year, n2 = num, d2 = den)
  l3 <- base |> mutate(target_year = game_year + 3L) |> select(pid, target_year, n3 = num, d3 = den)

  if (is.null(target_years)) {
    skel <- df |> select(all_of(c(id_col, "game_year"))) |> rename(pid = all_of(id_col), target_year = game_year)
  } else {
    skel <- target_years |> rename(pid = all_of(id_col), target_year = game_year)
  }

  out <- skel |>
    left_join(l1, by = c("pid", "target_year")) |>
    left_join(l2, by = c("pid", "target_year")) |>
    left_join(l3, by = c("pid", "target_year")) |>
    left_join(lg_by_yr |> mutate(target_year = game_year + 1L) |> select(target_year, lg_prev = lg_rate),
              by = "target_year") |>
    mutate(
      n1 = coalesce(n1, 0), d1 = coalesce(d1, 0),
      n2 = coalesce(n2, 0), d2 = coalesce(d2, 0),
      n3 = coalesce(n3, 0), d3 = coalesce(d3, 0),
      w_num = 5 * n1 + 4 * n2 + 3 * n3,
      w_den = 5 * d1 + 4 * d2 + 3 * d3,
      marcel_pred = (w_num + n0 * lg_prev) / (w_den + n0)
    )
  out$marcel_pred
}

fit_ridge <- function(df_tr, y_col, x_cols, lambda) {
  X_raw <- as.matrix(df_tr[, x_cols, drop = FALSE])
  meds  <- apply(X_raw, 2, function(v) stats::median(v[is.finite(v)]))
  meds[!is.finite(meds)] <- 0
  for (j in seq_len(ncol(X_raw))) {
    bad <- !is.finite(X_raw[, j])
    if (any(bad)) X_raw[bad, j] <- meds[j]
  }
  mu <- colMeans(X_raw)
  sdv <- apply(X_raw, 2, stats::sd)
  sdv[!is.finite(sdv) | sdv < 1e-8] <- 1.0
  Z <- scale(X_raw, center = mu, scale = sdv)
  y <- as.numeric(df_tr[[y_col]])
  y_bar <- mean(y)
  yc <- y - y_bar

  p <- ncol(Z)
  beta <- as.numeric(solve(crossprod(Z) + diag(lambda, p), crossprod(Z, yc)))
  list(x_cols = x_cols, meds = meds, mu = mu, sdv = sdv, y_bar = y_bar, beta = beta, lambda = lambda)
}

predict_ridge <- function(mod, df_new) {
  X_raw <- as.matrix(df_new[, mod$x_cols, drop = FALSE])
  for (j in seq_len(ncol(X_raw))) {
    bad <- !is.finite(X_raw[, j])
    if (any(bad)) X_raw[bad, j] <- mod$meds[j]
  }
  Z <- scale(X_raw, center = mod$mu, scale = mod$sdv)
  as.numeric(mod$y_bar + Z %*% mod$beta)
}

paired_rmse_boot <- function(y, p0, p1, B = 2000L, seed = 2026060L) {
  set.seed(seed)
  n <- length(y)
  e0 <- (y - p0)^2
  e1 <- (y - p1)^2
  rmse0 <- sqrt(mean(e0))
  rmse1 <- sqrt(mean(e1))
  d_obs <- rmse1 - rmse0
  r2_0  <- 1 - sum(e0) / sum((y - mean(y))^2)
  r2_1  <- 1 - sum(e1) / sum((y - mean(y))^2)
  boots <- numeric(B)
  for (b in seq_len(B)) {
    ix <- sample.int(n, n, replace = TRUE)
    boots[b] <- sqrt(mean(e1[ix])) - sqrt(mean(e0[ix]))
  }
  qs <- stats::quantile(boots, probs = c(0.025, 0.975), names = FALSE)
  list(
    n = n, rmse_m0 = rmse0, rmse_m1 = rmse1, delta_rmse = d_obs,
    pct_rmse_imp = -100 * d_obs / rmse0,
    ci_low = qs[1], ci_high = qs[2], p_boot_gt0 = mean(boots >= 0),
    r2_m0 = r2_0, r2_m1 = r2_1, pass_sig = (qs[2] < 0)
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

  cat(sprintf("=== EXP-060: Unified Multi-Modal Level 2 Ensemble & 2027 Projections [mode=%s] ===\n", mode))
  con <- mlbr::lake_duckdb(lake = lake)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  # ----------------------------------------------------------------------------
  # 1. Load Full-Population Pitcher Feature Panel (2020-2026)
  #    PitchNet+ + Arm-Slot Biomechanics + Pitch Tunneling + Age
  # ----------------------------------------------------------------------------
  cat("-> [1/4] Building Pitcher Multimodal Panel (PitchNet + Biomechanics + Tunneling + Age, 2020-2026)...\n")
  pit_df <- DBI::dbGetQuery(con, "
    WITH base AS (
      SELECT
        CAST(pn.game_year AS INTEGER) AS game_year,
        CAST(pn.pitcher AS BIGINT) AS pitcher,
        COUNT(*) AS n_pitches,
        SUM(CASE WHEN sc.events IS NOT NULL THEN 1 ELSE 0 END) AS n_pa,
        SUM(CASE WHEN sc.events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS n_k,
        SUM(pn.pn_p_csw + pn.pn_csw_surprise) AS sum_actual_csw,
        SUM(pn.pn_p_whiff_all + pn.pn_whiff_surprise) AS sum_actual_whiff,
        AVG(pn.pn_p_csw) AS pn_csw_mean,
        AVG(pn.pn_p_whiff_all) AS pn_whiff_mean,
        AVG(pn.pn_p_csw + pn.pn_csw_surprise) AS actual_csw,
        AVG(pn.pn_p_whiff_all + pn.pn_whiff_surprise) AS actual_whiff,
        AVG(pn.pn_csw_surprise) AS pn_exec_raw,
        AVG(bio.ivb_above_slot) AS avg_ivb_above_slot,
        AVG(bio.arm_angle) AS avg_arm_angle,
        AVG(tun.break_to_tunnel_ratio) AS avg_break_to_tunnel,
        AVG(tun.tunnel_dist_in) AS avg_tunnel_dist_in,
        AVG(ABS(tun.delta_velo_mph)) AS avg_delta_velo_mph,
        AVG(CAST(tun.is_chase AS DOUBLE)) AS chase_rate
      FROM v_statcast_pitchnet pn
      INNER JOIN v_statcast sc
        ON pn.game_pk = sc.game_pk AND pn.at_bat_number = sc.at_bat_number AND pn.pitch_number = sc.pitch_number
      LEFT JOIN v_statcast_biomechanics bio
        ON pn.game_pk = bio.game_pk AND pn.at_bat_number = bio.at_bat_number AND pn.pitch_number = bio.pitch_number
      LEFT JOIN v_statcast_tunneling tun
        ON pn.game_pk = tun.game_pk AND pn.at_bat_number = tun.at_bat_number AND pn.pitch_number = tun.pitch_number
      WHERE pn.game_year BETWEEN 2020 AND 2026
      GROUP BY 1, 2
    ),
    reg AS (
      SELECT
        CAST(key_mlbam AS BIGINT) AS pitcher,
        ANY_VALUE(TRIM(COALESCE(name_first, '') || ' ' || COALESCE(name_last, ''))) AS player_name,
        ANY_VALUE(CAST(birth_year AS INTEGER)) AS birth_year
      FROM v_chadwick_register
      WHERE key_mlbam IS NOT NULL
      GROUP BY 1
    )
    SELECT
      b.*,
      COALESCE(r.player_name, 'MLBAM_' || CAST(b.pitcher AS VARCHAR)) AS player_name,
      r.birth_year
    FROM base b
    LEFT JOIN reg r ON b.pitcher = r.pitcher
    ORDER BY b.game_year, b.pitcher
  ") |> as_tibble() |>
    mutate(
      actual_k_rate = ifelse(n_pa > 0, n_k / n_pa, NA_real_),
      qualified     = (n_pitches >= 500L & n_pa >= 100L),
      age           = ifelse(!is.na(birth_year), game_year - birth_year, 28),
      age_c         = age - 28,
      age_over_29   = pmax(0, age - 29)
    )

  pit_norms <- pit_df |> filter(qualified) |> group_by(game_year) |>
    summarise(mu_csw = mean(pn_csw_mean), sd_csw = sd(pn_csw_mean),
              mu_wh  = mean(pn_whiff_mean), sd_wh = sd(pn_whiff_mean),
              mu_ex  = mean(pn_exec_raw), sd_ex = sd(pn_exec_raw), .groups = "drop")

  pit_df <- pit_df |> left_join(pit_norms, by = "game_year") |>
    mutate(
      pn_csw_plus   = 100 + 10 * (pn_csw_mean - mu_csw) / sd_csw,
      pn_whiff_plus = 100 + 10 * (pn_whiff_mean - mu_wh) / sd_wh,
      pn_exec_plus  = 100 + 10 * (pn_exec_raw - mu_ex) / sd_ex
    ) |> select(-mu_csw, -sd_csw, -mu_wh, -sd_wh, -mu_ex, -sd_ex)

  # ----------------------------------------------------------------------------
  # 2. Load Full-Population Batter Multimodal Panel (2020-2026)
  #    PitchNet+ + Bat-Tracking Biomechanics (2023-2026) + Age
  # ----------------------------------------------------------------------------
  cat("-> [2/4] Building Batter Multimodal Panel (PitchNet+ + Bat-Tracking Biomechanics + Age)...\n")
  bat_lb  <- arrow::read_parquet(file.path(lake, "data/gold/pitchnet_plus_batter_leaderboards_2020_2026.parquet"))
  bat_bio <- arrow::read_parquet(file.path(lake, "data/gold/pitchnet_biomechanics_batter_profiles_2023_2026.parquet")) |>
    select(game_year, batter, n_tracked_swings, avg_bat_speed, avg_swing_length,
           avg_attack_angle, squared_up_rate, blast_rate)
  reg_bat <- DBI::dbGetQuery(con, "
    SELECT CAST(key_mlbam AS BIGINT) AS batter, ANY_VALUE(CAST(birth_year AS INTEGER)) AS birth_year
    FROM v_chadwick_register WHERE key_mlbam IS NOT NULL GROUP BY 1
  ") |> as_tibble()

  bat_df <- bat_lb |>
    left_join(bat_bio, by = c("game_year", "batter")) |>
    left_join(reg_bat, by = "batter") |>
    mutate(
      age         = ifelse(!is.na(birth_year), game_year - birth_year, 28),
      age_c       = age - 28,
      age_over_29 = pmax(0, age - 29)
    ) |>
    arrange(game_year, batter)

  # ----------------------------------------------------------------------------
  # 3. Strictly Chronological Ensemble Benchmark (M0 vs M1 vs M2 vs M3)
  # ----------------------------------------------------------------------------
  cat("-> [3/4] Running Strictly Chronological Multimodal Benchmark (Val 2025 -> Locked 2026 OOS)...\n")

  run_multimodal_task <- function(df_all, id_col, role_label, target_label,
                                  y_col, num_col, den_col, pn_cols, multi_cols,
                                  n0_grid, train_years, require_bio = FALSE) {
    lag_all_cols <- unique(c(pn_cols, multi_cols))
    lag1 <- df_all |>
      mutate(target_year = game_year + 1L) |>
      select(all_of(c(id_col, "target_year", "qualified", lag_all_cols,
                      if (require_bio) "n_tracked_swings" else character(0)))) |>
      rename(prev_qualified = qualified) |>
      rename_with(~ paste0("lag1_", .x), all_of(lag_all_cols))
    if (require_bio) lag1 <- lag1 |> rename(prev_tracked_swings = n_tracked_swings)

    # 1. Tune expanded Marcel N0 strictly on 2025 Validation
    best_n0 <- n0_grid[1]
    best_val_rmse <- Inf
    for (n0 in n0_grid) {
      mp <- build_marcel_preds(df_all, id_col, num_col, den_col, n0 = n0)
      tmp <- df_all |>
        mutate(marcel_pred = mp) |>
        inner_join(lag1, by = setNames(c(id_col, "target_year"), c(id_col, "game_year"))) |>
        filter(game_year == 2025L, qualified, prev_qualified, is.finite(marcel_pred), is.finite(.data[[y_col]]))
      if (require_bio) tmp <- tmp |> filter(!is.na(prev_tracked_swings), prev_tracked_swings >= 150L)
      vr <- sqrt(mean((tmp[[y_col]] - tmp$marcel_pred)^2))
      if (is.finite(vr) && vr < best_val_rmse) { best_val_rmse <- vr; best_n0 <- n0 }
    }

    mp_best <- build_marcel_preds(df_all, id_col, num_col, den_col, n0 = best_n0)
    full_ds <- df_all |>
      mutate(marcel_pred = mp_best) |>
      inner_join(lag1, by = setNames(c(id_col, "target_year"), c(id_col, "game_year"))) |>
      filter(qualified, prev_qualified, is.finite(marcel_pred), is.finite(.data[[y_col]]))
    if (require_bio) full_ds <- full_ds |> filter(!is.na(prev_tracked_swings), prev_tracked_swings >= 150L)

    tr_df  <- full_ds |> filter(game_year %in% train_years) |> arrange(.data[[id_col]], game_year)
    val_df <- full_ds |> filter(game_year == 2025L) |> arrange(.data[[id_col]], game_year)
    oos_df <- full_ds |> filter(game_year == 2026L) |> arrange(.data[[id_col]], game_year)

    # M1: Marcel + PitchNet+ OLS
    lag_pn <- paste0("lag1_", pn_cols)
    fml_m1 <- stats::as.formula(paste(y_col, "~ marcel_pred +", paste(lag_pn, collapse = " + ")))
    fit_m1 <- stats::lm(fml_m1, data = tr_df)
    val_p1 <- as.numeric(stats::predict(fit_m1, newdata = val_df))
    oos_p1 <- as.numeric(stats::predict(fit_m1, newdata = oos_df))

    # M2: Unified Multimodal Ridge (lambda tuned strictly on 2025 Val)
    x_multi <- c("marcel_pred", "age_c", "age_over_29", paste0("lag1_", lag_all_cols))
    lam_grid <- c(0.1, 1, 5, 15, 50, 150, 500)
    best_lam <- lam_grid[1]
    best_m2_val <- Inf
    best_fit_m2 <- NULL
    for (lam in lam_grid) {
      fm <- fit_ridge(tr_df, y_col, x_multi, lambda = lam)
      vp <- predict_ridge(fm, val_df)
      vr <- sqrt(mean((val_df[[y_col]] - vp)^2))
      if (is.finite(vr) && vr < best_m2_val) {
        best_m2_val <- vr; best_lam <- lam; best_fit_m2 <- fm
      }
    }
    val_p2 <- predict_ridge(best_fit_m2, val_df)
    oos_p2 <- predict_ridge(best_fit_m2, oos_df)

    # M3: Convex Ensemble w*M1 + (1-w)*M2 tuned strictly on 2025 Val
    w_grid <- c(0.0, 0.25, 0.50, 0.75, 1.0)
    best_w <- 0.5
    best_m3_val <- Inf
    for (w in w_grid) {
      vp3 <- w * val_p1 + (1 - w) * val_p2
      vr  <- sqrt(mean((val_df[[y_col]] - vp3)^2))
      if (is.finite(vr) && vr < best_m3_val) { best_m3_val <- vr; best_w <- w }
    }
    val_p3 <- best_w * val_p1 + (1 - best_w) * val_p2
    oos_p3 <- best_w * oos_p1 + (1 - best_w) * oos_p2

    mk_row <- function(split_name, df_sp, p0, pm, model_name) {
      st <- paired_rmse_boot(df_sp[[y_col]], p0, pm, B = B_boot, seed = 2026060L)
      tibble(
        role = role_label, target = target_label, split = split_name, model = model_name,
        n_players = st$n, marcel_n0 = best_n0, ridge_lambda = best_lam, ens_w_m1 = best_w,
        rmse_m0 = st$rmse_m0, rmse_model = st$rmse_m1, delta_rmse = st$delta_rmse,
        pct_rmse_imp = st$pct_rmse_imp, ci_low = st$ci_low, ci_high = st$ci_high,
        p_boot_gt0 = st$p_boot_gt0, r2_m0 = st$r2_m0, r2_model = st$r2_m1, pass_sig = st$pass_sig
      )
    }

    summary_rows <- bind_rows(
      mk_row("VAL_2025", val_df, val_df$marcel_pred, val_p1, "M1_Marcel_PitchNet"),
      mk_row("VAL_2025", val_df, val_df$marcel_pred, val_p2, "M2_Unified_Ridge"),
      mk_row("VAL_2025", val_df, val_df$marcel_pred, val_p3, "M3_Convex_Ensemble"),
      mk_row("OOS_2026", oos_df, oos_df$marcel_pred, oos_p1, "M1_Marcel_PitchNet"),
      mk_row("OOS_2026", oos_df, oos_df$marcel_pred, oos_p2, "M2_Unified_Ridge"),
      mk_row("OOS_2026", oos_df, oos_df$marcel_pred, oos_p3, "M3_Convex_Ensemble")
    )

    # Generate 2027 Pre-Season Projections for all 2026 Qualified Players
    # Refit frozen best_lam on all available historical targets up to 2026 (strictly causal for 2027!)
    tr_2027 <- full_ds |> filter(game_year %in% c(train_years, 2025L, 2026L))
    fit_m1_27 <- stats::lm(fml_m1, data = tr_2027)
    fit_m2_27 <- fit_ridge(tr_2027, y_col, x_multi, lambda = best_lam)

    base_26 <- df_all |> filter(game_year == 2026L, qualified)
    if (require_bio) base_26 <- base_26 |> filter(!is.na(n_tracked_swings), n_tracked_swings >= 150L)

    skel_27 <- base_26 |> transmute(!!id_col := .data[[id_col]], game_year = 2027L)
    mp_27   <- build_marcel_preds(df_all, id_col, num_col, den_col, n0 = best_n0, target_years = skel_27)

    df_27 <- base_26 |>
      select(all_of(c(id_col, "player_name", "birth_year", "n_pitches", "n_pa", y_col, lag_all_cols))) |>
      rename(actual_2026 = all_of(y_col)) |>
      rename_with(~ paste0("lag1_", .x), all_of(lag_all_cols)) |>
      mutate(
        game_year   = 2027L,
        age_2027    = ifelse(!is.na(birth_year), 2027L - birth_year, 28L),
        age_c       = age_2027 - 28,
        age_over_29 = pmax(0, age_2027 - 29),
        marcel_pred = mp_27
      )

    p1_27 <- as.numeric(stats::predict(fit_m1_27, newdata = df_27))
    p2_27 <- predict_ridge(fit_m2_27, df_27)
    p3_27 <- best_w * p1_27 + (1 - best_w) * p2_27

    proj_27 <- df_27 |>
      transmute(
        !!id_col := .data[[id_col]],
        player_name = player_name,
        age_2027    = age_2027,
        n_pitches_2026 = n_pitches,
        n_pa_2026      = n_pa,
        actual_2026    = actual_2026,
        proj_2027_marcel  = marcel_pred,
        proj_2027_unified = p3_27,
        delta_unified_vs_marcel = p3_27 - marcel_pred
      )

    list(summary = summary_rows, proj_27 = proj_27)
  }

  pit_pn    <- c("pn_csw_plus", "pn_whiff_plus", "pn_exec_plus")
  pit_multi <- c("avg_ivb_above_slot", "avg_arm_angle", "avg_break_to_tunnel",
                 "avg_tunnel_dist_in", "avg_delta_velo_mph", "chase_rate")
  bat_pn    <- c("bat_pn_whiff_avoid_plus", "bat_pn_csw_avoid_plus", "bat_pq_faced_plus")
  bat_multi <- c("avg_bat_speed", "avg_swing_length", "avg_attack_angle",
                 "squared_up_rate", "blast_rate")

  n0_pa    <- c(100, 200, 400, 800, 1200, 1600, 2400)
  n0_pitch <- c(500, 1000, 2000, 4000, 6000, 8000)

  tasks <- list(
    list(df = pit_df, id = "pitcher", role = "Pitcher", target = "K%",     y = "actual_k_rate", num = "n_k",              den = "n_pa",      pn = pit_pn, multi = pit_multi, n0 = n0_pa,    tr = 2021L:2024L, bio = FALSE),
    list(df = pit_df, id = "pitcher", role = "Pitcher", target = "CSW%",   y = "actual_csw",    num = "sum_actual_csw",   den = "n_pitches", pn = pit_pn, multi = pit_multi, n0 = n0_pitch, tr = 2021L:2024L, bio = FALSE),
    list(df = pit_df, id = "pitcher", role = "Pitcher", target = "Whiff%", y = "actual_whiff",  num = "sum_actual_whiff", den = "n_pitches", pn = pit_pn, multi = pit_multi, n0 = n0_pitch, tr = 2021L:2024L, bio = FALSE),
    list(df = bat_df, id = "batter",  role = "Batter",  target = "K%",     y = "actual_k_rate", num = "n_k",              den = "n_pa",      pn = bat_pn, multi = bat_multi, n0 = n0_pa,    tr = 2024L,       bio = TRUE),
    list(df = bat_df, id = "batter",  role = "Batter",  target = "CSW%",   y = "actual_csw",    num = "sum_actual_csw",   den = "n_pitches", pn = bat_pn, multi = bat_multi, n0 = n0_pitch, tr = 2024L,       bio = TRUE),
    list(df = bat_df, id = "batter",  role = "Batter",  target = "Whiff%", y = "actual_whiff",  num = "sum_actual_whiff", den = "n_pitches", pn = bat_pn, multi = bat_multi, n0 = n0_pitch, tr = 2024L,       bio = TRUE)
  )

  res_list <- lapply(tasks, function(tk) {
    run_multimodal_task(tk$df, tk$id, tk$role, tk$target, tk$y, tk$num, tk$den,
                        tk$pn, tk$multi, tk$n0, tk$tr, require_bio = tk$bio)
  })
  bench_tbl <- bind_rows(lapply(res_list, `[[`, "summary"))

  cat("\n--- Locked 2026 OOS Ladder: M0_Marcel_Expanded vs M1 vs M2_Unified_Ridge vs M3_Convex_Ensemble ---\n")
  print(bench_tbl |> filter(split == "OOS_2026") |>
          select(role, target, model, n_players, marcel_n0, ridge_lambda, ens_w_m1,
                 rmse_m0, rmse_model, pct_rmse_imp, ci_low, ci_high, r2_m0, r2_model, pass_sig),
        n = 20)

  if (mode == "smoke") {
    cat(sprintf("\n=== EXP-060 SMOKE COMPLETE in %.1fs ===\n", proc.time()[["elapsed"]] - t0))
    return(invisible(NULL))
  }

  # ----------------------------------------------------------------------------
  # 4. Assemble & Write Production 2027 Pre-Season Gold Projection Tables
  # ----------------------------------------------------------------------------
  cat("-> [4/4] Writing Gold Benchmark & 2027 Pre-Season Unified Projection Tables...\n")
  assemble_2027 <- function(idx_k, idx_csw, idx_wh, id_col) {
    pk <- res_list[[idx_k]]$proj_27 |>
      rename(k_2026 = actual_2026, proj_2027_k_marcel = proj_2027_marcel,
             proj_2027_k_unified = proj_2027_unified, delta_k_unified = delta_unified_vs_marcel)
    pc <- res_list[[idx_csw]]$proj_27 |>
      select(all_of(id_col), csw_2026 = actual_2026,
             proj_2027_csw_marcel = proj_2027_marcel, proj_2027_csw_unified = proj_2027_unified)
    pw <- res_list[[idx_wh]]$proj_27 |>
      select(all_of(id_col), whiff_2026 = actual_2026,
             proj_2027_whiff_marcel = proj_2027_marcel, proj_2027_whiff_unified = proj_2027_unified)
    pk |> inner_join(pc, by = id_col) |> inner_join(pw, by = id_col) |> arrange(.data[[id_col]])
  }

  proj_pit_2027 <- assemble_2027(1L, 2L, 3L, "pitcher")
  proj_bat_2027 <- assemble_2027(4L, 5L, 6L, "batter")

  gold_dir <- file.path(lake, "data", "gold")
  dir.create(gold_dir, recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(bench_tbl,     file.path(gold_dir, "exp060_unified_level2_ensemble_benchmark_2025_2026.parquet"), compression = "zstd")
  arrow::write_parquet(proj_pit_2027, file.path(gold_dir, "projections_2027_pitchers_unified.parquet"), compression = "zstd")
  arrow::write_parquet(proj_bat_2027, file.path(gold_dir, "projections_2027_batters_unified.parquet"), compression = "zstd")

  # Figure 60.1: Locked 2026 OOS Multimodal Ladder (M1 vs M2 vs M3 vs M0)
  lad_df <- bench_tbl |>
    filter(split == "OOS_2026") |>
    mutate(
      task_label = paste0(role, " ", target),
      model_lbl  = recode(model,
                          "M1_Marcel_PitchNet" = "M1: Marcel + PitchNet+",
                          "M2_Unified_Ridge"   = "M2: Unified Ridge (All Signals)",
                          "M3_Convex_Ensemble" = "M3: Convex Ensemble (M1+M2)")
    )

  make_gg1 <- function(df) {
    ggplot(df, aes(x = task_label, y = pct_rmse_imp, fill = model_lbl)) +
      geom_hline(yintercept = 0, color = "#94a3b8", linewidth = 0.6) +
      geom_col(position = position_dodge(width = 0.78), width = 0.72, alpha = 0.92) +
      geom_errorbar(
        aes(ymin = -100 * ci_high / rmse_m0, ymax = -100 * ci_low / rmse_m0),
        position = position_dodge(width = 0.78), width = 0.22, color = "#f8fafc", linewidth = 0.55
      ) +
      scale_fill_manual(values = c(
        "M1: Marcel + PitchNet+"          = "#38bdf8",
        "M2: Unified Ridge (All Signals)" = "#f59e0b",
        "M3: Convex Ensemble (M1+M2)"     = "#10b981"
      ), name = "Level 2 Architecture") +
      labs(
        title = "Locked 2026 OOS Multimodal Level 2 Ladder: RMSE Reduction vs Expanded Marcel Baseline",
        subtitle = "Fusing Marcel + Age + PitchNet+ + Biomechanics + Tunneling (2,000 paired bootstrap 95% CIs)",
        x = "Role & Target Rate (2026 Locked OOS)",
        y = "OOS RMSE Reduction vs M0_Marcel_Expanded (%)",
        caption = "Positive bars = RMSE reduction vs expanded 3-year Marcel. Source: mlbr EXP-060 / ADR-059"
      ) +
      mlbr::theme_cyber() +
      theme(legend.position = "top")
  }
  environment(make_gg1) <- globalenv()
  gg1 <- make_gg1(lad_df)

  pl1 <- plotly::plot_ly(
    data = lad_df,
    x = ~task_label, y = ~pct_rmse_imp, color = ~model_lbl,
    colors = c("#38bdf8", "#f59e0b", "#10b981"),
    type = "bar",
    text = ~sprintf("<b>%s | %s</b><br>n = %d | Marcel N0 = %d | Lambda = %.1f<br>RMSE: %.4f -> %.4f (%+.2f%%)<br>R2: %.3f -> %.3f | Sig: %s",
                    task_label, model_lbl, n_players, marcel_n0, ridge_lambda, rmse_m0, rmse_model,
                    -pct_rmse_imp, r2_m0, r2_model, ifelse(pass_sig, "PASS", "Neutral")),
    hoverinfo = "text"
  ) |>
    plotly::layout(
      barmode = "group",
      title = list(text = "Locked 2026 OOS Multimodal Level 2 Ladder (% RMSE Reduction vs Expanded Marcel)", font = list(color = "#f8fafc", size = 15)),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#cbd5e1"),
      xaxis = list(title = "Role & Target", gridcolor = "#1e293b"),
      yaxis = list(title = "OOS RMSE Reduction (%)", gridcolor = "#1e293b"),
      legend = list(orientation = "h", y = 1.08)
    )
  save_4assets(gg1, pl1, lad_df, "fig60_1_multimodal_level2_oos_ladder", lake)

  # Figure 60.2: 2027 Pre-Season Projections Frontier (Unified vs Marcel K%)
  front_df <- bind_rows(
    proj_pit_2027 |> transmute(role = "Pitcher", player_name, age_2027, marcel_k = proj_2027_k_marcel * 100,
                               unified_k = proj_2027_k_unified * 100, delta_k = delta_k_unified * 100),
    proj_bat_2027 |> transmute(role = "Batter",  player_name, age_2027, marcel_k = proj_2027_k_marcel * 100,
                               unified_k = proj_2027_k_unified * 100, delta_k = delta_k_unified * 100)
  )

  make_gg2 <- function(df) {
    top_lbl <- df |> group_by(role) |> slice_max(abs(delta_k), n = 5, with_ties = FALSE) |> ungroup()
    ggplot(df, aes(x = marcel_k, y = unified_k, color = delta_k)) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#64748b", linewidth = 0.6) +
      geom_point(alpha = 0.82, size = 2.0) +
      geom_text(data = top_lbl, aes(label = player_name), size = 2.7, color = "#e2e8f0", vjust = -0.7, check_overlap = TRUE) +
      facet_wrap(~ role, scales = "free") +
      scale_color_gradient2(low = "#f43f5e", mid = "#94a3b8", high = "#10b981", midpoint = 0, name = "Unified - Marcel\n(K% pp)") +
      labs(
        title = "2027 Pre-Season K% Projections: Unified Multimodal Ensemble vs 3-Year Marcel",
        subtitle = sprintf("Pitchers (n = %d) & Batters (n = %d) — largest divergences highlight PitchNet+ & swing-mechanics breakout/regression signals",
                           sum(df$role == "Pitcher"), sum(df$role == "Batter")),
        x = "2027 Marcel K% Projection (%)",
        y = "2027 Unified Multimodal K% Projection (%)",
        caption = "Source: mlbr projections_2027_{pitchers,batters}_unified.parquet (EXP-060 / ADR-059)"
      ) +
      mlbr::theme_cyber()
  }
  environment(make_gg2) <- globalenv()
  gg2 <- make_gg2(front_df)

  pl2 <- plotly::plot_ly(
    data = front_df,
    x = ~marcel_k, y = ~unified_k, color = ~role,
    colors = c("Pitcher" = "#38bdf8", "Batter" = "#10b981"),
    type = "scatter", mode = "markers",
    text = ~sprintf("<b>%s (%s, Age %d)</b><br>2027 Marcel K%%: %.1f%%<br>2027 Unified K%%: %.1f%%<br><b>Shift: %+.2f pp</b>",
                    player_name, role, age_2027, marcel_k, unified_k, delta_k),
    hoverinfo = "text"
  ) |>
    plotly::layout(
      title = list(text = "2027 Pre-Season K% Projections: Unified Multimodal Ensemble vs Marcel", font = list(color = "#f8fafc", size = 15)),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#cbd5e1"),
      xaxis = list(title = "2027 Marcel K% (%)", gridcolor = "#1e293b"),
      yaxis = list(title = "2027 Unified K% (%)", gridcolor = "#1e293b"),
      legend = list(orientation = "h", y = 1.08)
    )
  save_4assets(gg2, pl2, front_df, "fig60_2_2027_preseason_projections_frontier", lake)

  cat("\n--- Top 8 Projected 2027 Pitchers by Unified K% ---\n")
  print(proj_pit_2027 |> arrange(desc(proj_2027_k_unified)) |> slice_head(n = 8) |>
          select(player_name, age_2027, k_2026, proj_2027_k_marcel, proj_2027_k_unified, delta_k_unified))
  cat("\n--- Top 8 Projected 2027 Contact Batters (Lowest Unified K%) ---\n")
  print(proj_bat_2027 |> arrange(proj_2027_k_unified) |> slice_head(n = 8) |>
          select(player_name, age_2027, k_2026, proj_2027_k_marcel, proj_2027_k_unified, delta_k_unified))

  cat(sprintf("\n=== EXP-060 FULL COMPLETE in %.1fs ===\n", proc.time()[["elapsed"]] - t0))
}

main()
