#!/usr/bin/env Rscript
# ==============================================================================
# EXP-058: Full-Population Batter PitchNet+ Leaderboards (2020-2026) &
#          Cross-Tier Level 2 Marcel + PitchNet+ Projection Benchmark
# ==============================================================================
# Implements specs/SPEC-58-batter-pitchnet-plus-and-level2-projections.md.
#
# CLI contract (ADR-006):
#   Rscript models/58_batter_pitchnet_plus_and_level2_projections.R --smoke
#   Rscript models/58_batter_pitchnet_plus_and_level2_projections.R --full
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

save_4assets <- function(gg, pl, df_audit, stem, lake_root, width = 11.5, height = 6.8) {
  mod_dir  <- file.path(lake_root, "models")
  site_dir <- file.path(lake_root, "site", "assets")
  dir.create(mod_dir,  recursive = TRUE, showWarnings = FALSE)
  dir.create(site_dir, recursive = TRUE, showWarnings = FALSE)

  png_path     <- file.path(mod_dir,  paste0(stem, ".png"))
  rds_path     <- file.path(mod_dir,  paste0(stem, ".rds"))
  pq_path      <- file.path(mod_dir,  paste0(stem, ".parquet"))
  html_path    <- file.path(mod_dir,  paste0(stem, ".html"))
  site_png     <- file.path(site_dir, paste0(stem, ".png"))
  site_html    <- file.path(site_dir, paste0(stem, ".html"))

  ggplot2::ggsave(png_path, plot = gg, width = width, height = height, dpi = 300, bg = "#090d16")
  saveRDS(gg, rds_path)
  arrow::write_parquet(df_audit, pq_path, compression = "zstd")
  htmlwidgets::saveWidget(pl, file = html_path, selfcontained = TRUE)
  unlink(file.path(mod_dir, paste0(stem, "_files")), recursive = TRUE)

  file.copy(png_path,  site_png,  overwrite = TRUE)
  file.copy(html_path, site_html, overwrite = TRUE)

  invisible(list(png = png_path, rds = rds_path, parquet = pq_path, html = html_path))
}

build_marcel_preds <- function(df, id_col, num_col, den_col, n0) {
  # Strictly causal 3-year 5/4/3 weighted + EB regressed baseline
  # Target season t uses strictly t-1, t-2, t-3 and league mean from t-1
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

  out <- df |>
    select(all_of(c(id_col, "game_year"))) |>
    rename(pid = all_of(id_col), target_year = game_year) |>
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

paired_rmse_boot <- function(y, p0, p1, B = 2000L, seed = 2026058L) {
  set.seed(seed)
  n <- length(y)
  e0 <- (y - p0)^2
  e1 <- (y - p1)^2
  rmse0 <- sqrt(mean(e0))
  rmse1 <- sqrt(mean(e1))
  d_obs <- rmse1 - rmse0
  mae0  <- mean(abs(y - p0))
  mae1  <- mean(abs(y - p1))
  r2_0  <- 1 - sum(e0) / sum((y - mean(y))^2)
  r2_1  <- 1 - sum(e1) / sum((y - mean(y))^2)

  boots <- numeric(B)
  for (b in seq_len(B)) {
    ix <- sample.int(n, n, replace = TRUE)
    boots[b] <- sqrt(mean(e1[ix])) - sqrt(mean(e0[ix]))
  }
  qs <- stats::quantile(boots, probs = c(0.025, 0.975), names = FALSE)
  p_one <- mean(boots >= 0)
  list(
    n = n,
    rmse_m0 = rmse0, rmse_m1 = rmse1, delta_rmse = d_obs,
    ci_low = qs[1], ci_high = qs[2], p_boot_gt0 = p_one,
    mae_m0 = mae0, mae_m1 = mae1, delta_mae = mae1 - mae0,
    r2_m0 = r2_0, r2_m1 = r2_1, delta_r2 = r2_1 - r2_0
  )
}

main <- function() {
  t0 <- proc.time()[["elapsed"]]
  args <- commandArgs(trailingOnly = TRUE)
  mode <- parse_mode(args)
  lake <- mlbr::default_lake()

  cat(sprintf("=== EXP-058: Batter PitchNet+ & Level 2 Projections [mode=%s] ===\n", mode))
  con <- mlbr::lake_duckdb(lake = lake)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  year_clause <- if (mode == "smoke") "WHERE pn.game_year IN (2024, 2025, 2026)" else "WHERE pn.game_year BETWEEN 2020 AND 2026"

  # ----------------------------------------------------------------------------
  # 1. Full-Population Batter-Season Aggregation (4.96M pitches, 2020-2026)
  # ----------------------------------------------------------------------------
  cat("-> [Track A] Aggregating full-population Batter PitchNet+ (v_statcast_pitchnet JOIN v_statcast)...\n")
  bat_raw <- DBI::dbGetQuery(con, sprintf("
    WITH joined AS (
      SELECT
        CAST(pn.game_year AS INTEGER) AS game_year,
        CAST(sc.batter AS BIGINT) AS batter,
        sc.events,
        pn.pn_p_csw,
        pn.pn_p_whiff_all,
        pn.pn_p_k,
        pn.pn_csw_surprise,
        pn.pn_whiff_surprise
      FROM v_statcast_pitchnet pn
      INNER JOIN v_statcast sc
        ON pn.game_pk = sc.game_pk
       AND pn.at_bat_number = sc.at_bat_number
       AND pn.pitch_number = sc.pitch_number
      %s
    ),
    agg AS (
      SELECT
        game_year,
        batter,
        COUNT(*) AS n_pitches,
        SUM(CASE WHEN events IS NOT NULL THEN 1 ELSE 0 END) AS n_pa,
        SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS n_k,
        SUM(CASE WHEN events IN ('walk', 'intent_walk') THEN 1 ELSE 0 END) AS n_bb,
        SUM(pn_p_csw + pn_csw_surprise) AS sum_actual_csw,
        SUM(pn_p_whiff_all + pn_whiff_surprise) AS sum_actual_whiff,
        AVG(pn_p_csw) AS bat_pq_faced_csw,
        AVG(pn_p_whiff_all) AS bat_pq_faced_whiff,
        AVG(pn_p_k) AS bat_pq_faced_k,
        AVG(pn_p_csw + pn_csw_surprise) AS actual_csw,
        AVG(pn_p_whiff_all + pn_whiff_surprise) AS actual_whiff,
        -AVG(pn_csw_surprise) AS bat_csw_avoid_raw,
        -AVG(pn_whiff_surprise) AS bat_whiff_avoid_raw
      FROM joined
      WHERE batter IS NOT NULL
      GROUP BY 1, 2
    ),
    names AS (
      SELECT
        CAST(key_mlbam AS BIGINT) AS batter,
        ANY_VALUE(TRIM(COALESCE(name_first, '') || ' ' || COALESCE(name_last, ''))) AS player_name
      FROM v_chadwick_register
      WHERE key_mlbam IS NOT NULL
      GROUP BY 1
    )
    SELECT
      a.*,
      COALESCE(n.player_name, 'MLBAM_' || CAST(a.batter AS VARCHAR)) AS player_name
    FROM agg a
    LEFT JOIN names n ON a.batter = n.batter
    ORDER BY a.game_year, a.batter
  ", year_clause)) |> as_tibble()

  bat_raw <- bat_raw |>
    mutate(
      actual_k_rate  = ifelse(n_pa > 0, n_k / n_pa, NA_real_),
      actual_bb_rate = ifelse(n_pa > 0, n_bb / n_pa, NA_real_),
      qualified      = (n_pitches >= 500L & n_pa >= 100L)
    )

  # Within-season 100 + 10*z standardization across qualified batters
  bat_norms <- bat_raw |>
    filter(qualified) |>
    group_by(game_year) |>
    summarise(
      mu_csw_av   = mean(bat_csw_avoid_raw),   sd_csw_av   = sd(bat_csw_avoid_raw),
      mu_whiff_av = mean(bat_whiff_avoid_raw), sd_whiff_av = sd(bat_whiff_avoid_raw),
      mu_pq_csw   = mean(bat_pq_faced_csw),    sd_pq_csw   = sd(bat_pq_faced_csw),
      .groups = "drop"
    )

  bat_lb <- bat_raw |>
    left_join(bat_norms, by = "game_year") |>
    mutate(
      bat_pn_csw_avoid_plus   = 100 + 10 * (bat_csw_avoid_raw - mu_csw_av) / sd_csw_av,
      bat_pn_whiff_avoid_plus = 100 + 10 * (bat_whiff_avoid_raw - mu_whiff_av) / sd_whiff_av,
      bat_pq_faced_plus       = 100 + 10 * (bat_pq_faced_csw - mu_pq_csw) / sd_pq_csw
    ) |>
    select(-mu_csw_av, -sd_csw_av, -mu_whiff_av, -sd_whiff_av, -mu_pq_csw, -sd_pq_csw)

  cat(sprintf("   -> Batter-seasons: %d total (%d qualified, %s pitches)\n",
              nrow(bat_lb), sum(bat_lb$qualified), format(sum(bat_lb$n_pitches), big.mark = ",")))

  # Track A: Batter YoY stability & incremental OOS lift
  bat_qual <- bat_lb |> filter(qualified)
  bat_pairs <- bat_qual |>
    inner_join(
      bat_qual |> mutate(prev_year = game_year - 1L),
      by = c("batter" = "batter", "game_year" = "prev_year"),
      suffix = c("_t", "_t1")
    )

  compute_bat_yoy <- function(df_p, label) {
    m_wh <- lm(actual_whiff_t1 ~ actual_whiff_t + bat_pn_whiff_avoid_plus_t + bat_pn_csw_avoid_plus_t, data = df_p)
    m_k  <- lm(actual_k_rate_t1 ~ actual_k_rate_t + bat_pn_whiff_avoid_plus_t + bat_pn_csw_avoid_plus_t, data = df_p)
    m_wh0 <- lm(actual_whiff_t1 ~ actual_whiff_t, data = df_p)
    m_k0  <- lm(actual_k_rate_t1 ~ actual_k_rate_t, data = df_p)
    an_wh <- anova(m_wh0, m_wh)
    an_k  <- anova(m_k0, m_k)
    tibble(
      pair_window                 = label,
      n_batters                   = nrow(df_p),
      yoy_r_bat_whiff_avoid_plus  = cor(df_p$bat_pn_whiff_avoid_plus_t, df_p$bat_pn_whiff_avoid_plus_t1),
      yoy_r_raw_whiff             = cor(df_p$actual_whiff_t, df_p$actual_whiff_t1),
      yoy_r_bat_csw_avoid_plus    = cor(df_p$bat_pn_csw_avoid_plus_t, df_p$bat_pn_csw_avoid_plus_t1),
      yoy_r_raw_csw               = cor(df_p$actual_csw_t, df_p$actual_csw_t1),
      yoy_r_bat_pq_faced_plus     = cor(df_p$bat_pq_faced_plus_t, df_p$bat_pq_faced_plus_t1),
      yoy_r_raw_k_rate            = cor(df_p$actual_k_rate_t, df_p$actual_k_rate_t1),
      inc_p_whiff_avoid_for_whiff = summary(m_wh)$coefficients["bat_pn_whiff_avoid_plus_t", "Pr(>|t|)"],
      inc_p_joint_for_whiff       = an_wh$`Pr(>F)`[2],
      inc_p_whiff_avoid_for_k     = summary(m_k)$coefficients["bat_pn_whiff_avoid_plus_t", "Pr(>|t|)"],
      inc_p_joint_for_k           = an_k$`Pr(>F)`[2],
      r2_raw_k                    = summary(m_k0)$r.squared,
      r2_plus_k                   = summary(m_k)$r.squared
    )
  }

  bat_yoy <- bind_rows(
    compute_bat_yoy(bat_pairs, "ALL_2020_2026"),
    compute_bat_yoy(bat_pairs |> filter(game_year == 2025L), "OOS_2025_to_2026")
  )
  print(bat_yoy |> select(pair_window, n_batters, yoy_r_bat_whiff_avoid_plus, yoy_r_raw_whiff,
                          yoy_r_bat_csw_avoid_plus, yoy_r_bat_pq_faced_plus, inc_p_joint_for_whiff, inc_p_joint_for_k))

  # ----------------------------------------------------------------------------
  # 2. Full-Population Pitcher-Season PA/K/BB + PitchNet+ (for Track B)
  # ----------------------------------------------------------------------------
  cat("-> [Track B] Aggregating Pitcher PA/K/BB + PitchNet+ for Level 2 Marcel Benchmark...\n")
  pit_raw <- DBI::dbGetQuery(con, sprintf("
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
      AVG(pn.pn_csw_surprise) AS pn_exec_raw
    FROM v_statcast_pitchnet pn
    INNER JOIN v_statcast sc
      ON pn.game_pk = sc.game_pk
     AND pn.at_bat_number = sc.at_bat_number
     AND pn.pitch_number = sc.pitch_number
    %s
    GROUP BY 1, 2
    ORDER BY 1, 2
  ", year_clause)) |> as_tibble() |>
    mutate(
      actual_k_rate = ifelse(n_pa > 0, n_k / n_pa, NA_real_),
      qualified     = (n_pitches >= 500L & n_pa >= 100L)
    )

  pit_norms <- pit_raw |>
    filter(qualified) |>
    group_by(game_year) |>
    summarise(
      mu_csw = mean(pn_csw_mean), sd_csw = sd(pn_csw_mean),
      mu_wh  = mean(pn_whiff_mean), sd_wh = sd(pn_whiff_mean),
      mu_ex  = mean(pn_exec_raw), sd_ex = sd(pn_exec_raw),
      .groups = "drop"
    )

  pit_lb <- pit_raw |>
    left_join(pit_norms, by = "game_year") |>
    mutate(
      pn_csw_plus   = 100 + 10 * (pn_csw_mean - mu_csw) / sd_csw,
      pn_whiff_plus = 100 + 10 * (pn_whiff_mean - mu_wh) / sd_wh,
      pn_exec_plus  = 100 + 10 * (pn_exec_raw - mu_ex) / sd_ex
    ) |>
    select(-mu_csw, -sd_csw, -mu_wh, -sd_wh, -mu_ex, -sd_ex)

  # ----------------------------------------------------------------------------
  # 3. Track B: Strictly Chronological Level 2 Benchmark (M0_Marcel vs M1)
  # ----------------------------------------------------------------------------
  run_level2_task <- function(df_all, id_col, role_label, target_label,
                              y_col, num_col, den_col, pn_cols, n0_grid) {
    # Lagged t-1 PitchNet+ features (strictly causal, explicitly prefixed lag1_)
    lag_pn_cols <- paste0("lag1_", pn_cols)
    lag1 <- df_all |>
      mutate(target_year = game_year + 1L) |>
      select(all_of(c(id_col, "target_year", "qualified", pn_cols))) |>
      rename(prev_qualified = qualified) |>
      rename_with(~ paste0("lag1_", .x), all_of(pn_cols))

    # Tune N0 strictly on 2025 Val (or 2025 in smoke mode)
    best_n0 <- n0_grid[1]
    best_val_rmse <- Inf
    for (n0 in n0_grid) {
      mp <- build_marcel_preds(df_all, id_col, num_col, den_col, n0 = n0)
      tmp <- df_all |>
        mutate(marcel_pred = mp) |>
        inner_join(lag1, by = setNames(c(id_col, "target_year"), c(id_col, "game_year"))) |>
        filter(game_year == 2025L, qualified, prev_qualified, is.finite(marcel_pred), is.finite(.data[[y_col]]))
      v_rmse <- sqrt(mean((tmp[[y_col]] - tmp$marcel_pred)^2))
      if (is.finite(v_rmse) && v_rmse < best_val_rmse) {
        best_val_rmse <- v_rmse
        best_n0 <- n0
      }
    }

    # Build final dataset with chosen best_n0
    mp_best <- build_marcel_preds(df_all, id_col, num_col, den_col, n0 = best_n0)
    full_ds <- df_all |>
      mutate(marcel_pred = mp_best) |>
      inner_join(lag1, by = setNames(c(id_col, "target_year"), c(id_col, "game_year"))) |>
      filter(qualified, prev_qualified, is.finite(marcel_pred), is.finite(.data[[y_col]]))

    train_years <- if (mode == "smoke") c(2025L) else c(2021L, 2022L, 2023L, 2024L)
    tr_df  <- full_ds |> filter(game_year %in% train_years)
    val_df <- full_ds |> filter(game_year == 2025L)
    oos_df <- full_ds |> filter(game_year == 2026L)

    fml <- stats::as.formula(paste(y_col, "~ marcel_pred +", paste(lag_pn_cols, collapse = " + ")))
    fit_m1 <- stats::lm(fml, data = tr_df)

    eval_split <- function(sp_df, split_name) {
      sp_df <- sp_df |> arrange(.data[[id_col]], game_year)
      p0 <- sp_df$marcel_pred
      p1 <- as.numeric(stats::predict(fit_m1, newdata = sp_df))
      st <- paired_rmse_boot(sp_df[[y_col]], p0, p1, B = if (mode == "smoke") 400L else 2000L)
      tibble(
        role       = role_label,
        target     = target_label,
        split      = split_name,
        n_players  = st$n,
        marcel_n0  = best_n0,
        rmse_m0    = st$rmse_m0,
        rmse_m1    = st$rmse_m1,
        delta_rmse = st$delta_rmse,
        pct_rmse_imp = -100 * st$delta_rmse / st$rmse_m0,
        ci_low     = st$ci_low,
        ci_high    = st$ci_high,
        p_boot_gt0 = st$p_boot_gt0,
        mae_m0     = st$mae_m0,
        mae_m1     = st$mae_m1,
        r2_m0      = st$r2_m0,
        r2_m1      = st$r2_m1,
        pass_sig   = (st$ci_high < 0)
      )
    }

    list(
      summary = bind_rows(eval_split(val_df, "VAL_2025"), eval_split(oos_df, "OOS_2026")),
      oos_preds = oos_df |> mutate(
        role = role_label, target = target_label,
        y_actual = .data[[y_col]],
        p_m0 = marcel_pred,
        p_m1 = as.numeric(stats::predict(fit_m1, newdata = oos_df))
      ) |> select(role, target, game_year, y_actual, p_m0, p_m1)
    )
  }

  tasks <- list(
    list(df = pit_lb, id = "pitcher", role = "Pitcher", target = "K%",     y = "actual_k_rate", num = "n_k",              den = "n_pa",      pn = c("pn_csw_plus", "pn_whiff_plus", "pn_exec_plus"), n0 = c(50, 100, 200, 400, 800)),
    list(df = pit_lb, id = "pitcher", role = "Pitcher", target = "CSW%",   y = "actual_csw",    num = "sum_actual_csw",   den = "n_pitches", pn = c("pn_csw_plus", "pn_whiff_plus", "pn_exec_plus"), n0 = c(200, 500, 1000, 2000, 4000)),
    list(df = pit_lb, id = "pitcher", role = "Pitcher", target = "Whiff%", y = "actual_whiff",  num = "sum_actual_whiff", den = "n_pitches", pn = c("pn_csw_plus", "pn_whiff_plus", "pn_exec_plus"), n0 = c(200, 500, 1000, 2000, 4000)),
    list(df = bat_lb, id = "batter",  role = "Batter",  target = "K%",     y = "actual_k_rate", num = "n_k",              den = "n_pa",      pn = c("bat_pn_csw_avoid_plus", "bat_pn_whiff_avoid_plus", "bat_pq_faced_plus"), n0 = c(50, 100, 200, 400, 800)),
    list(df = bat_lb, id = "batter",  role = "Batter",  target = "CSW%",   y = "actual_csw",    num = "sum_actual_csw",   den = "n_pitches", pn = c("bat_pn_csw_avoid_plus", "bat_pn_whiff_avoid_plus", "bat_pq_faced_plus"), n0 = c(200, 500, 1000, 2000, 4000)),
    list(df = bat_lb, id = "batter",  role = "Batter",  target = "Whiff%", y = "actual_whiff",  num = "sum_actual_whiff", den = "n_pitches", pn = c("bat_pn_csw_avoid_plus", "bat_pn_whiff_avoid_plus", "bat_pq_faced_plus"), n0 = c(200, 500, 1000, 2000, 4000))
  )

  res_list <- lapply(tasks, function(tk) {
    run_level2_task(tk$df, tk$id, tk$role, tk$target, tk$y, tk$num, tk$den, tk$pn, tk$n0)
  })
  bench_tbl <- bind_rows(lapply(res_list, `[[`, "summary"))
  oos_preds <- bind_rows(lapply(res_list, `[[`, "oos_preds"))

  cat("\n--- Track B: Level 2 Marcel vs Marcel + PitchNet+ (Locked 2026 OOS) ---\n")
  print(bench_tbl |> filter(split == "OOS_2026") |>
          select(role, target, n_players, marcel_n0, rmse_m0, rmse_m1, delta_rmse, pct_rmse_imp, ci_low, ci_high, r2_m0, r2_m1, pass_sig))

  if (mode == "smoke") {
    cat(sprintf("\n=== EXP-058 SMOKE COMPLETE in %.1fs ===\n", proc.time()[["elapsed"]] - t0))
    return(invisible(NULL))
  }

  # ----------------------------------------------------------------------------
  # 4. Write Gold Parquet Artifacts (Full Mode Only)
  # ----------------------------------------------------------------------------
  gold_dir <- file.path(lake, "data", "gold")
  dir.create(gold_dir, recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(bat_lb,    file.path(gold_dir, "pitchnet_plus_batter_leaderboards_2020_2026.parquet"), compression = "zstd")
  arrow::write_parquet(bat_yoy,   file.path(gold_dir, "pitchnet_plus_batter_yoy_stability_2020_2026.parquet"), compression = "zstd")
  arrow::write_parquet(bench_tbl, file.path(gold_dir, "exp058_level2_pitchnet_projection_benchmark_2025_2026.parquet"), compression = "zstd")
  cat("-> Wrote 3 Gold Parquet tables to data/gold/.\n")

  # ----------------------------------------------------------------------------
  # 5. Figure 58.1: 2026 Batter PitchNet+ Landscape (4-Asset Dark Cyber)
  # ----------------------------------------------------------------------------
  bat_2026 <- bat_lb |>
    filter(game_year == 2026L, qualified) |>
    mutate(
      quadrant = case_when(
        bat_pn_whiff_avoid_plus >= 100 & bat_pq_faced_plus >= 100 ~ "Elite Contact vs Tough Pitches",
        bat_pn_whiff_avoid_plus >= 100 & bat_pq_faced_plus <  100 ~ "High Contact vs Easier Pitches",
        bat_pn_whiff_avoid_plus <  100 & bat_pq_faced_plus >= 100 ~ "High Whiff vs Tough Pitches",
        TRUE ~ "Below-Avg Contact vs Easier Pitches"
      ),
      label_flag = (bat_pn_whiff_avoid_plus >= 122 | bat_pn_whiff_avoid_plus <= 76 |
                    bat_pq_faced_plus >= 122 | bat_pq_faced_plus <= 78)
    )

  gg1 <- ggplot(bat_2026, aes(x = bat_pq_faced_plus, y = bat_pn_whiff_avoid_plus,
                              color = actual_k_rate * 100, size = n_pitches)) +
    geom_hline(yintercept = 100, linetype = "dashed", color = "#475569", linewidth = 0.5) +
    geom_vline(xintercept = 100, linetype = "dashed", color = "#475569", linewidth = 0.5) +
    geom_point(alpha = 0.82) +
    geom_text(
      data = bat_2026 |> filter(label_flag) |> arrange(desc(n_pitches)) |> slice_head(n = 16),
      aes(label = player_name),
      size = 2.8, color = "#e2e8f0", vjust = -0.8, check_overlap = TRUE, show.legend = FALSE
    ) +
    scale_color_gradientn(colors = c("#10b981", "#38bdf8", "#f59e0b", "#f43f5e"), name = "2026 K%") +
    scale_size_continuous(range = c(1.6, 5.2), name = "Pitches") +
    labs(
      title = "2026 Qualified Batters: Neural Contact Skill (PitchNet Whiff-Avoid+) vs Pitch Quality Faced",
      subtitle = sprintf("Full-population v_statcast_pitchnet (n = %d qualified batters, >=500 pitches & >=100 PA; OOS YoY r = %.3f)",
                         nrow(bat_2026), bat_yoy$yoy_r_bat_whiff_avoid_plus[bat_yoy$pair_window == "OOS_2025_to_2026"]),
      x = "Pitch Quality Faced+ (100 = Avg, Higher = Nastier Pitches Faced)",
      y = "Batter PitchNet Whiff-Avoid+ (100 = Avg, Higher = Elite Contact)",
      caption = "Source: mlbr v_statcast_pitchnet JOIN v_statcast (EXP-058 / ADR-057)"
    ) +
    mlbr::theme_cyber()

  pl1 <- plotly::plot_ly(
    data = bat_2026,
    x = ~bat_pq_faced_plus,
    y = ~bat_pn_whiff_avoid_plus,
    type = "scatter", mode = "markers",
    color = ~(actual_k_rate * 100),
    colors = c("#10b981", "#38bdf8", "#f59e0b", "#f43f5e"),
    marker = list(size = ~pmax(6, pmin(18, n_pitches / 180)), opacity = 0.85, line = list(width = 0.4, color = "#090d16")),
    text = ~sprintf("<b>%s</b><br>Whiff-Avoid+: %.1f<br>CSW-Avoid+: %.1f<br>Pitch Quality Faced+: %.1f<br>2026 K%%: %.1f%% | Whiff%%: %.1f%%<br>Pitches: %d | PA: %d",
                    player_name, bat_pn_whiff_avoid_plus, bat_pn_csw_avoid_plus, bat_pq_faced_plus,
                    actual_k_rate * 100, actual_whiff * 100, n_pitches, n_pa),
    hoverinfo = "text"
  ) |>
    plotly::colorbar(title = "2026 K%") |>
    plotly::layout(
      title = list(text = "2026 Batter PitchNet+ Contact Skill vs Pitch Quality Faced", font = list(color = "#f8fafc", size = 15)),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
      font = list(color = "#cbd5e1"),
      xaxis = list(title = "Pitch Quality Faced+ (Higher = Tougher Pitches)", gridcolor = "#1e293b", zeroline = FALSE),
      yaxis = list(title = "Batter PitchNet Whiff-Avoid+ (Higher = Better Contact)", gridcolor = "#1e293b", zeroline = FALSE)
    )

  save_4assets(gg1, pl1, bat_2026, "fig58_1_batter_pitchnet_plus_landscape", lake)

  # ----------------------------------------------------------------------------
  # 6. Figure 58.2: Level 2 Locked 2026 OOS ΔRMSE (Marcel+PitchNet vs Marcel)
  # ----------------------------------------------------------------------------
  oos_plot_df <- bench_tbl |>
    filter(split == "OOS_2026") |>
    mutate(
      task_label = paste0(role, " ", target),
      delta_bps  = delta_rmse * 10000,
      ci_low_bps = ci_low * 10000,
      ci_hi_bps  = ci_high * 10000,
      status_col = ifelse(pass_sig, "Significant Improvement (CI < 0)", "Neutral / Overlapping 0")
    )

  gg2 <- ggplot(oos_plot_df, aes(x = reorder(task_label, -pct_rmse_imp), y = pct_rmse_imp, fill = status_col)) +
    geom_hline(yintercept = 0, color = "#94a3b8", linewidth = 0.6) +
    geom_col(width = 0.62, alpha = 0.9) +
    geom_errorbar(
      aes(ymin = -100 * ci_high / rmse_m0, ymax = -100 * ci_low / rmse_m0),
      width = 0.22, color = "#f8fafc", linewidth = 0.7
    ) +
    geom_text(
      aes(label = sprintf("%+.2f%% RMSE\n(n=%d)", -pct_rmse_imp, n_players)),
      vjust = -0.55, color = "#e2e8f0", size = 3.1
    ) +
    scale_fill_manual(values = c("Significant Improvement (CI < 0)" = "#10b981",
                                 "Neutral / Overlapping 0" = "#f59e0b"), name = "95% Paired Bootstrap CI") +
    coord_cartesian(ylim = c(min(-2, min(-100 * oos_plot_df$ci_high / oos_plot_df$rmse_m0) - 1),
                             max(oos_plot_df$pct_rmse_imp) + 4.5)) +
    labs(
      title = "Locked 2026 Out-of-Sample Level 2 Forecast Lift: Marcel + PitchNet+ vs Marcel Baseline",
      subtitle = "Trained strictly on 2021-2024 (N0 tuned on 2025 Val, frozen for 2026 OOS); positive bars = RMSE reduction",
      x = "Role & Target Rate (2026 Locked OOS)",
      y = "OOS RMSE Reduction vs Marcel (%)",
      caption = "Error bars: 95% paired bootstrap CI (2,000 resamples). Source: mlbr EXP-058 / ADR-057"
    ) +
    mlbr::theme_cyber() +
    theme(legend.position = "top")

  pl2 <- plotly::plot_ly(
    data = oos_plot_df,
    x = ~task_label,
    y = ~pct_rmse_imp,
    type = "bar",
    color = ~status_col,
    colors = c("Significant Improvement (CI < 0)" = "#10b981", "Neutral / Overlapping 0" = "#f59e0b"),
    error_y = list(
      type = "data",
      symmetric = FALSE,
      array = ~((-100 * ci_low / rmse_m0) - pct_rmse_imp),
      arrayminus = ~(pct_rmse_imp - (-100 * ci_high / rmse_m0)),
      color = "#f8fafc"
    ),
    text = ~sprintf("<b>%s (2026 OOS)</b><br>n = %d | Marcel N0 = %d<br>Marcel RMSE: %.4f | M1 RMSE: %.4f<br>RMSE Reduction: %.2f%%<br>R2: %.3f -> %.3f",
                    task_label, n_players, marcel_n0, rmse_m0, rmse_m1, pct_rmse_imp, r2_m0, r2_m1),
    hoverinfo = "text"
  ) |>
    plotly::layout(
      title = list(text = "Locked 2026 OOS Level 2 RMSE Reduction: Marcel + PitchNet+ vs Marcel", font = list(color = "#f8fafc", size = 15)),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
      font = list(color = "#cbd5e1"),
      xaxis = list(title = "Role & Target Rate", gridcolor = "#1e293b"),
      yaxis = list(title = "OOS RMSE Reduction (%)", gridcolor = "#1e293b", zeroline = TRUE, zerolinecolor = "#64748b"),
      legend = list(orientation = "h", y = 1.08)
    )

  save_4assets(gg2, pl2, oos_plot_df, "fig58_2_level2_marcel_vs_pitchnet_oos_2026", lake)

  # Print top 10 2026 Batter Whiff-Avoid+ for Study 58 table accuracy
  cat("\n--- Top 10 2026 Qualified Batters by PitchNet Whiff-Avoid+ ---\n")
  print(bat_2026 |> arrange(desc(bat_pn_whiff_avoid_plus)) |> slice_head(n = 10) |>
          select(player_name, n_pitches, n_pa, bat_pn_whiff_avoid_plus, bat_pn_csw_avoid_plus,
                 bat_pq_faced_plus, actual_whiff, actual_k_rate))

  cat(sprintf("\n=== EXP-058 FULL COMPLETE in %.1fs ===\n", proc.time()[["elapsed"]] - t0))
}

main()
