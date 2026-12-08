#!/usr/bin/env Rscript
# ==============================================================================
# EXP-057: Full-Population PitchNet+ Neural Leaderboards (2020-2026) &
#          Strictly Causal Online CSW/Whiff Drift Recalibration (ADR-056)
# ==============================================================================
# Pre-Registration: specs/SPEC-57-pitchnet-plus-leaderboards-and-causal-csw-drift-recalibration.md
# Supports ADR-006 two-stage CLI contract: --smoke | --full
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

logit_clip <- function(p, eps = 1e-6) {
  pc <- pmin(pmax(as.numeric(p), eps), 1.0 - eps)
  log(pc / (1.0 - pc))
}

expit <- function(z) 1.0 / (1.0 + exp(-z))

parse_args <- function(args) {
  mode <- if ("--full" %in% args) "full" else if ("--smoke" %in% args) "smoke" else "smoke"
  list(mode = mode)
}

# Build Dark Cyber Figure 1: Secular CSW Drift & Causal Recalibration (top-level fn w/ force())
build_fig57_1 <- function(secular_df, recal_df) {
  force(secular_df)
  force(recal_df)
  plot_df <- secular_df |>
    transmute(
      game_year = as.integer(game_year),
      bias_pp   = avg_csw_surp * 100.0,
      regime    = ifelse(game_year <= 2024L, "Train (2020-2024)",
                         ifelse(game_year == 2025L, "Val (2025 OOS)", "Test (2026 Locked OOS)")),
      series    = "Raw PitchNet"
    )
  recal_pts <- recal_df |>
    filter(task == "CSW", model_id == "Causal_Online_Nstar") |>
    transmute(
      game_year = as.integer(season),
      bias_pp   = cal_bias_pp,
      regime    = "Causal Online Recalibrated",
      series    = "Recalibrated"
    )
  comb_df <- bind_rows(plot_df, recal_pts)
  ggplot(comb_df, aes(x = game_year, y = bias_pp)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.6) +
    geom_line(data = plot_df, color = "#38bdf8", linewidth = 1.1, alpha = 0.85) +
    geom_point(aes(color = regime), size = 4.0) +
    scale_x_continuous(breaks = 2020:2026) +
    scale_color_manual(values = c(
      "Train (2020-2024)"          = "#38bdf8",
      "Val (2025 OOS)"             = "#f59e0b",
      "Test (2026 Locked OOS)"     = "#f43f5e",
      "Causal Online Recalibrated" = "#10b981"
    )) +
    labs(
      title    = "EXP-057: Secular PitchNet CSW Drift (2020-2026, 4.96M Pitches) & Online Recalibration",
      subtitle = "Raw PitchNet CSW bias (Actual - Pred, pp) vs strictly causal prior-day online logit recalibration",
      x        = "MLB Season",
      y        = "Mean CSW Calibration Bias (Actual - Predicted, pp)",
      color    = "Evaluation Regime"
    ) +
    mlbr::theme_cyber()
}

# Build Dark Cyber Figure 2: Top 2026 PitchNet CSW+ Leaderboard (top-level fn w/ force())
build_fig57_2 <- function(lb_2026_top) {
  force(lb_2026_top)
  df <- lb_2026_top |>
    mutate(label = reorder(sprintf("%s (%d p)", pitcher_name, n_pitches), pn_csw_plus))
  ggplot(df, aes(x = label, y = pn_csw_plus, fill = pn_whiff_plus)) +
    geom_col(width = 0.72) +
    geom_hline(yintercept = 100, linetype = "dashed", color = "#94a3b8", linewidth = 0.6) +
    coord_flip() +
    scale_fill_gradient(low = "#38bdf8", high = "#10b981", name = "PitchNet\nWhiff+") +
    labs(
      title    = "EXP-057: Top 20 Qualified Pitchers by 2026 OOS PitchNet CSW+ (v_statcast_pitchnet)",
      subtitle = "Strictly out-of-sample 2026 neural pitch-sequence quality (100 = league avg, SD = 10; >= 1,000 pitches)",
      x        = NULL,
      y        = "PitchNet CSW+ (100 = Avg)"
    ) +
    mlbr::theme_cyber()
}

run_exp057 <- function(mode = "smoke", lake = mlbr::default_lake()) {
  t0 <- proc.time()[["elapsed"]]
  cat(sprintf("=== EXP-057: PitchNet+ Leaderboards & Causal Drift Recalibration [--%s] ===\n", mode))

  con <- mlbr::lake_duckdb(lake = lake)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "SET memory_limit = '12GB';")

  yr_filter <- if (mode == "smoke") "WHERE pn.game_year IN (2025, 2026)" else "WHERE pn.game_year BETWEEN 2020 AND 2026"

  # ----------------------------------------------------------------------------
  # TRACK A: Full-Population 2020-2026 PitchNet+ Pitcher Leaderboards & YoY
  # ----------------------------------------------------------------------------
  cat("-> [Track A] Aggregating v_statcast_pitchnet across Hawk-Eye population...\n")
  raw_lb <- DBI::dbGetQuery(con, sprintf("
    SELECT
      CAST(pn.game_year AS INTEGER) AS game_year,
      CAST(pn.pitcher AS BIGINT) AS pitcher_id,
      COALESCE(MAX(cw.name_first || ' ' || cw.name_last), CAST(ANY_VALUE(pn.pitcher) AS VARCHAR)) AS pitcher_name,
      COUNT(*) AS n_pitches,
      AVG(pn.pn_p_csw) AS pn_csw_pred,
      AVG(pn.pn_p_whiff_all) AS pn_whiff_pred,
      AVG(pn.pn_p_k) AS pn_k_pred,
      AVG(pn.pn_p_csw + pn.pn_csw_surprise) AS actual_csw,
      AVG(pn.pn_p_whiff_all + pn.pn_whiff_surprise) AS actual_whiff,
      SUM(pn.pn_csw_surprise) / (COUNT(*) + 500.0) AS csw_exec_eb
    FROM v_statcast_pitchnet pn
    LEFT JOIN v_chadwick_register cw ON pn.pitcher = cw.key_mlbam
    %s
    GROUP BY 1, 2
    HAVING COUNT(*) >= 100
  ", yr_filter)) |> as_tibble()

  # Season-specific qualified scaling (n_pitches >= 500 -> mean=100, sd=10)
  qual_scales <- raw_lb |>
    filter(n_pitches >= 500L) |>
    group_by(game_year) |>
    summarise(
      mu_csw = mean(pn_csw_pred), sd_csw = sd(pn_csw_pred),
      mu_wh  = mean(pn_whiff_pred), sd_wh = sd(pn_whiff_pred),
      mu_k   = mean(pn_k_pred), sd_k = sd(pn_k_pred),
      mu_ex  = mean(csw_exec_eb), sd_ex = sd(csw_exec_eb),
      .groups = "drop"
    )

  lb <- raw_lb |>
    left_join(qual_scales, by = "game_year") |>
    mutate(
      pn_csw_plus   = 100.0 + 10.0 * (pn_csw_pred   - mu_csw) / sd_csw,
      pn_whiff_plus = 100.0 + 10.0 * (pn_whiff_pred - mu_wh)  / sd_wh,
      pn_k_plus     = 100.0 + 10.0 * (pn_k_pred     - mu_k)   / sd_k,
      pn_exec_plus  = 100.0 + 10.0 * (csw_exec_eb   - mu_ex)  / sd_ex,
      qualified_500 = n_pitches >= 500L
    ) |>
    select(game_year, pitcher_id, pitcher_name, n_pitches, qualified_500,
           pn_csw_pred, pn_whiff_pred, pn_k_pred, actual_csw, actual_whiff, csw_exec_eb,
           pn_csw_plus, pn_whiff_plus, pn_k_plus, pn_exec_plus) |>
    arrange(desc(game_year), desc(pn_csw_plus))

  # YoY stability & forward predictive power (t -> t+1 on qualified >= 500 pitches in both seasons)
  q_lb <- lb |> filter(qualified_500)
  pairs_df <- q_lb |>
    inner_join(
      q_lb |> mutate(prev_year = game_year - 1L),
      by = c("pitcher_id", "game_year" = "prev_year"),
      suffix = c("_t", "_t1")
    )

  compute_yoy_row <- function(df_sub, label) {
    m_csw <- lm(actual_csw_t1 ~ actual_csw_t + pn_csw_plus_t, data = df_sub)
    m_wh  <- lm(actual_whiff_t1 ~ actual_whiff_t + pn_whiff_plus_t, data = df_sub)
    tibble(
      pair_window            = label,
      n_pitchers             = nrow(df_sub),
      yoy_r_pn_csw_plus      = cor(df_sub$pn_csw_plus_t, df_sub$pn_csw_plus_t1),
      yoy_r_raw_csw          = cor(df_sub$actual_csw_t, df_sub$actual_csw_t1),
      yoy_r_pn_whiff_plus    = cor(df_sub$pn_whiff_plus_t, df_sub$pn_whiff_plus_t1),
      yoy_r_raw_whiff        = cor(df_sub$actual_whiff_t, df_sub$actual_whiff_t1),
      yoy_r_pn_k_plus        = cor(df_sub$pn_k_plus_t, df_sub$pn_k_plus_t1),
      yoy_r_pn_exec_plus     = cor(df_sub$pn_exec_plus_t, df_sub$pn_exec_plus_t1),
      fwd_r_pn_to_act_csw    = cor(df_sub$pn_csw_plus_t, df_sub$actual_csw_t1),
      fwd_r_raw_to_act_csw   = cor(df_sub$actual_csw_t, df_sub$actual_csw_t1),
      fwd_r_pn_to_act_whiff  = cor(df_sub$pn_whiff_plus_t, df_sub$actual_whiff_t1),
      fwd_r_raw_to_act_whiff = cor(df_sub$actual_whiff_t, df_sub$actual_whiff_t1),
      inc_p_csw_plus         = summary(m_csw)$coefficients["pn_csw_plus_t", "Pr(>|t|)"],
      inc_p_whiff_plus       = summary(m_wh)$coefficients["pn_whiff_plus_t", "Pr(>|t|)"]
    )
  }

  yoy_rows <- list()
  if (nrow(pairs_df) > 20L) {
    yoy_rows[[length(yoy_rows) + 1L]] <- compute_yoy_row(pairs_df, "ALL_2020_2026")
    p2526 <- pairs_df |> filter(game_year == 2025L)
    if (nrow(p2526) > 20L) {
      yoy_rows[[length(yoy_rows) + 1L]] <- compute_yoy_row(p2526, "OOS_2025_to_2026")
    }
  }
  yoy_tbl <- bind_rows(yoy_rows)
  print(yoy_tbl |> select(pair_window, n_pitchers, yoy_r_pn_csw_plus, yoy_r_raw_csw,
                          fwd_r_pn_to_act_csw, fwd_r_raw_to_act_csw, inc_p_csw_plus, inc_p_whiff_plus))

  # ----------------------------------------------------------------------------
  # TRACK B: Secular CSW Drift & Strictly Causal Online Logit Recalibration
  # ----------------------------------------------------------------------------
  cat("-> [Track B] Auditing secular drift (2020-2026) & causal online recalibration (2025 Val -> 2026 Locked OOS)...\n")
  secular_df <- DBI::dbGetQuery(con, "
    SELECT
      CAST(game_year AS INTEGER) AS game_year,
      COUNT(*) AS n_pitches,
      AVG(pn_p_csw) AS avg_csw_pred,
      AVG(pn_p_csw + pn_csw_surprise) AS avg_csw_act,
      AVG(pn_csw_surprise) AS avg_csw_surp,
      AVG(pn_p_whiff_all) AS avg_whiff_pred,
      AVG(pn_p_whiff_all + pn_whiff_surprise) AS avg_whiff_act,
      AVG(pn_whiff_surprise) AS avg_whiff_surp
    FROM v_statcast_pitchnet
    GROUP BY 1
    ORDER BY 1
  ") |> as_tibble()
  print(secular_df)

  # Frozen 2020-2024 training base rates
  tr_base <- DBI::dbGetQuery(con, "
    SELECT
      AVG(pn_p_csw + pn_csw_surprise) AS p0_csw,
      AVG(pn_p_whiff_all + pn_whiff_surprise) AS p0_whiff
    FROM v_statcast_pitchnet
    WHERE game_year BETWEEN 2020 AND 2024
  ")
  p0_csw   <- as.numeric(tr_base$p0_csw[1])
  p0_whiff <- as.numeric(tr_base$p0_whiff[1])

  # Daily aggregates for 2025 & 2026 to compute strictly causal prior-day (d < t) shifts
  daily_agg <- DBI::dbGetQuery(con, "
    SELECT
      CAST(game_year AS INTEGER) AS season,
      CAST(game_date AS DATE) AS game_date,
      COUNT(*) AS n_p,
      SUM(pn_p_csw + pn_csw_surprise) AS sum_y_csw,
      SUM(pn_p_csw) AS sum_p_csw,
      SUM(pn_p_whiff_all + pn_whiff_surprise) AS sum_y_wh,
      SUM(pn_p_whiff_all) AS sum_p_wh
    FROM v_statcast_pitchnet
    WHERE game_year IN (2025, 2026)
    GROUP BY 1, 2
    ORDER BY 1, 2
  ") |> as_tibble()

  compute_daily_shifts <- function(df_s, n0_grid = c(5000, 20000, 50000)) {
    df_s <- df_s |> arrange(game_date) |>
      mutate(
        cum_n      = cumsum(n_p) - n_p,
        cum_y_csw  = cumsum(sum_y_csw) - sum_y_csw,
        cum_p_csw  = cumsum(sum_p_csw) - sum_p_csw,
        cum_y_wh   = cumsum(sum_y_wh)  - sum_y_wh,
        cum_p_wh   = cumsum(sum_p_wh)  - sum_p_wh
      )
    out <- list()
    for (n0 in n0_grid) {
      out[[length(out) + 1L]] <- df_s |>
        transmute(
          season    = season,
          game_date = game_date,
          n0        = as.numeric(n0),
          delta_csw = logit_clip((cum_y_csw + n0 * p0_csw) / (cum_n + n0)) -
                      logit_clip((cum_p_csw + n0 * p0_csw) / (cum_n + n0)),
          delta_wh  = logit_clip((cum_y_wh  + n0 * p0_whiff) / (cum_n + n0)) -
                      logit_clip((cum_p_wh  + n0 * p0_whiff) / (cum_n + n0))
        )
    }
    bind_rows(out)
  }

  shifts_all <- bind_rows(
    compute_daily_shifts(daily_agg |> filter(season == 2025L)),
    compute_daily_shifts(daily_agg |> filter(season == 2026L))
  )

  # Evaluate exact pitch-level LogLoss & Brier per game_date inside DuckDB for fast zero-copy exactness
  duckdb::duckdb_register(con, "tmp_shifts", shifts_all)
  on.exit(try(duckdb::duckdb_unregister(con, "tmp_shifts"), silent = TRUE), add = TRUE)

  smoke_date_clause <- if (mode == "smoke") "AND EXTRACT(MONTH FROM pn.game_date) = 7" else ""
  day_eval <- DBI::dbGetQuery(con, sprintf("
    WITH scored AS (
      SELECT
        CAST(pn.game_year AS INTEGER) AS season,
        CAST(pn.game_date AS DATE) AS game_date,
        sh.n0,
        GREATEST(LEAST(CAST(pn.pn_p_csw AS DOUBLE), 0.999999), 0.000001) AS p_csw_raw,
        GREATEST(LEAST(CAST(pn.pn_p_whiff_all AS DOUBLE), 0.999999), 0.000001) AS p_wh_raw,
        CAST(ROUND(pn.pn_p_csw + pn.pn_csw_surprise) AS DOUBLE) AS y_csw,
        CAST(ROUND(pn.pn_p_whiff_all + pn.pn_whiff_surprise) AS DOUBLE) AS y_wh,
        sh.delta_csw,
        sh.delta_wh
      FROM v_statcast_pitchnet pn
      INNER JOIN tmp_shifts sh
        ON CAST(pn.game_year AS INTEGER) = sh.season
       AND CAST(pn.game_date AS DATE) = sh.game_date
      WHERE pn.game_year IN (2025, 2026) %s
    ),
    recal AS (
      SELECT
        season, game_date, n0, y_csw, y_wh, p_csw_raw, p_wh_raw,
        1.0 / (1.0 + EXP(-(LN(p_csw_raw / (1.0 - p_csw_raw)) + delta_csw))) AS p_csw_cal,
        1.0 / (1.0 + EXP(-(LN(p_wh_raw  / (1.0 - p_wh_raw))  + delta_wh)))  AS p_wh_cal
      FROM scored
    )
    SELECT
      season, game_date, n0,
      COUNT(*) AS n_p,
      SUM(-(y_csw * LN(p_csw_raw) + (1.0 - y_csw) * LN(1.0 - p_csw_raw))) AS sum_ll_csw_raw,
      SUM(-(y_csw * LN(p_csw_cal) + (1.0 - y_csw) * LN(1.0 - p_csw_cal))) AS sum_ll_csw_cal,
      SUM(POWER(y_csw - p_csw_raw, 2)) AS sum_br_csw_raw,
      SUM(POWER(y_csw - p_csw_cal, 2)) AS sum_br_csw_cal,
      SUM(y_csw - p_csw_raw) AS sum_bias_csw_raw,
      SUM(y_csw - p_csw_cal) AS sum_bias_csw_cal,
      SUM(-(y_wh * LN(p_wh_raw) + (1.0 - y_wh) * LN(1.0 - p_wh_raw))) AS sum_ll_wh_raw,
      SUM(-(y_wh * LN(p_wh_cal) + (1.0 - y_wh) * LN(1.0 - p_wh_cal))) AS sum_ll_wh_cal,
      SUM(POWER(y_wh - p_wh_raw, 2)) AS sum_br_wh_raw,
      SUM(POWER(y_wh - p_wh_cal, 2)) AS sum_br_wh_cal,
      SUM(y_wh - p_wh_raw) AS sum_bias_wh_raw,
      SUM(y_wh - p_wh_cal) AS sum_bias_wh_cal
    FROM recal
    GROUP BY 1, 2, 3
    ORDER BY 1, 3, 2
  ", smoke_date_clause)) |> as_tibble()

  # Select N0* strictly on 2025 Validation CSW LogLoss
  val25 <- day_eval |>
    filter(season == 2025L) |>
    group_by(n0) |>
    summarise(ll_csw_cal = sum(sum_ll_csw_cal) / sum(n_p),
              ll_wh_cal  = sum(sum_ll_wh_cal)  / sum(n_p), .groups = "drop") |>
    arrange(ll_csw_cal)
  n0_star_csw <- val25$n0[1]
  n0_star_wh  <- val25$n0[which.min(val25$ll_wh_cal)]
  cat(sprintf("   2025 Val selected N0*_CSW = %.0f | N0*_Whiff = %.0f\n", n0_star_csw, n0_star_wh))

  # Date-cluster block bootstrap (2,000 replicates) for exact Delta LogLoss 95% CIs
  boot_eval <- function(df_sub, task_name, n0_sel, B = 2000L, seed = 57L) {
    set.seed(seed)
    nd <- nrow(df_sub)
    ll_r <- if (task_name == "CSW") df_sub$sum_ll_csw_raw else df_sub$sum_ll_wh_raw
    ll_c <- if (task_name == "CSW") df_sub$sum_ll_csw_cal else df_sub$sum_ll_wh_cal
    br_r <- if (task_name == "CSW") df_sub$sum_br_csw_raw else df_sub$sum_br_wh_raw
    br_c <- if (task_name == "CSW") df_sub$sum_br_csw_cal else df_sub$sum_br_wh_cal
    bs_r <- if (task_name == "CSW") df_sub$sum_bias_csw_raw else df_sub$sum_bias_wh_raw
    bs_c <- if (task_name == "CSW") df_sub$sum_bias_csw_cal else df_sub$sum_bias_wh_cal
    np_v <- df_sub$n_p

    tot_n  <- sum(np_v)
    raw_ll <- sum(ll_r) / tot_n
    cal_ll <- sum(ll_c) / tot_n
    dll_bps <- (cal_ll - raw_ll) * 10000.0

    b_dll <- numeric(B)
    for (b in seq_len(B)) {
      idx <- sample.int(nd, nd, replace = TRUE)
      b_dll[b] <- (sum(ll_c[idx]) - sum(ll_r[idx])) / sum(np_v[idx]) * 10000.0
    }
    ci <- quantile(b_dll, probs = c(0.025, 0.975), names = FALSE)

    bind_rows(
      tibble(
        season = df_sub$season[1], task = task_name, model_id = "PitchNet_Raw",
        n0 = NA_real_, n_pitches = as.integer(tot_n), n_days = as.integer(nd),
        logloss = raw_ll, brier = sum(br_r) / tot_n,
        cal_bias_pp = sum(bs_r) / tot_n * 100.0,
        delta_ll_bps = 0.0, ci_lo_bps = 0.0, ci_hi_bps = 0.0
      ),
      tibble(
        season = df_sub$season[1], task = task_name, model_id = "Causal_Online_Nstar",
        n0 = n0_sel, n_pitches = as.integer(tot_n), n_days = as.integer(nd),
        logloss = cal_ll, brier = sum(br_c) / tot_n,
        cal_bias_pp = sum(bs_c) / tot_n * 100.0,
        delta_ll_bps = dll_bps, ci_lo_bps = ci[1], ci_hi_bps = ci[2]
      )
    )
  }

  B_rep <- if (mode == "smoke") 200L else 2000L
  recal_tbl <- bind_rows(
    boot_eval(day_eval |> filter(season == 2025L, n0 == n0_star_csw), "CSW",   n0_star_csw, B = B_rep, seed = 571L),
    boot_eval(day_eval |> filter(season == 2026L, n0 == n0_star_csw), "CSW",   n0_star_csw, B = B_rep, seed = 572L),
    boot_eval(day_eval |> filter(season == 2025L, n0 == n0_star_wh),  "Whiff", n0_star_wh,  B = B_rep, seed = 573L),
    boot_eval(day_eval |> filter(season == 2026L, n0 == n0_star_wh),  "Whiff", n0_star_wh,  B = B_rep, seed = 574L)
  )
  print(recal_tbl)

  if (mode == "smoke") {
    cat(sprintf("SMOKE PASS in %.1fs (lb=%d rows, recal=%d rows).\n",
                proc.time()[["elapsed"]] - t0, nrow(lb), nrow(recal_tbl)))
    return(invisible(list(lb = lb, yoy = yoy_tbl, recal = recal_tbl)))
  }

  # Save Gold ZSTD Parquet tables
  gold_dir <- file.path(lake, "data", "gold")
  dir.create(gold_dir, recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(lb,        file.path(gold_dir, "pitchnet_plus_pitcher_leaderboards_2020_2026.parquet"), compression = "zstd")
  arrow::write_parquet(yoy_tbl,   file.path(gold_dir, "pitchnet_plus_yoy_stability_2020_2026.parquet"), compression = "zstd")
  arrow::write_parquet(recal_tbl, file.path(gold_dir, "exp057_pitchnet_causal_drift_recalibration_2025_2026.parquet"), compression = "zstd")

  # Save 2 Dark Cyber 4-Asset Figures (.png, .rds, .parquet, .html) in models/ & site/assets/
  mod_dir  <- file.path(lake, "models")
  site_dir <- file.path(lake, "site", "assets")
  dir.create(site_dir, recursive = TRUE, showWarnings = FALSE)

  p1 <- build_fig57_1(secular_df, recal_tbl)
  f1_base <- file.path(mod_dir, "fig57_1_pitchnet_secular_drift_recalibration")
  ggsave(paste0(f1_base, ".png"), p1, width = 9.5, height = 5.4, dpi = 300, bg = "#090d16")
  saveRDS(p1, paste0(f1_base, ".rds"))
  arrow::write_parquet(secular_df, paste0(f1_base, ".parquet"), compression = "zstd")
  w1 <- plotly::plot_ly(secular_df, x = ~game_year, y = ~(avg_csw_surp * 100), type = "scatter",
                        mode = "lines+markers", name = "Raw PitchNet CSW Bias (pp)",
                        line = list(color = "#38bdf8", width = 2.5),
                        marker = list(color = "#38bdf8", size = 9)) |>
    plotly::add_markers(
      data = recal_tbl |> filter(task == "CSW", model_id == "Causal_Online_Nstar"),
      x = ~season, y = ~cal_bias_pp, name = "Causal Online Recalibrated (pp)",
      marker = list(color = "#10b981", size = 12, symbol = "diamond")
    ) |>
    plotly::layout(
      title = list(text = "EXP-057: Secular PitchNet CSW Drift (2020-2026) & Online Recalibration", font = list(color = "#e2e8f0")),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
      font = list(color = "#cbd5e1"),
      xaxis = list(title = "Season", gridcolor = "#1e293b", dtick = 1),
      yaxis = list(title = "CSW Calibration Bias (pp)", gridcolor = "#1e293b", zerolinecolor = "#94a3b8")
    )
  htmlwidgets::saveWidget(w1, paste0(f1_base, ".html"), selfcontained = TRUE)
  file.copy(paste0(f1_base, ".png"),  file.path(site_dir, "fig57_1_pitchnet_secular_drift_recalibration.png"),  overwrite = TRUE)
  file.copy(paste0(f1_base, ".html"), file.path(site_dir, "fig57_1_pitchnet_secular_drift_recalibration.html"), overwrite = TRUE)

  lb_2026_top <- lb |> filter(game_year == 2026L, n_pitches >= 1000L) |> slice_head(n = 20L)
  p2 <- build_fig57_2(lb_2026_top)
  f2_base <- file.path(mod_dir, "fig57_2_pitchnet_plus_yoy_and_2026_leaderboard")
  ggsave(paste0(f2_base, ".png"), p2, width = 9.5, height = 6.2, dpi = 300, bg = "#090d16")
  saveRDS(p2, paste0(f2_base, ".rds"))
  arrow::write_parquet(lb_2026_top, paste0(f2_base, ".parquet"), compression = "zstd")
  lb_ord <- lb_2026_top |> arrange(pn_csw_plus)
  w2 <- plotly::plot_ly(
    lb_ord,
    x = ~pn_csw_plus, y = ~factor(pitcher_name, levels = pitcher_name),
    type = "bar", orientation = "h",
    marker = list(color = ~pn_whiff_plus, colorscale = list(c(0, "#38bdf8"), c(1, "#10b981")),
                  colorbar = list(title = "Whiff+")),
    text = ~sprintf("CSW+: %.1f | Whiff+: %.1f | K+: %.1f | Pitches: %d", pn_csw_plus, pn_whiff_plus, pn_k_plus, n_pitches),
    hoverinfo = "y+text"
  ) |>
    plotly::layout(
      title = list(text = "EXP-057: Top 20 Qualified 2026 OOS Pitchers by PitchNet CSW+", font = list(color = "#e2e8f0")),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
      font = list(color = "#cbd5e1"),
      xaxis = list(title = "PitchNet CSW+ (100 = Avg)", gridcolor = "#1e293b"),
      yaxis = list(title = "", gridcolor = "#1e293b")
    )
  htmlwidgets::saveWidget(w2, paste0(f2_base, ".html"), selfcontained = TRUE)
  file.copy(paste0(f2_base, ".png"),  file.path(site_dir, "fig57_2_pitchnet_plus_yoy_and_2026_leaderboard.png"),  overwrite = TRUE)
  file.copy(paste0(f2_base, ".html"), file.path(site_dir, "fig57_2_pitchnet_plus_yoy_and_2026_leaderboard.html"), overwrite = TRUE)

  cat(sprintf("\n=== EXP-057 FULL RUN COMPLETE in %.1fs ===\n", proc.time()[["elapsed"]] - t0))
  cat("Top 10 Qualified 2026 OOS Pitchers by PitchNet CSW+:\n")
  print(lb_2026_top |> slice_head(n = 10L) |> select(pitcher_name, n_pitches, pn_csw_plus, pn_whiff_plus, pn_k_plus, pn_exec_plus, actual_csw))
  invisible(list(lb = lb, yoy = yoy_tbl, recal = recal_tbl))
}

if (sys.nframe() == 0L) {
  cfg <- parse_args(commandArgs(trailingOnly = TRUE))
  run_exp057(mode = cfg$mode)
}
