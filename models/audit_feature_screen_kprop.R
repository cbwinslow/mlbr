#!/usr/bin/env Rscript
# audit_feature_screen_kprop.R - transform / interaction / new-information screen for the
# live K-prop M4 model components (AUD-065). Read-only on the lake.
#
# Data: 2026 regular-season live checkpoints (end of innings 1-5, starting pitchers), built
# with R/live_kprop_research.R::build_live_kprop_checkpoints() exactly as the trader does.
# Two targets, each with the M4 stage's own inputs as the base GLM:
#   hook : hooked_before_next (binomial)  - base = M4 f_hook terms
#   k_rem: strikeouts after the checkpoint (Poisson NLL) - base = M4 stage-2 inputs
#          (single-stage Poisson; M4 itself is a negative binomial fed by stage-1 outputs)
# Rolling origin by month: train on months < m. Screen May-Jul, confirm Aug-Sep.
# New-information candidates: PitchNet in-game cumulative features from v_pitchnet_checkpoints
# (2026 rows are pn_split = 'test', i.e. out-of-sample for PitchNet itself).
#
# Usage: Rscript models/audit_feature_screen_kprop.R [--smoke | --full] [--cores N] [--chk cached.parquet]

suppressPackageStartupMessages({ library(dplyr); library(data.table); library(ggplot2) })

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- !("--full" %in% args)
cores <- if ("--cores" %in% args) as.integer(args[which(args == "--cores") + 1L]) else 6L
chk_cache <- if ("--chk" %in% args) args[which(args == "--chk") + 1L] else ""
lake <- mlbr::default_lake()
setwd(lake)
out_dir <- if (is_smoke) file.path(tempdir(), "aud065_smoke") else file.path(lake, "data/processed")
fig_dir <- if (is_smoke) out_dir else file.path(lake, "models")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

SCREEN_MONTHS  <- if (is_smoke) 6L else 5:7
CONFIRM_MONTHS <- if (is_smoke) 7L else 8:9

# ---- Checkpoints ---------------------------------------------------------------------
if (nzchar(chk_cache) && file.exists(chk_cache)) {
  chk <- as.data.frame(arrow::read_parquet(chk_cache))
} else {
  source("R/live_kprop_paper_trader.R"); source("R/live_kprop_research.R")
  live <- load_trader_live_ts(lake, 2026L) |> mutate(game_date = as.Date(game_date))
  chk <- as.data.frame(build_live_kprop_checkpoints(
    live, load_trader_schedule(lake, 2026L), load_prior_season_batter_seed(lake, 2025L)))
}
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))
reg_pks <- DBI::dbGetQuery(con, "SELECT DISTINCT CAST(game_pk AS INTEGER) AS game_pk FROM v_mlbmeta_schedule
                                 WHERE season = 2026 AND game_type = 'R'")$game_pk
pn <- DBI::dbGetQuery(con, "
  SELECT CAST(game_pk AS INTEGER) AS game_pk, CAST(pitcher_id AS INTEGER) AS sp_mlbam, half_inning, inning,
         pn_csw_p_cum, pn_whiff_p_cum, pn_k_p_cum, pn_whiff_resid_cum, pn_csw_delta_inn, pn_split
  FROM v_pitchnet_checkpoints WHERE game_year = 2026")
stopifnot(all(pn$pn_split == "test"))

chk <- chk |> mutate(game_pk = as.integer(game_pk), sp_mlbam = as.integer(sp_mlbam),
                     half_inning = tolower(half_inning), inning = as.integer(inning)) |>
  filter(game_pk %in% reg_pks)
n_reg <- nrow(chk)
chk <- inner_join(chk, select(pn, -pn_split), by = c("game_pk", "sp_mlbam", "half_inning", "inning"))
cat(sprintf("-> %d regular-season checkpoints, %d (%.1f%%) matched PitchNet\n", n_reg, nrow(chk), 100 * nrow(chk) / n_reg))

tr <- mlbr:::prepare_live_survival_features(chk, train_inns = 1:5, m_csw = 40, m_k = 20, m_whiff = 40,
                                            use_bp = TRUE, use_whiff = TRUE, use_next3 = TRUE)
dt <- as.data.table(tr)
dt[, month := as.integer(format(as.Date(game_date), "%m"))]
for (i in 2:5) dt[, (paste0("inn_", i)) := as.numeric(inning == i)]
dt[, `:=`(pitches_x_inning = pitches_so_far * inning, is_tto2p = as.numeric(is_tto2p),
          hooked_before_next = as.integer(hooked_before_next), k_rem = as.integer(k_rem))]
# Derived candidates (nonlinear in the base inputs, or not in the base at all)
dt[, `:=`(
  pitches_per_bf  = pitches_so_far / pmax(bf_so_far, 1),
  velo_drop_hinge = pmax(-dv_ff_in_game, 0),          # only velocity LOSS matters
  pitch_count_over_85 = pmax(pitches_so_far - 85, 0),  # manager hook threshold zone
  k_vs_prior      = k_post - dyn_k,                    # in-game K rate vs pre-game talent
  whiff_vs_prior  = whiff_post - dyn_whiff,
  lead_flag       = as.numeric(score_diff > 0)
)]
INN <- paste0("inn_", 2:5)
HOOK_BASE <- c("pitches_so_far", INN, "pitches_x_inning", "pitches_in_cur_inn", "runs_in_cur_inn",
               "bb_in_cur_inn", "runs_allowed_so_far", "bb_so_far", "score_diff", "abs_score_diff",
               "dv_ff", "dv_ff_in_game", "dext_ff", "drel_drift", "log_mu_pre", "bp_pitches_3d", "bp_pitches_7d")
K_BASE <- c("log_mu_pre", "k_so_far", "csw_post", "whiff_post", "k_post", "next3_k_prior", INN,
            "pitches_so_far", "pitches_x_inning", "bf_so_far", "is_tto2p", "pitches_in_cur_inn",
            "runs_in_cur_inn", "runs_allowed_so_far", "bb_so_far", "score_diff", "abs_score_diff",
            "dv_ff", "dv_ff_in_game", "dspin_ff", "dext_ff", "drel_drift", "bp_pitches_3d", "bp_pitches_7d")
PN <- c("pn_csw_p_cum", "pn_whiff_p_cum", "pn_k_p_cum", "pn_whiff_resid_cum", "pn_csw_delta_inn")
DERIVED <- c("pitches_per_bf", "velo_drop_hinge", "pitch_count_over_85", "k_vs_prior", "whiff_vs_prior", "lead_flag")
CONT <- function(b) setdiff(b, c(INN, "is_tto2p"))  # transforms only for continuous inputs
INTERACT <- c("pitches_so_far", "inning", "score_diff", "dv_ff_in_game", "runs_in_cur_inn", "log_mu_pre",
              "bp_pitches_3d", "is_tto2p", "k_post", "next3_k_prior", "pn_whiff_resid_cum")

all_cols <- unique(c(HOOK_BASE, K_BASE, PN, DERIVED, INTERACT))
keep <- Reduce(`&`, lapply(all_cols, function(c) is.finite(dt[[c]])))
cat(sprintf("-> dropping %d rows with non-finite inputs\n", sum(!keep)))
dt <- dt[keep]

run <- function(target, base, family) {
  t0 <- proc.time()[3]
  r <- mlbr::feature_screen(dt, target, base, screen_seasons = SCREEN_MONTHS, confirm_seasons = CONFIRM_MONTHS,
                            transforms = c("sq", "cube", "log", "signed_log", "ns3"),
                            transform_features = if (is_smoke) CONT(base)[1:4] else CONT(base),
                            interaction_features = if (is_smoke) INTERACT[1:4] else INTERACT,
                            extra_features = setdiff(c(PN, DERIVED), base),
                            season_col = "month", cores = cores, family = family)
  cd <- as.data.table(r$candidates)[, target := target]
  cat(sprintf("\n== %s (%s): %d candidates in %.0fs | screen_pass=%d confirmed=%d | base loss (screen) %.5f\n",
              target, family, nrow(cd), proc.time()[3] - t0, sum(cd$screen_pass), sum(cd$confirmed, na.rm = TRUE),
              mean(r$by_season$base_logloss[r$by_season$season %in% SCREEN_MONTHS])))
  print(cd[1:12, .(candidate, kind, screen_bps = round(screen_delta_bps, 1), q = signif(screen_q_value, 2),
                   share = round(screen_share_seasons_better, 2), confirm_bps = round(confirm_delta_bps, 1),
                   confirmed)])
  list(cand = cd, by = as.data.table(r$by_season)[, target := target])
}
res <- list(hook = run("hooked_before_next", HOOK_BASE, "binomial"),
            k_rem = run("k_rem", K_BASE, "poisson"))

cand <- rbindlist(lapply(res, `[[`, "cand"), fill = TRUE)
by_m <- rbindlist(lapply(res, `[[`, "by"), fill = TRUE)
arrow::write_parquet(cand, file.path(out_dir, "feature_screen_kprop_candidates.parquet"))
arrow::write_parquet(by_m, file.path(out_dir, "feature_screen_kprop_by_month.parquet"))

# ---- End-to-end M4 ablation -----------------------------------------------------------
# The single-stage screen above has no stage-1 outputs; M4's strikeout stage does
# (log_e_rem_bf, p_hook_next). Refit the full published M4 with each confirmed idea added to
# all three stages and score its own predictions: hook log loss and the k_rem negative-binomial
# NLL from M4's mu_rem/theta_rem.
VARIANTS <- list(
  M4_published   = character(),
  plus_hinge85   = "pmax(pitches_so_far - 85, 0)",
  plus_pitch_sq  = "I((pitches_so_far - 60)^2)",
  plus_pn_resid  = "pn_whiff_resid_cum",
  plus_hinge_pn  = c("pmax(pitches_so_far - 85, 0)", "pn_whiff_resid_cum")
)
chk_dt <- as.data.table(chk)[, month := as.integer(format(as.Date(game_date), "%m"))]
abl <- rbindlist(lapply(c(SCREEN_MONTHS, CONFIRM_MONTHS), function(m) {
  trn <- as.data.frame(chk_dt[month < m]); tst <- as.data.frame(chk_dt[month == m])
  rbindlist(lapply(names(VARIANTS), function(v) {
    f <- suppressWarnings(mlbr::fit_live_hook_survival(trn, newdata = tst, extra_terms = VARIANTS[[v]]))
    pr <- f$predictions
    nb <- -stats::dnbinom(tst$k_rem, size = pr$theta_rem, mu = pmax(pr$mu_rem, 1e-6), log = TRUE)
    ph <- pmin(pmax(pr$p_hook_next, 1e-6), 1 - 1e-6); yh <- as.integer(tst$hooked_before_next)
    data.table(month = m, variant = v, row = seq_len(nrow(tst)), k_nll = nb,
               hook_nll = -(yh * log(ph) + (1 - yh) * log(1 - ph)))
  }))
}))
# Paired per-row deltas vs the published model on the same checkpoint.
base_rows <- abl[variant == "M4_published", .(month, row, k0 = k_nll, h0 = hook_nll)]
abl <- merge(abl[variant != "M4_published"], base_rows, by = c("month", "row"))
abl[, `:=`(dk = k_nll - k0, dh = hook_nll - h0,
           fold = fifelse(month %in% CONFIRM_MONTHS, "confirm", "screen"))]
ci <- function(d) { m <- mean(d); se <- sd(d) / sqrt(length(d))
  sprintf("%+.1f [%+.1f, %+.1f]", 1e4 * m, 1e4 * (m - 1.96 * se), 1e4 * (m + 1.96 * se)) }
abl_sum <- abl[, .(n = .N, k_rem_bps_ci = ci(dk), hook_bps_ci = ci(dh),
                   k_delta_bps = 1e4 * mean(dk), hook_delta_bps = 1e4 * mean(dh),
                   months_k_better = uniqueN(month[month %in% .SD[, .(m = mean(dk)), by = month][m < 0, month]]),
                   months = uniqueN(month)), by = .(variant, fold)][order(variant, fold)]
cat("\n== End-to-end M4 ablation: mean per-row loss change vs published M4, bps [95% CI]; negative = better\n")
print(abl_sum[, .(variant, fold, n, k_rem_bps_ci, hook_bps_ci, months_k_better, months)])
arrow::write_parquet(abl_sum, file.path(out_dir, "feature_screen_kprop_m4_ablation.parquet"))

top <- cand[order(screen_delta_bps), head(.SD, 12), by = target]
top[, label := factor(paste0(target, ": ", candidate), levels = rev(paste0(target, ": ", candidate)))]
g <- ggplot(top, aes(x = screen_delta_bps, y = label, colour = kind)) +
  geom_vline(xintercept = 0, colour = "#1f2937") +
  geom_errorbar(aes(xmin = screen_ci_lo_bps, xmax = screen_ci_hi_bps), width = 0, orientation = "y") +
  geom_point(aes(shape = confirmed), size = 2.4) +
  scale_colour_manual(values = c(transform = "#38bdf8", interaction = "#10b981", extra = "#f59e0b")) +
  labs(title = "AUD-065: K-prop (M4) feature screen, 2026 live checkpoints",
       subtitle = "Out-of-sample loss change vs M4 stage inputs; screen May-Jul, confirm Aug-Sep",
       x = "Delta loss (bps of per-row NLL, negative = better), 95% CI", y = NULL) +
  mlbr::theme_cyber()
plot_obj <- force(g)
ggsave(file.path(fig_dir, "aud065_feature_screen_kprop.png"), plot_obj, width = 11, height = 8, dpi = 300, bg = "#090d16")
saveRDS(plot_obj, file.path(fig_dir, "aud065_feature_screen_kprop.rds"))
arrow::write_parquet(top[, !"label"], file.path(fig_dir, "aud065_feature_screen_kprop.parquet"))
cat(sprintf("-> wrote outputs to %s (%s)\n", out_dir, if (is_smoke) "SMOKE" else "FULL"))
