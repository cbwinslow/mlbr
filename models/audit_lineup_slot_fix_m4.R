#!/usr/bin/env Rscript
# ==============================================================================
# Audit: impact of the lineup-slot fix and the 18-game telemetry backfill on M4
# ==============================================================================
# Re-runs the EXP-053 M4 locked-H2 evaluation (train <= 2026-06-30, test KXMLBKS
# quotes >= 2026-07-01) three ways, without touching EXP-053's published outputs:
#   A  published: old lineup_pocket_k_features, telemetry without the 18 backfilled games
#   B  slot fix:  fixed lineup_pocket_k_features, same telemetry as A
#   C  slot fix + backfill: fixed features, full telemetry
# The old function is loaded from git (`--old-ref`, default the commit before the fix).
# Writes data/gold/audit_lineup_slot_fix_m4_{features,ablation,replay}.parquet.
# Usage: Rscript models/audit_lineup_slot_fix_m4.R [--smoke] [--old-ref <git ref>]
# ==============================================================================
suppressPackageStartupMessages({
  library(arrow); library(dplyr); library(duckdb); library(DBI); library(tibble)
})

args <- commandArgs(trailingOnly = TRUE)
smoke <- "--smoke" %in% args
old_ref <- if ("--old-ref" %in% args) args[which(args == "--old-ref") + 1L] else "d6b640d"

lake <- mlbr::default_lake()
setwd(lake)
source("R/live_kprop_paper_trader.R")
source("R/live_kprop_research.R")
devtools::load_all("pkg/mlbr", quiet = TRUE)  # fixed version from the working tree

# Old lineup_pocket_k_features from git, evaluated inside the package namespace for its helpers.
old_env <- new.env(parent = asNamespace("mlbr"))
old_exprs <- parse(text = system2("git", c("show", sprintf("%s:pkg/mlbr/R/live_survival_features.R", old_ref)), stdout = TRUE))
for (e in old_exprs) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("lineup_pocket_k_features"))) eval(e, old_env)
}
stopifnot(is.function(old_env$lineup_pocket_k_features))
lineup_old <- old_env$lineup_pocket_k_features

BACKFILL_GPKS <- c(822732L, 822960L, 823164L, 823177L, 823521L, 823679L, 823813L, 824126L, 824303L,
                   824369L, 824621L, 824622L, 824784L, 824956L, 825067L, 849816L, 849833L, 849849L)

con <- DBI::dbConnect(duckdb::duckdb())
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB'")

bat_seed <- load_prior_season_batter_seed(lake, 2025L)
sched26 <- load_trader_schedule(lake, 2026L)
live_all <- load_trader_live_ts(lake, 2026L) |>
  mutate(game_date = as.Date(game_date),
         ts_epoch = if (inherits(pitch_end_ts, "POSIXt")) as.numeric(pitch_end_ts)
                    else suppressWarnings(as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")))) |>
  filter(!is.na(ts_epoch))
if (smoke) live_all <- live_all |> filter(game_date <= as.Date("2026-07-10"))

live_pub <- live_all |> filter(!game_pk %in% BACKFILL_GPKS)
variants <- list(
  A_published         = build_live_kprop_checkpoints(live_pub, sched26, bat_seed, lineup_old),
  B_slot_fix          = build_live_kprop_checkpoints(live_pub, sched26, bat_seed),
  C_slot_fix_backfill = build_live_kprop_checkpoints(live_all, sched26, bat_seed)
)

feat_cmp <- inner_join(
  variants$A_published |> select(game_pk, half_inning, inning, n3_old = next3_k_prior),
  variants$B_slot_fix |> select(game_pk, half_inning, inning, n3_new = next3_k_prior),
  by = c("game_pk", "half_inning", "inning")
) |> summarise(n_checkpoints = n(), share_changed = mean(abs(n3_new - n3_old) > 1e-9),
               mean_abs_change = mean(abs(n3_new - n3_old)), max_abs_change = max(abs(n3_new - n3_old)))
print(feat_cmp)

quotes_for <- function(chk_all, label) {
  tr_df <- chk_all |> filter(game_date <= as.Date("2026-06-30"))
  te_df <- chk_all |> filter(game_date >= as.Date("2026-07-01"))
  fit <- mlbr::fit_live_hook_survival(tr_df, newdata = te_df, cross_fit = TRUE)
  stopifnot(isTRUE(fit$used_whiff), isTRUE(fit$used_next3))
  te_df$mu <- fit$predictions$mu_rem
  kxmlbks_first_quotes(con, lake, te_df, from_date = "2026-07-01") |>
    mutate(variant = label,
           p_model = mlbr::live_count_prop_prob(k_so_far, mu, strike, overdispersion = 1.0 / fit$theta_rem),
           next3_z = summary(fit$fit_k_rem)$coefficients["next3_k_prior", "z value"])
}

q_all <- bind_rows(lapply(names(variants), function(v) quotes_for(variants[[v]], v)))
calc_ll <- binary_logloss
ablation <- q_all |> group_by(variant) |>
  summarise(n_quotes = n(), n_games = n_distinct(game_pk), brier = mean((p_model - y_out)^2),
            logloss = calc_ll(p_model, y_out), next3_z = first(next3_z), .groups = "drop") |>
  mutate(delta_ll_bps_vs_A = (logloss - logloss[variant == "A_published"]) * 1e4)
print(ablation)

# Same-quote comparison: only quotes present in all three variants.
common <- q_all |> count(game_pk, sp_mlbam, inning, strike) |> filter(n == length(variants)) |> select(-n)
ablation_common <- q_all |> semi_join(common, by = c("game_pk", "sp_mlbam", "inning", "strike")) |>
  group_by(variant) |> summarise(n_quotes = n(), logloss = calc_ll(p_model, y_out), .groups = "drop") |>
  mutate(delta_ll_bps_vs_A = (logloss - logloss[variant == "A_published"]) * 1e4)
print(ablation_common)

replay <- bind_rows(lapply(names(variants), function(v) {
  bind_rows(lapply(c("T5", "T6"), function(tier) replay_paper_strategy(q_all |> filter(variant == v), tier = tier))) |>
    mutate(variant = v, .before = 1)
}))
print(replay)

if (!smoke) {
  dir.create("data/gold", recursive = TRUE, showWarnings = FALSE)
  write_parquet(feat_cmp, "data/gold/audit_lineup_slot_fix_m4_features.parquet")
  write_parquet(bind_rows(ablation |> mutate(scope = "all_quotes"), ablation_common |> mutate(scope = "common_quotes")),
                "data/gold/audit_lineup_slot_fix_m4_ablation.parquet")
  write_parquet(replay, "data/gold/audit_lineup_slot_fix_m4_replay.parquet")
}
