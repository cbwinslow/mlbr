#!/usr/bin/env Rscript
# Claude-01: robustness of the KXMLBKS paper-trading edge (specs/claude_01_*.md).
# Read-only on market and pitch data. The replay writes its daily summary under
# <lake>/data/paper_trading, so pass a scratch lake whose data/raw links to the real one.
#
#   Rscript models/claude_01_kprop_paper_edge_robustness.R <scratch_lake>

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Usage: claude_01_kprop_paper_edge_robustness.R <scratch_lake>", call. = FALSE)
lake <- args[1]
if (normalizePath(lake) == normalizePath(mlbr::default_lake())) {
  stop("Refusing to run against the real lake; pass a scratch lake.", call. = FALSE)
}
source("R/live_kprop_paper_trader.R")

WINDOWS <- data.frame(
  start = c("2026-05-01", "2026-06-01", "2026-07-01", "2026-08-01", "2026-09-01", "2026-10-01"),
  end   = c("2026-05-31", "2026-06-30", "2026-07-31", "2026-08-31", "2026-09-30", "2026-10-31")
)
LAGS <- c(60L, 120L, 300L, 600L)
cfg0 <- parse_cli_args(c("--tier", "T5"))

# One walk-forward pass per fill delay: each month is fit on everything before it.
quotes_for_lag <- function(lag) {
  bind_rows(lapply(seq_len(nrow(WINDOWS)), function(i) {
    cfg <- cfg0
    cfg$start_date <- WINDOWS$start[i]
    cfg$end_date <- WINDOWS$end[i]
    cfg$fill_lag_sec <- lag
    invisible(capture.output(res <- run_historical_replay(cfg, lake = lake)))
    cat(sprintf("  lag=%ds %s: %d quotes\n", lag, WINDOWS$start[i], nrow(res$quotes)))
    res$quotes
  }))
}

settle <- function(quotes, side = "all", slippage_c = 1, fee = NULL, first_only = FALSE) {
  cfg <- cfg0
  cfg$slippage_c <- slippage_c
  # `fee` is the multiplier applied to games before Kalshi's logged 2026-08-07 change.
  parts <- if (is.null(fee)) list(quotes) else split(quotes, quotes$game_date < as.Date("2026-08-07"))
  sel <- bind_rows(lapply(names(parts) %||% "all", function(nm) {
    p <- if (is.null(fee)) parts[[1]] else parts[[nm]]
    cfg$fee_multiplier <- if (identical(nm, "TRUE")) fee else 0.5
    out <- score_and_select_orders(p, cfg)
    out$fee_m <- cfg$fee_multiplier
    out
  }))
  if (side == "no_only") sel <- filter(sel, side == "NO")
  if (first_only) sel <- sel |> group_by(game_pk, sp_mlbam) |> slice_min(inning, n = 1L, with_ties = FALSE) |> ungroup()
  if (is.null(fee)) return(filter(size_and_settle_paper_orders(sel, cfg)$orders, contracts > 0L))
  bind_rows(lapply(split(sel, sel$fee_m), function(s) {
    cfg$fee_multiplier <- s$fee_m[1]
    size_and_settle_paper_orders(s, cfg)$orders
  })) |> filter(contracts > 0L)
}

# Stake-weighted ROI with a percentile interval from resampling whole clusters.
# `scale = "bankroll"` divides each order by that day's starting bankroll (no compounding weights).
roi_ci <- function(orders, cluster, scale = "dollars", draws = 10000L) {
  if (scale == "bankroll") {
    orders <- mutate(orders, pnl_usd = pnl_usd / sod_bankroll, stake_usd = stake_usd / sod_bankroll)
  }
  agg <- orders |>
    group_by(across(all_of(cluster))) |>
    summarise(pnl = sum(pnl_usd), stake = sum(stake_usd), .groups = "drop")
  set.seed(1)
  idx <- matrix(sample.int(nrow(agg), nrow(agg) * draws, replace = TRUE), nrow = draws)
  boot <- rowSums(matrix(agg$pnl[idx], nrow = draws)) / rowSums(matrix(agg$stake[idx], nrow = draws))
  data.frame(
    n_orders = nrow(orders), n_clusters = nrow(agg),
    roi = sum(agg$pnl) / sum(agg$stake),
    lo = unname(quantile(boot, 0.025)), hi = unname(quantile(boot, 0.975))
  )
}

row <- function(test, setting, side, orders, cluster = "game_date") {
  bind_rows(lapply(c("dollars", "bankroll"), function(scale) {
    cbind(data.frame(test = test, setting = setting, side = side, scale = scale),
          roi_ci(orders, cluster, scale))
  }))
}

cache <- file.path(lake, "claude01_quotes.rds")
if (!file.exists(cache)) saveRDS(setNames(lapply(LAGS, quotes_for_lag), LAGS), cache)
q_by_lag <- readRDS(cache)
q <- q_by_lag[["60"]]

results <- list()
add <- function(x) results[[length(results) + 1L]] <<- x
for (side in c("all", "no_only")) {
  base <- settle(q, side)
  add(row("1 uncertainty", "May-Oct, date clusters", side, base))
  add(row("1 uncertainty", "May-Oct, pitcher-game clusters", side, base, c("game_pk", "sp_mlbam")))
  add(row("2 near-holdout", "May-Jun", side, filter(base, game_date < as.Date("2026-07-01"))))
  add(row("2 near-holdout", "Jul-Oct", side, filter(base, game_date >= as.Date("2026-07-01"))))
  for (m in sort(unique(format(base$game_date, "%Y-%m")))) {
    add(row("3 month", m, side, filter(base, format(game_date, "%Y-%m") == m)))
  }
  for (s in c(0, 1, 2, 3, 5)) add(row("4 slippage", sprintf("%d cents", s), side, settle(q, side, s)))
  for (l in LAGS) add(row("5 fill delay", sprintf("%d s", l), side, settle(q_by_lag[[as.character(l)]], side)))
  add(row("6 fees", "1.0x before Aug 7", side, settle(q, side, fee = 1.0)))
  add(row("7 correlation", "first order per pitcher-game", side, settle(q, side, first_only = TRUE)))
}
# 10. Walk-forward blend of model and market (exploratory).
clip <- function(p) pmin(pmax(p, 0.005), 0.995)
q$mon <- format(q$game_date, "%Y-%m")
months <- sort(unique(q$mon))
blended <- bind_rows(lapply(months[-1], function(m) {
  tr <- filter(q, mon < m, yes_bid > 0, yes_ask < 1, yes_ask >= yes_bid,
               yes_ask - yes_bid <= cfg0$max_spread, !is.na(p_model))
  tr <- mutate(tr, l_mid = qlogis(clip((yes_bid + yes_ask) / 2)), l_model = qlogis(clip(p_model)))
  f <- glm(y_out ~ l_mid + l_model, family = binomial(), data = tr)
  te <- filter(q, mon == m)
  te$p_model <- unname(predict(f, transmute(te, l_mid = qlogis(clip((yes_bid + yes_ask) / 2)),
                                            l_model = qlogis(clip(p_model))), type = "response"))
  te
}))
game_type <- bind_rows(lapply(Sys.glob(file.path(lake, "data/raw/mlbmeta/schedule-2026.parquet")), function(f) {
  arrow::read_parquet(f, col_select = c("game_pk", "game_type"))
})) |> distinct(game_pk, .keep_all = TRUE)
for (side in c("all", "no_only")) {
  add(row("10 blend", "model only, Jun-Oct", side, filter(settle(q, side), game_date >= as.Date("2026-06-01"))))
  add(row("10 blend", "blend, Jun-Oct", side, settle(blended, side)))
}
base_all <- settle(q, "all") |> left_join(game_type, by = "game_pk") |>
  mutate(phase = ifelse(game_type == "R", "regular", "postseason"))
for (ph in c("regular", "postseason")) for (sd in c("YES", "NO")) {
  sub <- filter(base_all, phase == ph, side == sd)
  if (nrow(sub) > 0L) add(row("11 phase and side", paste(ph, sd), "all", sub))
}
results <- bind_rows(results)

# 8. Does the model add anything to the market mid?
info <- q |>
  filter(yes_bid > 0, yes_ask < 1, yes_ask >= yes_bid, yes_ask - yes_bid <= cfg0$max_spread, !is.na(p_model)) |>
  mutate(mid = (yes_bid + yes_ask) / 2, l_mid = qlogis(clip(mid)), l_model = qlogis(clip(p_model)))
fit <- glm(y_out ~ l_mid + l_model, family = binomial(), data = info)
dates <- split(seq_len(nrow(info)), info$game_date)
set.seed(1)
boot <- t(replicate(500L, {
  i <- unlist(dates[sample.int(length(dates), replace = TRUE)], use.names = FALSE)
  b <- coef(glm.fit(cbind(1, info$l_mid[i], info$l_model[i]), info$y_out[i], family = binomial()))
  c(w_model = unname(b[3]),
    brier_diff = mean((info$p_model[i] - info$y_out[i])^2) - mean((info$mid[i] - info$y_out[i])^2))
}))
information <- data.frame(
  n_quotes = nrow(info),
  brier_market = mean((info$mid - info$y_out)^2),
  brier_model = mean((info$p_model - info$y_out)^2),
  brier_diff_lo = unname(quantile(boot[, "brier_diff"], 0.025)),
  brier_diff_hi = unname(quantile(boot[, "brier_diff"], 0.975)),
  w_market = unname(coef(fit)["l_mid"]),
  w_model = unname(coef(fit)["l_model"]),
  w_model_lo = unname(quantile(boot[, "w_model"], 0.025)),
  w_model_hi = unname(quantile(boot[, "w_model"], 0.975))
)

# 9. Do Kalshi results agree with the pitch telemetry strikeout count?
final_k <- load_live_pitches(lake) |>
  group_by(game_pk, sp_mlbam = as.integer(pitcher_id)) |>
  summarise(actual_so = max(sp_cum_k, na.rm = TRUE), .groups = "drop")
agree <- q |>
  distinct(ticker, game_pk, sp_mlbam, strike, y_out) |>
  inner_join(final_k, by = c("game_pk", "sp_mlbam")) |>
  mutate(mismatch = as.integer(actual_so >= ceiling(strike)) != y_out)

verdict_rows <- results |>
  filter((test == "1 uncertainty" & setting == "May-Oct, date clusters") |
           setting %in% c("2 cents", "120 s"))

options(width = 160)
cat("\n=== ROI with 95% intervals ===\n")
print(mutate(results, across(c(roi, lo, hi), ~ sprintf("%+.2f%%", 100 * .x))), row.names = FALSE)
cat("\n=== Model vs market ===\n")
print(information, row.names = FALSE)
cat(sprintf("\n=== Settlement check: %d of %d markets disagree ===\n", sum(agree$mismatch), nrow(agree)))
if (any(agree$mismatch)) print(head(filter(agree, mismatch), 10))
cat("\n=== Pre-registered verdict ===\n")
for (s in c("all", "no_only")) for (sc in c("dollars", "bankroll")) {
  v <- filter(verdict_rows, side == s, scale == sc)
  cat(sprintf("%s [%s]: %s (lowest interval bound %+.2f%%)\n", s, sc,
              if (all(v$lo > 0)) "HOLDS" else "UNPROVEN", 100 * min(v$lo)))
}

stem <- "models/claude_01_kprop_paper_edge_robustness"
write.csv(results, paste0(stem, ".csv"), row.names = FALSE)
write.csv(information, paste0(stem, "_information.csv"), row.names = FALSE)
plot_df <- results |> filter(scale == "bankroll", !test %in% c("3 month", "11 phase and side")) |> mutate(label = paste(sub("^[0-9] ", "", test), setting, sep = ": "))
fig <- ggplot(plot_df, aes(roi, factor(label, levels = rev(unique(label))), colour = side)) +
  geom_vline(xintercept = 0, colour = "#f43f5e", linetype = "dashed") +
  geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(width = 0.6)) +
  scale_x_continuous(labels = function(x) sprintf("%+.0f%%", 100 * x)) +
  scale_colour_manual(values = c(all = "#38bdf8", no_only = "#10b981")) +
  labs(title = "KXMLBKS paper edge under stress, 2026 May-Oct walk-forward",
       subtitle = "ROI weighted by stake as a share of daily bankroll, 95% bootstrap intervals", x = NULL, y = NULL, colour = NULL) +
  mlbr::theme_cyber() +
  theme(plot.title.position = "plot")
ggsave(paste0(stem, ".png"), fig, width = 10, height = 7, dpi = 300)
saveRDS(fig, paste0(stem, ".rds"))
