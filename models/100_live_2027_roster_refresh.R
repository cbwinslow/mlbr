#!/usr/bin/env Rscript
# ==============================================================================
# EXP-100: Live 2026-2027 Offseason 40-Man Roster & Transactions Refresh +
#          PECOTA-Bio v4 10,000-Season Bracket & Polymarket CLOB Re-Audit
#
# Spec:   specs/100_live_2027_roster_refresh.md
# Linear: CLO-369 (Project P-CLO-6)
# Usage:
#   Rscript models/100_live_2027_roster_refresh.R --smoke
#   Rscript models/100_live_2027_roster_refresh.R --full
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(arrow)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
  library(jsonlite)
})

source("R/ingest/snapshot_rosters_daily.R")
source("R/ingest/venue_adapters.R")

t0 <- proc.time()[["elapsed"]]
args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args

repo <- normalizePath(".", mustWork = TRUE)
lake <- mlbr::default_lake()

out_proc  <- if (is_smoke) file.path(tempdir(), "exp100_smoke") else file.path(lake, "data", "processed")
out_mod   <- if (is_smoke) out_proc else file.path(repo, "models")
out_paper <- file.path(lake, "data", "paper_trading")
dir.create(out_proc,  recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,   recursive = TRUE, showWarnings = FALSE)
dir.create(out_paper, recursive = TRUE, showWarnings = FALSE)

N_SEASONS <- if (is_smoke) 1500L else 10000L
SEED_MAIN <- 2026098L  # CRN matched to EXP-098
CARRY_10M <- 0.0425 * (10 / 12)
PV_1      <- 1.0 / (1.0 + CARRY_10M)

cat(sprintf("=== EXP-100 Live 2027 Roster Refresh & Bracket Rescore [%s | N_SIM=%d] ===\n",
            if (is_smoke) "SMOKE" else "FULL", N_SEASONS))

TEAM_NAME_MAP <- tibble::tribble(
  ~team, ~full_name,
  "AZ",  "Arizona Diamondbacks", "ATL", "Atlanta Braves",      "BAL", "Baltimore Orioles",
  "BOS", "Boston Red Sox",       "CHC", "Chicago Cubs",        "CWS", "Chicago White Sox",
  "CIN", "Cincinnati Reds",      "CLE", "Cleveland Guardians", "COL", "Colorado Rockies",
  "DET", "Detroit Tigers",       "HOU", "Houston Astros",      "KC",  "Kansas City Royals",
  "LAA", "Los Angeles Angels",   "LAD", "Los Angeles Dodgers", "MIA", "Miami Marlins",
  "MIL", "Milwaukee Brewers",    "MIN", "Minnesota Twins",     "NYM", "New York Mets",
  "NYY", "New York Yankees",     "ATH", "Athletics",           "PHI", "Philadelphia Phillies",
  "PIT", "Pittsburgh Pirates",   "SD",  "San Diego Padres",    "SF",  "San Francisco Giants",
  "SEA", "Seattle Mariners",     "STL", "St. Louis Cardinals", "TB",  "Tampa Bay Rays",
  "TEX", "Texas Rangers",        "TOR", "Toronto Blue Jays",   "WSH", "Washington Nationals"
)

theme_dark_cyber <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background   = element_rect(fill = "#090d16", color = NA),
      panel.background  = element_rect(fill = "#111827", color = "#1e293b", linewidth = 0.5),
      panel.grid.major  = element_line(color = "#1e293b", linewidth = 0.35),
      panel.grid.minor  = element_blank(),
      text              = element_text(color = "#e2e8f0"),
      axis.text         = element_text(color = "#94a3b8"),
      axis.title        = element_text(color = "#e2e8f0", face = "bold"),
      plot.title        = element_text(color = "#f8fafc", face = "bold", size = base_size + 3),
      plot.subtitle     = element_text(color = "#94a3b8", size = base_size - 0.5),
      plot.caption      = element_text(color = "#64748b", size = base_size - 2),
      legend.background = element_rect(fill = "#090d16", color = NA),
      legend.key        = element_rect(fill = "#111827", color = NA),
      legend.text       = element_text(color = "#cbd5e1"),
      strip.background  = element_rect(fill = "#1e293b", color = NA),
      strip.text        = element_text(color = "#38bdf8", face = "bold")
    )
}

save_4assets <- function(stem, gg_obj, pl_obj, data_df, w = 11, h = 6.5) {
  p_png <- file.path(out_mod, paste0(stem, ".png"))
  p_rds <- file.path(out_mod, paste0(stem, ".rds"))
  p_par <- file.path(out_mod, paste0(stem, ".parquet"))
  p_htm <- file.path(out_mod, paste0(stem, ".html"))
  ggsave(p_png, plot = gg_obj, width = w, height = h, dpi = 300, bg = "#090d16")
  saveRDS(list(ggplot = gg_obj, plotly = pl_obj), p_rds)
  arrow::write_parquet(data_df, p_par, compression = "zstd")
  htmlwidgets::saveWidget(pl_obj, p_htm, selfcontained = TRUE, background = "#090d16")
  unlink(file.path(out_mod, paste0(stem, "_files")), recursive = TRUE, force = TRUE)
}

# ------------------------------------------------------------------------------
# [1/4] Gate 1 — Live 40-Man Roster Reassignment & Player WAR-Equivalent Valuation
# ------------------------------------------------------------------------------
cat("[1/4] Loading latest 2027 Bronze roster/transactions snapshots & computing WAR transfers...\n")

r_path  <- latest_roster_snapshot(lake, 2027L)
tx_path <- latest_transactions_snapshot(lake, 2027L)
stopifnot(!is.null(r_path), file.exists(r_path))

roster_live <- arrow::read_parquet(r_path) |> as_tibble()
tx_live     <- if (!is.null(tx_path) && file.exists(tx_path)) arrow::read_parquet(tx_path) |> as_tibble() else tibble()
roster_snap_date <- sub("^snapshot_date=(.*)\\.parquet$", "\\1", basename(r_path))

proj_base <- arrow::read_parquet(file.path(lake, "data/processed/exp089_pecota_bio_v3_2027_players.parquet")) |>
  as_tibble()
v4_base   <- arrow::read_parquet(file.path(lake, "data/processed/exp098_2027_teams_bracket_v4.parquet")) |>
  as_tibble()

# Reassign players onto live 40-man rosters & drop blowout position-player pitching rows (M1)
players_live_raw <- apply_roster_snapshot_to_projections(proj_base, roster_live) |>
  as_tibble()
bat_ids <- unique(players_live_raw$player_id[players_live_raw$role == "Batter"])
players_live <- players_live_raw |>
  filter(!(role == "Pitcher" & player_id %in% bat_ids & coalesce(volume_prev, 0) < 40))

# B1 FIX: Exact per-PA ISO conversion & non-double-counted singles/XBH reconstruction
compute_batter_woba <- function(bb_proj, k_proj, hr_proj, iso_proj) {
  bb_r       <- coalesce(bb_proj,  0.085)
  k_r        <- coalesce(k_proj,   0.225)
  hr_r       <- coalesce(hr_proj,  0.032)
  iso_r      <- coalesce(iso_proj, 0.145)
  bip_r      <- pmax(1.0 - bb_r - k_r - hr_r, 0.45)
  iso_pa     <- iso_r * (1.0 - bb_r)
  f_3b       <- 0.085
  non_hr_xbh <- pmax(iso_pa - 3.0 * hr_r, 0.0) / (1.0 + f_3b)
  singles_r  <- pmax(bip_r * 0.292 - non_hr_xbh, 0.05)
  0.69 * bb_r + 0.89 * singles_r +
    1.27 * (non_hr_xbh * (1.0 - f_3b)) + 1.62 * (non_hr_xbh * f_3b) + 2.10 * hr_r
}

players_live <- players_live |>
  mutate(woba_proj = if_else(role == "Batter", compute_batter_woba(bb_proj, k_proj, hr_proj, v3_stat), NA_real_))

bat_sub <- players_live |> filter(role == "Batter")
pit_sub <- players_live |> filter(role == "Pitcher")

woba_lg   <- stats::weighted.mean(bat_sub$woba_proj, w = pmax(bat_sub$volume_prev, 1), na.rm = TRUE)
woba_repl <- woba_lg - (20.0 * 1.15 / 600.0)
fip_lg    <- stats::weighted.mean(pit_sub$v3_stat,   w = pmax(pit_sub$volume_prev, 1), na.rm = TRUE)

# B2 & M3 FIX: Role-tiered playing-time regression + calibrated SP/RP replacement FIP (+1.25/+0.90)
players_val <- players_live |>
  mutate(
    v_prev = coalesce(volume_prev, 0.0),
    vol_proj = case_when(
      role == "Batter"  & v_prev < 50.0  ~ v_prev,
      role == "Batter"                   ~ pmin(0.70 * v_prev + 0.30 * 250.0, 680.0),
      role == "Pitcher" & v_prev >= 350  ~ pmin(0.75 * v_prev + 0.25 * 550.0, 820.0),
      role == "Pitcher" & v_prev >= 40   ~ 0.70 * v_prev + 0.30 * 180.0,
      role == "Pitcher"                  ~ v_prev,
      TRUE ~ 0.0
    ),
    fip_repl = if_else(role == "Pitcher", if_else(v_prev >= 350, fip_lg + 1.25, fip_lg + 0.90), NA_real_),
    war_proj = case_when(
      role == "Batter"  ~ pmin(pmax(((woba_proj - woba_repl) / 1.15) * (vol_proj / 10.0), -0.5), 7.5),
      role == "Pitcher" ~ pmin(pmax(((fip_repl - coalesce(v3_stat, fip_lg)) * (vol_proj / 4.25)) / (9.0 * 10.0), -0.5), 7.5),
      TRUE ~ 0.0
    )
  ) |>
  dplyr::select(-v_prev)

cat(sprintf("    Calibrated Anchors: woba_lg=%.4f (repl=%.4f) | fip_lg=%.3f (SP repl=%.3f, RP repl=%.3f)\n",
            woba_lg, woba_repl, fip_lg, fip_lg + 1.25, fip_lg + 0.90))

# Compute strictly zero-sum team deltas under Scenario A (Verified Moves Only) and Scenario B (Full 40-Man + Repl)
movers <- players_val |> filter(roster_status == "MOVED")
fa_out <- players_val |> filter(roster_status == "FREE_AGENT_OR_NON40")

war_in <- movers |> group_by(team = team_live) |>
  summarise(n_in = n_distinct(player_id), war_in = sum(war_proj, na.rm = TRUE), .groups = "drop")
war_out <- movers |> group_by(team = team_prev) |>
  summarise(n_out = n_distinct(player_id), war_out = sum(war_proj, na.rm = TRUE), .groups = "drop")
war_fa <- fa_out |> group_by(team = team_prev) |>
  summarise(n_fa_out = n_distinct(player_id), war_fa_out = sum(war_proj, na.rm = TRUE), .groups = "drop")

team_moves <- v4_base |>
  dplyr::select(team, league, division, mean_wins_v4, sd_wins_v4, p_playoffs_v4, p_pennant_v4, p_ws_v4) |>
  left_join(war_in,  by = "team") |>
  left_join(war_out, by = "team") |>
  left_join(war_fa,  by = "team") |>
  mutate(
    n_in       = coalesce(n_in, 0L),
    n_out      = coalesce(n_out, 0L),
    n_fa_out   = coalesce(n_fa_out, 0L),
    war_in     = coalesce(war_in, 0.0),
    war_out    = coalesce(war_out, 0.0),
    war_fa_out = coalesce(war_fa_out, 0.0),
    # Scenario A: Verified 40-man transfers only (strictly zero-sum by conservation!)
    delta_wins_moves = war_in - war_out,
    # Scenario B: Verified transfers + unsigned FA/non-40 departures backfilled at 0.0 WAR, league-centered
    raw_full40 = (war_in - war_out) - war_fa_out,
    delta_wins_full40 = raw_full40 - mean(raw_full40),
    fa_exposure_wins  = delta_wins_full40 - delta_wins_moves,
    mean_wins_moves_in  = pmin(pmax(mean_wins_v4 + delta_wins_moves,  50.0), 110.0),
    mean_wins_full40_in = pmin(pmax(mean_wins_v4 + delta_wins_full40, 50.0), 110.0)
  )

# Re-center post-clamp inputs to exact 81.0 league average
team_moves <- team_moves |>
  mutate(
    mean_wins_moves_in  = mean_wins_moves_in  - mean(mean_wins_moves_in)  + 81.0,
    mean_wins_full40_in = mean_wins_full40_in - mean(mean_wins_full40_in) + 81.0
  )

# Gate 1 Hard Invariants
stopifnot(
  nrow(team_moves) == 30L,
  abs(sum(team_moves$delta_wins_moves))  < 1e-9,
  abs(sum(team_moves$delta_wins_full40)) < 1e-9,
  !anyNA(team_moves$mean_wins_moves_in),
  !anyNA(team_moves$mean_wins_full40_in)
)

cat(sprintf("    Snapshot %s: %d 40-man players | %d transactions | %d MOVED | %d FREE_AGENT_OR_NON40\n",
            roster_snap_date, nrow(roster_live), nrow(tx_live), nrow(movers), nrow(fa_out)))
cat("    Top 6 Winter Winners (Verified Moves Only):\n")
print(team_moves |> arrange(desc(delta_wins_moves)) |>
        dplyr::select(team, n_in, n_out, war_in, war_out, delta_wins_moves, fa_exposure_wins) |> head(6))
cat("    Top 6 Winter Losers (Verified Moves Only):\n")
print(team_moves |> arrange(delta_wins_moves) |>
        dplyr::select(team, n_in, n_out, war_in, war_out, delta_wins_moves, fa_exposure_wins) |> head(6))

# ------------------------------------------------------------------------------
# [2/4] Gate 2 — CRN 10,000-Season 2027 Playoff Bracket Simulation
# ------------------------------------------------------------------------------
cat(sprintf("[2/4] Running CRN %s-Season 12-Team Playoff Bracket Simulations...\n",
            format(N_SEASONS, big.mark = ",")))

sim_series <- function(p_a, p_b, best_of) {
  p_g <- (p_a * (1 - p_b)) / (p_a * (1 - p_b) + p_b * (1 - p_a))
  need <- (best_of + 1L) %/% 2L
  stats::pbinom(need - 1L, size = best_of, prob = p_g, lower.tail = FALSE)
}

run_bracket_sim <- function(mean_w_vec, sd_w_vec, lg_vec, div_vec, n_sim, seed) {
  n_tm <- length(mean_w_vec)
  p_vec <- mean_w_vec / 162.0
  al_idx <- which(lg_vec == "AL")
  nl_idx <- which(lg_vec == "NL")
  al_divs <- split(al_idx, div_vec[al_idx])
  nl_divs <- split(nl_idx, div_vec[nl_idx])

  play_lg <- function(w_row, div_list) {
    div_w <- vapply(div_list, function(ix) ix[which.max(w_row[ix])], integer(1))
    div_w <- div_w[order(w_row[div_w], decreasing = TRUE)]
    rem   <- setdiff(unlist(div_list), div_w)
    wc_w  <- rem[order(w_row[rem], decreasing = TRUE)][1:3]
    seeds <- c(div_w, wc_w)
    w_36  <- if (stats::runif(1) < sim_series(p_vec[seeds[3]], p_vec[seeds[6]], 3L)) seeds[3] else seeds[6]
    w_45  <- if (stats::runif(1) < sim_series(p_vec[seeds[4]], p_vec[seeds[5]], 3L)) seeds[4] else seeds[5]
    w_ds1 <- if (stats::runif(1) < sim_series(p_vec[seeds[1]], p_vec[w_45],     5L)) seeds[1] else w_45
    w_ds2 <- if (stats::runif(1) < sim_series(p_vec[seeds[2]], p_vec[w_36],     5L)) seeds[2] else w_36
    champ <- if (stats::runif(1) < sim_series(p_vec[w_ds1],    p_vec[w_ds2],    7L)) w_ds1    else w_ds2
    list(seeds = seeds, champ = champ)
  }

  set.seed(seed)
  wins_mat <- matrix(0.0, nrow = n_sim, ncol = n_tm)
  po_cnt <- integer(n_tm); pen_cnt <- integer(n_tm); ws_cnt <- integer(n_tm)
  for (s in seq_len(n_sim)) {
    w_raw <- stats::rnorm(n_tm, mean = mean_w_vec, sd = sd_w_vec)
    w_raw <- pmin(pmax(w_raw - mean(w_raw) + 81.0, 42.0), 118.0)
    wins_mat[s, ] <- w_raw
    al_r <- play_lg(w_raw, al_divs)
    nl_r <- play_lg(w_raw, nl_divs)
    po_cnt[c(al_r$seeds, nl_r$seeds)] <- po_cnt[c(al_r$seeds, nl_r$seeds)] + 1L
    pen_cnt[c(al_r$champ, nl_r$champ)] <- pen_cnt[c(al_r$champ, nl_r$champ)] + 1L
    ws_w <- if (stats::runif(1) < sim_series(p_vec[al_r$champ], p_vec[nl_r$champ], 7L)) al_r$champ else nl_r$champ
    ws_cnt[ws_w] <- ws_cnt[ws_w] + 1L
  }
  tibble(
    mean_wins  = colMeans(wins_mat),
    sd_wins    = apply(wins_mat, 2, stats::sd),
    p_playoffs = po_cnt / n_sim,
    p_pennant  = pen_cnt / n_sim,
    p_ws       = ws_cnt / n_sim
  )
}

# Match ADR-098 preseason true-talent SD (~8.5 W) and CRN seed across all 3 scenarios
sd_sim <- pmax(team_moves$sd_wins_v4, 8.2)
sim_base   <- run_bracket_sim(team_moves$mean_wins_v4,        sd_sim, team_moves$league, team_moves$division, N_SEASONS, SEED_MAIN + 2027L)
sim_moves  <- run_bracket_sim(team_moves$mean_wins_moves_in,  sd_sim, team_moves$league, team_moves$division, N_SEASONS, SEED_MAIN + 2027L)
sim_full40 <- run_bracket_sim(team_moves$mean_wins_full40_in, sd_sim, team_moves$league, team_moves$division, N_SEASONS, SEED_MAIN + 2027L)

bracket_100 <- team_moves |>
  mutate(
    mean_wins_base   = sim_base$mean_wins,
    p_playoffs_base  = sim_base$p_playoffs,
    p_pennant_base   = sim_base$p_pennant,
    p_ws_base        = sim_base$p_ws,
    mean_wins_moves  = sim_moves$mean_wins,
    sd_wins_moves    = sim_moves$sd_wins,
    p_playoffs_moves = sim_moves$p_playoffs,
    p_pennant_moves  = sim_moves$p_pennant,
    p_ws_moves       = sim_moves$p_ws,
    mean_wins_full40 = sim_full40$mean_wins,
    p_playoffs_full40 = sim_full40$p_playoffs,
    p_pennant_full40  = sim_full40$p_pennant,
    p_ws_full40       = sim_full40$p_ws,
    delta_ws_moves_bps  = 10000 * (p_ws_moves  - p_ws_base),
    delta_ws_full40_bps = 10000 * (p_ws_full40 - p_ws_base)
  ) |>
  arrange(desc(p_ws_moves))

cat("    Top 10 2027 WS Contenders (EXP-100 Live 2027-01-02 Rosters, S_Moves_Only):\n")
print(bracket_100 |>
        dplyr::select(team, mean_wins_base, delta_wins_moves, mean_wins_moves,
                      p_playoffs_moves, p_ws_base, p_ws_moves, delta_ws_moves_bps) |>
        head(10))

# ------------------------------------------------------------------------------
# [3/4] Gate 3 — Live Polymarket 2027 CLOB Re-Audit (ADR-098 Strict Active Only)
# ------------------------------------------------------------------------------
cat("[3/4] Re-auditing Live Keyless Polymarket 2027 WS & Advance-to-WS CLOB Books...\n")

pm_raw <- fetch_polymarket_mlb_markets(limit = 15L)
pm_ws  <- pm_raw |> filter(grepl("World Series Champion 2027", event_title, ignore.case = TRUE)) |>
  mutate(market_group = "WS_Champion_2027")
pm_pen <- pm_raw |> filter(grepl("advance to 2027 World Series", event_title, ignore.case = TRUE)) |>
  mutate(market_group = "Advance_to_WS_2027")
pm_both <- bind_rows(pm_ws, pm_pen)

match_team <- function(q_vec) {
  vapply(q_vec, function(q) {
    hit <- TEAM_NAME_MAP$team[vapply(TEAM_NAME_MAP$full_name, function(fn) grepl(fn, q, fixed = TRUE), logical(1))]
    if (length(hit) >= 1L) hit[1L] else NA_character_
  }, character(1))
}

pm_matched <- pm_both |>
  mutate(team = match_team(question)) |>
  filter(!is.na(team)) |>
  distinct(market_group, team, .keep_all = TRUE)
stopifnot(nrow(pm_matched) > 0L)

book_rows <- lapply(seq_len(nrow(pm_matched)), function(idx) {
  tok <- pm_matched$yes_token_id[idx]
  if (is.na(tok) || !nzchar(tok)) {
    return(tibble(yes_token_id = tok, clob_bid = NA_real_, clob_ask = NA_real_,
                  bid_depth_usd = 0.0, ask_depth_usd = 0.0))
  }
  bk <- tryCatch(fetch_polymarket_clob_book(tok), error = function(e) NULL)
  if (is.null(bk)) {
    return(tibble(yes_token_id = tok, clob_bid = NA_real_, clob_ask = NA_real_,
                  bid_depth_usd = 0.0, ask_depth_usd = 0.0))
  }
  tibble(yes_token_id = tok, clob_bid = bk$best_bid, clob_ask = bk$best_ask,
         bid_depth_usd = bk$bid_depth_usd, ask_depth_usd = bk$ask_depth_usd)
})
books_df <- bind_rows(book_rows)

pm_live <- pm_matched |>
  left_join(books_df, by = "yes_token_id") |>
  mutate(
    snapshot_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    yes_bid      = if_else(coalesce(bid_depth_usd, 0.0) > 0 & is.finite(clob_bid), clob_bid, NA_real_),
    yes_ask      = if_else(coalesce(ask_depth_usd, 0.0) > 0 & is.finite(clob_ask), clob_ask, NA_real_),
    is_two_sided = is.finite(yes_bid) & is.finite(yes_ask) & yes_ask >= yes_bid - 1e-9,
    yes_mid      = if_else(is_two_sided, 0.5 * (yes_bid + yes_ask), NA_real_),
    spread       = if_else(is_two_sided, pmax(yes_ask - yes_bid, 0.0), NA_real_),
    no_ask       = if_else(is.finite(yes_bid), pmin(pmax(1.0 - yes_bid, 0.001), 0.999), NA_real_)
  )

snap_date <- substr(pm_live$snapshot_utc[1L], 1L, 10L)
if (!is_smoke) {
  arrow::write_parquet(pm_live, file.path(out_paper, sprintf("polymarket_2027_ws_snapshot_%s.parquet", snap_date)),
                       compression = "zstd")
}

audit_futures <- pm_live |>
  inner_join(bracket_100, by = "team") |>
  mutate(
    model_prob      = if_else(market_group == "WS_Champion_2027", p_ws_moves, p_pennant_moves),
    prob_sum_target = if_else(market_group == "WS_Champion_2027", 1.0, 2.0)
  ) |>
  group_by(market_group) |>
  mutate(
    n_active_grp   = sum(is_two_sided, na.rm = TRUE),
    full_book_cov  = n_active_grp == n(),
    mid_sum        = sum(yes_mid[is_two_sided], na.rm = TRUE),
    mod_sum_active = sum(model_prob[is_two_sided], na.rm = TRUE),
    # M2 FIX: Only normalize against full prob_sum_target when all 30 teams have active books
    norm_mkt_prob  = if_else(is_two_sided & full_book_cov & mid_sum > 0, prob_sum_target * (yes_mid / mid_sum), NA_real_),
    net_ev_yes     = if_else(is.finite(yes_ask), model_prob * PV_1 - yes_ask, NA_real_),
    net_ev_no      = if_else(is.finite(no_ask),  (1.0 - model_prob) * PV_1 - no_ask, NA_real_),
    best_side      = case_when(
      !is.finite(net_ev_yes) & !is.finite(net_ev_no) ~ NA_character_,
      !is.finite(net_ev_no)  ~ "YES",
      !is.finite(net_ev_yes) ~ "NO",
      net_ev_yes >= net_ev_no ~ "YES",
      TRUE ~ "NO"
    ),
    best_net_ev = case_when(best_side == "YES" ~ net_ev_yes, best_side == "NO" ~ net_ev_no, TRUE ~ NA_real_),
    best_cost   = case_when(best_side == "YES" ~ yes_ask,    best_side == "NO" ~ no_ask,    TRUE ~ NA_real_),
    best_depth  = case_when(best_side == "YES" ~ ask_depth_usd, best_side == "NO" ~ bid_depth_usd, TRUE ~ 0.0),
    gate3_pass  = is_two_sided & is.finite(best_net_ev) & (best_net_ev > 0.02) &
                  (best_depth >= 250.0) & (spread <= 0.05),
    # B3 FIX: Compute Bregman KL strictly over matching re-normalized probability simplexes (Gibbs >= 0)
    p_simplex   = if_else(is_two_sided & mod_sum_active > 0, model_prob / mod_sum_active, NA_real_),
    q_simplex   = if_else(is_two_sided & mid_sum > 0,        yes_mid    / mid_sum,        NA_real_),
    kl_term     = if_else(is_two_sided & is.finite(p_simplex) & is.finite(q_simplex),
                          p_simplex * log(pmax(p_simplex, 1e-6) / pmax(q_simplex, 1e-6)), NA_real_)
  ) |>
  ungroup()

mkt_summary <- audit_futures |>
  group_by(market_group) |>
  summarise(
    n_teams           = n(),
    n_two_sided_books = sum(is_two_sided, na.rm = TRUE),
    full_book_cov     = all(full_book_cov),
    ask_overround     = if (all(full_book_cov)) sum(yes_ask[is_two_sided], na.rm = TRUE) - first(prob_sum_target) else NA_real_,
    bid_underround    = if (all(full_book_cov)) first(prob_sum_target) - sum(yes_bid[is_two_sided], na.rm = TRUE) else NA_real_,
    med_spread        = stats::median(spread[is_two_sided], na.rm = TRUE),
    mean_spread       = mean(spread[is_two_sided], na.rm = TRUE),
    med_ask_depth_usd = stats::median(ask_depth_usd[is_two_sided], na.rm = TRUE),
    tot_ask_depth_usd = sum(ask_depth_usd[is_two_sided], na.rm = TRUE),
    bregman_kl_nats   = if (all(full_book_cov)) sum(kl_term, na.rm = TRUE) else NA_real_,
    n_gate3_pass      = sum(gate3_pass, na.rm = TRUE),
    max_net_ev_bps    = if (any(is_two_sided)) 10000 * max(best_net_ev[is_two_sided], na.rm = TRUE) else NA_real_,
    .groups = "drop"
  )
stopifnot(all(mkt_summary$bregman_kl_nats >= -1e-9, na.rm = TRUE))

ws_flb   <- audit_futures |> filter(market_group == "WS_Champion_2027", is_two_sided, model_prob > 0.002, norm_mkt_prob > 0.002)
stopifnot(nrow(ws_flb) >= 5L)
flb_fit  <- stats::lm(qlogis(model_prob) ~ qlogis(norm_mkt_prob), data = ws_flb)
flb_coef <- summary(flb_fit)$coefficients
beta_hat <- flb_coef[2, 1]
beta_se  <- flb_coef[2, 2]
t_vs_1   <- (beta_hat - 1.0) / beta_se
p_vs_1   <- 2.0 * stats::pt(-abs(t_vs_1), df = flb_fit$df.residual)

cat("    Gate 3 Live Polymarket 2027 Active CLOB Microstructure Summary:\n")
print(mkt_summary)
cat(sprintf("    WS Champion FLB Logit Test (H0: beta = 1): beta = %.3f (SE = %.3f, t_vs_1 = %+.3f, p_vs_1 = %.4f)\n",
            beta_hat, beta_se, t_vs_1, p_vs_1))

# ------------------------------------------------------------------------------
# [4/4] Persist ADR-021-Clean Gold Parquets & 3 Dark Cyber 4-Asset Figures
# ------------------------------------------------------------------------------
cat("[4/4] Writing ADR-021-Clean Gold Parquets & 3 Dark Cyber 4-Asset Figures...\n")

# B4 FIX (ADR-021): Prevent algebraic inversion of raw Polymarket prices by omitting
# kelly_full, model_prob, norm_mkt_prob from EV exports and coarsening EV to 25-bps bins.
audit_gold <- audit_futures |>
  transmute(
    market_group, team, league, division, is_two_sided, full_book_cov,
    best_side,
    best_net_ev_bin_bps = round((10000 * best_net_ev) / 25) * 25,
    best_depth_bin_usd  = round(best_depth / 5) * 5,
    gate3_pass,
    med_spread_grp  = ave(spread, market_group, FUN = function(x) stats::median(x, na.rm = TRUE)),
    mean_spread_grp = ave(spread, market_group, FUN = function(x) mean(x, na.rm = TRUE))
  ) |>
  mlbr::mlbr_strip_public_market_cols()

arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(players_val),
                     file.path(out_proc, "exp100_2027_players_live_rosters.parquet"), compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(bracket_100),
                     file.path(out_proc, "exp100_2027_teams_bracket_live.parquet"), compression = "zstd")
arrow::write_parquet(audit_gold,
                     file.path(out_proc, "exp100_polymarket_2027_live_recheck.parquet"), compression = "zstd")

# --- Figure 1: 2027 Offseason Win Shifts (Verified Moves vs Full 40-Man + Repl) ---
f1_df <- bracket_100 |>
  arrange(delta_wins_moves) |>
  mutate(
    team_lbl = factor(team, levels = team),
    dir_lbl  = if_else(delta_wins_moves >= 0, "Net Talent Gain", "Net Talent Loss")
  )

gg1 <- ggplot(f1_df, aes(y = team_lbl)) +
  geom_vline(xintercept = 0, color = "#f8fafc", linewidth = 0.5) +
  geom_segment(aes(x = delta_wins_moves, xend = delta_wins_full40, yend = team_lbl),
               color = "#64748b", linewidth = 1.0, alpha = 0.7) +
  geom_col(aes(x = delta_wins_moves, fill = dir_lbl), width = 0.65, alpha = 0.85) +
  geom_point(aes(x = delta_wins_full40), color = "#f59e0b", size = 2.5) +
  scale_fill_manual(values = c("Net Talent Gain" = "#10b981", "Net Talent Loss" = "#f43f5e")) +
  labs(
    title = sprintf("EXP-100: 2027 Offseason Team Win Shifts (Live 40-Man Rosters, %s)", roster_snap_date),
    subtitle = "Bars = Verified 40-Man Moves Only (S_Moves_Only) | Amber Dots = Full 40-Man + Replacement Backfill (FA Exposure)",
    x = "Projected 2027 Win Shift vs. EXP-098 End-of-2026 Baseline (Wins)", y = NULL, fill = "Verified Moves",
    caption = sprintf("mlbr EXP-100 | %d Verified Movers & %d Unsigned FA/Non-40 | Zero-Sum League Centered | Dark Cyber", nrow(movers), nrow(fa_out))
  ) +
  theme_dark_cyber()

pl1 <- plotly::plot_ly(data = f1_df, y = ~team_lbl, x = ~delta_wins_moves, color = ~dir_lbl,
                       colors = c("Net Talent Gain" = "#10b981", "Net Talent Loss" = "#f43f5e"),
                       type = "bar", orientation = "h",
                       hovertemplate = "<b>%{y}</b><br>Verified Moves: %{x:+.2f} W<br>Full 40-Man + Repl: %{customdata:+.2f} W<extra></extra>",
                       customdata = ~delta_wins_full40) |>
  plotly::add_markers(x = ~delta_wins_full40, y = ~team_lbl, inherit = FALSE,
                      name = "Full 40-Man + Repl (FA Exposure)",
                      marker = list(color = "#f59e0b", size = 7),
                      hovertemplate = "<b>%{y}</b><br>Full 40-Man + Repl: %{x:+.2f} W<extra></extra>") |>
  plotly::layout(
    title = list(text = "EXP-100: 2027 Offseason Win Shifts (Verified Moves vs FA Exposure)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Projected Win Shift (Wins)", gridcolor = "#1e293b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4assets("fig_100_offseason_win_shifts", gg1, pl1, f1_df, w = 11, h = 7.5)

# --- Figure 2: 2027 World Series Probability Shift (EXP-100 Live vs EXP-098) ---
f2_df <- bracket_100 |>
  arrange(desc(p_ws_moves)) |>
  slice_head(n = 16L) |>
  mutate(team_lbl = factor(team, levels = rev(team)))

gg2 <- ggplot(f2_df, aes(y = team_lbl)) +
  geom_segment(aes(x = p_ws_base * 100, xend = p_ws_moves * 100, yend = team_lbl),
               color = "#38bdf8", linewidth = 1.2, alpha = 0.85) +
  geom_point(aes(x = p_ws_base * 100),  color = "#94a3b8", size = 3.0) +
  geom_point(aes(x = p_ws_moves * 100), color = "#10b981", size = 3.6) +
  geom_text(aes(x = pmax(p_ws_base, p_ws_moves) * 100 + 0.45,
                label = sprintf("%.1f%% (%+.0f bps)", p_ws_moves * 100, delta_ws_moves_bps)),
            hjust = 0, size = 2.9, color = "#e2e8f0") +
  xlim(0, max(f2_df$p_ws_moves, f2_df$p_ws_base) * 100 + 4.5) +
  labs(
    title = "EXP-100: Top 16 2027 World Series Contenders — Live Roster Refresh vs. EXP-098",
    subtitle = "Slate = EXP-098 End-of-2026 Rosters | Emerald = EXP-100 Live 40-Man Rosters (CRN 10,000-Season Bracket)",
    x = "Simulated 2027 World Series Title Probability (%)", y = NULL,
    caption = sprintf("mlbr EXP-100 | Common Random Numbers (N=%s) | Preseason SD ~ 8.5 W | Dark Cyber", format(N_SEASONS, big.mark = ","))
  ) +
  theme_dark_cyber()

pl2 <- plotly::plot_ly(data = f2_df) |>
  plotly::add_markers(x = ~(p_ws_base * 100), y = ~team_lbl, name = "EXP-098 Baseline",
                      marker = list(color = "#94a3b8", size = 9),
                      hovertemplate = "<b>%{y}</b><br>EXP-098 WS: %{x:.2f}%<extra></extra>") |>
  plotly::add_markers(x = ~(p_ws_moves * 100), y = ~team_lbl, name = "EXP-100 Live Rosters",
                      marker = list(color = "#10b981", size = 11),
                      hovertemplate = "<b>%{y}</b><br>EXP-100 WS: %{x:.2f}%<br>Shift: %{customdata:+.0f} bps<extra></extra>",
                      customdata = ~delta_ws_moves_bps) |>
  plotly::layout(
    title = list(text = "EXP-100: 2027 World Series Odds — Live Rosters vs EXP-098 (%)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Simulated WS Probability (%)", gridcolor = "#1e293b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4assets("fig_100_2027_ws_odds_shift", gg2, pl2, f2_df)

# --- Figure 3: Live Polymarket 2027 WS Re-Check (ADR-021 Coarse-Binned PV Net EV) ---
f3_df <- audit_gold |>
  filter(market_group == "WS_Champion_2027", is_two_sided) |>
  arrange(desc(best_net_ev_bin_bps)) |>
  slice_head(n = 15L) |>
  mutate(team_lbl = factor(team, levels = rev(team)))

gg3 <- ggplot(f3_df, aes(x = best_net_ev_bin_bps, y = team_lbl, fill = best_side)) +
  geom_vline(xintercept = 0, color = "#94a3b8", linewidth = 0.6) +
  geom_vline(xintercept = 200, color = "#f43f5e", linetype = "dashed", linewidth = 0.7) +
  geom_col(alpha = 0.88, width = 0.65) +
  scale_fill_manual(values = c("YES" = "#10b981", "NO" = "#f59e0b")) +
  labs(
    title = sprintf("EXP-100: Live Polymarket 2027 WS PV Net EV After Roster Refresh (%s)", snap_date),
    subtitle = "PV_1 = 1/(1+3.54%) 10-month carry + active CLOB spread (25-bps ADR-021 bins) | Red dashed = +200 bps floor",
    x = "Executable Present-Value Net EV (25-bps Binned, bps)", y = NULL, fill = "Best Side",
    caption = "mlbr EXP-100 | Strict Active CLOB Only (ADR-098) & Non-Invertible Export (ADR-021) | Dark Cyber"
  ) +
  theme_dark_cyber()

pl3 <- plotly::plot_ly(data = f3_df, x = ~best_net_ev_bin_bps, y = ~team_lbl, color = ~best_side,
                       colors = c("YES" = "#10b981", "NO" = "#f59e0b"),
                       type = "bar", orientation = "h",
                       hovertemplate = "<b>%{y}</b> (%{fullData.name})<br>PV Net EV (25-bps bin): %{x:+.0f} bps<br>L1 Depth (~$5 bin): $%{customdata:.0f}<extra></extra>",
                       customdata = ~best_depth_bin_usd) |>
  plotly::layout(
    title = list(text = "EXP-100: Live Polymarket 2027 WS PV Net EV (25-bps Bins)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "PV Net EV (25-bps bin, bps)", gridcolor = "#1e293b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4assets("fig_100_polymarket_live_recheck", gg3, pl3, f3_df)

elapsed <- round(proc.time()[["elapsed"]] - t0, 2)
top_movers <- movers |> arrange(desc(war_proj)) |>
  dplyr::select(role, player_name, team_prev, team = team_live, volume_prev, v3_stat, war_proj) |>
  head(12L)

summary_obj <- list(
  experiment_id = "EXP-100",
  mode = if (is_smoke) "smoke" else "full",
  roster_snapshot_date = roster_snap_date,
  polymarket_snapshot_date = snap_date,
  n_roster_players = nrow(roster_live),
  n_transactions = nrow(tx_live),
  n_movers = nrow(movers),
  n_fa_non40 = nrow(fa_out),
  n_seasons = N_SEASONS,
  elapsed_sec = elapsed,
  top_12_movers_by_war = top_movers,
  top_5_ws_contenders = bracket_100 |>
    dplyr::select(team, mean_wins_base, delta_wins_moves, mean_wins_moves, mean_wins_full40,
                  p_playoffs_moves, p_ws_base, p_ws_moves, delta_ws_moves_bps) |>
    head(5L),
  top_5_offseason_gainers = bracket_100 |> arrange(desc(delta_wins_moves)) |>
    dplyr::select(team, n_in, n_out, delta_wins_moves, fa_exposure_wins, delta_ws_moves_bps) |>
    head(5L),
  top_5_offseason_losers = bracket_100 |> arrange(delta_wins_moves) |>
    dplyr::select(team, n_in, n_out, delta_wins_moves, fa_exposure_wins, delta_ws_moves_bps) |>
    head(5L),
  gate3_polymarket_microstructure = mkt_summary,
  gate3_ws_flb_test_vs_1 = list(beta = beta_hat, se = beta_se, t_vs_1 = t_vs_1, p_val_vs_1 = p_vs_1)
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp100_summary.json"),
                     auto_unbox = TRUE, pretty = TRUE, digits = 6)

cat(sprintf("=== EXP-100 COMPLETE in %.1fs ===\n", elapsed))
