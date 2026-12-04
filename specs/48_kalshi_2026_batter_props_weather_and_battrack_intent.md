# SPEC-48: Open-Meteo Ballpark Weather Physics, KB `2507_01238` Bat-Tracking Count-Intent & Real-Tape 2026 Kalshi Batter Props Audit (`KXMLBHR`, `KXMLBTB`, `KXMLBHIT`)

- **Experiment ID:** `EXP-048`
- **Status:** `REJECTED` (AC1=FALSE, AC2=FALSE, AC3=FALSE — pre-game batter-prop closing books efficient; physics `PRE-REGISTERED` (locked before batter-prop market evaluation) bat-tracking tools retained per ADR-046)
- **Date:** `2026-12-04`
- **Literature Grounding:**
  - KB `2507_01238` (Bat-Tracking Intent & Count Modulation): Separates intended bat speed and swing length by strike count (0-strike vs. 2-strike shortening) from contact-timing confounding; cutting swing length with 2 strikes while preserving bat speed maximizes contact/power value.
  - Aerodynamic Ballpark Physics: Moist air density $\rho$ ($\text{kg/m}^3$, Magnus-Tetens vapor pressure + ideal gas law) and outfield wind projection (`wind_out_mph` along `azimuth_deg`, zeroed for fixed domes).
- **Primary Data (Local Research Only per `ADR-021`):**
  - Open-Meteo Hourly Archive API joined to `park_dimensions.parquet` (`latitude`, `longitude`, `azimuth_deg`, `roof_type`) and `first_pitch-2026.parquet` (`first_pitch_utc`) -> cached at `data/raw/mlbmeta/ballpark_weather-2026.parquet`.
  - `v_statcast_biomechanics` + `v_statcast` (2024–2026 swings with `bat_speed_dbl`, `swing_length_dbl`, `attack_angle_dbl`, `strikes`, `is_blast`).
  - `data/raw/markets_history/kalshi/kalshi_market/` & `kalshi_candle/` for `KXMLBHR` (`1+` HR, `floor_strike = 0.5`), `KXMLBTB` (`2+` TB, `floor_strike = 1.5`), and `KXMLBHIT` (`1+` Hit, `floor_strike = 0.5`).
- **Governance & Privacy (`ADR-021`):** Never publish raw Kalshi prices or `KXMLB*` tickers; Gold Parquets and figures contain aggregate metrics and sweeps only.

---

## 1. Objective & Strictly Causal Evaluation Design

Audit three massive untested 2026 Kalshi batter-prop series (`KXMLBHR`, `KXMLBTB`, `KXMLBHIT` — `>397,000` contracts) at the pre-game closing snapshot (`[first_pitch_utc - 900s, first_pitch_utc - 60s]`, active two-sided book `bid > 0.02`, `ask < 0.98`, `spread <= 0.15`):
- **Development Split:** `game_date < 2026-07-01`, scored strictly via **5-fold date-blocked OOF CV**.
- **Locked Test Split:** `game_date >= 2026-07-01`, scored strictly out-of-sample.
- **Model Comparison:**
  - `Batter_Base`: Strict PIT `d < t` EB batter event rate + opposing starter `d < t` allowed rate + platoon (`same_hand`) + home/away + prior-year baseline.
  - `Batter_Phys_KB`: Adds Open-Meteo `air_density_kgm3`, `wind_out_mph`, `temp_f`, park dimensions (`center_ft`, `elevation_ft`), plus KB `2507_01238` strictly PIT `d < t` bat-tracking count-intent (`intent_bat_speed_0k`, `intent_swing_len_0k`, `delta_swing_len_2k`, `delta_bat_speed_2k`, `attack_angle_eb`, `blast_rate_eb`).

---

## 2. Pre-Registered Acceptance Criteria (Locked Before Execution)

All confidence intervals use **1,500-rep date-clustered block bootstrap** over unique `game_date`.

- **AC1 (Physical & Bat-Tracking Calibration Lift):** On Locked Test (`>= 2026-07-01`), `Batter_Phys_KB` achieves statistically significant LogLoss improvement over `Batter_Base` (95% CI upper bound `< 0` bps) on **at least 2 of the 3** series (`KXMLBHR`, `KXMLBTB`, `KXMLBHIT`).
- **AC2 (Market Benchmark Calibration):** On Locked Test, `Batter_Phys_KB` achieves LogLoss CI lower bound `<= 0` bps against the pre-game Kalshi closing midpoint on at least 1 series.
- **AC3 (Real-Tape Taker Alpha):** On Locked Test, at least 1 series passes the pre-registered tight-spread taker filter (`|edge| >= 6c`, `spread <= 6c`, exact 7% Kalshi taker fee, deduplicated 1 contract per `(game_pk, batter_id, series)`) with:
  1. Statistically significant positive Net ROI at `+0c` slippage (95% CI lower bound `> 0%`), AND
  2. Positive point-estimate Net ROI at `+1c` adverse slippage, AND
  3. Positive 5-fold date-blocked OOF Dev Net ROI (`> 0%`).

---

## 3. Deliverables

- **Package Release #5:** `pkg/mlbr/R/weather_and_battrack.R` (`compute_air_density()`, `fetch_ballpark_weather()`, `batter_swing_intent_features()`) + unit tests + `R CMD check` `0/0/0`.
- **Model Script:** `models/48_kalshi_2026_batter_props_weather_battrack.R` (`--smoke` and `--full`).
- **Gold Parquets (Aggregate-Only):**
  - `data/gold/kalshi_2026_batter_props_model_skill.parquet`
  - `data/gold/kalshi_2026_batter_props_execution_audit.parquet`
- **4-Asset Figures (Dark Cyber):**
  - `fig48_01_batter_props_physics_battrack_skill.{png,rds,parquet,html}`
  - `fig48_02_batter_props_real_tape_roi_and_spreads.{png,rds,parquet,html}`
- **Parity & Governance:** Study 48, Lab 48 (`R` + `QMD`), `_quarto.yml`, `ADR-046`.
