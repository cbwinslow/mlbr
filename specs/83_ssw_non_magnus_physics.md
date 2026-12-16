# `EXP-083` Spec: Seam-Shifted Wake (SSW) Non-Magnus Physics Residuals

- **Experiment ID:** `EXP-083-SSW-NON-MAGNUS-PHYSICS`
- **Tier:** Tier 1 (Atomic Pitch Telemetry & Aerodynamics → `Stuff+` / `PitchNet`)
- **Date:** 2026-12-16
- **Status:** `IN_PROGRESS`

---

## 1. Literature Grounding (`/srv/kb`)

1. **`[Smith 2024, b59eb52c60890187]`** — *How seams alter boundary layer separation points on baseballs*, *Experiments in Fluids* (`10.1007/s00348-023-03751-3`). Wind-tunnel PIV proof that asymmetric seam placement shifts boundary-layer separation points, generating non-Magnus Seam-Shifted Wake (SSW) lateral/vertical force.
2. **`[Issakhanian 2025, 79c0332c3d50d464]`** — *Numerical investigation of the aerodynamic force variations during rotation of a pitched baseball*, *Discover Mechanical Engineering*. 2025 CFD simulation quantifying time-varying non-Magnus aerodynamic force components during ball rotation.
3. **`[Healey 2021, 99665a423d7c8e85]`** — *Analyzing the Side Force on a Baseball Using Hawk-Eye Measurements*. Demonstrates decomposing Hawk-Eye 3D spin-axis measurements against observed trajectory deflection to isolate non-Magnus break.
4. **`[Watts 1987, 750182038b449aab]`** — *The lateral force on a spinning sphere: Aerodynamics of a curveball*, *American Journal of Physics* (`170` cites). Classical Magnus-force baseline.

---

## 2. Exact Hawk-Eye SSW Decomposition

In Hawk-Eye / Statcast coordinates (`pfx_x` in ft, catcher's view `+x` toward 1B; `pfx_z` in ft, `+z` upward; `spin_axis` in `[0, 360)` degrees):
1. **Empirical Convention Verification:** Verify on `2020–2024` 4-seam fastballs (`FF`, pure backspin) that observed movement angle $\theta_{\text{mov}} = \operatorname{mod}(\operatorname{atan2}(-p_x, p_z)\cdot\frac{180}{\pi} + 180, 360)$ aligns with `spin_axis` (`median(|diff|) ~ 8.6°`).
2. **Signed SSW Axis Deviation ($\Delta\theta_{\text{SSW}} \in [-180^\circ, +180^\circ]$):**
   $$\Delta\theta_{\text{SSW}} = \operatorname{mod}\!\left(\theta_{\text{mov}} - \text{spin\_axis} + 180,\; 360\right) - 180$$
3. **Non-Magnus Perpendicular Break (`ssw_non_magnus_in`, inches):**
   $$M_{\perp} = 12 \cdot \sqrt{p_x^2 + p_z^2}\cdot \sin\!\left(\Delta\theta_{\text{SSW}} \cdot \frac{\pi}{180}\right)$$
   representing late movement orthogonal to the pure Magnus vector.

---

## 3. Chronological Split, Outcomes & Pre-Registered Gate

- **Train Split:** `2020–2024` regular-season Hawk-Eye pitches (`~3.1M` pitches).
- **Locked OOS Test Split:** `2026` regular-season pitches (`713,029` pitches across `~850` pitchers).
- **Models:**
  - **`M0` (Magnus-Only Stuff Baseline):** `release_speed + pfx_x + pfx_z + release_spin_rate + release_extension + factor(pitch_type) + factor(p_throws) + factor(stand) + balls + strikes`
  - **`M1` (+SSW Non-Magnus Physics):** `M0 + abs_ssw_deg + ssw_non_magnus_in + abs_ssw_in`
- **3 Locked `2026` OOS Targets (`4,000`-rep pitcher-clustered bootstrap):**
  1. **Ground-Ball | Ball-in-Play (`is_gb | bip`)** — LogLoss (`bps`)
  2. **Whiff | Swing (`is_whiff | swing`)** — LogLoss (`bps`)
  3. **Pitch Run Value (`delta_run_exp`)** — RMSE (`bps`)
- **Pre-Registered Gate (`VALIDATED`):** `M1` improves locked `2026` OOS LogLoss/RMSE on at least one primary pitch-outcome target with 95% pitcher-clustered CI strictly `< 0` (`p_improve >= 0.95`) AND pitcher-level YoY stickiness of `abs_ssw_in` exceeds `r > 0.65`.
