#include <R.h>
#include <Rinternals.h>
#include <Rmath.h>
#include <R_ext/Rdynload.h>
#include <math.h>
#include <stdlib.h>

#define MLBR_SIM_ENGINE_V3 "c99-v3.0"
#define MLBR_SIM_ENGINE_V4 "c99-v4.0"

static void check_finite_doubles(SEXP x, const char *label) {
  const double *p = REAL(x);
  R_xlen_t n = XLENGTH(x);
  for (R_xlen_t i = 0; i < n; i++) {
    if (!R_FINITE(p[i])) {
      error("C_sim_mlb_games: `%s` contains non-finite value (NA/NaN/Inf).", label);
    }
  }
}

static void check_valid_ints(SEXP x, const char *label) {
  const int *p = INTEGER(x);
  R_xlen_t n = XLENGTH(x);
  for (R_xlen_t i = 0; i < n; i++) {
    if (p[i] == NA_INTEGER) {
      error("C_sim_mlb_games: `%s` contains NA_INTEGER.", label);
    }
  }
}

static inline double clamp_d(double x, double lo, double hi) {
  if (x < lo) return lo;
  if (x > hi) return hi;
  return x;
}

static inline double logistic_c(double eta) {
  if (eta >= 0.0) {
    double z = exp(-eta);
    return 1.0 / (1.0 + z);
  } else {
    double z = exp(eta);
    return z / (1.0 + z);
  }
}

/* Strictly causal 2021-2024 empirical End-of-Inning hook hazard (finished_inn==1, SPEC-79) */
static inline double eval_hook_eoi_c(double p_eff, int inning, int cum_runs, int abs_diff) {
  double dp = p_eff - 60.0;
  double eta = -8.707589860
               + 0.061669449 * p_eff
               + 0.001527389 * dp * dp
               + 0.272192778 * (double)inning
               + 0.272022621 * (double)cum_runs
               + 0.018247676 * (double)abs_diff;
  return logistic_c(eta);
}

/* Strictly causal 2021-2024 empirical Mid-Inning hook hazard (SPEC-79) */
static inline double eval_hook_mid_c(double p_eff, int inning, int cum_runs, int reached) {
  double eta = -10.30661590
               + 0.08259563 * p_eff
               - 0.07936443 * (double)inning
               + 0.23719128 * (double)cum_runs
               + 1.49408378 * (double)reached;
  return logistic_c(eta);
}

/* Strictly causal 2021-2024 event-conditional pitches-per-PA draw (SPEC-79) */
static inline int draw_pa_pitches_c(int ev, double p_mult) {
  int base_p;
  double lam;
  if (ev == 0) {        /* SO: mean 4.852, min 3 */
    base_p = 3; lam = 1.852299;
  } else if (ev == 1) { /* BB: mean 5.425, min 4 */
    base_p = 4; lam = 1.424961;
  } else if (ev == 2) { /* HR: mean 3.350, min 1 */
    base_p = 1; lam = 2.349911;
  } else if (ev == 3) { /* 1B: mean 3.363, min 1 */
    base_p = 1; lam = 2.363002;
  } else if (ev == 4) { /* 2B: mean 3.352, min 1 */
    base_p = 1; lam = 2.351770;
  } else if (ev == 5) { /* 3B: mean 3.445, min 1 */
    base_p = 1; lam = 2.444730;
  } else {              /* OUT: mean 3.374, min 1 */
    base_p = 1; lam = 2.373643;
  }
  double adj_lam = lam * p_mult;
  if (adj_lam < 0.20) adj_lam = 0.20;
  int p = base_p + (int)rpois(adj_lam);
  if (p > 15) p = 15;
  return p;
}

static inline double log5_c(double p, double b, double l) {
  p = clamp_d(p, 1e-6, 0.999999);
  b = clamp_d(b, 1e-6, 0.999999);
  l = clamp_d(l, 1e-6, 0.999999);
  double num = (p * b) / l;
  double den = num + ((1.0 - p) * (1.0 - b)) / (1.0 - l);
  return clamp_d(num / den, 1e-6, 0.999999);
}

/* Build 9 x 7 cumulative distribution matrix for a pitcher vs 9-man lineup.
 * p_hand: 0 = R, 1 = L; b_hand[i]: 0 = R, 1 = L, 2 = S.
 * cdf_out: length 63 (row-major: slot * 7 + ev). */
static void build_lineup_cdf_c(
    int p_hand, double p_k, double p_bb, double p_hr, double p_babip,
    const int *b_hand, const double *b_k, const double *b_bb,
    const double *b_hr, const double *b_1b, const double *b_2b, const double *b_3b,
    double pk_k, double pk_hr, double pk_hit, double def_fac,
    double plat_k, double plat_hr,
    double lg_k, double lg_bb, double lg_hr,
    double tto_k_m, double tto_hr_m, double tto_hit_m,
    double *cdf_out) {

  double babip_mult = (p_babip / 0.295) * pk_hit * def_fac * tto_hit_m;

  for (int i = 0; i < 9; i++) {
    int same = (b_hand[i] != 2) && (p_hand == b_hand[i]);
    double k_shift  = same ? plat_k : (-0.5 * plat_k);
    double hr_shift = same ? (-0.5 * plat_hr) : plat_hr;

    double k_p  = log5_c(p_k,  b_k[i],  lg_k)  * pk_k  * tto_k_m  + k_shift;
    double bb_p = log5_c(p_bb, b_bb[i], lg_bb);
    double hr_p = log5_c(p_hr, b_hr[i], lg_hr) * pk_hr * tto_hr_m + hr_shift;

    k_p  = clamp_d(k_p,  0.02, 0.70);
    bb_p = clamp_d(bb_p, 0.01, 0.35);
    hr_p = clamp_d(hr_p, 0.002, 0.18);

    double bip_prob = 1.0 - k_p - bb_p - hr_p;
    if (bip_prob < 0.05) bip_prob = 0.05;
    double bat_bip_denom = 1.0 - b_k[i] - b_bb[i] - b_hr[i];
    if (bat_bip_denom < 0.05) bat_bip_denom = 0.05;

    double h_scale = (bip_prob / bat_bip_denom) * babip_mult;
    double r1 = b_1b[i] * h_scale;
    double r2 = b_2b[i] * h_scale;
    double r3 = b_3b[i] * h_scale;
    double h_sum = r1 + r2 + r3;
    double max_hit = 0.85 * bip_prob;
    if (max_hit < 0.02) max_hit = 0.02;
    if (h_sum > max_hit) {
      double sc = max_hit / h_sum;
      r1 *= sc; r2 *= sc; r3 *= sc;
    }

    double sum_ne = k_p + bb_p + hr_p + r1 + r2 + r3;
    double out_p = 1.0 - sum_ne;
    if (out_p < 1e-6) out_p = 1e-6;
    double tot = sum_ne + out_p;

    double *row = cdf_out + i * 7;
    row[0] = k_p / tot;
    row[1] = row[0] + bb_p / tot;
    row[2] = row[1] + hr_p / tot;
    row[3] = row[2] + r1 / tot;
    row[4] = row[3] + r2 / tot;
    row[5] = row[4] + r3 / tot;
    row[6] = 1.0;
  }
}

/* Simulate one half-inning (supports both c99-v3.0 pa_v3 and c99-v4.0 pitch_hook_v4).
 * When use_v4_hook == 0, consumes the exact c99-v3.0 RNG stream bit-for-bit. */
static int sim_half_inning_c(
    const double *sp_cdf_tto, /* 3 * 63 if use_tto else 63 */
    const double *bp_cdf,     /* 63 (or 126 when use_lev_bp: [0..62]=low, [63..125]=high) */
    int *slot_io, int *sp_bf_io, int hook_bf, int *sp_k_io,
    int *sp_outs_io, int *sp_pitches_io, int *sp_runs_io, int *sp_pulled_io,
    int inning, int fld_score_start, int bat_score_start,
    int start_ghost, int walkoff_target, int use_tto,
    int use_v4_hook, int use_lev_bp, double sp_leash_shift, double sp_p_mult) {

  int outs = 0, runs = 0;
  int b1 = 0, b2 = start_ghost ? 1 : 0, b3 = 0;
  int slot = *slot_io;
  int sp_bf = *sp_bf_io;
  int sp_k = 0;
  int sp_outs = *sp_outs_io;
  int sp_pitches = *sp_pitches_io;
  int sp_runs = *sp_runs_io;
  int sp_pulled = *sp_pulled_io;

  while (outs < 3) {
    int use_sp = use_v4_hook ? (!sp_pulled) : (sp_bf < hook_bf);
    const double *row;
    if (use_sp) {
      int tto_idx = 0;
      if (use_tto) {
        tto_idx = sp_bf / 9;
        if (tto_idx > 2) tto_idx = 2;
      }
      row = sp_cdf_tto + tto_idx * 63 + slot * 7;
      sp_bf++;
    } else {
      int high_lev = use_lev_bp && (inning >= 7) && (abs(fld_score_start - (bat_score_start + runs)) <= 3);
      row = bp_cdf + (high_lev ? 63 : 0) + slot * 7;
    }

    double u = unif_rand();
    int ev;
    if (u <= row[0])      ev = 0; /* SO  */
    else if (u <= row[1]) ev = 1; /* BB  */
    else if (u <= row[2]) ev = 2; /* HR  */
    else if (u <= row[3]) ev = 3; /* 1B  */
    else if (u <= row[4]) ev = 4; /* 2B  */
    else if (u <= row[5]) ev = 5; /* 3B  */
    else                  ev = 6; /* OUT */

    int outs_before = outs;
    int runs_before = runs;

    if (ev == 0) {
      outs++;
      if (use_sp) sp_k++;
    } else if (ev == 6) {
      /* Empirical 2021-2025 Retrosheet BIP-out transitions (GIDP + productive outs) */
      if (b1 && outs < 2 && unif_rand() < 0.2336) {
        outs += 2;
        b1 = 0;
        if (outs < 3) {
          if (b3 && unif_rand() < 0.55) {
            runs++; b3 = 0;
          }
          if (b2 && !b3) {
            b3 = 1; b2 = 0;
          }
        }
      } else {
        outs++;
        if (outs < 3) {
          if (b3 && unif_rand() < 0.6164) {
            runs++; b3 = 0;
          }
          if (b2 && !b3 && unif_rand() < 0.4619) {
            b3 = 1; b2 = 0;
          }
          if (b1 && !b2 && unif_rand() < 0.1660) {
            b2 = 1; b1 = 0;
          }
        }
      }
    } else if (ev == 1) {
      if (b1 && b2 && b3) runs++;
      if (b1 && b2) b3 = 1;
      if (b1) b2 = 1;
      b1 = 1;
    } else if (ev == 2) {
      runs += 1 + b1 + b2 + b3;
      b1 = 0; b2 = 0; b3 = 0;
    } else if (ev == 3) {
      /* Empirical 2021-2025 Retrosheet out-dependent single advancement */
      runs += b3;
      int nb3 = 0, nb2 = 0;
      if (b2) {
        double p_score_2b = (outs == 2) ? 0.7814 : 0.4813;
        if (unif_rand() < p_score_2b) runs++; else nb3 = 1;
      }
      if (b1) {
        if (!nb3) {
          double p_1b_3b = (outs == 2) ? 0.3636 : 0.2698;
          if (unif_rand() < p_1b_3b) nb3 = 1; else nb2 = 1;
        } else {
          nb2 = 1;
        }
      }
      b1 = 1; b2 = nb2; b3 = nb3;
    } else if (ev == 4) {
      /* Empirical 2021-2025 Retrosheet out-dependent double advancement */
      runs += b3 + b2;
      int nb3 = 0;
      if (b1) {
        double p_score_1b = (outs == 2) ? 0.5465 : 0.3065;
        if (unif_rand() < p_score_1b) runs++; else nb3 = 1;
      }
      b1 = 0; b2 = 1; b3 = nb3;
    } else { /* ev == 5 (3B) */
      runs += b1 + b2 + b3;
      b1 = 0; b2 = 0; b3 = 1;
    }

    int d_outs = outs - outs_before;
    int d_runs = runs - runs_before;
    if (use_sp) {
      sp_outs += d_outs;
      sp_runs += d_runs;
      if (use_v4_hook) {
        sp_pitches += draw_pa_pitches_c(ev, sp_p_mult);
        if (outs < 3) {
          if (sp_pitches >= 130) {
            sp_pulled = 1;
          } else {
            int reached = (ev >= 1 && ev <= 5) ? 1 : 0;
            double p_mid = eval_hook_mid_c((double)sp_pitches + sp_leash_shift, inning, sp_runs, reached);
            if (unif_rand() < p_mid) {
              sp_pulled = 1;
            }
          }
        }
      }
    }

    slot = (slot + 1) % 9;

    if (walkoff_target > 0 && runs >= walkoff_target) {
      if (ev != 2 && runs > walkoff_target) {
        runs = walkoff_target;
      }
      break;
    }
  }

  /* End-of-inning hook check in c99-v4.0 (decides whether SP returns next inning) */
  if (use_v4_hook && !sp_pulled) {
    if (sp_pitches >= 120 || inning >= 9) {
      sp_pulled = 1;
    } else {
      int abs_diff = abs(fld_score_start - (bat_score_start + runs));
      double p_eoi = eval_hook_eoi_c((double)sp_pitches + sp_leash_shift, inning, sp_runs, abs_diff);
      if (unif_rand() < p_eoi) {
        sp_pulled = 1;
      }
    }
  }

  *slot_io = slot;
  *sp_bf_io = sp_bf;
  *sp_k_io += sp_k;
  *sp_outs_io = sp_outs;
  *sp_pitches_io = sp_pitches;
  *sp_runs_io = sp_runs;
  *sp_pulled_io = sp_pulled;
  return runs;
}

SEXP C_sim_mlb_games(
    SEXP s_n_sim,
    SEXP s_hsp_hand, SEXP s_hsp_k, SEXP s_hsp_bb, SEXP s_hsp_hr, SEXP s_hsp_babip,
    SEXP s_asp_hand, SEXP s_asp_k, SEXP s_asp_bb, SEXP s_asp_hr, SEXP s_asp_babip,
    SEXP s_home_hooks, SEXP s_away_hooks,
    SEXP s_hbp_cdf, SEXP s_abp_cdf,
    SEXP s_alu_hand, SEXP s_alu_k, SEXP s_alu_bb, SEXP s_alu_hr, SEXP s_alu_1b, SEXP s_alu_2b, SEXP s_alu_3b,
    SEXP s_hlu_hand, SEXP s_hlu_k, SEXP s_hlu_bb, SEXP s_hlu_hr, SEXP s_hlu_1b, SEXP s_hlu_2b, SEXP s_hlu_3b,
    SEXP s_cfg) {

  if (!isInteger(s_n_sim) || LENGTH(s_n_sim) != 1 || INTEGER(s_n_sim)[0] < 1) {
    error("C_sim_mlb_games: n_sim must be a single integer >= 1.");
  }
  int n_sim = INTEGER(s_n_sim)[0];
  if (!isInteger(s_hsp_hand) || !isInteger(s_asp_hand) ||
      !isReal(s_hsp_babip) || !isReal(s_asp_babip) ||
      LENGTH(s_hsp_hand) != 1 || LENGTH(s_asp_hand) != 1 ||
      LENGTH(s_hsp_babip) != 1 || LENGTH(s_asp_babip) != 1) {
    error("C_sim_mlb_games: starter hand (integer) and babip (double) inputs must be scalars.");
  }
  if (!isReal(s_hsp_k) || !isReal(s_hsp_bb) || !isReal(s_hsp_hr) ||
      !isReal(s_asp_k) || !isReal(s_asp_bb) || !isReal(s_asp_hr)) {
    error("C_sim_mlb_games: starter rate vectors must be numeric (double).");
  }
  int prop_unc = (LENGTH(s_hsp_k) > 1);
  int exp_p_len = prop_unc ? n_sim : 1;
  if (LENGTH(s_hsp_k) != exp_p_len || LENGTH(s_hsp_bb) != exp_p_len || LENGTH(s_hsp_hr) != exp_p_len ||
      LENGTH(s_asp_k) != exp_p_len || LENGTH(s_asp_bb) != exp_p_len || LENGTH(s_asp_hr) != exp_p_len) {
    error("C_sim_mlb_games: starter rate vectors must all have length 1 or n_sim.");
  }
  if (!isInteger(s_home_hooks) || !isInteger(s_away_hooks) ||
      LENGTH(s_home_hooks) != n_sim || LENGTH(s_away_hooks) != n_sim) {
    error("C_sim_mlb_games: home_hooks and away_hooks must be integer vectors of length n_sim.");
  }
  if (!isReal(s_hbp_cdf) || !isReal(s_abp_cdf) ||
      (LENGTH(s_hbp_cdf) != 63 && LENGTH(s_hbp_cdf) != 126) ||
      (LENGTH(s_abp_cdf) != 63 && LENGTH(s_abp_cdf) != 126)) {
    error("C_sim_mlb_games: bullpen CDF matrices must be numeric (double) of length 63 or 126.");
  }
  if (!isInteger(s_alu_hand) || !isInteger(s_hlu_hand) ||
      !isReal(s_alu_k) || !isReal(s_alu_bb) || !isReal(s_alu_hr) ||
      !isReal(s_alu_1b) || !isReal(s_alu_2b) || !isReal(s_alu_3b) ||
      !isReal(s_hlu_k) || !isReal(s_hlu_bb) || !isReal(s_hlu_hr) ||
      !isReal(s_hlu_1b) || !isReal(s_hlu_2b) || !isReal(s_hlu_3b) ||
      LENGTH(s_alu_hand) != 9 || LENGTH(s_alu_k) != 9 || LENGTH(s_alu_bb) != 9 ||
      LENGTH(s_alu_hr) != 9 || LENGTH(s_alu_1b) != 9 || LENGTH(s_alu_2b) != 9 || LENGTH(s_alu_3b) != 9 ||
      LENGTH(s_hlu_hand) != 9 || LENGTH(s_hlu_k) != 9 || LENGTH(s_hlu_bb) != 9 ||
      LENGTH(s_hlu_hr) != 9 || LENGTH(s_hlu_1b) != 9 || LENGTH(s_hlu_2b) != 9 || LENGTH(s_hlu_3b) != 9) {
    error("C_sim_mlb_games: all lineup attribute vectors must have valid types and length 9.");
  }
  /* cfg vector:
   *   [0..11] : pk_k, pk_hr, pk_hit, h_def, a_def, plat_k, plat_hr, lg_k, lg_bb, lg_hr, ghost, use_tto
   *   [12]    : (optional) home_hfa_mult
   *   [13..16]: (optional v4) use_v4_hook, use_lev_bp, home_sp_leash_shift, away_sp_leash_shift
   *   [17..18]: (optional v4.1) home_sp_p_mult, away_sp_p_mult
   *   [19..28]: (optional live checkpoint) start_inn, ar_init, hr_init, a_slot_init, h_slot_init,
   *             h_sp_bf_init, a_sp_bf_init, h_sp_pit_init, a_sp_pit_init, sp_pulled_mask */
  int cfg_len = LENGTH(s_cfg);
  if (!isReal(s_cfg) || (cfg_len != 12 && cfg_len != 13 && cfg_len != 17 && cfg_len != 19 && cfg_len != 29)) {
    error("C_sim_mlb_games: s_cfg must be a numeric (double) vector of length 12, 13, 17, 19, or 29.");
  }

  check_valid_ints(s_hsp_hand, "s_hsp_hand");
  check_valid_ints(s_asp_hand, "s_asp_hand");
  check_valid_ints(s_home_hooks, "s_home_hooks");
  check_valid_ints(s_away_hooks, "s_away_hooks");
  check_valid_ints(s_alu_hand, "s_alu_hand");
  check_valid_ints(s_hlu_hand, "s_hlu_hand");
  check_finite_doubles(s_hsp_k, "s_hsp_k"); check_finite_doubles(s_hsp_bb, "s_hsp_bb");
  check_finite_doubles(s_hsp_hr, "s_hsp_hr"); check_finite_doubles(s_hsp_babip, "s_hsp_babip");
  check_finite_doubles(s_asp_k, "s_asp_k"); check_finite_doubles(s_asp_bb, "s_asp_bb");
  check_finite_doubles(s_asp_hr, "s_asp_hr"); check_finite_doubles(s_asp_babip, "s_asp_babip");
  check_finite_doubles(s_hbp_cdf, "s_hbp_cdf"); check_finite_doubles(s_abp_cdf, "s_abp_cdf");
  check_finite_doubles(s_alu_k, "s_alu_k"); check_finite_doubles(s_alu_bb, "s_alu_bb");
  check_finite_doubles(s_alu_hr, "s_alu_hr"); check_finite_doubles(s_alu_1b, "s_alu_1b");
  check_finite_doubles(s_alu_2b, "s_alu_2b"); check_finite_doubles(s_alu_3b, "s_alu_3b");
  check_finite_doubles(s_hlu_k, "s_hlu_k"); check_finite_doubles(s_hlu_bb, "s_hlu_bb");
  check_finite_doubles(s_hlu_hr, "s_hlu_hr"); check_finite_doubles(s_hlu_1b, "s_hlu_1b");
  check_finite_doubles(s_hlu_2b, "s_hlu_2b"); check_finite_doubles(s_hlu_3b, "s_hlu_3b");
  check_finite_doubles(s_cfg, "s_cfg");

  int hsp_hand = INTEGER(s_hsp_hand)[0];
  int asp_hand = INTEGER(s_asp_hand)[0];
  double hsp_babip = REAL(s_hsp_babip)[0];
  double asp_babip = REAL(s_asp_babip)[0];

  const double *hk_arr  = REAL(s_hsp_k);
  const double *hbb_arr = REAL(s_hsp_bb);
  const double *hhr_arr = REAL(s_hsp_hr);
  const double *ak_arr  = REAL(s_asp_k);
  const double *abb_arr = REAL(s_asp_bb);
  const double *ahr_arr = REAL(s_asp_hr);

  const int *home_hooks = INTEGER(s_home_hooks);
  const int *away_hooks = INTEGER(s_away_hooks);
  const double *hbp_cdf = REAL(s_hbp_cdf);
  const double *abp_cdf = REAL(s_abp_cdf);

  const int    *alu_h  = INTEGER(s_alu_hand);
  const double *alu_k  = REAL(s_alu_k);
  const double *alu_bb = REAL(s_alu_bb);
  const double *alu_hr = REAL(s_alu_hr);
  const double *alu_1b = REAL(s_alu_1b);
  const double *alu_2b = REAL(s_alu_2b);
  const double *alu_3b = REAL(s_alu_3b);

  const int    *hlu_h  = INTEGER(s_hlu_hand);
  const double *hlu_k  = REAL(s_hlu_k);
  const double *hlu_bb = REAL(s_hlu_bb);
  const double *hlu_hr = REAL(s_hlu_hr);
  const double *hlu_1b = REAL(s_hlu_1b);
  const double *hlu_2b = REAL(s_hlu_2b);
  const double *hlu_3b = REAL(s_hlu_3b);

  const double *cfg = REAL(s_cfg);
  double pk_k = cfg[0], pk_hr = cfg[1], pk_hit = cfg[2];
  double h_def = cfg[3], a_def = cfg[4];
  double plat_k = cfg[5], plat_hr = cfg[6];
  double lg_k = cfg[7], lg_bb = cfg[8], lg_hr = cfg[9];
  int ghost   = (int)cfg[10];
  int use_tto = (int)cfg[11];
  double home_hfa = (cfg_len >= 13) ? cfg[12] : 1.0;
  int use_v4_hook = (cfg_len >= 17) ? (int)cfg[13] : 0;
  int use_lev_bp  = (cfg_len >= 17) ? (int)cfg[14] : 0;
  double hsp_leash_shift = (cfg_len >= 17) ? cfg[15] : 0.0;
  double asp_leash_shift = (cfg_len >= 17) ? cfg[16] : 0.0;
  double hsp_p_mult = (cfg_len >= 19) ? cfg[17] : 1.0;
  double asp_p_mult = (cfg_len >= 19) ? cfg[18] : 1.0;

  int start_inn     = (cfg_len == 29) ? (int)cfg[19] : 1;
  int ar_init       = (cfg_len == 29) ? (int)cfg[20] : 0;
  int hr_init       = (cfg_len == 29) ? (int)cfg[21] : 0;
  int a_slot_init   = (cfg_len == 29) ? ((int)cfg[22] % 9) : 0;
  int h_slot_init   = (cfg_len == 29) ? ((int)cfg[23] % 9) : 0;
  int h_sp_bf_init  = (cfg_len == 29) ? (int)cfg[24] : 0;
  int a_sp_bf_init  = (cfg_len == 29) ? (int)cfg[25] : 0;
  int h_sp_pit_init = (cfg_len == 29) ? (int)cfg[26] : 0;
  int a_sp_pit_init = (cfg_len == 29) ? (int)cfg[27] : 0;
  int pulled_mask   = (cfg_len == 29) ? (int)cfg[28] : 0;

  if (home_hfa <= 0.0) error("C_sim_mlb_games: home_hfa_mult must be > 0.");
  if (hsp_p_mult <= 0.0 || asp_p_mult <= 0.0) error("C_sim_mlb_games: pitches_per_pa_mult must be > 0.");
  if (start_inn < 1 || start_inn > 18) error("C_sim_mlb_games: start_inn must be in [1, 18].");
  if (use_lev_bp && (LENGTH(s_hbp_cdf) != 126 || LENGTH(s_abp_cdf) != 126)) {
    error("C_sim_mlb_games: leverage_bullpen=TRUE requires length-126 bullpen CDF matrices.");
  }

  const double tto_k[3]   = {1.04, 1.00, 0.92};
  const double tto_hr[3]  = {0.94, 1.00, 1.10};
  const double tto_hit[3] = {0.97, 1.00, 1.05};

  SEXP out = PROTECT(allocVector(VECSXP, 11));
  SEXP v_ar  = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_hr  = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_ar5 = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_hr5 = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_ak  = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_hk  = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_inn = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_ao  = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_ho  = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_ap  = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_hp  = PROTECT(allocVector(INTSXP, n_sim));

  int *p_ar  = INTEGER(v_ar);
  int *p_hr  = INTEGER(v_hr);
  int *p_ar5 = INTEGER(v_ar5);
  int *p_hr5 = INTEGER(v_hr5);
  int *p_ak  = INTEGER(v_ak);
  int *p_hk  = INTEGER(v_hk);
  int *p_inn = INTEGER(v_inn);
  int *p_ao  = INTEGER(v_ao);
  int *p_ho  = INTEGER(v_ho);
  int *p_ap  = INTEGER(v_ap);
  int *p_hp  = INTEGER(v_hp);

  double hsp_cdf_tto[3 * 63];
  double asp_cdf_tto[3 * 63];
  int n_tto = use_tto ? 3 : 1;

  if (!prop_unc) {
    for (int t = 0; t < n_tto; t++) {
      double km = use_tto ? tto_k[t] : 1.0;
      double hrm = use_tto ? tto_hr[t] : 1.0;
      double hitm = use_tto ? tto_hit[t] : 1.0;
      build_lineup_cdf_c(hsp_hand, hk_arr[0], hbb_arr[0], hhr_arr[0], hsp_babip,
                         alu_h, alu_k, alu_bb, alu_hr, alu_1b, alu_2b, alu_3b,
                         pk_k, pk_hr, pk_hit, h_def, plat_k, plat_hr,
                         lg_k, lg_bb, lg_hr, km, hrm, hitm, hsp_cdf_tto + t * 63);
      build_lineup_cdf_c(asp_hand, ak_arr[0], abb_arr[0], ahr_arr[0], asp_babip,
                         hlu_h, hlu_k, hlu_bb, hlu_hr, hlu_1b, hlu_2b, hlu_3b,
                         pk_k, pk_hr * home_hfa, pk_hit * home_hfa, a_def, plat_k, plat_hr,
                         lg_k, lg_bb, lg_hr, km, hrm, hitm, asp_cdf_tto + t * 63);
    }
  }

  GetRNGstate();
  for (int s = 0; s < n_sim; s++) {
    if (prop_unc) {
      for (int t = 0; t < n_tto; t++) {
        double km = use_tto ? tto_k[t] : 1.0;
        double hrm = use_tto ? tto_hr[t] : 1.0;
        double hitm = use_tto ? tto_hit[t] : 1.0;
        build_lineup_cdf_c(hsp_hand, hk_arr[s], hbb_arr[s], hhr_arr[s], hsp_babip,
                           alu_h, alu_k, alu_bb, alu_hr, alu_1b, alu_2b, alu_3b,
                           pk_k, pk_hr, pk_hit, h_def, plat_k, plat_hr,
                           lg_k, lg_bb, lg_hr, km, hrm, hitm, hsp_cdf_tto + t * 63);
        build_lineup_cdf_c(asp_hand, ak_arr[s], abb_arr[s], ahr_arr[s], asp_babip,
                           hlu_h, hlu_k, hlu_bb, hlu_hr, hlu_1b, hlu_2b, hlu_3b,
                           pk_k, pk_hr * home_hfa, pk_hit * home_hfa, a_def, plat_k, plat_hr,
                           lg_k, lg_bb, lg_hr, km, hrm, hitm, asp_cdf_tto + t * 63);
      }
    }

    int a_slot = a_slot_init, h_slot = h_slot_init;
    int h_sp_bf = h_sp_bf_init, a_sp_bf = a_sp_bf_init;
    int h_sp_k = 0, a_sp_k = 0;
    int h_sp_outs = 0, a_sp_outs = 0;
    int h_sp_pitches = h_sp_pit_init, a_sp_pitches = a_sp_pit_init;
    int h_sp_runs = ar_init, a_sp_runs = hr_init;
    int h_sp_pulled = (pulled_mask & 1) ? 1 : 0;
    int a_sp_pulled = (pulled_mask & 2) ? 1 : 0;
    int a_r = ar_init, h_r = hr_init, a_r5 = ar_init, h_r5 = hr_init;
    int h_hook = home_hooks[s], a_hook = away_hooks[s];

    int inn = start_inn;
    while (1) {
      int is_extra = (inn >= 10);
      a_r += sim_half_inning_c(hsp_cdf_tto, hbp_cdf, &a_slot, &h_sp_bf, h_hook, &h_sp_k,
                               &h_sp_outs, &h_sp_pitches, &h_sp_runs, &h_sp_pulled,
                               inn, h_r, a_r, is_extra && ghost, 0, use_tto,
                               use_v4_hook, use_lev_bp, hsp_leash_shift, hsp_p_mult);

      if (inn == 9 && h_r > a_r) {
        break;
      }

      int wo_target = (inn >= 9) ? (a_r - h_r + 1) : 0;
      h_r += sim_half_inning_c(asp_cdf_tto, abp_cdf, &h_slot, &a_sp_bf, a_hook, &a_sp_k,
                               &a_sp_outs, &a_sp_pitches, &a_sp_runs, &a_sp_pulled,
                               inn, a_r, h_r, is_extra && ghost, wo_target, use_tto,
                               use_v4_hook, use_lev_bp, asp_leash_shift, asp_p_mult);

      if (inn == 5) {
        a_r5 = a_r;
        h_r5 = h_r;
      }
      if (inn >= 9 && h_r != a_r) {
        break;
      }
      inn++;
      if (inn > 18) {
        if (unif_rand() < 0.5) h_r++; else a_r++;
        break;
      }
    }

    p_ar[s]  = a_r;
    p_hr[s]  = h_r;
    p_ar5[s] = a_r5;
    p_hr5[s] = h_r5;
    p_ak[s]  = a_sp_k;
    p_hk[s]  = h_sp_k;
    p_inn[s] = inn;
    p_ao[s]  = a_sp_outs;
    p_ho[s]  = h_sp_outs;
    p_ap[s]  = a_sp_pitches;
    p_hp[s]  = h_sp_pitches;
  }
  PutRNGstate();

  SET_VECTOR_ELT(out, 0, v_ar);
  SET_VECTOR_ELT(out, 1, v_hr);
  SET_VECTOR_ELT(out, 2, v_ar5);
  SET_VECTOR_ELT(out, 3, v_hr5);
  SET_VECTOR_ELT(out, 4, v_ak);
  SET_VECTOR_ELT(out, 5, v_hk);
  SET_VECTOR_ELT(out, 6, v_inn);
  SET_VECTOR_ELT(out, 7, v_ao);
  SET_VECTOR_ELT(out, 8, v_ho);
  SET_VECTOR_ELT(out, 9, v_ap);
  SET_VECTOR_ELT(out, 10, v_hp);

  SEXP nms = PROTECT(allocVector(STRSXP, 11));
  SET_STRING_ELT(nms, 0, mkChar("away_runs"));
  SET_STRING_ELT(nms, 1, mkChar("home_runs"));
  SET_STRING_ELT(nms, 2, mkChar("away_r5"));
  SET_STRING_ELT(nms, 3, mkChar("home_r5"));
  SET_STRING_ELT(nms, 4, mkChar("away_sp_k"));
  SET_STRING_ELT(nms, 5, mkChar("home_sp_k"));
  SET_STRING_ELT(nms, 6, mkChar("innings"));
  SET_STRING_ELT(nms, 7, mkChar("away_sp_outs"));
  SET_STRING_ELT(nms, 8, mkChar("home_sp_outs"));
  SET_STRING_ELT(nms, 9, mkChar("away_sp_pitches"));
  SET_STRING_ELT(nms, 10, mkChar("home_sp_pitches"));
  setAttrib(out, R_NamesSymbol, nms);
  SEXP ver = PROTECT(mkString(use_v4_hook ? MLBR_SIM_ENGINE_V4 : MLBR_SIM_ENGINE_V3));
  setAttrib(out, install("sim_engine_version"), ver);

  UNPROTECT(14);
  return out;
}

/* Diagnostic entry point for exact R-vs-C CDF parity testing (review A-07). */
SEXP C_build_lineup_cdf(
    SEXP s_p_hand, SEXP s_p_rates,
    SEXP s_b_hand, SEXP s_b_k, SEXP s_b_bb, SEXP s_b_hr, SEXP s_b_1b, SEXP s_b_2b, SEXP s_b_3b,
    SEXP s_params) {
  if (!isInteger(s_p_hand) || LENGTH(s_p_hand) != 1 || !isReal(s_p_rates) || LENGTH(s_p_rates) != 4 ||
      !isInteger(s_b_hand) || LENGTH(s_b_hand) != 9 ||
      !isReal(s_b_k) || LENGTH(s_b_k) != 9 || !isReal(s_b_bb) || LENGTH(s_b_bb) != 9 ||
      !isReal(s_b_hr) || LENGTH(s_b_hr) != 9 || !isReal(s_b_1b) || LENGTH(s_b_1b) != 9 ||
      !isReal(s_b_2b) || LENGTH(s_b_2b) != 9 || !isReal(s_b_3b) || LENGTH(s_b_3b) != 9 ||
      !isReal(s_params) || LENGTH(s_params) != 12) {
    error("C_build_lineup_cdf: invalid argument types or lengths.");
  }
  const double *pr = REAL(s_p_rates);
  const double *pa = REAL(s_params);
  SEXP out = PROTECT(allocVector(REALSXP, 63));
  build_lineup_cdf_c(
    INTEGER(s_p_hand)[0], pr[0], pr[1], pr[2], pr[3],
    INTEGER(s_b_hand), REAL(s_b_k), REAL(s_b_bb), REAL(s_b_hr), REAL(s_b_1b), REAL(s_b_2b), REAL(s_b_3b),
    pa[0], pa[1], pa[2], pa[3], pa[4], pa[5], pa[6], pa[7], pa[8], pa[9], pa[10], pa[11],
    REAL(out)
  );
  UNPROTECT(1);
  return out;
}

/* Diagnostic entry point for exact 1e-12 R-vs-C hook-hazard parity testing (SPEC-79). */
SEXP C_eval_hook_hazard(SEXP s_p_eff, SEXP s_inning, SEXP s_cum_runs, SEXP s_abs_diff, SEXP s_reached) {
  if (!isReal(s_p_eff) || LENGTH(s_p_eff) != 1 ||
      !isInteger(s_inning) || LENGTH(s_inning) != 1 ||
      !isInteger(s_cum_runs) || LENGTH(s_cum_runs) != 1 ||
      !isInteger(s_abs_diff) || LENGTH(s_abs_diff) != 1 ||
      !isInteger(s_reached) || LENGTH(s_reached) != 1) {
    error("C_eval_hook_hazard: scalar numeric/integer arguments required.");
  }
  SEXP out = PROTECT(allocVector(REALSXP, 2));
  REAL(out)[0] = eval_hook_eoi_c(REAL(s_p_eff)[0], INTEGER(s_inning)[0], INTEGER(s_cum_runs)[0], INTEGER(s_abs_diff)[0]);
  REAL(out)[1] = eval_hook_mid_c(REAL(s_p_eff)[0], INTEGER(s_inning)[0], INTEGER(s_cum_runs)[0], INTEGER(s_reached)[0]);
  UNPROTECT(1);
  return out;
}

static const R_CallMethodDef CallEntries[] = {
  {"C_sim_mlb_games",    (DL_FUNC) &C_sim_mlb_games,    30},
  {"C_build_lineup_cdf", (DL_FUNC) &C_build_lineup_cdf, 10},
  {"C_eval_hook_hazard", (DL_FUNC) &C_eval_hook_hazard,  5},
  {NULL, NULL, 0}
};

void R_init_mlbr(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
