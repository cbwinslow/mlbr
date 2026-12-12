#include <R.h>
#include <Rinternals.h>
#include <Rmath.h>
#include <R_ext/Rdynload.h>

#define MLBR_SIM_ENGINE_VERSION "c99-v3.0"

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

/* Simulate one half-inning; updates *slot_io, *sp_bf_io, *sp_k_io, returns runs. */
static int sim_half_inning_c(
    const double *sp_cdf_tto, /* 3 * 63 if use_tto else 63 */
    const double *bp_cdf,     /* 63 */
    int *slot_io, int *sp_bf_io, int hook_bf, int *sp_k_io,
    int start_ghost, int walkoff_target, int use_tto) {

  int outs = 0, runs = 0;
  int b1 = 0, b2 = start_ghost ? 1 : 0, b3 = 0;
  int slot = *slot_io;
  int sp_bf = *sp_bf_io;
  int sp_k = 0;

  while (outs < 3) {
    int use_sp = (sp_bf < hook_bf);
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
      row = bp_cdf + slot * 7;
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

    slot = (slot + 1) % 9;

    if (walkoff_target > 0 && runs >= walkoff_target) {
      if (ev != 2 && runs > walkoff_target) {
        runs = walkoff_target;
      }
      break;
    }
  }

  *slot_io = slot;
  *sp_bf_io = sp_bf;
  *sp_k_io += sp_k;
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
      LENGTH(s_hbp_cdf) != 63 || LENGTH(s_abp_cdf) != 63) {
    error("C_sim_mlb_games: bullpen CDF matrices must be numeric (double) of length 63.");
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

  /* cfg vector: [pk_k, pk_hr, pk_hit, h_def, a_def, plat_k, plat_hr, lg_k, lg_bb, lg_hr, ghost, use_tto, (optional) home_hfa_mult] */
  if (!isReal(s_cfg) || (LENGTH(s_cfg) != 12 && LENGTH(s_cfg) != 13)) {
    error("C_sim_mlb_games: s_cfg must be a numeric (double) vector of length 12 or 13.");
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
  const double *cfg = REAL(s_cfg);
  double pk_k = cfg[0], pk_hr = cfg[1], pk_hit = cfg[2];
  double h_def = cfg[3], a_def = cfg[4];
  double plat_k = cfg[5], plat_hr = cfg[6];
  double lg_k = cfg[7], lg_bb = cfg[8], lg_hr = cfg[9];
  int ghost   = (int)cfg[10];
  int use_tto = (int)cfg[11];
  double home_hfa = (LENGTH(s_cfg) == 13) ? cfg[12] : 1.0;
  if (home_hfa <= 0.0) error("C_sim_mlb_games: home_hfa_mult must be > 0.");

  const double tto_k[3]   = {1.04, 1.00, 0.92};
  const double tto_hr[3]  = {0.94, 1.00, 1.10};
  const double tto_hit[3] = {0.97, 1.00, 1.05};

  SEXP out = PROTECT(allocVector(VECSXP, 7));
  SEXP v_ar  = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_hr  = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_ar5 = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_hr5 = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_ak  = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_hk  = PROTECT(allocVector(INTSXP, n_sim));
  SEXP v_inn = PROTECT(allocVector(INTSXP, n_sim));

  int *p_ar  = INTEGER(v_ar);
  int *p_hr  = INTEGER(v_hr);
  int *p_ar5 = INTEGER(v_ar5);
  int *p_hr5 = INTEGER(v_hr5);
  int *p_ak  = INTEGER(v_ak);
  int *p_hk  = INTEGER(v_hk);
  int *p_inn = INTEGER(v_inn);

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

    int a_slot = 0, h_slot = 0;
    int h_sp_bf = 0, a_sp_bf = 0;
    int h_sp_k = 0, a_sp_k = 0;
    int a_r = 0, h_r = 0, a_r5 = 0, h_r5 = 0;
    int h_hook = home_hooks[s], a_hook = away_hooks[s];

    int inn = 1;
    while (1) {
      int is_extra = (inn >= 10);
      a_r += sim_half_inning_c(hsp_cdf_tto, hbp_cdf, &a_slot, &h_sp_bf, h_hook, &h_sp_k,
                               is_extra && ghost, 0, use_tto);

      if (inn == 9 && h_r > a_r) {
        break;
      }

      int wo_target = (inn >= 9) ? (a_r - h_r + 1) : 0;
      h_r += sim_half_inning_c(asp_cdf_tto, abp_cdf, &h_slot, &a_sp_bf, a_hook, &a_sp_k,
                               is_extra && ghost, wo_target, use_tto);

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
  }
  PutRNGstate();

  SET_VECTOR_ELT(out, 0, v_ar);
  SET_VECTOR_ELT(out, 1, v_hr);
  SET_VECTOR_ELT(out, 2, v_ar5);
  SET_VECTOR_ELT(out, 3, v_hr5);
  SET_VECTOR_ELT(out, 4, v_ak);
  SET_VECTOR_ELT(out, 5, v_hk);
  SET_VECTOR_ELT(out, 6, v_inn);

  SEXP nms = PROTECT(allocVector(STRSXP, 7));
  SET_STRING_ELT(nms, 0, mkChar("away_runs"));
  SET_STRING_ELT(nms, 1, mkChar("home_runs"));
  SET_STRING_ELT(nms, 2, mkChar("away_r5"));
  SET_STRING_ELT(nms, 3, mkChar("home_r5"));
  SET_STRING_ELT(nms, 4, mkChar("away_sp_k"));
  SET_STRING_ELT(nms, 5, mkChar("home_sp_k"));
  SET_STRING_ELT(nms, 6, mkChar("innings"));
  setAttrib(out, R_NamesSymbol, nms);
  setAttrib(out, install("sim_engine_version"), mkString(MLBR_SIM_ENGINE_VERSION));

  UNPROTECT(9);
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

static const R_CallMethodDef CallEntries[] = {
  {"C_sim_mlb_games",    (DL_FUNC) &C_sim_mlb_games,    30},
  {"C_build_lineup_cdf", (DL_FUNC) &C_build_lineup_cdf, 10},
  {NULL, NULL, 0}
};

void R_init_mlbr(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
