#' ABS Strike-Zone Boundary Geometry and Strictly Causal Umpire/Catcher CSOE
#'
#' Implements the 0.25-ft (3-inch) strike-zone boundary band audit from
#' KB \code{arxiv_2609_03786} and \code{arxiv_2609_25525} for taken pitches
#' (\code{called_strike} vs \code{ball}), plus strictly causal (\code{d < t})
#' Empirical-Bayes shrunk umpire and catcher Called-Strike Over Expected (CSOE)
#' features.
#'
#' @param pitches_df Data frame of Statcast pitches containing at minimum
#'   \code{game_pk}, \code{game_date}, \code{plate_x}, \code{plate_z},
#'   \code{sz_top}, \code{sz_bot}, and \code{description}. Optional columns
#'   \code{umpire_id} and \code{fielder_2} enable causal umpire/catcher CSOE.
#' @param band_ft Numeric half-width (feet) of the strike-zone boundary band
#'   (default \code{0.25}, matching KB \code{arxiv_2609_03786}).
#' @param half_plate_ft Numeric half-width (feet) of the effective strike zone
#'   including ball radius (default \code{0.8333}, i.e., 10 inches = 8.5 in
#'   half-plate + ~1.5 in ball radius).
#' @param prior_n Positive numeric Empirical-Bayes prior sample size (default
#'   \code{150}) shrinking sparse umpire/catcher CSOE toward zero.
#'
#' @return A list with two tibbles:
#'   \describe{
#'     \item{\code{pitches}}{Filtered taken pitches with \code{is_called_strike},
#'       \code{in_true_zone}, \code{signed_edge_dist_ft}, and
#'       \code{in_boundary_band}.}
#'     \item{\code{game_csoe}}{Game-level strictly causal (\code{d < t})
#'       \code{ump_csoe_eb} and \code{catcher_csoe_eb} per
#'       \code{(game_pk, game_date, umpire_id, fielder_2)}.}
#'   }
#' @export
abs_zone_boundary_features <- function(pitches_df,
                                       band_ft = 0.25,
                                       half_plate_ft = 0.8333,
                                       prior_n = 150) {
  req_cols <- c("game_pk", "game_date", "plate_x", "plate_z", "sz_top", "sz_bot", "description")
  missing_cols <- setdiff(req_cols, names(pitches_df))
  if (length(missing_cols) > 0L) {
    stop("abs_zone_boundary_features(): missing required columns: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  if (!is.numeric(band_ft) || length(band_ft) != 1L || is.na(band_ft) || band_ft <= 0) {
    stop("abs_zone_boundary_features(): band_ft must be a positive scalar.", call. = FALSE)
  }
  if (!is.numeric(prior_n) || length(prior_n) != 1L || is.na(prior_n) || prior_n <= 0) {
    stop("abs_zone_boundary_features(): prior_n must be a positive scalar.", call. = FALSE)
  }

  gdate <- as.Date(pitches_df$game_date)
  if (anyNA(gdate)) {
    stop("abs_zone_boundary_features(): game_date contains NA or unparseable values.", call. = FALSE)
  }

  df <- pitches_df
  df$game_date <- gdate
  taken <- df[df$description %in% c("called_strike", "ball") &
              !is.na(df$plate_x) & !is.na(df$plate_z) &
              !is.na(df$sz_top) & !is.na(df$sz_bot), , drop = FALSE]

  if (nrow(taken) == 0L) {
    return(list(
      pitches = tibble::tibble(),
      game_csoe = tibble::tibble()
    ))
  }

  dx <- abs(as.numeric(taken$plate_x)) - half_plate_ft
  dz <- pmax(as.numeric(taken$sz_bot) - as.numeric(taken$plate_z),
             as.numeric(taken$plate_z) - as.numeric(taken$sz_top))
  outside <- (dx > 0) | (dz > 0)
  signed_dist <- ifelse(outside, sqrt(pmax(dx, 0)^2 + pmax(dz, 0)^2), pmax(dx, dz))

  taken$is_called_strike <- as.integer(taken$description == "called_strike")
  taken$in_true_zone <- as.integer(!outside)
  taken$signed_edge_dist_ft <- signed_dist
  taken$in_boundary_band <- abs(signed_dist) <= band_ft
  # Baseline expected strike indicator in boundary band = geometric in_true_zone
  taken$csoe_raw <- taken$is_called_strike - taken$in_true_zone

  # Strictly causal (d < t) EB CSOE for umpire_id and fielder_2 (catcher)
  band_df <- taken[taken$in_boundary_band, , drop = FALSE]
  compute_causal_entity <- function(dat, keys_df, id_col, out_col) {
    if (!(id_col %in% names(dat)) || !(id_col %in% names(keys_df)) || nrow(dat) == 0L) {
      return(NULL)
    }
    sub <- dat[!is.na(dat[[id_col]]), c(id_col, "game_date", "csoe_raw"), drop = FALSE]
    tgt <- unique(keys_df[!is.na(keys_df[[id_col]]), c(id_col, "game_date"), drop = FALSE])
    if (nrow(sub) == 0L || nrow(tgt) == 0L) return(NULL)

    daily <- stats::aggregate(
      list(csoe_sum = sub$csoe_raw, n_band = rep(1L, nrow(sub))),
      by = list(entity_id = sub[[id_col]], game_date = sub$game_date),
      FUN = sum
    )
    daily <- daily[order(daily$entity_id, daily$game_date), , drop = FALSE]
    hist_by_ent <- split(daily, daily$entity_id)
    tgt_by_ent  <- split(tgt, tgt[[id_col]])

    res_list <- lapply(names(tgt_by_ent), function(eid) {
      t_df <- tgt_by_ent[[eid]]
      h_df <- hist_by_ent[[eid]]
      if (is.null(h_df) || nrow(h_df) == 0L) {
        t_df[[out_col]] <- 0.0
        return(t_df)
      }
      cs_sum <- cumsum(h_df$csoe_sum)
      cs_n   <- cumsum(h_df$n_band)
      # Strictly causal d < t as-of lookup (carries forward on days with 0 boundary pitches)
      idx <- findInterval(as.numeric(t_df$game_date) - 1.0, as.numeric(h_df$game_date))
      val <- rep(0.0, length(idx))
      pos <- idx > 0L
      if (any(pos)) {
        val[pos] <- cs_sum[idx[pos]] / (cs_n[idx[pos]] + prior_n)
      }
      t_df[[out_col]] <- val
      t_df
    })
    out <- do.call(rbind, res_list)
    rownames(out) <- NULL
    tibble::as_tibble(out)
  }

  key_cols <- intersect(c("game_pk", "game_date", "umpire_id", "fielder_2"), names(taken))
  game_keys <- unique(taken[, key_cols, drop = FALSE])
  game_keys <- tibble::as_tibble(game_keys)

  ump_tbl <- compute_causal_entity(band_df, game_keys, "umpire_id", "ump_csoe_eb")
  if (!is.null(ump_tbl)) {
    game_keys <- dplyr::left_join(game_keys, ump_tbl, by = c("umpire_id", "game_date"))
    game_keys$ump_csoe_eb[is.na(game_keys$ump_csoe_eb)] <- 0.0
  }
  cat_tbl <- compute_causal_entity(band_df, game_keys, "fielder_2", "catcher_csoe_eb")
  if (!is.null(cat_tbl)) {
    game_keys <- dplyr::left_join(game_keys, cat_tbl, by = c("fielder_2", "game_date"))
    game_keys$catcher_csoe_eb[is.na(game_keys$catcher_csoe_eb)] <- 0.0
  }

  list(
    pitches = tibble::as_tibble(taken),
    game_csoe = game_keys
  )
}


#' Live Count-Prop Survival Tail Probability (Poisson / Negative Binomial)
#'
#' Computes \eqn{P(\text{Final Count} \ge \text{strike} \mid \text{obs\_count}, \mu_{\text{rem}})}
#' for live in-game integer count props (\code{KXMLBKS}, \code{KXMLBHA},
#' \code{KXMLBERA}, \code{KXMLBF5TOTAL}). Supports exact Poisson
#' (\code{overdispersion = 0}) and Negative-Binomial (\code{overdispersion > 0})
#' tails for clustered run-scoring outcomes.
#'
#' @param obs_count Non-negative numeric vector of already-observed counts at
#'   the live checkpoint.
#' @param rem_mean Non-negative numeric vector of model-predicted expected
#'   remaining counts after the checkpoint.
#' @param strike Numeric vector of contract strike thresholds (e.g., \code{4.5}
#'   or integer \code{5} for \code{"5+"}). For \code{"Over X.5"}, \code{ceiling(strike)}
#'   equals \code{X + 1}; for integer \code{"K+"}, \code{ceiling(strike)} equals \code{K}.
#' @param overdispersion Non-negative numeric scalar or vector (\code{alpha >= 0})
#'   where \eqn{\text{Var}(Y) = \mu + \alpha \mu^2}. Default \code{0} (Poisson).
#'
#' @return Numeric vector of probabilities in \code{[0, 1]}.
#' @export
live_count_prop_prob <- function(obs_count, rem_mean, strike, overdispersion = 0) {
  if (any(is.na(obs_count)) || any(obs_count < 0)) {
    stop("live_count_prop_prob(): obs_count must be non-negative and non-NA.", call. = FALSE)
  }
  if (any(is.na(rem_mean)) || any(rem_mean < 0)) {
    stop("live_count_prop_prob(): rem_mean must be non-negative and non-NA.", call. = FALSE)
  }
  if (any(is.na(strike))) {
    stop("live_count_prop_prob(): strike must be non-NA.", call. = FALSE)
  }
  if (any(is.na(overdispersion)) || any(overdispersion < 0)) {
    stop("live_count_prop_prob(): overdispersion must be >= 0 and non-NA.", call. = FALSE)
  }

  n <- max(length(obs_count), length(rem_mean), length(strike), length(overdispersion))
  obs <- rep_len(as.numeric(obs_count), n)
  mu  <- rep_len(as.numeric(rem_mean), n)
  k   <- rep_len(as.numeric(strike), n)
  alp <- rep_len(as.numeric(overdispersion), n)

  needed <- ceiling(k) - obs
  prob <- rep(NA_real_, n)

  cleared <- needed <= 0
  prob[cleared] <- 1.0

  rem_idx <- !cleared
  if (any(rem_idx)) {
    need_r <- as.integer(ceiling(needed[rem_idx]))
    mu_r   <- pmax(mu[rem_idx], 1e-9)
    alp_r  <- alp[rem_idx]

    is_pois <- alp_r <= 1e-12
    p_r <- rep(NA_real_, length(need_r))
    if (any(is_pois)) {
      p_r[is_pois] <- stats::ppois(need_r[is_pois] - 1L, lambda = mu_r[is_pois], lower.tail = FALSE)
    }
    if (any(!is_pois)) {
      p_r[!is_pois] <- stats::pnbinom(need_r[!is_pois] - 1L,
                                      size = 1 / alp_r[!is_pois],
                                      mu = mu_r[!is_pois],
                                      lower.tail = FALSE)
    }
    prob[rem_idx] <- pmin(pmax(p_r, 0.0), 1.0)
  }
  prob
}
