# pitch_markov.R - Hierarchical Dirichlet-Multinomial Next-Pitch Markov Chain

#' Map Raw Statcast Pitch Types to Canonical 10-Class Vocabulary
#'
#' Collapses rare or synonymous Statcast pitch codes (`FA -> FF`, `SV -> SL`,
#' rare `<0.1%` pitches -> `OTHER`) into a clean 10-class vocabulary suitable
#' for multi-class Markov chains and neural next-pitch heads.
#'
#' @param pitch_type Character vector of raw Statcast `pitch_type` codes.
#' @return Character vector with values in
#'   `c("FF", "SI", "FC", "SL", "ST", "CU", "KC", "CH", "FS", "OTHER")`.
#' @export
mlbr_canonical_pitch_class <- function(pitch_type) {
  x <- toupper(trimws(as.character(pitch_type)))
  x[x == "FA"] <- "FF"
  x[x == "SV"] <- "SL"
  canon <- c("FF", "SI", "FC", "SL", "ST", "CU", "KC", "CH", "FS")
  out <- ifelse(is.na(x) | !nzchar(x) | !(x %in% canon), "OTHER", x)
  out
}

# Fast base-R contingency matrix builder: rows = unique keys, cols = classes
.count_matrix_by_key <- function(keys, cls_idx, n_cls, classes) {
  u_keys <- unique(keys)
  n_keys <- length(u_keys)
  if (n_keys == 0L) {
    m <- matrix(0, nrow = 0L, ncol = n_cls, dimnames = list(character(), classes))
    return(m)
  }
  r_idx <- match(keys, u_keys)
  flat <- (cls_idx - 1L) * n_keys + r_idx
  counts <- tabulate(flat, nbins = n_keys * n_cls)
  mat <- matrix(as.numeric(counts), nrow = n_keys, ncol = n_cls,
                dimnames = list(u_keys, classes))
  mat
}

#' Fit a Hierarchical Dirichlet-Multinomial Next-Pitch Markov Chain
#'
#' Fits an Empirical-Bayes 3-level hierarchical transition model
#' \eqn{P(T_t = j \mid \text{pitcher}, \text{platoon}, \text{count}, T_{t-1})}
#' that modulates league-level sequencing lifts by each pitcher's empirical-Bayes
#' repertoire so pitchers never receive phantom probability mass on pitches they
#' do not throw, while smoothly handling rookie pitchers and rare counts.
#'
#' Returns an S3 object of class `c("mlbr_pitch_markov", "mlbr_model")`.
#'
#' @param data A data frame containing columns `pitcher`, `platoon`, `count`,
#'   `prev_pitch`, and `pitch_class` (or custom names via `target_col`).
#' @param alpha_seq Numeric >= 0; prior strength on the arsenal-modulated league
#'   sequence transition prior when pooling pitcher sequence counts.
#' @param alpha_cnt Numeric >= 0; prior strength on the pitcher count-level
#'   posterior when pooling pitcher sequence counts.
#' @param alpha_arsenal Numeric > 0; prior strength on the count-modulated
#'   pitcher arsenal when pooling pitcher count-level counts.
#' @param alpha_new Numeric > 0; small smoothing pseudocount toward league
#'   marginal pitch frequencies for unseen/debuted pitches (prevents zero
#'   probability / infinite log-loss).
#' @param league_eps Numeric > 0; Laplace smoothing on league transition tables.
#' @param classes Optional character vector of class labels (defaults to sorted
#'   unique values of `data[[target_col]]`).
#' @param target_col Character scalar naming the target state column (default
#'   `"pitch_class"`).
#' @param use_sequence Logical; if `FALSE`, ignores `prev_pitch` (memoryless
#'   count-conditional Dirichlet-Multinomial baseline `M3`).
#' @param use_count Logical; if `FALSE`, ignores `count` and `prev_pitch`
#'   (static pitcher arsenal prior baseline `M2`).
#' @return An S3 object of class `c("mlbr_pitch_markov", "mlbr_model")`.
#' @export
mlbr_pitch_markov_fit <- function(data,
                                  alpha_seq = 15,
                                  alpha_cnt = 25,
                                  alpha_arsenal = 10,
                                  alpha_new = 0.5,
                                  league_eps = 1.0,
                                  classes = NULL,
                                  target_col = "pitch_class",
                                  use_sequence = TRUE,
                                  use_count = TRUE) {
  req_cols <- c("pitcher", "platoon", "count", "prev_pitch", target_col)
  missing_cols <- setdiff(req_cols, names(data))
  if (length(missing_cols) > 0L) {
    stop(sprintf("mlbr_pitch_markov_fit(): missing required columns: %s",
                 paste(missing_cols, collapse = ", ")), call. = FALSE)
  }
  if (nrow(data) == 0L) {
    stop("mlbr_pitch_markov_fit(): `data` must have at least 1 row.", call. = FALSE)
  }
  for (nm in c("alpha_seq", "alpha_cnt")) {
    val <- get(nm)
    if (!is.numeric(val) || length(val) != 1L || !is.finite(val) || val < 0) {
      stop(sprintf("mlbr_pitch_markov_fit(): `%s` must be a single finite number >= 0.", nm),
           call. = FALSE)
    }
  }
  for (nm in c("alpha_arsenal", "alpha_new", "league_eps")) {
    val <- get(nm)
    if (!is.numeric(val) || length(val) != 1L || !is.finite(val) || val <= 0) {
      stop(sprintf("mlbr_pitch_markov_fit(): `%s` must be a single finite number > 0.", nm),
           call. = FALSE)
    }
  }
  if ((alpha_seq + alpha_cnt) <= 0) {
    stop("mlbr_pitch_markov_fit(): `alpha_seq + alpha_cnt` must be > 0.", call. = FALSE)
  }

  y <- as.character(data[[target_col]])
  if (any(is.na(y))) {
    stop("mlbr_pitch_markov_fit(): target column contains NA values.", call. = FALSE)
  }
  if (is.null(classes)) {
    classes <- sort(unique(y))
  } else {
    classes <- as.character(classes)
    if (length(classes) < 2L || anyDuplicated(classes)) {
      stop("mlbr_pitch_markov_fit(): `classes` must have >= 2 unique labels.", call. = FALSE)
    }
  }
  cls_idx <- match(y, classes)
  if (any(is.na(cls_idx))) {
    stop("mlbr_pitch_markov_fit(): target contains labels not in `classes`.", call. = FALSE)
  }
  n_cls <- length(classes)

  for (kcol in c("pitcher", "platoon", "count", "prev_pitch")) {
    if (any(is.na(data[[kcol]]))) {
      stop(sprintf("mlbr_pitch_markov_fit(): column `%s` contains NA values.", kcol), call. = FALSE)
    }
  }
  p_key <- as.character(data$pitcher)
  platoon <- as.character(data$platoon)
  cnt <- as.character(data$count)
  prev <- as.character(data$prev_pitch)

  # Level 0: League marginal prior
  lg_counts <- as.numeric(tabulate(cls_idx, nbins = n_cls))
  lg_marginal <- (lg_counts + league_eps) / (sum(lg_counts) + n_cls * league_eps)
  names(lg_marginal) <- classes

  # Level 0b: League (platoon, count) prior & lift
  lg_cnt_key <- paste(platoon, cnt, sep = "|")
  lg_cnt_mat <- .count_matrix_by_key(lg_cnt_key, cls_idx, n_cls, classes)
  lg_cnt_probs <- sweep(lg_cnt_mat + league_eps, 1L,
                        rowSums(lg_cnt_mat) + n_cls * league_eps, "/")
  lg_cnt_lift <- sweep(lg_cnt_probs, 2L, lg_marginal, "/")

  # Level 0c: League (platoon, count, prev_pitch) transition prior & lift
  lg_seq_key <- paste(platoon, cnt, prev, sep = "|")
  lg_seq_mat <- .count_matrix_by_key(lg_seq_key, cls_idx, n_cls, classes)
  lg_seq_probs <- sweep(lg_seq_mat + league_eps, 1L,
                        rowSums(lg_seq_mat) + n_cls * league_eps, "/")
  lg_seq_lift <- sweep(lg_seq_probs, 2L, lg_marginal, "/")

  # Level 1: Pitcher empirical-Bayes arsenal
  p_mat <- .count_matrix_by_key(p_key, cls_idx, n_cls, classes)
  p_n <- rowSums(p_mat)
  p_arsenal <- sweep(p_mat, 2L, alpha_new * lg_marginal, "+")
  p_arsenal <- sweep(p_arsenal, 1L, p_n + alpha_new, "/")

  # Level 2: Pitcher x (platoon, count) counts
  p_cnt_mat <- NULL
  if (isTRUE(use_count)) {
    p_cnt_key <- paste(p_key, platoon, cnt, sep = "|")
    p_cnt_mat <- .count_matrix_by_key(p_cnt_key, cls_idx, n_cls, classes)
  }

  # Level 3: Pitcher x (platoon, count, prev_pitch) transition counts
  p_seq_mat <- NULL
  if (isTRUE(use_count) && isTRUE(use_sequence)) {
    p_seq_key <- paste(p_key, platoon, cnt, prev, sep = "|")
    p_seq_mat <- .count_matrix_by_key(p_seq_key, cls_idx, n_cls, classes)
  }

  fit <- list(
    classes = classes,
    target_col = target_col,
    alpha_seq = alpha_seq,
    alpha_cnt = alpha_cnt,
    alpha_arsenal = alpha_arsenal,
    alpha_new = alpha_new,
    league_eps = league_eps,
    use_sequence = isTRUE(use_sequence),
    use_count = isTRUE(use_count),
    lg_marginal = lg_marginal,
    lg_cnt_lift = lg_cnt_lift,
    lg_seq_lift = lg_seq_lift,
    p_arsenal = p_arsenal,
    p_cnt_mat = p_cnt_mat,
    p_seq_mat = p_seq_mat
  )

  new_mlbr_model(
    fit = fit,
    model_type = "hierarchical_pitch_markov",
    task = "multiclass",
    target = target_col,
    features = c("pitcher", "platoon", "count", "prev_pitch"),
    metadata = list(
      n_train = nrow(data),
      n_classes = n_cls,
      n_pitchers = nrow(p_arsenal),
      use_sequence = isTRUE(use_sequence),
      use_count = isTRUE(use_count)
    ),
    class = "mlbr_pitch_markov"
  )
}

#' Predict Next-Pitch Transition Probabilities from a Hierarchical Markov Model
#'
#' @param object An `"mlbr_pitch_markov"` model created by
#'   [mlbr_pitch_markov_fit()].
#' @param newdata Data frame with columns `pitcher`, `platoon`, `count`, and
#'   `prev_pitch`.
#' @param ... Unused.
#' @return A numeric matrix (`nrow(newdata) x K`) of predicted next-pitch
#'   probabilities whose rows sum strictly to `1.0`.
#' @export
mlbr_predict.mlbr_pitch_markov <- function(object, newdata, ...) {
  req_cols <- c("pitcher", "platoon", "count", "prev_pitch")
  missing_cols <- setdiff(req_cols, names(newdata))
  if (length(missing_cols) > 0L) {
    stop(sprintf("mlbr_predict.mlbr_pitch_markov(): missing columns: %s",
                 paste(missing_cols, collapse = ", ")), call. = FALSE)
  }
  f <- object$fit
  classes <- f$classes
  n_cls <- length(classes)
  n_obs <- nrow(newdata)
  if (n_obs == 0L) {
    return(matrix(numeric(0), nrow = 0L, ncol = n_cls, dimnames = list(NULL, classes)))
  }

  for (kcol in req_cols) {
    if (any(is.na(newdata[[kcol]]))) {
      stop(sprintf("mlbr_predict.mlbr_pitch_markov(): column `%s` contains NA values.", kcol), call. = FALSE)
    }
  }
  p_key <- as.character(newdata$pitcher)
  platoon <- as.character(newdata$platoon)
  cnt <- as.character(newdata$count)
  prev <- as.character(newdata$prev_pitch)

  # 1. Pitcher arsenal prior (unseen pitchers -> league marginal)
  p_idx <- match(p_key, rownames(f$p_arsenal))
  arsenal <- matrix(rep(f$lg_marginal, each = n_obs), nrow = n_obs, ncol = n_cls,
                    dimnames = list(NULL, classes))
  seen_p <- which(!is.na(p_idx))
  if (length(seen_p) > 0L) {
    arsenal[seen_p, ] <- f$p_arsenal[p_idx[seen_p], , drop = FALSE]
  }
  if (!isTRUE(f$use_count)) {
    return(arsenal)
  }

  # 2. Count-modulated arsenal prior
  lg_cnt_key <- paste(platoon, cnt, sep = "|")
  lc_idx <- match(lg_cnt_key, rownames(f$lg_cnt_lift))
  cnt_prior <- arsenal
  seen_lc <- which(!is.na(lc_idx))
  if (length(seen_lc) > 0L) {
    unnorm <- arsenal[seen_lc, , drop = FALSE] * f$lg_cnt_lift[lc_idx[seen_lc], , drop = FALSE]
    cnt_prior[seen_lc, ] <- sweep(unnorm, 1L, rowSums(unnorm), "/")
  }

  # 3. Pitcher x (platoon, count) Dirichlet-Multinomial posterior
  p_cnt_key <- paste(p_key, platoon, cnt, sep = "|")
  pc_idx <- match(p_cnt_key, rownames(f$p_cnt_mat))
  p_cnt_post <- cnt_prior
  seen_pc <- which(!is.na(pc_idx))
  if (length(seen_pc) > 0L) {
    cnt_counts <- f$p_cnt_mat[pc_idx[seen_pc], , drop = FALSE]
    n_pc <- rowSums(cnt_counts)
    p_cnt_post[seen_pc, ] <- sweep(
      cnt_counts + f$alpha_arsenal * cnt_prior[seen_pc, , drop = FALSE],
      1L, n_pc + f$alpha_arsenal, "/"
    )
  }
  if (!isTRUE(f$use_sequence)) {
    return(p_cnt_post)
  }

  # 4. Arsenal-modulated league sequence transition prior
  lg_seq_key <- paste(platoon, cnt, prev, sep = "|")
  ls_idx <- match(lg_seq_key, rownames(f$lg_seq_lift))
  seq_prior <- cnt_prior
  seen_ls <- which(!is.na(ls_idx))
  if (length(seen_ls) > 0L) {
    unnorm_s <- arsenal[seen_ls, , drop = FALSE] * f$lg_seq_lift[ls_idx[seen_ls], , drop = FALSE]
    seq_prior[seen_ls, ] <- sweep(unnorm_s, 1L, rowSums(unnorm_s), "/")
  }

  # 5. Full hierarchical pitcher x (platoon, count, prev_pitch) posterior
  denom_prior <- f$alpha_cnt + f$alpha_seq
  prior_blend <- (f$alpha_cnt * p_cnt_post + f$alpha_seq * seq_prior) / denom_prior

  p_seq_key <- paste(p_key, platoon, cnt, prev, sep = "|")
  ps_idx <- match(p_seq_key, rownames(f$p_seq_mat))
  probs <- prior_blend
  seen_ps <- which(!is.na(ps_idx))
  if (length(seen_ps) > 0L) {
    seq_counts <- f$p_seq_mat[ps_idx[seen_ps], , drop = FALSE]
    n_ps <- rowSums(seq_counts)
    probs[seen_ps, ] <- sweep(
      seq_counts + denom_prior * prior_blend[seen_ps, , drop = FALSE],
      1L, n_ps + denom_prior, "/"
    )
  }

  # Exact row normalization guard against floating-point drift
  probs <- sweep(probs, 1L, rowSums(probs), "/")
  colnames(probs) <- classes
  probs
}
