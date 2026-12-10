test_that("mlbr_canonical_pitch_class collapses rare and synonymous codes cleanly", {
  raw <- c("FF", "FA", "SL", "SV", "SI", "FC", "ST", "CU", "KC", "CH", "FS", "KN", "EP", NA, "")
  got <- mlbr_canonical_pitch_class(raw)
  expect_equal(got, c("FF", "FF", "SL", "SL", "SI", "FC", "ST", "CU", "KC", "CH", "FS",
                      "OTHER", "OTHER", "OTHER", "OTHER"))
})

test_that("mlbr_multiclass_logloss and mlbr_multiclass_brier are exact and fail fast", {
  P <- matrix(c(0.8, 0.2,
                0.3, 0.7), nrow = 2, byrow = TRUE, dimnames = list(NULL, c("FF", "SL")))
  y <- c("FF", "SL")
  expect_equal(mlbr_multiclass_logloss(y, P), -mean(log(c(0.8, 0.7))), tolerance = 1e-12)
  # Row 1: (0.8-1)^2 + (0.2-0)^2 = 0.08; Row 2: (0.3-0)^2 + (0.7-1)^2 = 0.18 -> mean = 0.13
  expect_equal(mlbr_multiclass_brier(y, P), 0.13, tolerance = 1e-12)

  expect_error(mlbr_multiclass_logloss(c("FF", "CH"), P), "unknown labels")
  expect_error(mlbr_multiclass_brier(c("FF"), P), "must match")
})

test_that("mlbr_pitch_markov_fit learns sequencing, respects arsenal support, and handles unseen pitchers", {
  set.seed(42)
  # Pitcher A throws only FF and SL, and strongly alternates FF -> SL -> FF
  n_a <- 400L
  df_a <- data.frame(
    pitcher = rep("P_A", n_a),
    platoon = rep("R_R", n_a),
    count = rep("0-2", n_a),
    prev_pitch = rep(c("FF", "SL"), each = n_a / 2L),
    pitch_class = c(rep("SL", 180L), rep("FF", 20L),
                    rep("FF", 180L), rep("SL", 20L)),
    stringsAsFactors = FALSE
  )
  # Pitcher B throws only SI and CH (no SL)
  n_b <- 400L
  df_b <- data.frame(
    pitcher = rep("P_B", n_b),
    platoon = rep("R_R", n_b),
    count = rep("0-2", n_b),
    prev_pitch = rep(c("SI", "CH"), each = n_b / 2L),
    pitch_class = c(rep("CH", 160L), rep("SI", 40L),
                    rep("SI", 160L), rep("CH", 40L)),
    stringsAsFactors = FALSE
  )
  train <- rbind(df_a, df_b)

  m_seq <- mlbr_pitch_markov_fit(train, alpha_seq = 10, alpha_cnt = 10, alpha_arsenal = 5, alpha_new = 0.5)
  m_cnt <- mlbr_pitch_markov_fit(train, alpha_arsenal = 5, alpha_new = 0.5, use_sequence = FALSE)
  m_ars <- mlbr_pitch_markov_fit(train, alpha_new = 0.5, use_count = FALSE)

  expect_s3_class(m_seq, "mlbr_pitch_markov")
  expect_s3_class(m_seq, "mlbr_model")

  probe <- data.frame(
    pitcher = c("P_A", "P_A", "P_B", "ROOKIE_NEW"),
    platoon = rep("R_R", 4L),
    count = rep("0-2", 4L),
    prev_pitch = c("FF", "SL", "SI", "FF"),
    stringsAsFactors = FALSE
  )
  P_seq <- mlbr_predict(m_seq, probe)
  P_cnt <- mlbr_predict(m_cnt, probe)
  P_ars <- mlbr_predict(m_ars, probe)

  # Strict row-sum = 1 and strictly positive probabilities
  expect_equal(unname(rowSums(P_seq)), rep(1, 4L), tolerance = 1e-12)
  expect_equal(unname(rowSums(P_cnt)), rep(1, 4L), tolerance = 1e-12)
  expect_equal(unname(rowSums(P_ars)), rep(1, 4L), tolerance = 1e-12)
  expect_true(all(P_seq > 0 & P_seq < 1))

  # Sequence awareness: P_A after FF strongly favors SL; after SL strongly favors FF
  expect_gt(P_seq[1, "SL"], 0.80)
  expect_gt(P_seq[2, "FF"], 0.80)

  # Arsenal masking: P_B (who never throws SL) should assign tiny probability to SL
  expect_lt(P_seq[3, "SL"], 0.01)
  expect_gt(P_seq[3, "CH"], 0.70)

  # Sequence model beats memoryless count model on alternating data
  ll_seq <- mlbr_multiclass_logloss(train$pitch_class, mlbr_predict(m_seq, train))
  ll_cnt <- mlbr_multiclass_logloss(train$pitch_class, mlbr_predict(m_cnt, train))
  expect_lt(ll_seq, ll_cnt)

  # Rookie pitcher falls back smoothly without NAs
  expect_true(all(is.finite(P_seq[4, ])))
})

test_that("mlbr_pitch_markov_fit fails fast on malformed inputs", {
  df <- data.frame(pitcher = "P1", platoon = "R_R", count = "0-0",
                   prev_pitch = "START", pitch_class = "FF")
  expect_error(mlbr_pitch_markov_fit(df[, -1]), "missing required columns")
  expect_error(mlbr_pitch_markov_fit(df, alpha_seq = -1), "must be a single finite number")
  expect_error(mlbr_pitch_markov_fit(df, alpha_seq = 0, alpha_cnt = 0), "must be > 0")
})
