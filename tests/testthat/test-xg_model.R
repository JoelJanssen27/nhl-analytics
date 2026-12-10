simulated_features <- function(n) {
  set.seed(42)
  d <- data.table(
    game_id = rep(seq_len(n / 100), each = 100), distance = runif(n, 3, 70), angle = runif(n, 0, 80),
    shot_type_f = factor(sample(SHOT_TYPES[1:4], n, TRUE), levels = SHOT_TYPES),
    rebound = runif(n) < 0.07, rush = runif(n) < 0.1, skater_diff = sample(-1:1, n, TRUE),
    score_state = sample(-3:3, n, TRUE), is_home = runif(n) < 0.5, empty_net = runif(n) < 0.01, own_empty = runif(n) < 0.03, usable = TRUE
  )
  d[, outcome := ifelse(runif(n) < plogis(-0.8 - 0.06 * distance + 0.6 * rebound), "goal", "miss")]
  d[]
}

test_that("metrics match hand-worked values", {
  m <- score_metrics(c(1, 0), c(0.8, 0.4))
  expect_equal(m$log_loss, -(log(0.8) + log(0.6)) / 2)
  expect_equal(m$auc, 1)
  expect_equal(c(m$goals, m$xg, m$ratio), c(1, 1.2, 1.2))
  expect_equal(score_metrics(c(1, 0), c(0.5, 0.5))$auc, 0.5)
  expect_equal(score_metrics(c(1, 0, 0), c(0.2, 0.5, 0.1))$auc, 0.5)
})

test_that("calibration table groups shots by predicted chance", {
  t <- calibration_table(c(0, 0, 1, 1), c(0.1, 0.2, 0.7, 0.8), bins = 2)
  expect_equal(t$n, c(2L, 2L))
  expect_equal(t$xg_rate, c(0.15, 0.75))
  expect_equal(t$goal_rate, c(0, 1))
})

for (k in c("logistic", "xgboost")) {
  test_that(paste(k, "learns distance, repeats, and handles odd shots"), {
    d <- simulated_features(20000)
    m <- fit_xg(d, k)
    p <- predict_xg(m, d)
    expect_true(all(p > 0 & p < 1))
    expect_gt(mean(p[d$distance < 15]), 2 * mean(p[d$distance > 45]))
    expect_equal(p, predict_xg(fit_xg(d, k), d))
    odd <- d[1:2]
    odd[1, `:=`(usable = FALSE, distance = NA, angle = NA)]
    odd[2, shot_type_f := "other"] # never seen in training
    q <- predict_xg(m, odd)
    expect_true(is.na(q[1]))
    expect_true(q[2] > 0 & q[2] < 1)
  })
}

test_that("a saved logistic model does not carry the training data", {
  path <- withr::local_tempfile()
  saveRDS(fit_xg(simulated_features(20000), "logistic"), path)
  expect_lt(file.size(path), 50000)
})

test_that("shuffling distance hurts the model most when distance drives scoring", {
  d <- simulated_features(20000)
  imp <- feature_importance(fit_xg(d, "logistic"), d)
  expect_equal(imp$feature[1], "distance")
  expect_setequal(imp$feature, c("distance", "angle", "shot_type_f", MODEL_FLAGS))
  expect_lt(abs(imp[feature == "rush", loss_added]), 0.001)
})
