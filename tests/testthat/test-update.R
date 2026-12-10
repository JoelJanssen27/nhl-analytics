test_that("the weekly update runs every step in order and stops at the first failure", {
  ran <- character()
  fake <- function(status) function(step) { ran <<- c(ran, step); status(step) }
  run_steps(WEEKLY_STEPS, fake(function(step) 0))
  expect_equal(sub(" .*", "", ran), sprintf("scripts/%s.R", c("01_download", "02_build_tables", "03_train_xg", "04_analyses", "05_build_site")))
  expect_match(ran[3], "--score-only")
  ran <- character()
  expect_error(run_steps(WEEKLY_STEPS, fake(function(step) if (grepl("02", step)) 1 else 0)), "02_build_tables")
  expect_length(ran, 2)
})

test_that("scoring with the saved model gives the same xG as training did", {
  scored <- file.path(test_path("..", ".."), "data/processed/shots_xg_20262027.rds")
  skip_if_not(file.exists(scored), "this season's tables aren't here yet")
  d <- readRDS(scored)
  model <- readRDS(test_path("..", "..", "data/models/xg_current.rds"))
  expect_equal(predict_xg(model, d[, !"xg"]), d$xg, tolerance = 1e-6)
})
