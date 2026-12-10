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

test_that("the saved model loads and gives every usable shot a chance between 0 and 1", {
  model <- readRDS(test_path("..", "..", "data/models/xg_current.rds"))
  d <- readRDS(test_path("..", "..", "data/processed", paste0("shots_xg_", FULL[length(FULL)], ".rds")))[usable == TRUE][1:500]
  xg <- predict_xg(model, d[, !"xg"])
  expect_true(all(xg > 0 & xg < 1))
})

# The analyses and the site have to survive every point of a season, not just the middle of one.
season_at <- function(point) {
  d <- simulate_season(teams = c("CHI", LETTERS[1:7]), rounds = 4)
  keep <- switch(point, over = d$game_rows$game_id, none = integer(), opening = d$game_rows$game_id[1:2], week = d$game_rows$game_id[1:12])
  for (t in c("shots", "events", "toi", "game_rows", "players")) d[[t]] <- d[[t]][game_id %in% keep]
  d$games[, state := ifelse(game_id %in% keep, "OFF", "FUT")]
  d
}
log_for <- function(d) function(url) {
  id <- as.integer(sub(".*/player/(\\d+)/.*", "\\1", url))
  g <- d$shots[goalie_id == id, .(sa = sum(outcome != "miss"), ga = sum(outcome == "goal")), by = game_id]
  list(gameLog = lapply(seq_len(nrow(g)), function(i) {
    list(gameId = g$game_id[i], gamesStarted = 1L, decision = "W", toi = "60:00", shotsAgainst = g$sa[i], goalsAgainst = g$ga[i])
  }))
}
past_seasons <- function() {
  lapply(c("20232024" = 1, "20242025" = 2, "20252026" = 3), function(i) {
    d <- simulate_season(teams = c("CHI", LETTERS[1:7]), rounds = 4, seed = i, season = FULL[i])
    # The studies also count plays the simulator leaves out.
    extra <- d$events[rep(seq_len(.N), 2)][, `:=`(
      sort_order = 10000L + seq_len(.N), event_id = 10000L + seq_len(.N),
      type = sample(c("hit", "takeaway", "giveaway", "blocked-shot", "faceoff", "penalty"), .N, TRUE))]
    d$events[, sort_order := sort_order + 20000L]
    d$events <- rbind(extra, d$events)
    d
  })
}

test_that("step 4 and the site work before, during and after a season", {
  root <- test_path("..", "..")
  past <- past_seasons()
  for (point in c("none", "opening", "week", "over")) {
    d <- season_at(point)
    dir <- withr::local_tempdir()
    utils::capture.output(run_analyses(d, past, dir, log_for(d)))
    file.copy(file.path(root, "data/results", c("xg_report.json", "official_checks.json")), dir)
    results <- read_results(dir)
    site <- withr::local_tempdir()
    build_site(results, site, jsonlite::fromJSON(file.path(root, "site_config.json")), src = file.path(root, "site_src"))
    home <- paste(readLines(file.path(site, "index.html"), warn = FALSE), collapse = " ")
    expect_false(grepl("\\bNA\\b|NaN|character\\(0\\)|through  ,", home), label = point)
    expect_equal(is.null(results$prescout$next_opponent), point == "over", label = point)
  }
})

test_that("a new season starts from empty tables with the right columns", {
  full <- simulate_season()$shots
  expect_equal(nrow(empty_like(full)), 0)
  expect_equal(names(empty_like(full)), names(full))
})
