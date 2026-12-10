game <- function(id, type, state, date = "2025-10-07") {
  list(id = id, gameType = type, gameState = state, season = 20252026L, startTimeUTC = paste0(date, "T23:00:00Z"),
       homeTeam = list(abbrev = "CHI"), awayTeam = list(abbrev = "FLA"))
}
fake_schedule <- function(url) {
  if (grepl("2025-09-15$", url)) {
    return(list(nextStartDate = "2025-10-07", regularSeasonEndDate = "2026-04-16", gameWeek = list(
      list(date = "2025-09-20", games = list(game(2025010001L, 1L, "FINAL"))))))
  }
  if (grepl("2025-10-07$", url)) {
    return(list(nextStartDate = "2025-10-14", regularSeasonEndDate = "2026-04-16", gameWeek = list(
      list(date = "2025-10-07", games = list(game(2025020001L, 2L, "OFF"), game(2025020002L, 2L, "LIVE"))))))
  }
  if (grepl("2025-10-14$", url)) {
    return(list(nextStartDate = "2026-04-20", regularSeasonEndDate = "2026-04-16", gameWeek = list(
      list(date = "2025-10-14", games = list(game(2025020002L, 2L, "LIVE"), game(2025020003L, 2L, "FUT"))))))
  }
  stop("asked for a week past the end of the season: ", url)
}
finished_game <- read_game(test_path("fixtures/2023020001.json.gz"))

test_that("season_games keeps regular season, once each, across weeks", {
  g <- season_games("20252026", get = fake_schedule)
  expect_equal(g$game_id, c(2025020001L, 2025020002L, 2025020003L))
  expect_equal(g$state, c("OFF", "LIVE", "FUT"))
  # the second game moved to the next week, so its later date wins
  expect_equal(g$date, as.Date(c("2025-10-07", "2025-10-14", "2025-10-14")))
  expect_equal(unique(g$season), "20252026")
})

test_that("fetch_game downloads a finished game once", {
  n <- 0
  get <- function(url) { n <<- n + 1; finished_game }
  dir <- withr::local_tempdir()
  p <- fetch_game(2023020001L, dir, get)
  fetch_game(2023020001L, dir, get)
  expect_equal(n, 1)
  expect_equal(p, raw_path(2023020001L, dir))
  expect_equal(read_game(p)$id, finished_game$id)
})

test_that("fetch_game leaves nothing behind for bad or unfinished games", {
  dir <- withr::local_tempdir()
  live <- list(id = 2025020002L, gameState = "LIVE", plays = list(list(eventId = 1L)))
  empty <- list(id = 2025020002L, gameState = "OFF", plays = list())
  expect_error(fetch_game(2025020002L, dir, function(url) stop("HTTP 500")), "2025020002")
  expect_error(fetch_game(2025020002L, dir, function(url) live), "2025020002")
  expect_error(fetch_game(2025020002L, dir, function(url) empty), "2025020002")
  expect_length(list.files(dir, recursive = TRUE), 0)
})

test_that("a game missing some of its plays is not cached", {
  dir <- withr::local_tempdir()
  cut <- finished_game
  cut$plays <- cut$plays[1:150]
  expect_error(fetch_game(2023020001L, dir, function(url) cut), "2023020001", class = "game_not_ready")
  # the end is there but a goal is gone, so the goals no longer match the score
  goal <- which(sapply(finished_game$plays, `[[`, "typeDescKey") == "goal")[1]
  cut <- finished_game
  cut$plays <- cut$plays[-goal]
  expect_error(fetch_game(2023020001L, dir, function(url) cut), "2023020001", class = "game_not_ready")
  # a different game than the one asked for
  expect_error(fetch_game(2023020002L, dir, function(url) finished_game), "2023020002")
  expect_length(list.files(dir, recursive = TRUE), 0)
})

test_that("shootout games count as complete", {
  dir <- withr::local_tempdir()
  so <- read_game(test_path("fixtures/2025020074.json.gz"))
  expect_true(file.exists(fetch_game(2025020074L, dir, function(url) so)))
})

test_that("only finished games we have neither parsed nor cached are fetched", {
  dir <- withr::local_tempdir()
  fetch_game(2023020001L, dir, function(url) finished_game)
  games <- data.table(game_id = 2023020001:2023020004, state = c("OFF", "OFF", "FUT", "FINAL"))
  expect_equal(games_to_fetch(games, parsed = 2023020002L, dir = dir), 2023020004L)
})

test_that("a recent game may wait, an old one may not", {
  expect_true(may_wait(as.Date("2026-12-07"), today = as.Date("2026-12-09")))
  expect_false(may_wait(as.Date("2026-12-01"), today = as.Date("2026-12-09")))
})
