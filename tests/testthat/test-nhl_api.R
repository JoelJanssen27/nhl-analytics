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
finished_game <- list(id = 2025020001L, gameState = "OFF", plays = list(list(eventId = 1L)))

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
  p <- fetch_game(2025020001L, dir, get)
  fetch_game(2025020001L, dir, get)
  expect_equal(n, 1)
  expect_equal(p, raw_path(2025020001L, dir))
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
