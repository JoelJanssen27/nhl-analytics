row_for <- function(t, id, what) t[goalie_id == id & situation == what, .(shots, goals)]

test_that("situations match the official box score", {
  g <- goalie_situations(fixture_season(2023020001)$shots)
  expect_equal(row_for(g, 8477992L, "Even strength"), data.table(shots = 23L, goals = 2L))
  expect_equal(row_for(g, 8477992L, "Penalty kill"), data.table(shots = 7L, goals = 1L))
  expect_equal(row_for(g, 8477992L, "Power play"), data.table(shots = 1L, goals = 0L))
  expect_equal(row_for(g, 8477992L, "All"), data.table(shots = 31L, goals = 3L))
})

test_that("each goalie in a shared game gets his own shots, and nobody gets the empty-netter", {
  g <- goalie_situations(fixture_season(2026020489)$shots)
  chi <- g[goalie_id %in% c(8481519L, 8482123L) & situation == "All"][order(shots)]
  expect_equal(chi$shots, c(6L, 12L))
  expect_equal(sum(chi$goals), 4L) # Pittsburgh scored 5, one into the empty net
})

test_that("goals saved add up, and goals without xG count in neither", {
  d <- fixture_season(c(2023020001, 2026020489))
  g <- goalie_situations(d$shots)
  parts <- g[situation != "All", .(gsax = sum(gsax)), keyby = goalie_id]
  expect_equal(parts$gsax, g[situation == "All"][order(goalie_id), gsax])
  s <- rbind(make_shot(rated = TRUE, sxg = 0.4), make_shot(rated = FALSE, sxg = NA, outcome = "goal"))
  r <- goalie_situations(s)[situation == "All"]
  expect_equal(r$gsax, 0.4)
  expect_equal(r$goals, 1L)      # the goal still counts in save percentage
  expect_equal(r$sv, 0.5)
})

test_that("the NHL game log is read, with or without a decision", {
  log <- jsonlite::fromJSON(test_path("fixtures/goalie_log_8481519.json"), simplifyVector = FALSE)
  log$gameLog[[1]]$decision <- NULL
  r <- goalie_log(8481519L, "20262027", get = function(url) log)
  expect_equal(nrow(r), length(log$gameLog))
  first <- r[game_id == 2026020489]
  expect_true(is.na(first$decision))
  expect_equal(first[, .(started, toi_s, shots, goals)], data.table(started = TRUE, toi_s = 952L, shots = 6L, goals = 3L))
  expect_equal(nrow(goalie_log(1L, "20262027", get = function(url) list(gameLog = list()))), 0)
})

test_that("a rebound is another attempt within 3 s of a save", {
  ev <- function(id, t, type, team = "CHI", goalie = 90L) {
    data.table(game_id = 1L, sort_order = id, period = 1L, t = t, type = type, team = team, goalie_id = goalie)
  }
  expect_equal(rebounds_allowed(rbind(ev(1, 10, "shot-on-goal"), ev(2, 12, "missed-shot")))[, .(saves, rebounds)],
               data.table(saves = 1L, rebounds = 1L))
  expect_equal(rebounds_allowed(rbind(ev(1, 10, "shot-on-goal"), ev(2, 14, "goal")))$rebounds, 0L)
  expect_equal(rebounds_allowed(rbind(ev(1, 10, "shot-on-goal"), ev(2, 11, "stoppage", NA, NA), ev(3, 12, "goal")))$rebounds, 0L)
  expect_equal(rebounds_allowed(rbind(ev(1, 10, "shot-on-goal"), ev(2, 12, "shot-on-goal", "FLA", 91L)))[goalie_id == 90L, rebounds], 0L)
})

test_that("a Chicago profile holds together, and an empty season is not an error", {
  d <- simulate_season()
  luck <- list(carryover = data.table(group = "goalies_all", k = 3200))
  log <- d$shots[opp == "CHI", .(shotsAgainst = sum(outcome != "miss"), goalsAgainst = sum(outcome == "goal")), by = game_id]
  get <- function(url) list(gameLog = lapply(seq_len(nrow(log)), function(i) {
    list(gameId = log$game_id[i], gamesStarted = 1L, decision = "W", toi = "60:00",
         shotsAgainst = log$shotsAgainst[i], goalsAgainst = log$goalsAgainst[i])
  }))
  p <- build_goalies(d, NULL, luck, get)
  expect_length(p$goalies, 1)
  g <- p$goalies[[1]]
  expect_equal(g$starts, nrow(log))
  expect_equal(tail(g$games$running, 1), g$situations[situation == "All", gsax])
  none <- d
  for (t in c("shots", "events", "toi", "game_rows", "players")) none[[t]] <- none[[t]][0]
  expect_length(build_goalies(none, NULL, luck, get)$goalies, 0)
})

test_that("a count that disagrees with the NHL stops the run", {
  d <- simulate_season()
  luck <- list(carryover = data.table(group = "goalies_all", k = 3200))
  off <- function(url) list(gameLog = list(list(gameId = d$shots[opp == "CHI", game_id][1], gamesStarted = 1L, toi = "60:00",
                                                shotsAgainst = 999L, goalsAgainst = 0L)))
  expect_error(build_goalies(d, NULL, luck, off), "does not match the NHL game log")
})

test_that("a goalie's numbers are the same in his profile and in a pre-scout", {
  d <- simulate_season()
  luck <- list(carryover = data.table(group = "goalies_all", k = 3200))
  fit <- list(fit = fit_ratings(team_games(d), 16))
  scouted <- build_prescout(d, fit, luck)$opponents$A$goalies[1]
  profile <- goalie_situations(d$shots)[goalie_id == as.integer(scouted$id) & situation == "All"]
  expect_equal(scouted[, .(shots, goals, sxg, gsax)], profile[, .(shots, goals, sxg, gsax)])
})

test_that("a relief goalie who faced no shot still gets the game, and a game we don't have yet is left out", {
  d <- simulate_season()
  luck <- list(carryover = data.table(group = "goalies_all", k = 3200))
  ids <- unique(d$shots[opp == "CHI", game_id])
  quiet <- ids[2]
  d$shots <- d$shots[!(game_id == quiet & opp == "CHI")]
  log <- d$shots[opp == "CHI", .(shotsAgainst = sum(outcome != "miss"), goalsAgainst = sum(outcome == "goal")), by = game_id]
  row <- function(id, sa, ga, toi, started, decision) list(gameId = id, gamesStarted = started, decision = decision, toi = toi, shotsAgainst = sa, goalsAgainst = ga)
  rows <- lapply(seq_len(nrow(log)), function(i) row(log$game_id[i], log$shotsAgainst[i], log$goalsAgainst[i], "60:00", 1L, "W"))
  extra <- list(row(quiet, 0L, 0L, "10:30", 0L, NULL), row(2026029999L, 25L, 2L, "60:00", 1L, "W"))
  g <- build_goalies(d, NULL, luck, function(url) list(gameLog = c(rows, extra)))$goalies[[1]]
  expect_equal(g$gp, length(ids))
  expect_equal(g$starts, length(ids) - 1L)
  found <- g$games[date == as.character(d$game_rows[game_id == quiet, date])][shots == 0L]
  expect_equal(nrow(found), 1L)
  expect_equal(found$minutes, 10.5)
  expect_equal(found$gsax, 0)
  expect_equal(found$opponent, d$game_rows[game_id == quiet, ifelse(home == "CHI", away, home)])
  expect_false(anyNA(g$games$running))

  missed <- list(row(quiet, 20L, 2L, "60:00", 1L, "W"))
  expect_error(build_goalies(d, NULL, luck, function(url) list(gameLog = c(rows, missed))), "does not match the NHL game log")
})
