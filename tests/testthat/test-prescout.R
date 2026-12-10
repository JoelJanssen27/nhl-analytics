scout <- function(d) {
  luck <- list(carryover = data.table(group = "goalies", k = 3200))
  build_prescout(d, build_ratings(team_games(d), lapply(list(a = 1, b = 2), function(s) team_games(simulate_season(rounds = 12, seed = s)))), luck)
}

test_that("shot areas", {
  expect_equal(shot_area(c(85, 70, 60, 40, 75, NA), c(0, 10, 0, 0, 35, 0)), c("net front", "slot", "slot", "point", "outside", NA))
})

test_that("every other team gets a full pre-scout", {
  d <- simulate_season()
  p <- scout(d)
  expect_setequal(names(p$opponents), LETTERS[1:5])
  for (o in p$opponents) {
    expect_equal(sum(o$areas$for_share), 1)
    expect_equal(sum(o$areas$against_share), 1)
    expect_length(o$keys, 3)
    kinds <- vapply(o$keys, `[[`, "", "kind")
    expect_true(all(c("strength", "weakness") %in% kinds))
    expect_equal(anyDuplicated(vapply(o$keys, `[[`, "", "stat")), 0)
    expect_lte(nrow(o$shooters), 5)
    expect_equal(length(o$recent_starters), 5)
  }
})

test_that("a team Chicago hasn't met has empty meetings and a schedule", {
  d <- simulate_season()
  keep <- d$game_rows[!(home == "CHI" & away == "A" | home == "A" & away == "CHI"), game_id]
  d[c("shots", "events", "toi", "game_rows", "games", "players")] <-
    lapply(d[c("shots", "events", "toi", "game_rows", "games", "players")], function(t) t[game_id %in% keep])
  future <- data.table(game_id = 2026029001:2026029002, season = "20262027", date = as.Date(c("2027-01-09", "2027-01-05")),
                       home = c("B", "A"), away = "CHI", state = "FUT")
  d$games <- rbind(d$games, future)
  p <- scout(d)
  expect_equal(nrow(p$opponents$A$meetings), 0)
  expect_equal(p$opponents$A$upcoming$home, FALSE)
  expect_equal(p$next_opponent, list(team = "A", date = "2027-01-05", home = FALSE))
})

test_that("no games left means no next opponent", {
  expect_null(scout(simulate_season())$next_opponent)
})

test_that("a season with no games yet still lists the opponents", {
  d <- simulate_season()
  for (t in c("shots", "events", "toi", "game_rows", "players")) d[[t]] <- d[[t]][0]
  d$games[, state := "FUT"]
  p <- scout(d)
  expect_false(p$enough_games)
  expect_setequal(names(p$opponents), LETTERS[1:5])
  expect_length(p$opponents$A$keys, 0)
  expect_equal(p$next_opponent$team %in% LETTERS[1:5], TRUE)
})

test_that("area keys are rates, so a leaky net front can't make the slot look good", {
  # both teams allow the same from the slot, but B also leaks at the net front
  shots <- rbind(
    make_shot(team = "B", opp = "A", x = 70, rated = TRUE, sxg = 1), make_shot(team = "A", opp = "B", x = 70, rated = TRUE, sxg = 1),
    make_shot(team = "A", opp = "B", x = 86, rated = TRUE, sxg = 1)
  )
  tg <- data.table(team = c("A", "B"), min5 = 60, xgf5 = c(2, 1), xga5 = c(1, 2), pp_xgf = 1, pp_min = 5, pk_xga = 1, pk_min = 5,
                   sf5 = c(2, 1), sa5 = c(1, 2))
  k <- key_numbers(tg, shots)
  expect_equal(k[stat == "slot_against", value], c(1, 1))
  expect_equal(k[stat == "net_front_against"][order(team), value], c(0, 1))
  expect_equal(k[stat == "net_front_against"][order(team), rank], c(1, 2))
})

test_that("a team with no real strength or weakness is described that way", {
  bad <- data.table(team = "V", stat = c("create", "prevent", "volume"), value = c(2, 3, 25), z = c(-0.9, -1.5, -2), rank = c(27L, 30L, 32L))
  keys <- pick_keys(bad)
  expect_match(keys[[1]]$text, "^No clear strength\\. Their best mark is chances created at 5v5, 2.00 .*27th")
  expect_match(keys[[2]]$text, "^They don't shoot much")
  good <- copy(bad)[, `:=`(z = -z, rank = 33L - rank)]
  expect_match(pick_keys(good)[[2]]$text, "^No clear weakness\\. Their lowest mark is chances created at 5v5, 2.00 .*6th")
})
