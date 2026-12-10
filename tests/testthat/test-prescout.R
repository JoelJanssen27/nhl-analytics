scout <- function(d) {
  luck <- list(carryover = data.table(group = "goalies_all", k = 3200))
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
  bad <- data.table(team = "V", stat = c("create", "prevent", "volume"), value = c(2, 3, 25), z = c(-0.9, -1.5, -2), rank = c(27L, 30L, 32L), teams = 32L)
  keys <- pick_keys(bad)
  expect_match(keys[[1]]$text, "^No standout strength\\. Their best mark is chances created at 5v5, 2.00 .*27th")
  expect_match(keys[[2]]$text, "^They don't shoot much")
  good <- copy(bad)[, `:=`(z = -z, rank = 33L - rank)]
  expect_match(pick_keys(good)[[2]]$text, "^No standout weakness\\. Their lowest mark is chances created at 5v5, 2.00 .*6th")
})

test_that("middling numbers never get firm advice", {
  mid <- data.table(team = "M", stat = c("power_play", "create", "volume"), value = c(7, 2.6, 27), z = c(-0.4, 0.3, 0.1),
                    rank = c(17L, 12L, 14L), teams = 32L)
  text <- vapply(pick_keys(mid), `[[`, "", "text")
  expect_match(text[1], "^No standout strength")
  expect_match(text[2], "^No standout weakness")
  expect_match(text[3], "^Middle of the pack")
})

test_that("keys don't contradict each other", {
  d <- data.table(team = "X", stat = c("shots_allowed", "prevent", "power_play", "create"), value = c(24, 3, 5, 2.6),
                  z = c(1.9, -1.8, -1.2, 0.1), rank = c(2L, 30L, 28L, 15L), teams = 32L)
  stats <- vapply(pick_keys(d), `[[`, "", "stat")
  expect_false(all(c("shots_allowed", "prevent") %in% stats))
})

test_that("players who were traded away are not scouted, and arrivals keep their season", {
  d <- simulate_season()
  gone <- d$shots[opp == "A", goalie_id][1]
  last <- max(d$game_rows$game_id)
  d$players <- rbind(d$players[player_id != gone], data.table(game_id = last, player_id = gone, name = "Moved", team = "B", position = "G"))
  p <- scout(d)
  expect_false(as.character(gone) %in% p$opponents$A$goalies$id)
  b <- p$opponents$B$goalies[id == as.character(gone)]
  expect_equal(b$shots, d$shots[goalie_id == gone & outcome != "miss", .N])
})

test_that("a team without power play time yet doesn't break anyone's pre-scout", {
  d <- simulate_season()
  d$toi <- d$toi[!(team == "A" & label == "5v4")]
  d$shots <- d$shots[!(team == "A" & sit == "PP")]
  p <- scout(d)
  expect_length(p$opponents$B$keys, 3)
  expect_length(p$opponents$A$keys, 3)
  expect_silent(write_result("p", p, through = as.Date("2026-12-09"), dir = withr::local_tempdir()))
})

test_that("a shooter's goals include the ones expected goals leave out", {
  d <- simulate_season()
  who <- d$shots[team == "A" & outcome == "goal", shooter_id][1]
  extra <- d$shots[shooter_id == who][1]
  extra[, `:=`(outcome = "goal", empty_net = TRUE, rated = FALSE, sxg = NA_real_)]
  d$shots <- rbind(d$shots, extra)
  luck <- list(carryover = data.table(group = "goalies_all", k = 3200))
  s <- build_prescout(d, list(fit = fit_ratings(team_games(d), 16)), luck)$opponents$A$shooters
  if (as.character(who) %in% s$id) expect_equal(s[id == as.character(who), goals], d$shots[shooter_id == who, sum(outcome == "goal")])
  expect_equal(s$goals, vapply(s$id, function(i) d$shots[shooter_id == as.integer(i), sum(outcome == "goal")], 0L, USE.NAMES = FALSE))
})
