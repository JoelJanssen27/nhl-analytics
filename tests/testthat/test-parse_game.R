g1 <- read_game(test_path("fixtures/2023020001.json.gz")) # TBL 5, NSH 3
g2 <- read_game(test_path("fixtures/2026020489.json.gz")) # PIT 5, CHI 3
so <- read_game(test_path("fixtures/2025020074.json.gz")) # shootout

test_that("strength removes the extra attacker and reads from the shooter's side", {
  expect_equal(strength_for("1551", TRUE)$label, "5v5")
  expect_equal(strength_for("1551", TRUE)$sit, "EV")
  expect_equal(strength_for("1451", TRUE)$sit, "PP")
  expect_equal(strength_for("1451", TRUE)$label, "5v4")
  expect_equal(strength_for("1451", FALSE)$sit, "SH")
  s <- strength_for("0651", FALSE)
  expect_equal(s$label, "5v5")
  expect_true(s$own_empty)
  expect_false(s$opp_empty)
  expect_true(strength_for("0651", TRUE)$opp_empty)
  expect_equal(nrow(strength_for(c("1551", "1451"), c(TRUE, FALSE))), 2)
})

test_that("goalie splits match the official box scores", {
  split <- function(g, id) {
    parse_shots(g)[goalie_id == id & outcome != "miss", .(shots = .N, goals = sum(outcome == "goal")), keyby = sit]
  }
  expect_equal(split(g1, 8477992L), data.table(sit = c("EV", "PP", "SH"), shots = c(23L, 7L, 1L), goals = c(2L, 1L, 0L), key = "sit"))
  expect_equal(split(g2, 8483703L), data.table(sit = c("EV", "PP"), shots = c(18L, 3L), goals = c(3L, 0L), key = "sit"))
  # Chicago changed goalies mid-game
  expect_equal(split(g2, 8481519L)[, .(shots, goals)], data.table(shots = 6L, goals = 3L))
  expect_equal(split(g2, 8482123L)[, .(shots, goals)], data.table(shots = 12L, goals = 1L))
})

test_that("every shooting team attacks +x, and blocks belong to the shooting team", {
  expect_gt(parse_shots(g1)[outcome != "miss", mean(x > 0)], 0.95)
  expect_gt(parse_events(g1)[type == "blocked-shot", mean(x > 0)], 0.95)
})

test_that("goals add up to the final score before any shootout", {
  for (g in list(g1, g2)) {
    r <- parse_game_row(g)
    s <- parse_shots(g)[outcome == "goal"]
    expect_equal(s[, sum(is_home)], r$home_goals)
    expect_equal(s[, sum(!is_home)], r$away_goals)
    expect_equal(r$last_period, "REG")
  }
  r <- parse_game_row(so)
  s <- parse_shots(so)[outcome == "goal"]
  expect_equal(r$last_period, "SO")
  expect_equal(s[, sum(is_home)], s[, sum(!is_home)])
  expect_equal(abs(r$home_goals - r$away_goals), 1)
})

test_that("score_diff is the shooting team's lead before the shot", {
  goals <- parse_shots(g1)[outcome == "goal"][order(sort_order)]
  expect_equal(goals$score_diff[1], 0)
  # replay the game by hand: each goal's lead is what the goals before it add up to
  side <- ifelse(goals$is_home, 1, -1)
  before <- c(0, cumsum(side)[-length(side)])
  expect_equal(goals$score_diff, before * side)
})

test_that("both teams get the same total time, equal to game length", {
  t <- parse_toi(g2)[, .(s = sum(seconds)), by = team]
  expect_equal(nrow(t), 2)
  expect_equal(t$s, c(3600, 3600), tolerance = 0.01)
  toi <- parse_toi(g2)[, .(seconds = sum(seconds)), by = .(team, label)]
  expect_equal(toi[team == "CHI" & label == "5v4", seconds], toi[team == "PIT" & label == "4v5", seconds])
})

test_that("a shot without coordinates or type is kept", {
  g <- g1
  i <- which(sapply(g$plays, `[[`, "typeDescKey") == "shot-on-goal")[1]
  g$plays[[i]]$details[c("xCoord", "yCoord", "shotType")] <- NULL
  s <- parse_shots(g)
  expect_equal(nrow(s), nrow(parse_shots(g1)))
  expect_equal(s[is.na(x), .N], 1L)
  expect_true(is.na(s[is.na(x)]$shot_type))
})

test_that("empty-net shots carry no goalie", {
  expect_true(any(parse_shots(g1)$empty_net))
  expect_true(all(is.na(parse_shots(g1)[empty_net == TRUE]$goalie_id)))
})

test_that("players come with a name, team and position", {
  p <- parse_players(g2)
  expect_equal(nrow(p), 40)
  expect_setequal(unique(p$team), c("CHI", "PIT"))
  expect_equal(p[player_id == 8481519L, .(team, position)], data.table(team = "CHI", position = "G"))
})

test_that("pulled-goalie play is kept apart from true 5v5", {
  toi <- parse_toi(g1) # Nashville pulled its goalie late
  expect_gt(toi[team == "NSH" & label == "5v5" & pulled == TRUE, seconds], 0)
  expect_equal(toi[team == "NSH" & pulled == TRUE, sum(seconds)], toi[team == "TBL" & pulled == TRUE, sum(seconds)])
  s <- parse_shots(g1)
  expect_gt(s[team == "NSH" & own_empty == TRUE, .N], 0)
  expect_equal(s[team == "TBL", sum(own_empty)], 0)
  expect_false(any(s[penalty_shot == TRUE]$own_empty))
})
