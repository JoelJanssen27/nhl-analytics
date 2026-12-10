test_that("only tied play counts", {
  d <- fixture_season(2023020001)
  ev <- d$events
  lead <- home_lead_before(ev)
  first_goal <- ev[type == "goal", min(sort_order)]
  expect_true(all(lead[ev$sort_order <= first_goal] == 0))
  expect_equal(abs(lead[ev$sort_order > first_goal][1]), 1)
  hit <- function(so, lead_goals) {
    g <- if (lead_goals) ev[type == "goal"][seq_len(lead_goals)][, `:=`(sort_order = seq_len(lead_goals), is_home = TRUE, team = "TBL")]
    rbind(g, ev[type == "hit"][1][, `:=`(sort_order = so, team = "TBL", is_home = TRUE)])
  }
  count <- function(lead_goals) { d$events <- hit(99L, lead_goals); game_stats(d)[team == "TBL", hits] }
  expect_equal(count(0), 1)
  expect_equal(count(1), 0)
  expect_equal(count(3), 0)
})

test_that("stats mirror between the two teams", {
  s <- game_stats(fixture_season(c(2023020001, 2026020489)))
  expect_true(all(names(STATS) %in% names(s)))
  for (g in unique(s$game_id)) {
    p <- s[game_id == g]
    expect_equal(sum(p$xg_share), 1)
    expect_equal(sum(p$faceoffs), 1)
    for (v in c("hits", "takeaways", "giveaways", "blocks", "penalties")) expect_equal(sum(p[[v]]), 0)
    expect_equal(p$finishing, -rev(p$goaltending))
    expect_equal(p$power_play, -rev(p$penalty_kill))
  }
})

test_that("the stat that decides games gets the biggest effect", {
  set.seed(9)
  make <- function(n) { d <- data.table(real = rnorm(n), noise = rnorm(n)); d[, won := runif(n) < plogis(1.2 * real)]; d[] }
  m <- fit_wins(make(3000), make(1000), c("real", "noise"))
  expect_equal(m$effects$stat[1], "real")
  expect_lt(abs(m$effects[stat == "noise", effect]), m$effects[stat == "real", effect] / 5)
  expect_gt(m$accuracy, m$home_accuracy)
})

test_that("split halves tell a fixed trait from noise", {
  set.seed(4)
  d <- CJ(team = LETTERS[1:24], game = 1:80)
  d[, `:=`(season = "s", date = as.Date("2025-10-01") + game, won = runif(.N) < 0.5, last_period = "REG")]
  trait <- setNames(rnorm(24), LETTERS[1:24])
  d[, `:=`(fixed = trait[team] + rnorm(.N, 0, 0.5), noise = rnorm(.N))]
  r <- reliability(d, c("fixed", "noise"))
  expect_gt(r[stat == "fixed", split_half], 0.9)
  expect_lt(abs(r[stat == "noise", split_half]), 0.45)
})

test_that("verdict rules at their edges", {
  expect_equal(verdict(c(0.5, 0.29, 0.5, 0.49), c(0.3, 0.9, 0.29, 0.9)), c("trust", "noise", "careful", "careful"))
})

test_that("a rink that counts twice as many hits is caught", {
  d <- data.table(team = rep(c("A", "B"), each = 20), season = "s", is_home = rep(c(TRUE, FALSE), 20), hits_total = 40, shots_total = 60)
  d[team == "A" & is_home == TRUE, hits_total := 80]
  d <- rbind(d, copy(d)[, `:=`(season = "t", hits_total = 40)])
  r <- rink_gap(d, c("hits", "shots"))
  expect_equal(r[stat == "hits" & season == "s", rink_gap], 0.5)
  expect_true(r[stat == "hits" & season == "s", above_chance])
  # the other season counted evenly, so it is not blamed
  expect_equal(r[stat == "hits" & season == "t", rink_gap], 0)
  expect_false(r[stat == "hits" & season == "t", above_chance])
  expect_false(any(r[stat == "shots", above_chance]))
})

test_that("rink totals count the whole game, not just close play", {
  d <- fixture_season(2026020489)
  s <- game_stats(d)
  expect_equal(s$hits_total, rep(d$events[type == "hit", .N], 2))
  expect_equal(s$shots_total, rep(d$events[type %in% c("goal", "shot-on-goal"), .N], 2))
})

test_that("the headline model leaves out finishing and goaltending", {
  past <- list(a = simulate_season(rounds = 8, seed = 1), b = simulate_season(rounds = 8, seed = 2), c = simulate_season(rounds = 8, seed = 3))
  w <- build_wins(past)
  expect_false(any(c("finishing", "goaltending") %in% w$headline$effects$stat))
  expect_true(w$with_finishing$circular)
})
