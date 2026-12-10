attempts <- function(...) {
  a <- rbindlist(list(...), fill = TRUE)
  a[, `:=`(game_id = 1L, sort_order = .I, is_home = team == "CHI", code = "1551", opp = ifelse(team == "CHI", "FLA", "CHI"))]
  shots <- a[type %in% c("goal", "shot-on-goal", "missed-shot")]
  shots <- rbindlist(lapply(seq_len(nrow(shots)), function(i) {
    s <- shots[i]
    make_shot(sort_order = s$sort_order, period = s$period, t = s$t, team = s$team, opp = s$opp, is_home = s$is_home,
              outcome = c("goal" = "goal", "shot-on-goal" = "save", "missed-shot" = "miss")[[s$type]],
              rated = TRUE, sxg = s$sxg)
  }))
  list(shots = shots, events = a[, .(game_id, sort_order, period, t, type, team, is_home, x = 69, y = 0, code)])
}
play <- function(t, type, team = "CHI", sxg = NA_real_, period = 1L) data.table(t = t, type = type, team = team, sxg = sxg, period = period)

test_that("only shots inside the window, in the same period, count", {
  d <- attempts(play(100, "shot-on-goal", sxg = 0.5), play(115, "shot-on-goal", sxg = 0.2),
                play(118, "missed-shot", "FLA", 0.1), play(125, "shot-on-goal", sxg = 0.3))
  f <- follow_up(d$shots, d$events, 20)[sort_order == 1]
  expect_equal(f[, .(outcome, next_for, next_against)], data.table(outcome = "save", next_for = 0.2, next_against = 0.1))
  d <- attempts(play(1195, "missed-shot", sxg = 0.5), play(1200, "shot-on-goal", sxg = 0.2, period = 2L))
  expect_equal(follow_up(d$shots, d$events, 20)[sort_order == 1, next_for], 0)
})

test_that("a goal ends the window, and its own shot counts", {
  d <- attempts(play(100, "blocked-shot"), play(105, "goal", sxg = 0.3), play(112, "shot-on-goal", sxg = 0.2))
  f <- follow_up(d$shots, d$events, 20)
  expect_equal(f[sort_order == 1, .(outcome, next_for)], data.table(outcome = "block", next_for = 0.3))
  expect_false(2L %in% f$sort_order) # the goal itself is not an attempt that needs a follow-up
})

test_that("a faceoff does not end the window, and special teams are left out", {
  d <- attempts(play(100, "shot-on-goal", sxg = 0.5), play(101, "faceoff"), play(110, "shot-on-goal", sxg = 0.2))
  expect_equal(follow_up(d$shots, d$events, 20)[sort_order == 1, next_for], 0.2)
  d$events[sort_order == 1, code := "1451"]
  expect_false(1L %in% follow_up(d$shots, d$events, 20)$sort_order)
})

test_that("matching removes a gap that is only about distance", {
  f <- data.table(game_id = rep(1:50, each = 40), outcome = rep(c("save", "miss"), 1000),
                  distance = rep(c(55, 5, 55, 5, 55, 5, 5, 55), 250)) # misses mostly from in tight
  f[, net := ifelse(distance < 10, 0.04, 0.01)]
  expect_gt(f[outcome == "miss", mean(net)], f[outcome == "save", mean(net)])
  m <- matched_gap(f, resamples = 50)
  expect_equal(m$gap, 0)
  expect_equal(c(m$low, m$high), c(0, 0))
  f[outcome == "save", net := net + 0.02]
  m <- matched_gap(f, resamples = 50)
  expect_equal(m$gap, 0.02)
})
