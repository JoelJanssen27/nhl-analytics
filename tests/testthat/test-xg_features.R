shot_at <- function(x = 60, y = 0, type = "wrist", t = 100, id = 2L, ...) {
  data.table(game_id = 1L, sort_order = id, period = 1L, t = t, team = "CHI", is_home = TRUE, x = x, y = y,
             shot_type = type, label = "5v5", empty_net = FALSE, own_empty = FALSE, penalty_shot = FALSE, score_diff = 0, ...)
}
event <- function(id, t, type, team = "CHI", x = 60, y = 0, period = 1L) {
  data.table(game_id = 1L, sort_order = id, period = period, t = t, type = type, team = team, x = x, y = y)
}
no_events <- event(2L, 100, "shot-on-goal")
rebound_after <- function(gap, first = "shot-on-goal", other_team = FALSE, between = NULL, period = 1L) {
  ev <- rbind(event(0L, 100 - gap, first, if (other_team) "FLA" else "CHI", period = period),
              if (!is.null(between)) event(1L, 100, between, NA_character_, NA, NA),
              event(2L, 100, "shot-on-goal"))
  add_features(shot_at(), ev)$rebound
}
rush_after <- function(gap, x, type = "takeaway", other_team = FALSE) {
  ev <- rbind(event(1L, 100 - gap, type, if (other_team) "FLA" else "CHI", x), event(2L, 100, "shot-on-goal"))
  add_features(shot_at(), ev)$rush
}

test_that("distance and angle are measured from the net", {
  f <- add_features(shot_at(x = 59, y = 0), no_events)
  expect_equal(c(f$distance, f$angle), c(30, 0))
  f <- add_features(shot_at(x = 89, y = -10), no_events)
  expect_equal(c(f$distance, f$angle), c(10, 90))
  expect_gt(add_features(shot_at(x = 95, y = 5), no_events)$angle, 90)
})

test_that("rebound window is 3 s, same team, unbroken play", {
  expect_true(rebound_after(gap = 3))
  expect_false(rebound_after(gap = 4))
  expect_true(rebound_after(gap = 2, first = "blocked-shot"))
  expect_true(rebound_after(gap = 2, first = "missed-shot"))
  expect_true(rebound_after(gap = 2, between = "hit"))
  expect_false(rebound_after(gap = 2, other_team = TRUE))
  expect_false(rebound_after(gap = 2, between = "stoppage"))
  expect_false(rebound_after(gap = 2, between = "faceoff"))
  expect_false(rebound_after(gap = 2, first = "goal"))
  expect_false(rebound_after(gap = 2, period = 2L))
  expect_false(add_features(shot_at(), no_events)$rebound)
})

test_that("rush needs an event outside the zone within 4 s, in the shooter's frame", {
  expect_true(rush_after(gap = 4, x = 0))
  expect_false(rush_after(gap = 5, x = 0))
  expect_false(rush_after(gap = 2, x = 40))
  expect_false(rush_after(gap = 2, x = 0, type = "faceoff"))
  expect_true(rush_after(gap = 2, x = 60, other_team = TRUE)) # x flips to -60 for the shooter
  expect_false(rush_after(gap = 2, x = -60, other_team = TRUE))
  expect_false(add_features(shot_at(), no_events)$rush)
})

test_that("strength and score come from the shooter's side", {
  s <- shot_at()
  s[, `:=`(label = "4v5", score_diff = -5)]
  f <- add_features(s, no_events)
  expect_equal(f$skater_diff, -1)
  expect_equal(f$score_state, -3)
})

test_that("odd shots are kept, in order, and marked", {
  two <- rbind(shot_at(id = 9L, t = 200), shot_at(x = NA, y = NA))
  f <- add_features(two, no_events)
  expect_equal(f$sort_order, c(9L, 2L))
  expect_equal(f$usable, c(TRUE, FALSE))
  penalty <- shot_at()
  penalty[, penalty_shot := TRUE]
  expect_false(add_features(penalty, no_events)$usable)
  # every shot logged without a type is a goal, so the gap itself gives the answer away
  expect_false(add_features(shot_at(type = NA_character_), no_events)$usable)
  expect_equal(as.character(add_features(shot_at(type = "cradle"), no_events)$shot_type_f), "other")
})
