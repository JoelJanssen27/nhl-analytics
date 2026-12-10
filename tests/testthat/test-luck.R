halves_from <- function(talent, shots = 600, seed = 3) {
  set.seed(seed)
  half <- function() rnorm(length(talent), talent * shots, sqrt(shots * 0.06))
  data.table(diff1 = half(), shots1 = shots, diff2 = half(), shots2 = shots)
}

test_that("no real talent means nothing carries over", {
  b <- best_k(halves_from(rep(0, 800)))
  expect_gte(b$k, 3200)
  expect_lt(abs(b$r), 0.1)
  expect_equal(b$n, 800)
})

test_that("big talent differences carry over", {
  b <- best_k(halves_from(rnorm(800, 0, 0.03)))
  expect_lte(b$k, 400)
  expect_gt(b$r, 0.5)
})

test_that("true level shrinks toward average", {
  expect_equal(true_level(5, 100, 100), 2.5)
  expect_equal(true_level(5, 100, Inf), 0)
  expect_equal(true_level(0, 0, 0), 0)
})

test_that("finishing is positive when good, for shooters and for goalies", {
  s <- rbind(
    make_shot(rated = TRUE, sxg = 0.2, outcome = "goal"), make_shot(rated = TRUE, sxg = 0.2),
    make_shot(rated = FALSE, sxg = NA, outcome = "goal")
  )
  f <- finishing(s, "shooter_id")
  expect_equal(f[, .(id, attempts, goals, sxg, diff, per100)],
               data.table(id = "10", attempts = 2L, goals = 1L, sxg = 0.4, diff = 0.6, per100 = 30))
  expect_equal(finishing(s, "goalie_id")$diff, -0.6)
  expect_equal(finishing(s, "opp")$diff, -0.6)
  expect_equal(finishing(s, "team")$diff, 0.6)
})

test_that("a traded skater is one row under his latest team", {
  d <- fixture_season(c(2023020001, 2026020489))
  who <- d$shots[team == "NSH", shooter_id][1]
  moved <- copy(d$shots)
  moved[game_id == 2026020489 & team == "CHI", shooter_id := who]
  d$shots <- moved
  d$players <- rbind(d$players, d$players[player_id == who][, `:=`(game_id = 2026020489L, team = "CHI")])
  l <- player_luck(d, "skater", 400)
  expect_equal(l[id == who, .N], 1)
  expect_equal(l[id == who, team], "CHI")
  expect_true(l[id == who, chicago])
})

test_that("small samples are marked and never ranked", {
  d <- fixture_season(c(2023020001, 2026020489))
  g <- player_luck(d, "goalie", 400)
  expect_true(all(g$small_sample))
  expect_true(all(is.na(g$rank)))
  sk <- player_luck(d, "skater", 400)
  expect_equal(sum(sk$goals), d$shots[sit == "EV" & rated & outcome == "goal", .N])
  expect_equal(sk$diff, sk$lasting + sk$luck)
})

test_that("a season with no games gives empty tables", {
  d <- lapply(fixture_season(2023020001), function(t) t[0])
  expect_equal(nrow(player_luck(d, "skater", 400)), 0)
  expect_equal(nrow(team_luck(d, c(shooting = 400, goaltending = 400))), 0)
})
