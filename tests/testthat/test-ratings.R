simulated_games <- function(n = 400, seed = 7) {
  set.seed(seed)
  teams <- LETTERS[1:8]
  off <- setNames(seq(-0.6, 0.6, length.out = 8), teams)
  def <- setNames(c(0.3, -0.3, 0.2, -0.2, 0.4, -0.4, 0.1, -0.1), teams)
  rows <- rbindlist(lapply(seq_len(n), function(i) {
    p <- sample(teams, 2)
    rate <- c(2.6 + off[p[1]] - def[p[2]] + 0.1, 2.6 + off[p[2]] - def[p[1]]) + rnorm(2, 0, 0.5)
    data.table(game_id = i, date = as.Date("2025-10-07") + i %/% 4, team = p, opp = rev(p), is_home = c(TRUE, FALSE),
               min5 = 48, xgf5 = rate * 48 / 60, xga5 = rev(rate) * 48 / 60)
  }))
  list(games = rows, net = off + def)
}

test_that("ratings recover the true order of teams", {
  s <- simulated_games()
  r <- fit_ratings(s$games, 1)
  expect_gt(cor(r$net, s$net[r$team]), 0.95)
  expect_equal(mean(r$net), 0, tolerance = 0.05)
  expect_equal(r[rank == 1, net], max(r$net))
  expect_equal(r$net, r$off + r$def)
})

test_that("a hard schedule is credited", {
  s <- simulated_games()
  # D plays only against the two best defenses
  hard <- s$games[!(team == "D" | opp == "D") | (team %in% c("A", "E") | opp %in% c("A", "E"))]
  raw <- hard[, .(raw = sum(xgf5) / sum(min5) * 60), by = team]
  r <- fit_ratings(hard, 1)
  expect_gt(r[team == "D", off], raw[team == "D", raw] - mean(raw$raw))
})

test_that("predicted rates use both teams and home ice", {
  r <- fit_ratings(simulated_games()$games, 1)
  expect_gt(predict_xg_rate(r, "H", "B", TRUE), predict_xg_rate(r, "A", "B", TRUE))
  expect_gt(predict_xg_rate(r, "H", "B", TRUE), predict_xg_rate(r, "H", "E", TRUE))
  expect_gt(predict_xg_rate(r, "H", "B", TRUE), predict_xg_rate(r, "H", "B", FALSE))
})

test_that("with real differences, ratings predict better than calling every team average", {
  t <- test_ratings(simulated_games()$games, c(1, 4))
  expect_lt(t[method == "ratings", min(rmse)], t[method == "every team average", rmse])
  expect_setequal(t$method, c("ratings", "average pulled to the middle", "season average", "every team average"))
})

test_that("no games gives an empty table, not an error", {
  none <- simulated_games()$games[0]
  expect_equal(nrow(fit_ratings(none, 1)), 0)
  expect_false(enough_games(none))
  expect_true(enough_games(simulated_games()$games))
})
