test_that("scaled xG adds up to goals within each situation", {
  s <- rbind(
    make_shot(xg = 0.1), make_shot(xg = 0.3, outcome = "goal"),
    make_shot(xg = 0.2, sit = "PP", outcome = "goal"), make_shot(xg = 0.2, sit = "PP"),
    make_shot(xg = NA, usable = FALSE, penalty_shot = TRUE, outcome = "goal"),
    make_shot(xg = 0.9, empty_net = TRUE, outcome = "goal")
  )
  r <- scale_xg(s)
  expect_equal(r$rated, c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_equal(r[rated == TRUE, sum(sxg), by = sit]$V1, c(1, 1))
  expect_equal(r$sxg[1:2], c(0.25, 0.75))
  expect_true(all(is.na(r$sxg[5:6])))
})

test_that("a game becomes two mirrored team rows", {
  d <- fixture_season(c(2023020001, 2026020489, 2025020074))
  tg <- team_games(d)
  expect_equal(nrow(tg), 6)
  chi <- tg[game_id == 2026020489 & team == "CHI"]
  expect_equal(chi[, .(gf, ga, won, is_home, opp)], data.table(gf = 3L, ga = 5L, won = FALSE, is_home = FALSE, opp = "PIT"))
  for (g in unique(tg$game_id)) {
    p <- tg[game_id == g]
    expect_equal(p$xgf5, rev(p$xga5))
    expect_equal(p$sf5, rev(p$sa5))
    expect_equal(p$pp_xgf, rev(p$pk_xga))
    expect_equal(p$pp_min, rev(p$pk_min))
    expect_equal(sum(p$won), 1)
  }
  expect_true(all(tg[game_id == 2025020074, last_period] == "SO"))
  expect_true(all(tg$min5 > 30 & tg$min5 < 65))
})

test_that("pulled-goalie shots stay out of 5v5", {
  d <- fixture_season(2023020001)
  expect_gt(d$shots[own_empty == TRUE & label == "5v5", .N], 0)
  expect_equal(sum(team_games(d)$xgf5), d$shots[label == "5v5" & !own_empty & !empty_net & rated, sum(sxg)])
})

test_that("results are written with the date they run through", {
  dir <- withr::local_tempdir()
  write_result("demo", list(a = 1.23456789, b = NULL, list_of = list()), through = as.Date("2026-12-08"), dir = dir)
  r <- jsonlite::fromJSON(file.path(dir, "demo.json"))
  expect_equal(r$through, "2026-12-08")
  expect_equal(r$a, 1.234568)
  expect_error(write_result("bad", list(a = NaN), through = as.Date("2026-12-08"), dir = dir), "bad")
})

test_that("5v5 is scaled apart from other even-strength play", {
  s <- rbind(
    make_shot(xg = 0.5, outcome = "goal"), make_shot(xg = 0.5), make_shot(xg = 0.5),
    make_shot(xg = 0.2, label = "3v3", outcome = "goal"), make_shot(xg = 0.2, own_empty = TRUE, outcome = "goal")
  )
  r <- scale_xg(s)
  expect_equal(r[true_5v5(r), sum(sxg)], 1)
  expect_equal(r[!true_5v5(r), sum(sxg)], 2)
})
