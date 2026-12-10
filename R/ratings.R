# Opponent-adjusted team ratings from true 5v5 expected goals.

# Each team-game's xG rate is explained by the team shooting, the team defending and home ice.
# Ratings are pulled toward average: lambda is how many average games that pull is worth.
fit_ratings <- function(tg, lambda) {
  none <- data.table::data.table(team = character(), off = numeric(), def = numeric(), net = numeric(), rank = integer())
  tg <- tg[min5 > 0]
  if (!nrow(tg)) return(none)
  teams <- sort(unique(c(tg$team, tg$opp)))
  n <- length(teams)
  x <- matrix(0, nrow(tg), 2 * n + 2)
  row <- seq_len(nrow(tg))
  x[cbind(row, match(tg$team, teams))] <- 1
  x[cbind(row, n + match(tg$opp, teams))] <- -1 # xG prevented
  x[, 2 * n + 1] <- 1
  x[, 2 * n + 2] <- tg$is_home - 0.5
  w <- tg$min5 / mean(tg$min5)
  pull <- diag(c(rep(lambda, 2 * n), 0, 0))
  b <- drop(solve(crossprod(x, x * w) + pull, crossprod(x, w * tg$xgf5 / tg$min5 * 60)))
  r <- data.table::data.table(team = teams, off = b[seq_len(n)], def = b[n + seq_len(n)])
  r[, net := off + def]
  r[, rank := data.table::frank(-net, ties.method = "min")]
  data.table::setattr(r, "base", b[2 * n + 1])
  data.table::setattr(r, "home_edge", b[2 * n + 2])
  r[order(rank)]
}

# Expected 5v5 xG per 60 for `team` against `opp`. Unknown teams count as average.
predict_xg_rate <- function(ratings, team, opp, is_home) {
  value <- function(who, col) data.table::fcoalesce(ratings[[col]][match(who, ratings$team)], 0)
  attr(ratings, "base") + value(team, "off") - value(opp, "def") + attr(ratings, "home_edge") * (is_home - 0.5)
}

# The same pull toward average and home edge, but without adjusting for opponents.
predict_plain <- function(past, lambda, now) {
  mid <- past[, sum(xgf5) / sum(min5) * 60]
  t <- past[, .(gp = .N, f = sum(xgf5) / sum(min5) * 60 - mid, a = sum(xga5) / sum(min5) * 60 - mid), by = team]
  t[, `:=`(f = f * gp / (gp + lambda), a = a * gp / (gp + lambda))]
  edge <- past[, sum(xgf5[is_home]) / sum(min5[is_home]) - sum(xgf5[!is_home]) / sum(min5[!is_home])] * 60
  mid + fcoalesce(t$f[match(now$team, t$team)], 0) + fcoalesce(t$a[match(now$opp, t$team)], 0) + edge * (now$is_home - 0.5)
}

# Walk through a season week by week: fit on what came before, predict the week, measure the miss.
test_ratings <- function(tg, lambdas, first_week = 6) {
  tg <- tg[min5 > 0]
  week <- as.integer(tg$date - min(tg$date)) %/% 7L + 1L
  misses <- lapply(sort(unique(week[week >= first_week])), function(wk) {
    past <- tg[week < wk]
    now <- tg[week == wk]
    rates <- past[, .(xgf = sum(xgf5) / sum(min5) * 60, xga = sum(xga5) / sum(min5) * 60), by = team]
    flat <- past[, sum(xgf5) / sum(min5) * 60]
    guess <- c(
      lapply(lambdas, function(l) predict_xg_rate(fit_ratings(past, l), now$team, now$opp, now$is_home)),
      lapply(lambdas, function(l) predict_plain(past, l, now)),
      list((rates$xgf[match(now$team, rates$team)] + rates$xga[match(now$opp, rates$team)]) / 2, rep(flat, nrow(now)))
    )
    actual <- now$xgf5 / now$min5 * 60
    data.table::rbindlist(Map(function(method, lambda, g) {
      data.table::data.table(method = method, lambda = lambda, sq = (g - actual)^2 * now$min5, w = now$min5)
    }, c(rep(c("ratings", "average pulled to the middle"), each = length(lambdas)), "season average", "every team average"),
       c(lambdas, lambdas, NA, NA), guess))
  })
  data.table::rbindlist(misses)[!is.na(sq), .(rmse = sqrt(sum(sq) / sum(w))), by = .(method, lambda)]
}

RATING_LAMBDAS <- c(1, 2, 4, 8, 16, 32, 64)

# `current` is this season's team_games(); `past` is a named list of them for the full seasons.
build_ratings <- function(current, past) {
  tune <- utils::head(past, -1)
  trial <- data.table::rbindlist(lapply(tune, test_ratings, lambdas = RATING_LAMBDAS))
  lambda <- trial[method == "ratings", .(rmse = mean(rmse)), by = lambda][which.min(rmse), lambda]
  check <- test_ratings(utils::tail(past, 1)[[1]], lambda)
  r <- fit_ratings(current, lambda)
  rows <- if (nrow(r)) {
    raw <- current[, .(gp = .N, xgf60 = sum(xgf5) / sum(min5) * 60, xga60 = sum(xga5) / sum(min5) * 60,
                       wins = sum(won), points = sum(ifelse(won, 2L, ifelse(last_period == "REG", 0L, 1L)))), by = team]
    merge(r, raw, by = "team")[order(rank)]
  }
  list(enough_games = enough_games(current), lambda = lambda, teams = rows,
       average = attr(r, "base"), home_edge = attr(r, "home_edge"),
       test = list(season = names(past)[length(past)], errors = check),
       fit = r)
}
