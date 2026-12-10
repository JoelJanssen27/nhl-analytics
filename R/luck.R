# Goals against expected goals: how much is skill that lasts, and how much is luck?

K_GRID <- c(0, 100, 200, 400, 800, 1600, 3200, 6400, 12800, Inf)
MIN_SHOTS <- c(skater = 50, goalie = 300)

# Goals minus xG on rated attempts (goals, saves and misses with xG). Positive is good for whoever the row is about.
finishing <- function(shots, by) {
  f <- shots[rated == TRUE & !is.na(get(by)), .(
    attempts = .N, goals = sum(outcome == "goal"), sxg = sum(sxg)
  ), by = .(id = as.character(get(by)))]
  sign <- if (by %in% c("goalie_id", "opp")) -1 else 1
  f[, diff := sign * (goals - sxg)]
  f[, per100 := diff / attempts * 100]
  f[]
}

# The part of a goals-minus-xG total expected to last, per 100 shots. k is how many
# average attempts to mix in; an infinite k means none of it lasts.
true_level <- function(diff, attempts, k) ifelse(is.infinite(k) | attempts + k == 0, 0, diff / (attempts + k) * 100)

# The k that best predicts the second half of a season from the first.
best_k <- function(halves) {
  rate1 <- halves$diff1 / halves$shots1
  rate2 <- halves$diff2 / halves$shots2
  w <- halves$shots2
  miss <- vapply(K_GRID, function(k) sum(w * (true_level(halves$diff1, halves$shots1, k) / 100 - rate2)^2), numeric(1))
  list(k = K_GRID[which.min(miss)], r = stats::cov.wt(cbind(rate1, rate2), wt = w, cor = TRUE)$cor[1, 2], n = nrow(halves))
}

season_halves <- function(shots, by, min_shots = 1) {
  days <- sort(unique(shots[, .(game_id, date)])$date)
  middle <- days[ceiling(length(days) / 2)]
  a <- finishing(shots[date <= middle], by)
  b <- finishing(shots[date > middle], by)
  m <- merge(a[, .(id, diff1 = diff, shots1 = attempts)], b[, .(id, diff2 = diff, shots2 = attempts)], by = "id")
  m[shots1 >= min_shots & shots2 >= min_shots]
}

split_luck <- function(f, k) {
  f[, lasting := true_level(diff, attempts, k) * attempts / 100]
  f[, luck := diff - lasting]
  f[, true_per100 := true_level(diff, attempts, k)]
  f[]
}

player_luck <- function(d, role, k) {
  by <- c(skater = "shooter_id", goalie = "goalie_id")[[role]]
  f <- split_luck(finishing(d$shots[sit == "EV"], by), k)
  latest <- latest_players(d$players)[, .(id = as.character(player_id), name, team, position)]
  f <- merge(f, latest, by = "id", all.x = TRUE)
  f[, small_sample := attempts < MIN_SHOTS[[role]]]
  f[, rank := NA_integer_]
  f[small_sample == FALSE, rank := data.table::frank(-diff, ties.method = "min")]
  f[, chicago := team == HOME_TEAM]
  f[order(-diff)]
}

# Shooting and goaltending at true 5v5, side by side for every team.
team_luck <- function(d, k) {
  s <- d$shots[true_5v5(d$shots)]
  one <- function(by, k) {
    f <- split_luck(finishing(s, by), k)
    f[, .(team = id, attempts, goals, sxg, diff, lasting, luck)]
  }
  t <- merge(one("team", k[["shooting"]]), one("opp", k[["goaltending"]]), by = "team", suffixes = c("_for", "_against"))
  t[, `:=`(diff = diff_for + diff_against, luck = luck_for + luck_against, chicago = team == HOME_TEAM)]
  t[order(-luck)]
}

# Halves are pooled over the finished seasons, so this season never grades itself.
build_luck <- function(current, past) {
  pool <- function(pick, by, min_shots = 1) {
    best_k(data.table::rbindlist(lapply(past, function(d) season_halves(d$shots[pick(d$shots)], by, min_shots))))
  }
  even <- function(s) s$sit == "EV"
  carry <- list(
    shooting = pool(true_5v5, "team"), goaltending = pool(true_5v5, "opp"),
    skaters = pool(even, "shooter_id", MIN_SHOTS[["skater"]]), goalies = pool(even, "goalie_id", MIN_SHOTS[["goalie"]]),
    goalies_all = pool(function(s) rep(TRUE, nrow(s)), "goalie_id", MIN_SHOTS[["goalie"]])
  )
  list(
    enough_games = enough_games(team_games(current)),
    scope = list(teams = "5v5", skaters = "even strength", goalies = "even strength",
                 attempts = "goals, saves and misses", min_attempts = as.list(MIN_SHOTS)),
    teams = team_luck(current, c(shooting = carry$shooting$k, goaltending = carry$goaltending$k)),
    skaters = player_luck(current, "skater", carry$skaters$k),
    goalies = player_luck(current, "goalie", carry$goalies$k),
    carryover = data.table::rbindlist(carry, idcol = "group")
  )
}
