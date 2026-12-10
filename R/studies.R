# Two league studies on the finished seasons: what wins games, and which stats to trust.

STATS <- c(
  xg_share = "5v5 expected-goal share", shot_share = "5v5 shots-on-goal share", faceoffs = "Faceoff %",
  hits = "Hits", takeaways = "Takeaways", giveaways = "Giveaways", blocks = "Blocked shots",
  penalties = "Penalties drawn minus taken", power_play = "Power play expected goals",
  penalty_kill = "Penalty kill (fewer expected goals allowed)", finishing = "Finishing (goals above expected)",
  goaltending = "Goaltending (goals saved above expected)"
)
COUNTED_BY_SCORERS <- c("hits", "takeaways", "giveaways", "blocks")

# The home team's lead just before each event. Events must be in order within each game.
home_lead_before <- function(events) {
  step <- ifelse(events$type == "goal" & events$period_type != "SO", ifelse(events$is_home, 1, -1), 0)
  data.table::data.table(g = events$game_id, step = step)[, cumsum(step) - step, by = g]$V1
}

# One row per team per game. Play-driven stats count only while the score is tied,
# because a team protecting even a one-goal lead sits back and blocks more. Every stat is turned so that more is better
# except giveaways and hits, which are left as counted.
game_stats <- function(d) {
  tg <- team_games(d)
  ev <- d$events[order(game_id, sort_order)]
  ev <- ev[home_lead_before(ev) == 0 & period_type != "SO"]
  n_of <- function(what) ev[type == what & !is.na(team), .N, by = .(game_id, team)]
  add <- function(tg, n, name) {
    tg[, (name) := 0]
    tg[n, (name) := as.numeric(i.N), on = .(game_id, team)]
  }
  tied5 <- d$shots[true_5v5(d$shots) & score_diff == 0]
  raw <- list(
    xg = tied5[, .(N = sum(sxg, na.rm = TRUE)), by = .(game_id, team)],
    sog = tied5[outcome != "miss", .N, by = .(game_id, team)],
    fo = n_of("faceoff"), hits_own = n_of("hit"), takeaways_own = n_of("takeaway"), giveaways_own = n_of("giveaway"),
    blocked = n_of("blocked-shot"), # credited to the shooting team
    pens = n_of("penalty"),
    over = d$shots[rated == TRUE, .(N = sum(outcome == "goal") - sum(sxg)), by = .(game_id, team)]
  )
  for (name in names(raw)) add(tg, raw[[name]], name)
  both <- tg[, c(.(game_id = game_id, team = opp), setNames(.SD, paste0("o_", names(raw)))), .SDcols = names(raw)]
  tg <- merge(tg, both, by = c("game_id", "team"))
  share <- function(a, b) ifelse(a + b > 0, a / (a + b), 0.5)
  tg[, `:=`(
    xg_share = share(xg, o_xg), shot_share = share(sog, o_sog), faceoffs = share(fo, o_fo),
    hits = hits_own - o_hits_own, takeaways = takeaways_own - o_takeaways_own, giveaways = giveaways_own - o_giveaways_own,
    blocks = o_blocked - blocked, penalties = o_pens - pens,
    power_play = pp_xgf, penalty_kill = -pk_xga, finishing = over, goaltending = -o_over
  )]
  # Whole-game counts for both teams together, to compare how rinks keep score.
  totals <- d$events[period_type != "SO", .(
    hits_total = sum(type == "hit"), takeaways_total = sum(type == "takeaway"), giveaways_total = sum(type == "giveaway"),
    blocks_total = sum(type == "blocked-shot"), shots_total = sum(type %in% c("goal", "shot-on-goal"))
  ), by = game_id]
  tg <- merge(tg, totals, by = "game_id", all.x = TRUE)
  tg[, c(names(raw), paste0("o_", names(raw))) := NULL]
  tg[order(date, game_id, -is_home)]
}

# Logistic ridge on standardized stats. An effect is the change in win chance, from even,
# that goes with a game one standard deviation better in that stat.
fit_wins <- function(train, test, stats) {
  x <- as.matrix(train[, ..stats])
  center <- colMeans(x)
  spread <- apply(x, 2, stats::sd)
  spread[spread == 0] <- 1 # a stat that never varies simply has no effect
  z <- function(d) scale(as.matrix(d[, ..stats]), center, spread)
  set.seed(1)
  fold <- sample(rep_len(1:5, nrow(train)))
  fit <- glmnet::cv.glmnet(z(train), as.numeric(train$won), family = "binomial", alpha = 0, foldid = fold, standardize = FALSE)
  b <- as.matrix(stats::coef(fit, s = "lambda.min"))[stats, 1]
  p <- drop(stats::predict(fit, z(test), s = "lambda.min", type = "response"))
  e <- data.table::data.table(stat = stats, effect = stats::plogis(b) - 0.5)[order(-abs(effect))]
  list(effects = e, accuracy = mean((p > 0.5) == test$won), home_accuracy = mean(test$won), games = nrow(test))
}

build_wins <- function(past) {
  games <- lapply(past, function(d) game_stats(d)[is_home == TRUE & last_period != "SO"])
  train <- data.table::rbindlist(utils::head(games, -1))
  test <- utils::tail(games, 1)[[1]]
  all <- fit_wins(train, test, names(STATS))
  play <- fit_wins(train, test, setdiff(names(STATS), c("finishing", "goaltending")))
  all$effects[, label := STATS[stat]]
  play$effects[, label := STATS[stat]]
  # Expected goals plus finishing plus goaltending is nearly the score itself, so that version
  # can't help but "predict" the winner. The headline is the model of how the game was played.
  list(train_games = nrow(train), test_season = utils::tail(names(past), 1), headline = play, with_finishing = c(all, circular = TRUE))
}

# Is a stat a team trait? Odd against even games, and first half against second-half points.
reliability <- function(d, stats, resamples = 500, seed = 1) {
  d <- d[order(season, team, date)]
  d[, n := seq_len(.N), by = .(season, team)]
  d[, points := ifelse(won, 1, ifelse(last_period == "REG", 0, 0.5))]
  mean_of <- function(rows, v) d[rows, .(m = mean(get(v))), keyby = .(season, team)]$m
  odd <- d$n %% 2 == 1
  first <- d[, n <= .N / 2, by = .(season, team)]$V1
  later <- mean_of(!first, "points")
  set.seed(seed)
  picks <- replicate(resamples, sample(length(later), replace = TRUE))
  data.table::rbindlist(lapply(stats, function(v) {
    a <- mean_of(odd, v)
    b <- mean_of(!odd, v)
    early <- mean_of(first, v)
    range <- function(x, y) stats::quantile(apply(picks, 2, function(i) stats::cor(x[i], y[i])), c(0.05, 0.95), names = FALSE)
    half <- range(a, b)
    ahead <- range(early, later)
    data.table::data.table(stat = v, split_half = stats::cor(a, b), split_low = half[1], split_high = half[2],
                           next_half_points = stats::cor(early, later), points_low = ahead[1], points_high = ahead[2])
  }))
}

verdict <- function(split_half, next_half_points) {
  ifelse(split_half < 0.3, "noise", ifelse(split_half >= 0.5 & next_half_points >= 0.3, "trust", "careful"))
}

# How differently home rinks count something, for both teams, than the rinks those teams visit,
# season by season. Some gap is always there by chance, so it is compared with shuffled home labels.
rink_gap <- function(d, stats, shuffles = 200, seed = 1) {
  set.seed(seed)
  d <- d[order(season, team)]
  one <- function(v, s) {
    r <- d[season == s]
    value <- r[[paste0(v, "_total")]]
    group <- match(r$team, unique(r$team))
    gaps <- function(home) {
      at <- rowsum(value * home, group) / rowsum(home + 0, group)
      away <- rowsum(value * !home, group) / rowsum((!home) + 0, group)
      drop(at / away - 1)
    }
    real <- gaps(r$is_home)
    chance <- replicate(shuffles, mean(abs(gaps(r$is_home[order(group, stats::runif(nrow(r)))]))))
    limit <- stats::quantile(chance, 0.95, names = FALSE)
    data.table::data.table(stat = v, season = s, rink_gap = mean(abs(real)), chance_gap = mean(chance),
                           above_chance = mean(abs(real)) > limit + 1e-9,
                           biggest = max(abs(real)), biggest_team = unique(r$team)[which.max(abs(real))])
  }
  data.table::rbindlist(lapply(stats, function(v) data.table::rbindlist(lapply(unique(d$season), function(s) one(v, s)))))
}

build_trust <- function(past) {
  d <- data.table::rbindlist(lapply(names(past), function(s) game_stats(past[[s]])[, season := s]))
  r <- reliability(d, names(STATS))
  r[, verdict := verdict(split_half, next_half_points)]
  rinks <- rink_gap(d, c(COUNTED_BY_SCORERS, "shots"))
  seen <- rinks[above_chance == TRUE, .(rink_seasons = list(season)), by = stat]
  r[, rink_seasons := lapply(stat, function(v) as.list(unlist(seen[stat == v, rink_seasons])))]
  r[, label := STATS[stat]]
  list(seasons = names(past), team_seasons = nrow(unique(d[, .(season, team)])),
       stats = r[order(-split_half)], rinks = rinks)
}
