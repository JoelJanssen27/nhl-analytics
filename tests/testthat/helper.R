library(data.table)
for (f in list.files(test_path("..", "..", "R"), "\\.R$", full.names = TRUE)) source(f)

# One shot, with every column the analyses use. Override any of them by name.
make_shot <- function(...) {
  d <- list(game_id = 1L, season = "20252026", date = as.Date("2025-10-07"), sort_order = 1L, period = 1L, t = 100,
            team = "CHI", opp = "FLA", is_home = TRUE, shooter_id = 10L, goalie_id = 90L, outcome = "save",
            x = 69, y = 0, shot_type = "wrist", label = "5v5", sit = "EV", empty_net = FALSE, own_empty = FALSE,
            penalty_shot = FALSE, usable = TRUE, distance = 20, score_diff = 0, xg = 0.1)
  new <- list(...)
  d[names(new)] <- new
  as.data.table(d)
}

fixture_game <- function(id) read_game(test_path(paste0("fixtures/", id, ".json.gz")))

# A season_data list, as load_season returns it, from saved games; every usable shot is worth 0.1.
fixture_season <- function(ids) {
  games <- lapply(ids, fixture_game)
  bind <- function(parse) rbindlist(lapply(games, parse))
  shots <- bind(parse_shots)
  events <- bind(parse_events)
  shots <- add_features(shots, events)
  shots[, xg := ifelse(usable, 0.1, NA)]
  rows <- bind(parse_game_row)
  list(shots = scale_xg(shots), events = events, toi = bind(parse_toi), game_rows = rows,
       games = rows[, .(game_id, season, date, home, away, state = "OFF")], players = bind(parse_players))
}

# A made-up season: every pair of teams meets `rounds` times, 30 shots a side.
simulate_season <- function(teams = c("CHI", LETTERS[1:5]), rounds = 4, seed = 5, season = "20262027") {
  set.seed(seed)
  pairs <- as.data.table(t(utils::combn(teams, 2)))
  # Each pair swaps home ice from one round to the next.
  fixtures <- rbindlist(lapply(seq_len(rounds), function(i) if (i %% 2) pairs else pairs[, .(V1 = V2, V2 = V1)]))[sample(.N)]
  n <- nrow(fixtures)
  rows <- data.table(game_id = 2026020000L + seq_len(n), season = season, date = as.Date("2026-10-06") + seq_len(n) %/% 3,
                     home = fixtures$V1, away = fixtures$V2)
  shots <- rows[, {
    k <- 60L
    home_shot <- rep(c(TRUE, FALSE), k / 2)
    tm <- ifelse(home_shot, home, away)
    op <- ifelse(home_shot, away, home)
    xg <- runif(k, 0.01, 0.25)
    .(season = season, date = date, sort_order = seq_len(k) * 10L, period = rep(1:3, each = k / 3), t = sort(sample(3600, k)),
      team = tm, opp = op, is_home = home_shot, shooter_id = match(tm, teams) * 100L + sample(8, k, TRUE),
      goalie_id = match(op, teams) * 100L + 90L, outcome = ifelse(runif(k) < xg, "goal", sample(c("save", "miss"), k, TRUE)),
      x = runif(k, 30, 88), y = runif(k, -35, 35), label = sample(c("5v5", "5v4"), k, TRUE, c(.85, .15)),
      empty_net = FALSE, own_empty = FALSE, penalty_shot = FALSE, usable = TRUE, score_diff = 0L, xg = xg)
  }, by = game_id]
  shots[, sit := ifelse(label == "5v5", "EV", "PP")]
  shots[, distance := sqrt((89 - x)^2 + y^2)]
  toi <- rows[, .(team = rep(c(home, away), 3), label = rep(c("5v5", "5v4", "4v5"), each = 2), pulled = FALSE,
                  seconds = rep(c(2880, 360, 360), each = 2)), by = game_id]
  events <- shots[, .(game_id, event_id = sort_order, sort_order, period, period_type = "REG", t,
                      type = c(goal = "goal", save = "shot-on-goal", miss = "missed-shot")[outcome], team, is_home,
                      player_id = shooter_id, x, y, code = "1551", shot_type = "wrist", goalie_id)]
  score <- shots[outcome == "goal", .(h = sum(is_home), a = sum(!is_home)), by = game_id]
  rows <- merge(rows, score, by = "game_id", all.x = TRUE)
  rows[, `:=`(home_goals = fcoalesce(h, 0L), away_goals = fcoalesce(a, 0L), last_period = "REG", h = NULL, a = NULL)]
  rows[home_goals == away_goals, `:=`(home_goals = home_goals + 1L, last_period = "SO")]
  ids <- CJ(team = teams, n = c(1:8, 90L))
  players <- merge(ids[, player_id := match(team, teams) * 100L + n], rows[, .(team = c(home, away)), by = game_id],
                   by = "team", allow.cartesian = TRUE)
  players <- players[, .(game_id, player_id, name = paste("Player", player_id), team, position = ifelse(n == 90, "G", "C"))]
  list(shots = scale_xg(shots), events = events, toi = toi, game_rows = rows,
       games = rows[, .(game_id, season, date, home, away, state = "OFF")], players = players)
}
