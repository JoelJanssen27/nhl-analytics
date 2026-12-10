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
