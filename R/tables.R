# Tables shared by every analysis, and the JSON the website reads.

FULL <- c("20232024", "20242025", "20252026")
CURRENT <- "20262027"
HOME_TEAM <- "CHI"

load_season <- function(season, dir = "data/processed") {
  read <- function(name) readRDS(file.path(dir, paste0(name, "_", season, ".rds")))
  tables <- c(shots = "shots_xg", events = "events", toi = "toi", game_rows = "game_rows", games = "games", players = "players")
  d <- lapply(tables, read)
  d$shots <- scale_xg(d$shots)
  d
}

# The feed's habits drift from season to season, so xG is scaled to the goals actually scored
# in each season and situation, with true 5v5 apart from 3v3, 4v4 and pulled-goalie play,
# which score at different rates. Goals-minus-xG then adds up to zero across the league.
scale_xg <- function(shots) {
  s <- data.table::copy(shots)
  s[, rated := usable & !empty_net]
  s[, sxg := NA_real_]
  s[rated == TRUE, sxg := xg * sum(outcome == "goal") / sum(xg), by = .(season, sit, label == "5v5" & !own_empty)]
  s[]
}

true_5v5 <- function(shots) shots$label == "5v5" & !shots$own_empty & !shots$empty_net

# Two rows per game, one from each side.
team_games <- function(d) {
  side <- function(is_home) {
    r <- d$game_rows
    r[, .(game_id, date, team = if (is_home) home else away, opp = if (is_home) away else home, is_home = is_home,
          gf = if (is_home) home_goals else away_goals, ga = if (is_home) away_goals else home_goals, last_period)]
  }
  tg <- rbind(side(TRUE), side(FALSE))
  tg[, won := gf > ga]

  s <- d$shots[true_5v5(d$shots), .(
    xgf5 = sum(sxg, na.rm = TRUE), gf5 = sum(outcome == "goal"), sf5 = sum(outcome != "miss")
  ), by = .(game_id, team)]
  pp <- d$shots[sit == "PP" & !own_empty & !empty_net, .(pp_xgf = sum(sxg, na.rm = TRUE)), by = .(game_id, team)]
  toi <- d$toi[pulled == FALSE]
  skaters <- function(i) as.integer(substr(toi$label, i, i))
  toi <- cbind(toi, edge = skaters(1) - skaters(3))[, .(
    min5 = sum(seconds[label == "5v5"]) / 60, pp_min = sum(seconds[edge > 0]) / 60, pk_min = sum(seconds[edge < 0]) / 60
  ), by = .(game_id, team)]

  for (part in list(s, pp, toi)) tg <- merge(tg, part, by = c("game_id", "team"), all.x = TRUE)
  against <- tg[, .(game_id, opp = team, xga5 = xgf5, ga5 = gf5, sa5 = sf5, pk_xga = pp_xgf)]
  tg <- merge(tg, against, by = c("game_id", "opp"))
  counts <- c("xgf5", "gf5", "sf5", "pp_xgf", "min5", "pp_min", "pk_min", "xga5", "ga5", "sa5", "pk_xga")
  data.table::setnafill(tg, fill = 0, cols = counts)
  tg[order(date, game_id, -is_home)]
}

# Each player once, under the team he last dressed for.
latest_players <- function(players) {
  players[order(game_id), .(name = data.table::last(name), team = data.table::last(team),
                            position = data.table::last(position)), by = player_id]
}

# At least 10 games for the median team before anything is ranked.
enough_games <- function(tg) nrow(tg) > 0 && stats::median(tg[, .N, by = team]$N) >= 10

# The same columns with no rows, for a season that hasn't started.
empty_like <- function(table) table[0]

through_date <- function(d) if (nrow(d$game_rows)) max(d$game_rows$date) else as.Date(NA)

write_result <- function(name, x, through, dir = "data/results") {
  bad <- rapply(list(x), function(v) any(is.nan(v) | is.infinite(v)), classes = "numeric", how = "unlist")
  if (any(bad)) stop(name, ": a result is not a number", call. = FALSE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  json <- jsonlite::toJSON(c(list(through = as.character(through)), x), auto_unbox = TRUE, digits = 6,
                           null = "null", na = "null", pretty = FALSE)
  writeLines(json, file.path(dir, paste0(name, ".json")), useBytes = TRUE)
  invisible(x)
}
