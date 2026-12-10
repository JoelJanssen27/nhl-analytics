# Chicago's goalie profiles.

# Named from the goalie's side: when the shooters are on the power play, he is on the penalty kill.
GOALIE_SITUATIONS <- c(EV = "Even strength", PP = "Penalty kill", SH = "Power play")
MIN_RANKED_SHOTS <- 300

goalie_log <- function(player_id, season, get = nhl_get) {
  log <- get(sprintf("%s/player/%s/game-log/%s/2", NHL_WEB, player_id, season))$gameLog
  clock <- vapply(log, function(g) g$toi, character(1))
  parts <- strsplit(clock, ":")
  data.table::data.table(
    game_id = as.integer(pluck_num(log, "gameId")),
    started = pluck_num(log, "gamesStarted") == 1,
    decision = pluck_chr(log, "decision"),
    toi_s = vapply(parts, function(p) as.numeric(p[1]) * 60 + as.numeric(p[2]), numeric(1)),
    shots = as.integer(pluck_num(log, "shotsAgainst")),
    goals = as.integer(pluck_num(log, "goalsAgainst"))
  )
}

# Shots on goal and goals count everything he faced. Goals saved above expected uses rated shots only,
# so a goal without xG (a penalty shot, say) is left out of both sides of it.
goalie_totals <- function(s, by) {
  s[!is.na(goalie_id), .(
    shots = sum(outcome != "miss"), goals = sum(outcome == "goal"), sxg = sum(sxg, na.rm = TRUE),
    gsax = sum(sxg, na.rm = TRUE) - sum(outcome == "goal" & rated)
  ), by = by]
}

goalie_situations <- function(shots) {
  parts <- goalie_totals(shots, c("goalie_id", "sit"))
  parts[, situation := GOALIE_SITUATIONS[sit]]
  all <- goalie_totals(shots, "goalie_id")[, situation := "All"]
  t <- rbind(all, parts[, !"sit"])
  t[, `:=`(sv = ifelse(shots > 0, 1 - goals / shots, NA), xsv = ifelse(shots > 0, 1 - sxg / shots, NA))]
  t[order(goalie_id, match(situation, c("All", GOALIE_SITUATIONS)))]
}

rebounds_allowed <- function(events) {
  ev <- events[order(game_id, sort_order), .(game_id, period, t, type, team, goalie_id)]
  ev[, stretch := shift(cumsum(type %in% BREAKS), fill = 0L), by = .(game_id, period)]
  ev <- ev[type %in% ATTEMPTS]
  ev[, rebound := fcoalesce(shift(t, -1) - t <= REBOUND_SECONDS, FALSE), by = .(game_id, period, stretch, team)]
  ev[type == "shot-on-goal" & !is.na(goalie_id), .(saves = .N, rebounds = sum(rebound), rate = mean(rebound)), by = goalie_id]
}

build_goalies <- function(current, past, luck, get = nhl_get) {
  shots <- current$shots
  mine <- sort(unique(shots[opp == HOME_TEAM & !is.na(goalie_id), goalie_id]))
  k <- luck$carryover[group == "goalies_all", k]
  names <- latest_players(current$players)
  sits <- goalie_situations(shots)
  rebounds <- rebounds_allowed(current$events)
  league <- sits[situation == "All" & shots >= MIN_RANKED_SHOTS]
  league[, `:=`(rank = data.table::frank(-gsax, ties.method = "min"), name = names$name[match(goalie_id, names$player_id)],
                team = names$team[match(goalie_id, names$player_id)])]
  before <- if (length(past)) utils::tail(past, 1)[[1]]
  season <- as.character(current$games$season[1])

  one <- function(g) {
    faced <- shots[goalie_id == g]
    ours <- goalie_totals(faced, c("game_id", "date", "opp", "team"))
    # The NHL log can be a game ahead of our download; those games wait for the next update.
    log <- goalie_log(g, season, get)[game_id %in% current$game_rows$game_id]
    # A relief goalie can play without facing an attempt, so the log adds the games our shots can't show.
    quiet <- log$game_id[!log$game_id %in% ours$game_id]
    if (length(quiet)) {
      side <- current$players[player_id == g & game_id %in% quiet, .(game_id, opp = team)]
      added <- merge(current$game_rows[game_id %in% quiet, .(game_id, date, home, away)], side, by = "game_id")
      ours <- rbind(ours, added[, .(game_id, date, opp, team = ifelse(opp == home, away, home), shots = 0L, goals = 0L, sxg = 0, gsax = 0)])
    }
    games <- merge(ours, log, by = "game_id", suffixes = c("", "_nhl"), all.x = TRUE)[order(date, game_id)]
    off <- games[!is.na(shots_nhl) & (shots != shots_nhl | goals != goals_nhl)]
    if (nrow(off)) {
      stop("Goalie ", g, ": our count does not match the NHL game log in game ", paste(off$game_id, collapse = ", "), call. = FALSE)
    }
    games[, running := cumsum(gsax)]
    total <- sits[goalie_id == g & situation == "All"]
    rated <- faced[rated == TRUE, .N]
    minutes <- sum(games$toi_s, na.rm = TRUE) / 60
    where <- faced[rated == TRUE, .(attempts = .N, goals = sum(outcome == "goal"), sxg = sum(sxg)), by = .(area = shot_area(x, y))]
    list(
      id = g, name = names$name[match(g, names$player_id)], gp = nrow(games), starts = sum(games$started, na.rm = TRUE),
      wins = sum(games$decision == "W", na.rm = TRUE), losses = sum(games$decision == "L", na.rm = TRUE),
      overtime_losses = sum(games$decision == "O", na.rm = TRUE), minutes = minutes,
      gsax60 = if (minutes > 0) total$gsax / minutes * 60,
      true_per100 = true_level(total$gsax, rated, k),
      small_sample = total$shots < MIN_RANKED_SHOTS,
      rank = if (total$shots >= MIN_RANKED_SHOTS) league[goalie_id == g, rank],
      situations = sits[goalie_id == g, !"goalie_id"],
      areas = where[match(AREAS, area)][!is.na(area)][, gsax := sxg - goals][],
      rebounds = rebounds[goalie_id == g, .(saves, rebounds, rate)],
      games = games[, .(date = as.character(date), opponent = team, started, decision, minutes = toi_s / 60, shots, goals, sxg, gsax, running)],
      last_season = if (!is.null(before)) goalie_situations(before$shots[goalie_id == g])[, !"goalie_id"]
    )
  }
  list(
    enough_games = enough_games(team_games(current)),
    scope = list(situation = "all situations unless named", shots = "shots on goal", min_ranked_shots = MIN_RANKED_SHOTS),
    goalies = lapply(mine, one),
    league = league[order(rank), .(rank, goalie_id, name, team, shots, goals, sxg, gsax, sv, xsv)],
    league_rebound_rate = if (nrow(rebounds)) rebounds[, sum(rebounds) / sum(saves)],
    league_situations = sits[, .(sv = 1 - sum(goals) / sum(shots)), by = situation]
  )
}
