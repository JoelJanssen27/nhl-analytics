# Turn one raw play-by-play file into tables.

SHOT_OUTCOMES <- c("goal" = "goal", "shot-on-goal" = "save", "missed-shot" = "miss")
PENALTY_SHOT_CODES <- c("1010", "0101")

# A field from each item of a list, with NA where it is missing.
pluck_chr <- function(items, ...) vapply(items, function(i) as.character(field(i, ...)), character(1))
pluck_num <- function(items, ...) vapply(items, function(i) as.numeric(field(i, ...)), numeric(1))
field <- function(item, ...) {
  for (key in c(...)) item <- item[[key]]
  if (is.null(item)) NA else item
}

# situationCode is away goalie, away skaters, home skaters, home goalie.
# A pulled goalie's extra skater is removed, so 6v5 with an empty net reads as 5v5.
strength_for <- function(code, is_home) {
  digit <- function(i) as.integer(substr(code, i, i))
  away_in <- digit(1); away <- digit(2); home <- digit(3); home_in <- digit(4)
  away <- away - (1L - away_in)
  home <- home - (1L - home_in)
  own <- ifelse(is_home, home, away)
  opp <- ifelse(is_home, away, home)
  data.table::data.table(
    own = own, opp = opp, label = ifelse(is.na(own), NA_character_, paste0(own, "v", opp)),
    sit = data.table::fifelse(own > opp, "PP", data.table::fifelse(own < opp, "SH", "EV")),
    own_empty = ifelse(is_home, home_in, away_in) == 0L,
    opp_empty = ifelse(is_home, away_in, home_in) == 0L
  )
}

# Every play, in order. x and y are turned so the play's own team always attacks +x.
parse_events <- function(game) {
  plays <- game$plays
  home_id <- game$homeTeam$id
  team_id <- pluck_num(plays, "details", "eventOwnerTeamId")
  is_home <- team_id == home_id
  period <- as.integer(pluck_num(plays, "periodDescriptor", "number"))
  clock <- pluck_chr(plays, "timeInPeriod")
  type <- pluck_chr(plays, "typeDescKey")
  shooter <- pluck_num(plays, "details", "shootingPlayerId")
  scorer <- pluck_num(plays, "details", "scoringPlayerId")
  attacks_right <- (pluck_chr(plays, "homeTeamDefendingSide") == "left") == is_home
  turn <- ifelse(attacks_right, 1, -1)
  events <- data.table::data.table(
    game_id = as.integer(game$id),
    event_id = as.integer(pluck_num(plays, "eventId")),
    sort_order = as.integer(pluck_num(plays, "sortOrder")),
    period = period,
    period_type = pluck_chr(plays, "periodDescriptor", "periodType"),
    t = (period - 1L) * 1200L + as.integer(substr(clock, 1, 2)) * 60L + as.integer(substr(clock, 4, 5)),
    type = type,
    team = ifelse(is_home, game$homeTeam$abbrev, game$awayTeam$abbrev),
    is_home = is_home,
    player_id = as.integer(data.table::fcoalesce(scorer, shooter)),
    x = pluck_num(plays, "details", "xCoord") * turn,
    y = pluck_num(plays, "details", "yCoord") * turn,
    code = pluck_chr(plays, "situationCode"),
    shot_type = pluck_chr(plays, "details", "shotType"),
    goalie_id = as.integer(pluck_num(plays, "details", "goalieInNetId"))
  )
  events[order(sort_order)]
}

# Goals, shots on goal and misses, one row each, without the shootout.
parse_shots <- function(game) {
  shots <- parse_events(game)[type %in% names(SHOT_OUTCOMES) & period_type != "SO"]
  strength <- strength_for(shots$code, shots$is_home)
  home_goal <- shots$type == "goal" & shots$is_home
  away_goal <- shots$type == "goal" & !shots$is_home
  home_lead <- cumsum(home_goal - away_goal) - (home_goal - away_goal)
  penalty_shot <- shots$code %in% PENALTY_SHOT_CODES
  empty_net <- strength$opp_empty & !penalty_shot
  shots[, .(
    game_id, season = as.character(game$season), date = as.Date(game$gameDate),
    event_id, sort_order, period, t, team,
    opp = ifelse(is_home, game$awayTeam$abbrev, game$homeTeam$abbrev), is_home,
    shooter_id = player_id, goalie_id = ifelse(empty_net, NA_integer_, goalie_id),
    outcome = unname(SHOT_OUTCOMES[type]), x, y,
    shot_type,
    label = strength$label, sit = strength$sit, empty_net = empty_net,
    own_empty = strength$own_empty & !penalty_shot, penalty_shot = penalty_shot,
    score_diff = ifelse(is_home, home_lead, -home_lead)
  )]
}

# Seconds each team spent at each strength. The feed gives the strength only at events,
# so each gap is split evenly between the strength before it and the strength after it.
# pulled marks time with either goalie out: the label alone would count 6v5 as 5v5.
parse_toi <- function(game) {
  ev <- parse_events(game)[period_type != "SO" & !is.na(code) & !code %in% PENALTY_SHOT_CODES, .(t, code)]
  n <- nrow(ev)
  gap <- pmax(diff(ev$t), 0)
  pieces <- data.table::data.table(code = c(ev$code[-n], ev$code[-1]), seconds = c(gap, gap) / 2)
  side <- function(is_home, team) {
    strength <- strength_for(pieces$code, rep(is_home, nrow(pieces)))
    pieces[, .(game_id = as.integer(game$id), team = team, label = strength$label,
               pulled = strength$own_empty | strength$opp_empty, seconds)]
  }
  both <- rbind(side(TRUE, game$homeTeam$abbrev), side(FALSE, game$awayTeam$abbrev))
  both[, .(seconds = sum(seconds)), by = .(game_id, team, label, pulled)][seconds > 0]
}

parse_game_row <- function(game) {
  data.table::data.table(
    game_id = as.integer(game$id), season = as.character(game$season), date = as.Date(game$gameDate),
    home = game$homeTeam$abbrev, away = game$awayTeam$abbrev,
    home_goals = as.integer(game$homeTeam$score), away_goals = as.integer(game$awayTeam$score),
    last_period = game$gameOutcome$lastPeriodType
  )
}

parse_players <- function(game) {
  spots <- game$rosterSpots
  data.table::data.table(
    game_id = as.integer(game$id),
    player_id = as.integer(pluck_num(spots, "playerId")),
    name = paste(pluck_chr(spots, "firstName", "default"), pluck_chr(spots, "lastName", "default")),
    team = ifelse(pluck_num(spots, "teamId") == game$homeTeam$id, game$homeTeam$abbrev, game$awayTeam$abbrev),
    position = pluck_chr(spots, "positionCode")
  )
}
