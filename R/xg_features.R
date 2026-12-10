# What the expected-goals model knows about a shot.

NET_X <- 89        # feet from center ice to the goal line
BLUE_LINE_X <- 25  # feet from center ice to the blue line
REBOUND_SECONDS <- 3
RUSH_SECONDS <- 4
SHOT_TYPES <- c("wrist", "snap", "slap", "backhand", "tip-in", "deflected", "wrap-around", "other")
ATTEMPTS <- c("goal", "shot-on-goal", "missed-shot", "blocked-shot")
BREAKS <- c("stoppage", "faceoff", "goal", "period-start", "period-end")

# For every event: did it follow the same team's attempt within 3 s with play unbroken,
# and did play come from outside the attacking zone within the last 4 s?
play_context <- function(events) {
  ev <- events[order(game_id, sort_order), .(game_id, sort_order, period, t, type, team, x)]
  # A break ends the stretch of play, but the goal itself still belongs to it.
  ev[, stretch := shift(cumsum(type %in% BREAKS), fill = 0L), by = .(game_id, period)]
  ev[, c("p_type", "p_team", "p_x", "p_t") := shift(list(type, team, x, t)), by = .(game_id, period)]
  ev[, from_x := fifelse(p_team == team, p_x, -p_x)]
  ev[, rush := fcoalesce(t - p_t <= RUSH_SECONDS & !p_type %in% BREAKS & from_x < BLUE_LINE_X, FALSE)]
  ev[, rebound := FALSE]
  ev[type %in% ATTEMPTS, rebound := fcoalesce(t - shift(t) <= REBOUND_SECONDS, FALSE),
     by = .(game_id, period, stretch, team)]
  ev[, .(game_id, sort_order, rebound, rush)]
}

add_features <- function(shots, events) {
  f <- data.table::copy(shots)
  f[play_context(events), on = .(game_id, sort_order), `:=`(rebound = i.rebound, rush = i.rush)]
  f[, `:=`(
    distance = sqrt((NET_X - x)^2 + y^2),
    angle = atan2(abs(y), NET_X - x) * 180 / pi,
    shot_type_f = factor(fifelse(shot_type %in% c(SHOT_TYPES, NA), shot_type, "other"), levels = SHOT_TYPES),
    rebound = fcoalesce(rebound, FALSE),
    rush = fcoalesce(rush, FALSE),
    skater_diff = as.integer(substr(label, 1, 1)) - as.integer(substr(label, 3, 3)),
    score_state = pmin(pmax(score_diff, -3), 3),
    # The feed only leaves the shot type out on goals, so training on those would leak the answer.
    usable = !penalty_shot & !is.na(x) & !is.na(y) & !is.na(shot_type)
  )]
  f[]
}
