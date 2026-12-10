# Chicago's pre-scout for every opponent.

AREAS <- c("net front", "slot", "outside", "point")

# Where a shot came from, with the shooting team attacking the net at x = 89.
shot_area <- function(x, y) {
  data.table::fcase(
    is.na(x) | is.na(y), NA_character_,
    sqrt((NET_X - x)^2 + y^2) <= 10, "net front",
    x >= 54 & x <= NET_X & abs(y) <= 22, "slot",
    x >= BLUE_LINE_X & x < 54, "point",
    default = "outside"
  )
}

# The goalie who faced each team's first shot of the game.
starters <- function(shots) {
  shots[!is.na(goalie_id)][order(date, game_id, sort_order), .(goalie_id = goalie_id[1]), by = .(date, game_id, team = opp)]
}

ordinal <- function(n) {
  end <- ifelse(n %% 100 %in% 11:13, "th", c("th", "st", "nd", "rd", rep("th", 6))[n %% 10 + 1])
  paste0(n, end)
}

# Ten numbers per team, each turned so that higher is better for that team.
# good and bad are what Chicago's staff should read when it stands out.
KEY_STATS <- list(
  create = list(good = "Limit their chances at 5v5. They create %s expected goals per 60 (%s).",
                bad = "They struggle to create at 5v5, with %s expected goals per 60 (%s)."),
  prevent = list(good = "Chances will be scarce at 5v5. They allow %s expected goals per 60 (%s).",
                 bad = "Attack them at 5v5. They allow %s expected goals per 60 (%s)."),
  power_play = list(good = "Stay out of the box. Their power play creates %s expected goals per 60 (%s).",
                    bad = "Their power play is not a big threat, with %s expected goals per 60 (%s)."),
  penalty_kill = list(good = "Their penalty kill is tight, allowing %s expected goals per 60 (%s).",
                      bad = "Draw penalties. Their penalty kill allows %s expected goals per 60 (%s)."),
  net_front_for = list(good = "Box out. They create %s expected goals per 60 at the net front (%s).",
                       bad = "They rarely get to the net front, creating %s expected goals per 60 there (%s)."),
  net_front_against = list(good = "They protect the net front, allowing %s expected goals per 60 there (%s).",
                           bad = "Get to the net front. They allow %s expected goals per 60 there (%s)."),
  slot_for = list(good = "Take away the slot. They create %s expected goals per 60 there (%s).",
                  bad = "They don't get much from the slot, creating %s expected goals per 60 there (%s)."),
  slot_against = list(good = "They close down the slot, allowing %s expected goals per 60 there (%s).",
                      bad = "Work the slot. They allow %s expected goals per 60 there (%s)."),
  volume = list(good = "Expect a lot of rubber. They put %s shots on goal per 60 at 5v5 (%s).",
                bad = "They don't shoot much, with %s shots on goal per 60 at 5v5 (%s)."),
  shots_allowed = list(good = "Shots will be hard to come by. They allow %s per 60 at 5v5 (%s).",
                       bad = "Shoot often. They allow %s shots on goal per 60 at 5v5 (%s).")
)
KEY_LABELS <- c(
  create = "chances created at 5v5", prevent = "chances allowed at 5v5",
  power_play = "power play chances created", penalty_kill = "penalty kill chances allowed",
  net_front_for = "net-front chances created", net_front_against = "net-front chances allowed",
  slot_for = "slot chances created", slot_against = "slot chances allowed",
  volume = "shots on goal at 5v5", shots_allowed = "shots on goal allowed at 5v5"
)
LOWER_IS_BETTER <- c("prevent", "penalty_kill", "net_front_against", "slot_against", "shots_allowed")

area_shares <- function(shots, by) {
  s <- shots[true_5v5(shots) & rated == TRUE, .(sxg = sum(sxg)), by = .(team = get(by), area = shot_area(x, y))]
  s <- merge(data.table::CJ(team = unique(s$team), area = AREAS), s, by = c("team", "area"), all.x = TRUE)
  s[is.na(sxg), sxg := 0]
  s[, share := sxg / sum(sxg), by = team]
  s[, .(team, area, share)]
}

key_numbers <- function(tg, shots) {
  k <- tg[, .(
    create = sum(xgf5) / sum(min5) * 60, prevent = sum(xga5) / sum(min5) * 60,
    power_play = sum(pp_xgf) / sum(pp_min) * 60, penalty_kill = sum(pk_xga) / sum(pk_min) * 60,
    volume = sum(sf5) / sum(min5) * 60, shots_allowed = sum(sa5) / sum(min5) * 60
  ), by = team]
  # Rates, not shares: a share can look good only because another area is worse.
  minutes <- tg[, .(min5 = sum(min5)), by = team]
  spots <- shots[true_5v5(shots) & rated == TRUE]
  spots[, area := shot_area(x, y)]
  rate <- function(by, a) {
    from <- spots[area == a, .(sxg = sum(sxg)), by = .(team = get(by))]
    data.table::fcoalesce(from$sxg[match(k$team, from$team)], 0) / minutes$min5[match(k$team, minutes$team)] * 60
  }
  k[, `:=`(net_front_for = rate("team", "net front"), net_front_against = rate("opp", "net front"),
           slot_for = rate("team", "slot"), slot_against = rate("opp", "slot"))]
  long <- data.table::melt(k, id.vars = "team", variable.name = "stat", variable.factor = FALSE)
  long[, better := ifelse(stat %in% LOWER_IS_BETTER, -value, value)]
  long[, `:=`(z = (better - mean(better)) / stats::sd(better), rank = data.table::frank(-better, ties.method = "min")), by = stat]
  long[]
}

# The clearest strength, the clearest weakness, then whatever else stands out most.
pick_keys <- function(numbers) {
  if (!nrow(numbers) || anyNA(numbers$z)) return(list())
  best <- numbers[which.max(z)]
  worst <- numbers[which.min(z)]
  rest <- numbers[!stat %in% c(best$stat, worst$stat)][which.max(abs(z))]
  picks <- rbind(best[, kind := "strength"], worst[, kind := "weakness"],
                 rest[, kind := ifelse(z >= 0, "strength", "weakness")])
  lapply(seq_len(nrow(picks)), function(i) {
    p <- picks[i]
    text <- KEY_STATS[[p$stat]][[if (p$kind == "strength") "good" else "bad"]]
    place <- paste0(ordinal(p$rank), " in the league")
    value <- formatC(p$value, format = "f", digits = if (p$value >= 5) 1 else 2)
    # A weak team's best number may still be poor, and a strong team's worst still good.
    if (p$kind == "strength" && p$z < 0) text <- paste0("No clear strength. Their best mark is ", KEY_LABELS[[p$stat]], ", %s per 60 (%s).")
    if (p$kind == "weakness" && p$z > 0) text <- paste0("No clear weakness. Their lowest mark is ", KEY_LABELS[[p$stat]], ", %s per 60 (%s).")
    list(kind = p$kind, stat = p$stat, value = p$value, rank = p$rank, text = sprintf(text, value, place))
  })
}

build_prescout <- function(current, ratings, luck) {
  tg <- team_games(current)
  shots <- current$shots
  games <- current$games
  opponents <- setdiff(sort(unique(c(games$home, games$away))), HOME_TEAM)
  names <- current$players[order(game_id), .(name = data.table::last(name)), by = player_id]
  name_of <- function(id) names$name[match(id, names$player_id)]

  chicago <- games[home == HOME_TEAM | away == HOME_TEAM]
  chicago[, `:=`(opp = ifelse(home == HOME_TEAM, away, home), at_home = home == HOME_TEAM)]
  coming <- chicago[!is_finished(state) & !game_id %in% current$game_rows$game_id][order(date, game_id)]
  nxt <- if (nrow(coming)) list(team = coming$opp[1], date = as.character(coming$date[1]), home = coming$at_home[1])

  own <- area_shares(shots, "team")
  against <- area_shares(shots, "opp")
  league <- shots[true_5v5(shots) & rated == TRUE, .(sxg = sum(sxg)), by = .(area = shot_area(x, y))]
  numbers <- if (nrow(tg)) key_numbers(tg, shots) else data.table::data.table(team = character())
  start <- starters(shots)
  k <- luck$carryover[group == "goalies", k]

  one <- function(o) {
    mine <- tg[team == o][order(date, game_id)]
    theirs <- shots[opp == o]
    net <- finishing(theirs, "goalie_id")
    started <- start[team == o]
    net[, `:=`(name = name_of(as.integer(id)), starts = vapply(id, function(g) sum(started$goalie_id == g), integer(1)),
               true_per100 = true_level(diff, shots, k))]
    shooters <- finishing(shots[team == o], "shooter_id")[order(-sxg)][seq_len(min(5, .N))]
    spots <- shots[team == o & rated == TRUE, .N, by = .(id = as.character(shooter_id), area = shot_area(x, y))]
    favorite <- spots[order(-N), .(area = area[1]), by = id]
    shooters[, `:=`(name = name_of(as.integer(id)), area = favorite$area[match(id, favorite$id)])]
    last10 <- utils::tail(mine, 10)
    expected <- if (nrow(ratings$fit)) list(
      home = list(chicago = predict_xg_rate(ratings$fit, HOME_TEAM, o, TRUE), opponent = predict_xg_rate(ratings$fit, o, HOME_TEAM, FALSE)),
      away = list(chicago = predict_xg_rate(ratings$fit, HOME_TEAM, o, FALSE), opponent = predict_xg_rate(ratings$fit, o, HOME_TEAM, TRUE))
    )
    list(
      meetings = tg[team == HOME_TEAM & opp == o, .(date = as.character(date), home = is_home, chicago = gf, opponent = ga, last_period)],
      upcoming = coming[opp == o, .(date = as.character(date), home = at_home)],
      rating = ratings$fit[team %in% c(o, HOME_TEAM)],
      expected = expected,
      special = if (nrow(mine)) numbers[team == o & stat %in% c("power_play", "penalty_kill"), .(stat, value, rank)],
      areas = data.table::data.table(
        area = AREAS, for_share = own[team == o][match(AREAS, area), share],
        against_share = against[team == o][match(AREAS, area), share],
        league_share = league$sxg[match(AREAS, league$area)] / sum(league$sxg)
      ),
      shooters = shooters[, .(id, name, shots, goals, sxg, area)],
      goalies = net[starts > 0][order(-starts), .(id, name, starts, shots, goals, sxg, gsax = diff, true_per100)],
      recent_starters = as.list(name_of(rev(utils::tail(started$goalie_id, 5)))),
      form = list(games = nrow(last10), wins = sum(last10$won),
                  overtime_losses = last10[, sum(!won & last_period != "REG")],
                  xg_share = if (nrow(last10)) last10[, sum(xgf5) / sum(xgf5 + xga5)]),
      keys = pick_keys(numbers[team == o])
    )
  }
  list(enough_games = enough_games(tg), next_opponent = nxt, opponents = sapply(opponents, one, simplify = FALSE))
}
