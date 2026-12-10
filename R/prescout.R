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
  per60 <- function(amount, minutes) if (sum(minutes) > 0) sum(amount) / sum(minutes) * 60 else NA_real_
  k <- tg[, .(
    create = per60(xgf5, min5), prevent = per60(xga5, min5), power_play = per60(pp_xgf, pp_min), penalty_kill = per60(pk_xga, pk_min),
    volume = per60(sf5, min5), shots_allowed = per60(sa5, min5)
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
  # A team with no power play yet has no number there; everyone else still gets ranked.
  long[, `:=`(z = (better - mean(better, na.rm = TRUE)) / stats::sd(better, na.rm = TRUE),
              rank = data.table::frank(-better, ties.method = "min", na.last = "keep"), teams = sum(!is.na(better))), by = stat]
  long[]
}

# Pairs that measure nearly the same thing: opposite advice from the two would confuse.
CONFLICTS <- list(c("prevent", "shots_allowed"), c("create", "volume"))

# The clearest strength, the clearest weakness, then whatever else stands out most.
# Only the top and bottom quarter of the league earns firm advice.
pick_keys <- function(numbers) {
  if (!nrow(numbers)) return(list())
  numbers <- numbers[is.finite(z)]
  if (nrow(numbers) < 3) return(list())
  numbers[, edge := ceiling(teams / 4)]
  numbers[, advice := fcase(rank <= edge, 1, rank > teams - edge, -1, default = 0)]
  # Firm advice one way on a stat rules out firm advice the other way on its partner.
  clashes <- function(candidates, picked) {
    partner <- unlist(lapply(CONFLICTS, function(p) if (picked$stat %in% p) setdiff(p, picked$stat)))
    candidates$stat %in% partner & candidates$advice * picked$advice < 0
  }
  best <- numbers[which.max(z)]
  left <- numbers[stat != best$stat]
  worst <- left[!clashes(left, best)][which.min(z)]
  left <- left[stat != worst$stat]
  rest <- left[!clashes(left, best) & !clashes(left, worst)][which.max(abs(z))]
  picks <- rbind(best[, kind := "strength"], worst[, kind := "weakness"],
                 rest[, kind := ifelse(z >= 0, "strength", "weakness")])
  lapply(seq_len(nrow(picks)), function(i) {
    p <- picks[i]
    firm <- p$advice == if (p$kind == "strength") 1 else -1
    start <- if (i == 1) "No standout strength. Their best mark is " else if (i == 2) "No standout weakness. Their lowest mark is " else "Middle of the pack in "
    text <- if (firm) KEY_STATS[[p$stat]][[if (p$kind == "strength") "good" else "bad"]] else paste0(start, KEY_LABELS[[p$stat]], ", %s per 60 (%s).")
    value <- formatC(p$value, format = "f", digits = if (p$value >= 5) 1 else 2)
    list(kind = p$kind, stat = p$stat, value = p$value, rank = p$rank, firm = firm,
         text = sprintf(text, value, paste0(ordinal(p$rank), " in the league")))
  })
}

build_prescout <- function(current, ratings, luck) {
  tg <- team_games(current)
  shots <- current$shots
  games <- current$games
  opponents <- setdiff(sort(unique(c(games$home, games$away))), HOME_TEAM)
  names <- latest_players(current$players)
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
  k <- luck$carryover[group == "goalies_all", k]
  # Full-season totals, listed under the team each player is with now.
  goalies <- goalie_situations(shots)[situation == "All"]
  faced <- finishing(shots, "goalie_id")
  goalies[, `:=`(name = name_of(goalie_id), now = names$team[match(goalie_id, names$player_id)],
                 starts = vapply(goalie_id, function(g) sum(start$goalie_id == g), integer(1)),
                 true_per100 = true_level(gsax, faced$attempts[match(goalie_id, faced$id)], k))]
  skaters <- finishing(shots, "shooter_id")
  # Every goal counts here, as in the NHL's totals; xG leaves out empty nets and penalty shots.
  scored <- shots[outcome == "goal" & !is.na(shooter_id), .N, by = .(id = as.character(shooter_id))]
  skaters[, goals := data.table::fcoalesce(scored$N[match(id, scored$id)], 0L)]
  spots <- shots[rated == TRUE, .N, by = .(id = as.character(shooter_id), area = shot_area(x, y))]
  favorite <- spots[order(-N), .(area = area[1]), by = id]
  skaters[, `:=`(name = name_of(as.integer(id)), now = names$team[match(as.integer(id), names$player_id)],
                 area = favorite$area[match(id, favorite$id)])]

  one <- function(o) {
    mine <- tg[team == o][order(date, game_id)]
    started <- start[team == o]
    top <- skaters[now == o][order(-sxg)]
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
      shooters = top[seq_len(min(5, .N)), .(id, name, attempts, goals, sxg, area)],
      goalies = goalies[now == o & starts > 0][order(-starts), .(id = as.character(goalie_id), name, starts, shots, goals, sxg, gsax, true_per100)],
      recent_starters = as.list(name_of(rev(utils::tail(started$goalie_id, 5)))),
      form = list(games = nrow(last10), wins = sum(last10$won),
                  overtime_losses = last10[, sum(!won & last_period != "REG")],
                  xg_share = if (nrow(last10)) last10[, sum(xgf5) / sum(xgf5 + xga5)]),
      keys = pick_keys(numbers[team == o])
    )
  }
  list(enough_games = enough_games(tg), next_opponent = nxt, opponents = sapply(opponents, one, simplify = FALSE))
}
