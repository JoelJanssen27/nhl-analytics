# What a shot that doesn't score is still worth: the chances in the seconds that follow.

WINDOWS <- c(10, 20, 30)
MAIN_WINDOW <- 20
DISTANCE_BINS <- c(0, 10, 20, 30, 40, 50, 60, Inf)

# Every true 5v5 attempt that did not score, with the xG each side creates in the next `window`
# seconds of the period. Play can stop for a faceoff; a goal ends the window, its own shot included.
follow_up <- function(shots, events, window = MAIN_WINDOW) {
  ev <- events[order(game_id, sort_order), .(game_id, sort_order, period, t, type, team, is_home, x, y, code)]
  ev[, goals_before := shift(cumsum(type == "goal"), fill = 0L), by = game_id]
  a <- ev[type %in% c("shot-on-goal", "missed-shot", "blocked-shot")]
  strength <- strength_for(a$code, a$is_home)
  a <- a[strength$label == "5v5" & !strength$own_empty & !strength$opp_empty]
  a[, `:=`(outcome = c("shot-on-goal" = "save", "missed-shot" = "miss", "blocked-shot" = "block")[type], until = t + window)]
  # The feed puts a block where it was blocked, so its distance and area are unknown.
  a[, `:=`(distance = ifelse(outcome == "block", NA, sqrt((NET_X - x)^2 + y^2)),
           area = ifelse(outcome == "block", NA, shot_area(x, y)))]

  s <- shots[rated == TRUE, .(game_id, sort_order, period, t, team, sxg)]
  s[ev, goals_before := i.goals_before, on = .(game_id, sort_order)]
  hits <- s[a, on = .(game_id, period, goals_before, sort_order > sort_order, t >= t, t <= until),
            .(game_id, from = i.sort_order, same = x.team == i.team, sxg = x.sxg), nomatch = NULL]
  sums <- hits[, .(next_for = sum(sxg[same]), next_against = sum(sxg[!same])), by = .(game_id, sort_order = from)]
  a <- merge(a, sums, by = c("game_id", "sort_order"), all.x = TRUE)
  a[is.na(next_for), `:=`(next_for = 0, next_against = 0)]
  a[, .(game_id, sort_order, team, outcome, area, distance, next_for, next_against, net = next_for - next_against)]
}

# Saves minus misses at matching distances, with a 90% range from resampling whole games.
matched_gap <- function(f, value = "net", resamples = 500, seed = 1) {
  d <- f[outcome %in% c("save", "miss") & !is.na(distance)]
  d[, cell := interaction(outcome, cut(distance, DISTANCE_BINS, right = FALSE, labels = FALSE), drop = TRUE)]
  by_game <- function(v) {
    w <- data.table::dcast(d[, .(v = v(.SD)), by = .(game_id, cell), .SDcols = value], game_id ~ cell, value.var = "v", fill = 0)
    as.matrix(w[, !"game_id"])
  }
  total <- by_game(function(x) sum(x[[1]]))
  count <- by_game(nrow)
  bins <- sub(".*\\.", "", colnames(count))
  save <- startsWith(colnames(count), "save")
  both <- intersect(bins[save], bins[!save])
  share <- vapply(both, function(b) sum(count[, bins == b]), numeric(1))
  share <- share / sum(share)
  estimate <- function(weight) {
    mean_cell <- colSums(total * weight) / pmax(colSums(count * weight), 1)
    pick <- function(s) mean_cell[s][match(both, bins[s])]
    c(save = sum(share * pick(save)), miss = sum(share * pick(!save)))
  }
  point <- estimate(rep(1, nrow(total)))
  set.seed(seed)
  draws <- replicate(resamples, {
    e <- estimate(tabulate(sample(nrow(total), replace = TRUE), nrow(total)))
    e[["save"]] - e[["miss"]]
  })
  range <- stats::quantile(draws, c(0.05, 0.95), names = FALSE)
  data.table::data.table(save = point[["save"]], miss = point[["miss"]], gap = point[["save"]] - point[["miss"]],
                         low = range[1], high = range[2], attempts = nrow(d))
}

build_shot_value <- function(past, current) {
  league <- function(window) data.table::rbindlist(lapply(past, function(d) follow_up(d$shots, d$events, window)))
  gaps <- data.table::rbindlist(lapply(WINDOWS, function(w) cbind(window = w, matched_gap(league(w)))))
  f <- league(MAIN_WINDOW)
  per100 <- function(d, by) {
    d[, .(attempts = .N, next_for = 100 * mean(next_for), next_against = 100 * mean(next_against), net = 100 * mean(net)), by = by]
  }
  now <- follow_up(current$shots, current$events, MAIN_WINDOW)
  chicago <- now[team == HOME_TEAM]
  hundred <- function(g) g[, c("save", "miss", "gap", "low", "high") := lapply(.SD, `*`, 100), .SDcols = c("save", "miss", "gap", "low", "high")][]
  list(
    enough_games = enough_games(team_games(current)),
    window = MAIN_WINDOW, matched = hundred(gaps),
    same_direction = length(unique(sign(gaps$gap))) == 1,
    outcomes = per100(f, "outcome"),
    by_area = per100(f[outcome != "block"], c("area", "outcome")),
    chicago = if (nrow(chicago)) list(outcomes = per100(chicago, "outcome"), matched = hundred(matched_gap(chicago))),
    chicago_mix = now[, .(saved = mean(outcome == "save"), missed = mean(outcome == "miss"), blocked = mean(outcome == "block")),
                      by = .(chicago = team == HOME_TEAM)]
  )
}
