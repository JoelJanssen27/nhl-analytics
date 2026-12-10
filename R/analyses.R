# Step 4: run every analysis and write the results the website reads.
# Everything printed here has to cope with an empty or barely started season.

ends <- function(d, n = 5) if (nrow(d) <= 2 * n) d else rbind(utils::head(d, n), utils::tail(d, n))

run_analyses <- function(current, past, dir = "data/results", get = nhl_get) {
  through <- through_date(current)
  current_tg <- team_games(current)
  past_tg <- lapply(past, team_games)
  finished <- through_date(past[[length(past)]])

  ratings <- build_ratings(current_tg, past_tg)
  write_result("ratings", ratings[names(ratings) != "fit"], through, dir)
  cat("Ratings: lambda", ratings$lambda, "\n")
  print(ratings$test$errors)
  print(ratings$teams, digits = 3, nrows = 40)

  luck <- build_luck(current, past)
  # An infinite k means "nothing lasts"; JSON has no infinity, so it is written as null.
  for_json <- luck
  for_json$carryover <- data.table::copy(luck$carryover)[is.infinite(k), k := NA]
  write_result("luck", for_json, through, dir)
  cat("\nLuck vs skill: how much carries over\n")
  print(luck$carryover)
  if (NROW(luck$teams)) {
    cat("League check, teams (should be 0):", round(luck$teams[, sum(diff_for)], 2), round(luck$teams[, sum(diff)], 2), "\n")
    print(ends(luck$teams)[, .(team, diff_for, diff_against, luck)], digits = 2)
  }
  for (role in c("skaters", "goalies")) {
    if (!NROW(luck[[role]])) next
    print(ends(luck[[role]][small_sample == FALSE])[, .(name, team, attempts, goals, sxg, diff, lasting, luck)], digits = 2)
  }

  prescout <- build_prescout(current, ratings, luck)
  write_result("prescout", prescout, through, dir)
  cat("\nPre-scouts:", length(prescout$opponents), "opponents. Next:",
      if (is.null(prescout$next_opponent)) "no games left" else unlist(prescout$next_opponent), "\n")

  goalies <- build_goalies(current, past, luck, get)
  write_result("goalies", goalies, through, dir)
  cat("\nChicago goalies (every game matches the NHL game log)\n")
  for (g in goalies$goalies) {
    cat(sprintf("%s: %d-%d-%d, %d starts, GSAx/60 %.2f\n", g$name, g$wins, g$losses, g$overtime_losses, g$starts, g$gsax60))
  }

  value <- build_shot_value(past, current)
  write_result("shot_value", value, through, dir)
  cat("\nShot value: xG per 100 attempts in the next 20 s\n")
  print(value$outcomes, digits = 3)
  print(value$matched, digits = 3)

  wins <- build_wins(past)
  write_result("wins", wins, finished, dir)
  cat("\nWhat wins games\n")
  for (m in wins[c("headline", "with_finishing")]) {
    cat(sprintf("%d test games: %.1f%% right, always picking home %.1f%%\n", m$games, 100 * m$accuracy, 100 * m$home_accuracy))
    print(m$effects, digits = 3)
  }
  trust <- build_trust(past)
  write_result("trust", trust, finished, dir)
  cat("\nWhich stats to trust\n")
  print(trust$stats[, .(label, split_half, next_half_points, verdict)], digits = 2)
  invisible(TRUE)
}
