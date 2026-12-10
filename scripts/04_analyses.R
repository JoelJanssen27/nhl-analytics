# Step 4: run every analysis and write the results the website reads.
library(data.table)
for (f in list.files("R", "\\.R$", full.names = TRUE)) source(f)

current <- load_season(CURRENT)
past <- sapply(FULL, load_season, simplify = FALSE)
through <- through_date(current)
current_tg <- team_games(current)
past_tg <- lapply(past, team_games)

ratings <- build_ratings(current_tg, past_tg)
write_result("ratings", ratings[names(ratings) != "fit"], through)
cat("Ratings: lambda", ratings$lambda, "\n")
print(ratings$test$errors)
print(ratings$teams, digits = 3, nrows = 40)

luck <- build_luck(current, past)
# An infinite k means "nothing lasts"; JSON has no infinity, so it is written as null.
for_json <- luck
for_json$carryover <- copy(luck$carryover)[is.infinite(k), k := NA]
write_result("luck", for_json, through)
cat("\nLuck vs skill: how much carries over\n")
print(luck$carryover)
cat("League check, teams (should be 0):", round(luck$teams[, sum(diff_for)], 2), round(luck$teams[, sum(diff)], 2), "\n")
print(luck$teams[c(1:5, (.N - 4):.N), .(team, diff_for, diff_against, luck)], digits = 2)
for (role in c("skaters", "goalies")) {
  print(luck[[role]][small_sample == FALSE][c(1:5, (.N - 4):.N), .(name, team, shots, goals, sxg, diff, lasting, luck)], digits = 2)
}

prescout <- build_prescout(current, ratings, luck)
write_result("prescout", prescout, through)
cat("\nPre-scouts:", length(prescout$opponents), "opponents. Next:", unlist(prescout$next_opponent), "\n")
print(prescout$opponents[[prescout$next_opponent$team]], digits = 3)

goalies <- build_goalies(current, past, luck)
write_result("goalies", goalies, through)
cat("\nChicago goalies (every game matches the NHL game log)\n")
for (g in goalies$goalies) {
  cat(sprintf("%s: %d-%d-%d, %d starts, GSAx/60 %.2f, rank %s, rebounds per save %.3f (league %.3f)\n", g$name, g$wins, g$losses,
              g$overtime_losses, g$starts, g$gsax60, paste(g$rank, ""), g$rebounds$rate, goalies$league_rebound_rate))
  print(g$situations, digits = 3)
}

value <- build_shot_value(past, current)
write_result("shot_value", value, through)
cat("\nShot value: xG per 100 attempts in the next 20 s\n")
print(value$outcomes, digits = 3); print(value$matched, digits = 3); print(value$by_area[order(area, outcome)], digits = 3)
print(value$chicago, digits = 3); print(value$chicago_mix, digits = 3)

wins <- build_wins(past)
write_result("wins", wins, through_date(past[[length(past)]]))
cat("\nWhat wins games\n")
for (m in wins[c("headline", "with_finishing")]) {
  cat(sprintf("%d test games: %.1f%% right, always picking home %.1f%%\n", m$games, 100 * m$accuracy, 100 * m$home_accuracy))
  print(m$effects, digits = 3)
}
trust <- build_trust(past)
write_result("trust", trust, through_date(past[[length(past)]]))
cat("\nWhich stats to trust\n")
print(trust$stats[, .(label, split_half, next_half_points, verdict, rink_gap, scorer_bias)], digits = 2)
print(trust$rinks, digits = 2)
