# Step 1: list every game and download the finished ones we don't have yet.
library(data.table)
source("R/nhl_api.R")

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
failed <- character()

for (s in SEASONS) {
  games <- season_games(s)
  saveRDS(games, file.path("data/processed", paste0("games_", s, ".rds")))
  # Games already in the season tables are never downloaded again, even if the raw file is gone.
  done_path <- file.path("data/processed", paste0("game_rows_", s, ".rds"))
  parsed <- if (file.exists(done_path)) readRDS(done_path)$game_id else integer()
  need <- games_to_fetch(games, parsed)
  waiting <- 0
  for (id in need) {
    result <- tryCatch(fetch_game(id), error = identity)
    if (!inherits(result, "error")) next
    if (inherits(result, "game_not_ready") && may_wait(games[game_id == id, date])) {
      waiting <- waiting + 1
      cat("Waiting:", conditionMessage(result), "\n")
    } else {
      failed <- c(failed, conditionMessage(result))
    }
  }
  cat(sprintf("%s: %d games, %d finished, %d needed downloading, %d waiting for the NHL\n",
              s, nrow(games), games[, sum(is_finished(state))], length(need), waiting))
}

if (length(failed)) stop(length(failed), " games failed:\n", paste(failed, collapse = "\n"))
