# Step 1: list every game and download the finished ones that aren't cached yet.
library(data.table)
source("R/nhl_api.R")

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
failed <- character()

for (s in SEASONS) {
  games <- season_games(s)
  saveRDS(games, file.path("data/processed", paste0("games_", s, ".rds")))
  done <- games[is_finished(state)]
  for (id in done$game_id[!file.exists(raw_path(done$game_id))]) {
    msg <- tryCatch({ fetch_game(id); NULL }, error = conditionMessage)
    if (!is.null(msg)) failed <- c(failed, msg)
  }
  cat(sprintf("%s: %d games, %d finished, %d cached\n", s, nrow(games), nrow(done), sum(file.exists(raw_path(done$game_id)))))
}

if (length(failed)) stop(length(failed), " games failed:\n", paste(failed, collapse = "\n"))
