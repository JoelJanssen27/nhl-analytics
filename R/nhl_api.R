# Download and cache the NHL's public schedule and play-by-play.

SEASONS <- c("20232024", "20242025", "20252026", "20262027")
NHL_WEB <- "https://api-web.nhle.com/v1"

nhl_get <- function(url) {
  req <- httr2::request(url) |>
    httr2::req_user_agent("nhl-analytics-r") |>
    httr2::req_timeout(60) |>
    httr2::req_retry(max_tries = 3, retry_on_failure = TRUE) |>
    httr2::req_throttle(capacity = 10, fill_time_s = 1.5)
  jsonlite::fromJSON(httr2::resp_body_string(httr2::req_perform(req)), simplifyVector = FALSE)
}

# Every regular-season game in a season, whatever its state.
season_games <- function(season, get = nhl_get) {
  wanted <- season
  week <- paste0(substr(season, 1, 4), "-09-15")
  rows <- list()
  repeat {
    page <- get(paste0(NHL_WEB, "/schedule/", week))
    for (day in page$gameWeek) for (g in day$games) {
      if (g$gameType != 2 || as.character(g$season) != wanted) next
      rows[[length(rows) + 1]] <- data.table::data.table(
        game_id = as.integer(g$id), season = wanted, date = as.Date(day$date),
        home = g$homeTeam$abbrev, away = g$awayTeam$abbrev, state = g$gameState
      )
    }
    nxt <- page$nextStartDate
    if (is.null(nxt) || as.Date(nxt) > as.Date(page$regularSeasonEndDate)) break
    week <- nxt
  }
  games <- data.table::rbindlist(rows)
  # A postponed game can show up twice; the later listing is the one that counts.
  unique(games, by = "game_id", fromLast = TRUE)[order(date, game_id)]
}

is_finished <- function(state) state %in% c("OFF", "FINAL")

raw_path <- function(game_id, dir = "data/raw") {
  if (!length(game_id)) return(character())
  start <- as.integer(substr(as.character(game_id), 1, 4))
  file.path(dir, paste0(start, start + 1L), paste0(game_id, ".json.gz"))
}

# What is wrong with a downloaded game, or NULL if it is whole: finished, played to the end,
# and with every goal in the final score present.
incomplete_reason <- function(game) {
  if (!isTRUE(is_finished(game$gameState))) return("not finished")
  types <- vapply(game$plays, function(p) p$typeDescKey, character(1))
  if (!"game-end" %in% types) return("play-by-play stops early")
  live_goal <- types == "goal" & vapply(game$plays, function(p) p$periodDescriptor$periodType != "SO", logical(1))
  by <- vapply(game$plays[live_goal], function(p) p$details$eventOwnerTeamId, numeric(1))
  found <- c(sum(by == game$homeTeam$id), sum(by == game$awayTeam$id))
  final <- c(game$homeTeam$score, game$awayTeam$score)
  # The shootout winner is credited with one extra goal.
  if (identical(game$gameOutcome$lastPeriodType, "SO")) final <- rep(min(final), 2)
  if (!all(found == final)) return("goals do not match the final score")
  NULL
}

# The feed can lag behind the schedule, so a recent game may be incomplete for a few days.
may_wait <- function(date, today = Sys.Date()) today - date <= 3

games_to_fetch <- function(games, parsed = integer(), dir = "data/raw") {
  ids <- games$game_id[is_finished(games$state)]
  ids <- setdiff(ids, parsed)
  ids[!file.exists(raw_path(ids, dir))]
}

# Download one finished game, once. Nothing is cached unless the game is complete.
fetch_game <- function(game_id, dir = "data/raw", get = nhl_get) {
  path <- raw_path(game_id, dir)
  if (file.exists(path)) return(path)
  game <- tryCatch(
    get(paste0(NHL_WEB, "/gamecenter/", game_id, "/play-by-play")),
    error = function(e) stop("Game ", game_id, ": ", conditionMessage(e), call. = FALSE)
  )
  if (!identical(as.integer(game$id), as.integer(game_id))) {
    stop("Game ", game_id, ": the feed sent game ", game$id, call. = FALSE)
  }
  reason <- incomplete_reason(game)
  if (!is.null(reason)) {
    stop(errorCondition(paste0("Game ", game_id, ": ", reason), class = "game_not_ready"))
  }
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  part <- paste0(path, ".part")
  on.exit(unlink(part))
  con <- gzfile(part, "w", encoding = "UTF-8")
  writeLines(jsonlite::toJSON(game, auto_unbox = TRUE, null = "null", digits = NA), con, useBytes = TRUE)
  close(con)
  file.rename(part, path)
  path
}

read_game <- function(path) {
  con <- gzfile(path, "r", encoding = "UTF-8")
  on.exit(close(con))
  jsonlite::fromJSON(paste(readLines(con, warn = FALSE), collapse = "\n"), simplifyVector = FALSE)
}
