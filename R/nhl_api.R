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
  start <- as.integer(substr(as.character(game_id), 1, 4))
  file.path(dir, paste0(start, start + 1L), paste0(game_id, ".json.gz"))
}

# Download one finished game, once. Nothing is cached unless the game is complete.
fetch_game <- function(game_id, dir = "data/raw", get = nhl_get) {
  path <- raw_path(game_id, dir)
  if (file.exists(path)) return(path)
  game <- tryCatch(
    get(paste0(NHL_WEB, "/gamecenter/", game_id, "/play-by-play")),
    error = function(e) stop("Game ", game_id, ": ", conditionMessage(e), call. = FALSE)
  )
  if (!isTRUE(is_finished(game$gameState)) || length(game$plays) == 0) {
    stop("Game ", game_id, " is not finished or has no plays", call. = FALSE)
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
