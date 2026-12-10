# Step 2: turn cached games into season tables, then check them against NHL totals.
library(data.table)
for (f in list.files("R", "\\.R$", full.names = TRUE)) source(f)

CHECK_SEASON <- "20252026"
PARSERS <- list(shots = parse_shots, events = parse_events, toi = parse_toi,
                game_rows = parse_game_row, players = parse_players)
table_path <- function(name, season) file.path("data/processed", paste0(name, "_", season, ".rds"))

for (s in SEASONS) {
  games <- readRDS(table_path("games", s))[is_finished(state)]
  have <- if (file.exists(table_path("game_rows", s))) readRDS(table_path("game_rows", s))$game_id else integer()
  new <- setdiff(games$game_id, have)
  missing <- new[!file.exists(raw_path(new))]
  late <- games[game_id %in% missing & !may_wait(date), game_id]
  if (length(late)) stop(s, ": not downloaded: ", paste(late, collapse = ", "))
  new <- setdiff(new, missing) # recent games the NHL hasn't finished posting
  if (length(new)) {
    parsed <- lapply(new, function(id) {
      game <- read_game(raw_path(id))
      tryCatch(lapply(PARSERS, function(parse) parse(game)),
               error = function(e) stop("Game ", id, ": ", conditionMessage(e), call. = FALSE))
    })
    # game_rows is written last: it is what marks a game as done.
    for (name in c(setdiff(names(PARSERS), "game_rows"), "game_rows")) {
      old <- if (length(have)) readRDS(table_path(name, s))[game_id %in% have]
      saveRDS(rbind(old, rbindlist(lapply(parsed, `[[`, name))), table_path(name, s), compress = "xz")
    }
  }
  # Before a season's first game there is nothing to parse, but later steps still need the tables.
  if (!length(have) && !length(new)) {
    for (name in names(PARSERS)) saveRDS(empty_like(readRDS(table_path(name, CHECK_SEASON))), table_path(name, s), compress = "xz")
  }
  cat(sprintf("%s: %d new games, %d in total, %d shots\n", s, length(new), length(have) + length(new),
              nrow(readRDS(table_path("shots", s)))))
}

shots <- readRDS(table_path("shots", CHECK_SEASON))
toi <- readRDS(table_path("toi", CHECK_SEASON))
realtime <- official_report("realtime", CHECK_SEASON)
goals <- official_report("goalsforbystrength", CHECK_SEASON)
pp <- official_report("powerplaytime", CHECK_SEASON)
pk <- official_report("penaltykilltime", CHECK_SEASON)
seconds_at <- function(strength, keep = TRUE) toi[keep & label == strength, .(value = sum(seconds)), by = team]

checks <- list(
  "Shots on goal" = compare_totals(shots[outcome != "miss", .(value = .N), by = team], realtime[, .(team, value = shots)], 0.005),
  "Missed shots" = compare_totals(shots[outcome == "miss", .(value = .N), by = team], realtime[, .(team, value = missedShots)], 0.02),
  "Goals" = compare_totals(shots[outcome == "goal", .(value = .N), by = team], goals[, .(team, value = goalsFor)], 0.005),
  "5v5 time" = compare_totals(seconds_at("5v5", !toi$pulled), realtime[, .(team, value = timeOnIcePerGame5v5 * gamesPlayed)], 0.01),
  "5v4 time" = compare_totals(seconds_at("5v4"), pp[, .(team, value = timeOnIce5v4)], 0.05),
  "4v5 time" = compare_totals(seconds_at("4v5"), pk[, .(team, value = timeOnIce4v5)], 0.05)
)
for (name in names(checks)) {
  r <- checks[[name]]
  cat(sprintf("%-14s %d teams, worst gap %.2f%%, Chicago %.0f vs %.0f\n", name, nrow(r), max(abs(r$pct_off)),
              r[team == "CHI", ours], r[team == "CHI", official]))
}
bad <- rbindlist(lapply(checks, function(r) r[ok == FALSE]), idcol = "check")
if (nrow(bad)) { print(bad, nrows = 200); stop(nrow(bad), " official checks failed") }
cat("All official checks passed\n")
write_result("official_checks", list(season = CHECK_SEASON, checks = rbindlist(lapply(checks, function(r) {
  data.table(teams = nrow(r), worst_pct = max(abs(r$pct_off)))
}), idcol = "check")), max(readRDS(table_path("game_rows", CHECK_SEASON))$date))
