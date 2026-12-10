# Compare our season totals with the NHL's published team reports.

NHL_STATS <- "https://api.nhle.com/stats/rest/en"

compare_totals <- function(ours, official, tolerance) {
  m <- merge(ours[, .(team, ours = value)], official[, .(team, official = value)], by = "team", all = TRUE)
  m[, pct_off := round(100 * (ours / official - 1), 2)]
  m[, ok := !is.na(pct_off) & abs(ours / official - 1) <= tolerance + 1e-9]
  m[]
}

# One NHL team report for a regular season, with team abbreviations added.
official_report <- function(report, season, get = nhl_get) {
  filter <- utils::URLencode(sprintf("seasonId=%s and gameTypeId=2", season), reserved = TRUE)
  rows <- get(sprintf("%s/team/%s?cayenneExp=%s&limit=-1", NHL_STATS, report, filter))$data
  teams <- get(paste0(NHL_STATS, "/team"))$data
  out <- data.table::rbindlist(rows, fill = TRUE)
  ids <- data.table::rbindlist(lapply(teams, function(t) list(teamId = t$id, team = t$triCode)))
  merge(out, ids, by = "teamId")
}
