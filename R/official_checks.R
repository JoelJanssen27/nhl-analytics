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
  # The NHL rejects anything but the exact query its own stats page sends: paging, a sort and a season range.
  encode <- function(x) utils::URLencode(x, reserved = TRUE)
  sort <- encode('[{"property":"teamId","direction":"ASC"}]')
  filter <- encode(sprintf("gameTypeId=2 and seasonId<=%s and seasonId>=%s", season, season))
  rows <- get(sprintf("%s/team/%s?isAggregate=false&isGame=false&sort=%s&start=0&limit=50&cayenneExp=%s",
                      NHL_STATS, report, sort, filter))$data
  teams <- get(paste0(NHL_STATS, "/team"))$data
  out <- data.table::rbindlist(rows, fill = TRUE)
  ids <- data.table::rbindlist(lapply(teams, function(t) list(teamId = t$id, team = t$triCode)))
  merge(out, ids, by = "teamId")
}
