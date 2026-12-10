# Build the website: templates in site_src/ plus results in data/results/ become site/.

TEAM_NAMES <- c(
  ANA = "Anaheim", BOS = "Boston", BUF = "Buffalo", CAR = "Carolina", CBJ = "Columbus", CGY = "Calgary", CHI = "Chicago",
  COL = "Colorado", DAL = "Dallas", DET = "Detroit", EDM = "Edmonton", FLA = "Florida", LAK = "Los Angeles", MIN = "Minnesota",
  MTL = "Montréal", NJD = "New Jersey", NSH = "Nashville", NYI = "NY Islanders", NYR = "NY Rangers", OTT = "Ottawa",
  PHI = "Philadelphia", PIT = "Pittsburgh", SEA = "Seattle", SJS = "San Jose", STL = "St. Louis", TBL = "Tampa Bay",
  TOR = "Toronto", UTA = "Utah", VAN = "Vancouver", VGK = "Vegas", WPG = "Winnipeg", WSH = "Washington"
)

# name is the template, script and page file; data lists the results the page carries.
PAGES <- list(
  list(name = "index", title = "NHL Analytics", menu = "Home", data = character(),
       description = "Team ratings, pre-scouts, luck vs skill and goalie profiles, built from scratch on public NHL data by Joel Janssen."),
  list(name = "ratings", title = "Team Ratings", menu = "Ratings", data = "ratings",
       description = "All 32 NHL teams rated at 5v5 on the chances they create and the chances they allow."),
  list(name = "prescouts", title = "Pre-Scouts", menu = "Pre-Scouts", data = "prescout",
       description = "What Chicago should know about every opponent: strengths, weak spots, shooters and goalies."),
  list(name = "luck", title = "Luck vs Skill", menu = "Luck vs Skill", data = "luck",
       description = "Which NHL teams, skaters and goalies are running hot or cold, and how much of it should last."),
  list(name = "goalies", title = "Chicago Goalies", menu = "Goalies", data = "goalies",
       description = "Chicago's goalies at even strength, on the penalty kill and on the power play, against what was expected."),
  list(name = "shot-value", title = "Shot Value", menu = "Shot Value", data = "shot_value",
       description = "What a saved shot is still worth, compared with a miss or a block."),
  list(name = "studies", title = "What Wins, What to Trust", menu = "Studies", data = c("wins", "trust"),
       description = "Which parts of a game go with winning it, and which team stats are real traits rather than noise."),
  list(name = "method", title = "How It's Built", menu = "Method", data = "xg_report",
       description = "The data, the expected-goals model, how it was tested and where it falls short."),
  list(name = "tracking", title = "What Tracking Data Adds", menu = "Tracking Data", data = character(),
       description = "The questions public play-by-play can't answer, and what tracking data makes possible.")
)

read_results <- function(dir) {
  files <- list.files(dir, "\\.json$", full.names = TRUE)
  names(files) <- sub("\\.json$", "", basename(files))
  lapply(files, jsonlite::fromJSON, simplifyVector = TRUE, simplifyMatrix = FALSE)
}

# JSON that can sit inside an HTML page: no character can end the block early.
json_for_html <- function(x) {
  json <- as.character(jsonlite::toJSON(x, auto_unbox = TRUE, digits = 4, null = "null", na = "null"))
  for (ch in c("<", ">", "&")) json <- gsub(ch, sprintf("\\u%04x", utf8ToInt(ch)), json, fixed = TRUE)
  json
}

html_text <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub('"', "&quot;", x, fixed = TRUE)
}

long_date <- function(d) {
  d <- as.Date(d)
  paste0(month.name[as.integer(format(d, "%m"))], " ", as.integer(format(d, "%d")), ", ", format(d, "%Y"))
}

read_text <- function(path) paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

# Where a page's template lives, or NULL if it isn't ready or isn't approved to show.
page_source <- function(page, src, config) {
  if (page$name == "tracking") {
    if (!isTRUE(config$show_tracking)) return(NULL)
    path <- file.path(dirname(src), "private", "tracking.html")
  } else {
    path <- file.path(src, "pages", paste0(page$name, ".html"))
  }
  if (file.exists(path)) path
}

# Four headline findings, worded around whatever the latest results say.
findings <- function(results) {
  r <- results$ratings
  early <- "Too early in the season to rank teams or players. This fills in once the typical team has played 10 games."
  gap <- results$shot_value$matched
  gap <- gap[gap$window == results$shot_value$window, ]
  value <- sprintf(
    paste("In the next %d seconds at 5v5, a shot that gets saved leads to %.1f more expected goals per 100 attempts than one",
          "that misses the net from the same distance."), as.integer(gap$window), gap$gap)

  sk <- results$luck$skaters
  luck <- if (isTRUE(results$luck$enough_games) && is.data.frame(sk)) {
    top <- sk[!sk$small_sample, ]
    top <- top[which.max(top$diff), ]
    sprintf(paste("%s has scored %.1f more goals than expected at even strength, the most in the league.",
                  "Past seasons say only about %.1f of that reflects lasting skill."), top$name, top$diff, max(top$lasting, 0))
  } else early

  ranked <- isTRUE(r$enough_games) && is.data.frame(r$teams)
  if (ranked) {
    t <- r$teams[r$teams$team == HOME_TEAM, ]
    rank <- sprintf("Chicago rates %s of %d", ordinal(t$rank), nrow(r$teams))
    chicago <- sprintf("At 5v5, Chicago creates %.2f expected goals per 60 minutes and allows %.2f. The pre-scouts look for ways to win anyway.",
                       t$xgf60, t$xga60)
    if (t$rank <= 16) chicago <- sub(" The pre-scouts.*", "", chicago)
  } else {
    rank <- "Where Chicago stands"
    chicago <- early
  }

  st <- results$trust$stats
  good <- st$label[st$verdict == "trust"]
  trust <- if (length(good)) {
    sprintf("Of %d team stats tested over three seasons, %s earned trust: %s.", nrow(st),
            if (length(good) == 1) "only one" else paste("only", length(good)), paste(good, collapse = " and "))
  } else sprintf("Of %d team stats tested over three seasons, none cleared the bar to be trusted on its own.", nrow(st))

  list(
    list(title = if (gap$gap > 0) "Hit the net, even if it's saved" else "Saves and misses", text = value, link = "shot-value.html"),
    list(title = "Hot shooting rarely lasts", text = luck, link = "luck.html"),
    list(title = rank, text = chicago, link = "ratings.html"),
    list(title = "Most stats shouldn't be trusted alone", text = trust, link = "studies.html")
  )
}

fill <- function(template, values) {
  for (key in names(values)) template <- gsub(paste0("{{", key, "}}"), values[[key]], template, fixed = TRUE)
  template
}

index_content <- function(template, results, pages, config) {
  ready <- vapply(pages, function(p) paste0(p$name, ".html"), "")
  cards <- vapply(findings(results), function(f) {
    inner <- sprintf("<h3>%s</h3><p>%s</p>", html_text(f$title), html_text(f$text))
    if (f$link %in% ready) sprintf('<a class="finding" href="%s">%s<span class="more">See the numbers</span></a>', f$link, inner)
    else sprintf('<div class="finding">%s</div>', inner)
  }, "")
  links <- vapply(Filter(function(p) p$name != "index", pages), function(p) {
    sprintf('<li><a href="%s.html"><b>%s</b><span>%s</span></a></li>', p$name, html_text(p$title), html_text(p$description))
  }, "")
  fill(template, list(intro = html_text(config$intro), findings = paste(cards, collapse = "\n"), pages = paste(links, collapse = "\n")))
}

render_page <- function(page, pages, config, results, src) {
  path <- if (page$name == "404") file.path(src, "pages", "404.html") else page_source(page, src, config)
  content <- read_text(path)
  if (page$name == "index") content <- index_content(content, results, pages, config)
  menu <- paste(vapply(pages, function(p) {
    sprintf('<a href="%s"%s>%s</a>', if (p$name == "index") "/" else paste0("/", p$name, ".html"),
            if (p$name == page$name) ' aria-current="page"' else "", html_text(p$menu))
  }, ""), collapse = "\n")
  has_script <- file.exists(file.path(src, "pages", paste0(page$name, ".js")))
  data <- c(list(teams = as.list(TEAM_NAMES), home = HOME_TEAM), results[page$data])
  html <- fill(read_text(file.path(src, "layout.html")), list(
    content = content, menu = menu, title = html_text(page$title), description = html_text(page$description),
    full_title = html_text(if (page$name == "index") paste(page$title, "|", config$author) else paste(page$title, "|", config$site_name)),
    site_name = html_text(config$site_name), author = html_text(config$author), portfolio_url = config$portfolio_url,
    linkedin_url = config$linkedin_url, repo_url = config$repo_url,
    url = paste0(config$site_url, "/", if (page$name != "index") paste0(page$name, ".html")),
    through = long_date(results$ratings$through),
    scripts = if (has_script) sprintf('<script src="/common.js" defer></script>\n<script src="/%s.js" defer></script>', page$name) else "",
    data = if (has_script) sprintf('<script type="application/json" id="data">%s</script>', json_for_html(data)) else ""
  ))
  if (grepl("\\{\\{\\w+\\}\\}", html)) stop(page$name, ": a placeholder was left unfilled", call. = FALSE)
  html
}

SECURITY_POLICY <- paste(
  "default-src 'none'; script-src 'self'; style-src 'self' https://fonts.googleapis.com; font-src https://fonts.gstatic.com;",
  "img-src 'self'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'"
)

build_site <- function(results, out, config, src = "site_src") {
  unlink(out, recursive = TRUE)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  put <- function(text, file) {
    con <- file(file.path(out, file), "wb")
    on.exit(close(con))
    writeBin(charToRaw(enc2utf8(paste0(text, "\n"))), con)
  }
  pages <- Filter(function(p) !is.null(page_source(p, src, config)), PAGES)
  for (p in pages) put(render_page(p, pages, config, results, src), paste0(p$name, ".html"))
  lost <- list(name = "404", title = "Page not found", data = character(),
               description = "That page doesn't exist. Head back to the home page of NHL Analytics.")
  put(render_page(lost, pages, config, results, src), "404.html")
  file.copy(file.path(src, c("styles.css", "common.js")), out)
  scripts <- file.path(src, "pages", paste0(vapply(pages, `[[`, "", "name"), ".js"))
  file.copy(scripts[file.exists(scripts)], out)
  urls <- vapply(pages, function(p) {
    sprintf("  <url><loc>%s/%s</loc></url>", config$site_url, if (p$name == "index") "" else paste0(p$name, ".html"))
  }, "")
  put(paste0('<?xml version="1.0" encoding="UTF-8"?>\n<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">\n',
             paste(urls, collapse = "\n"), "\n</urlset>"), "sitemap.xml")
  put(paste0("User-agent: *\nAllow: /\nSitemap: ", config$site_url, "/sitemap.xml"), "robots.txt")
  put(paste0("/*\n  Content-Security-Policy: ", SECURITY_POLICY,
             "\n  X-Content-Type-Options: nosniff\n  Referrer-Policy: strict-origin-when-cross-origin"), "_headers")
  invisible(vapply(pages, `[[`, "", "name"))
}
