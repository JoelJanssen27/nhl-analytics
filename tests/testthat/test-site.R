root <- test_path("..", "..")
site_config <- function(...) {
  cfg <- jsonlite::fromJSON(file.path(root, "site_config.json"))
  new <- list(...)
  cfg[names(new)] <- new
  cfg
}
build_to_temp <- function(config = site_config(), results = read_results(file.path(root, "data/results")), env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  build_site(results, dir, config, src = file.path(root, "site_src"))
  dir
}
read_page <- function(dir, file) paste(readLines(file.path(dir, file), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
all_pages <- function(dir) list.files(dir, "\\.html$")

test_that("every page is complete, credited and dated", {
  dir <- build_to_temp()
  expect_true(all(c("index.html", "ratings.html", "404.html") %in% all_pages(dir)))
  for (p in all_pages(dir)) {
    html <- read_page(dir, p)
    expect_false(grepl("{{", html, fixed = TRUE), label = p)
    expect_match(html, '<a href="https://joeljanssen.com"[^>]*>Joel Janssen</a>')
    expect_match(html, "Not affiliated with the NHL or any team")
    expect_match(html, "Updated weekly during the season")
    expect_match(html, "Data through [A-Z][a-z]+ \\d+, \\d{4}", perl = TRUE)
    current <- lengths(regmatches(html, gregexpr('aria-current="page"', html)))
    expect_equal(current, if (p == "404.html") 0L else 1L, label = p)
  }
  for (f in c("styles.css", "common.js", "robots.txt", "sitemap.xml", "_headers")) expect_true(file.exists(file.path(dir, f)))
})

test_that("data placed in a page can't break out of it", {
  nasty <- "</script><b>O'Reilly St\u00fctzle & co"
  json <- json_for_html(list(a = nasty))
  expect_false(grepl("[<>&]", json))
  expect_equal(jsonlite::fromJSON(json)$a, nasty)
})

test_that("findings read as sentences, in season and out", {
  results <- read_results(file.path(root, "data/results"))
  check <- function(f) {
    expect_length(f, 4)
    for (x in f) {
      expect_setequal(names(x), c("title", "text", "link"))
      expect_false(grepl("\\bNA\\b|NULL|NaN|character\\(0\\)", paste(x$title, x$text)))
      expect_match(x$text, "\\.$")
    }
  }
  check(findings(results))
  early <- results
  early$ratings$enough_games <- early$luck$enough_games <- FALSE
  early$ratings$teams <- early$luck$skaters <- list()
  check(findings(early))
  expect_match(findings(early)[[3]]$text, "Too early in the season")
})

test_that("the tracking page stays hidden until approved", {
  dir <- build_to_temp(site_config(show_tracking = FALSE))
  for (f in list.files(dir)) expect_false(grepl("tracking.html", read_page(dir, f), fixed = TRUE), label = f)
})

test_that("nothing private or trademarked is published", {
  dir <- build_to_temp()
  for (f in list.files(dir, "\\.(html|css|js|xml|txt)$")) {
    expect_false(grepl("private-draft|assets\\.nhle\\.com|<img[^>]+src=\"http|C:/", read_page(dir, f), ignore.case = TRUE), label = f)
  }
})

# What a reader sees in a page: its template, without the data block or the scripts.
page_text <- function(dir, file) {
  html <- sub('<script type="application/json".*?</script>', "", read_page(dir, file), perl = TRUE)
  gsub("\\s+", " ", gsub("<[^>]+>", " ", html))
}
page_data <- function(dir, file) {
  json <- regmatches(read_page(dir, file), regexec('id="data">(.*?)</script>', read_page(dir, file), perl = TRUE))[[1]][2]
  jsonlite::fromJSON(json, simplifyVector = FALSE)
}

test_that("the luck page says what it counts and has a note for early in the season", {
  dir <- build_to_temp()
  text <- page_text(dir, "luck.html")
  expect_match(text, "Too early in the season")
  expect_match(text, "goals, saves and misses")
  d <- page_data(dir, "luck.html")
  expect_equal(d$luck$scope$teams, "5v5")
  expect_equal(d$luck$scope$skaters, "even strength")
  expect_length(d$luck$teams, 32)
})

test_that("the shot value page warns that blocks aren't a fair comparison", {
  dir <- build_to_temp()
  expect_match(page_text(dir, "shot-value.html"), "not matched for distance")
  expect_length(page_data(dir, "shot-value.html")$shot_value$matched, 3)
})

test_that("every opponent can be picked, with or without a game left", {
  results <- read_results(file.path(root, "data/results"))
  d <- page_data(build_to_temp(), "prescouts.html")$prescout
  expect_setequal(names(d$opponents), setdiff(names(TEAM_NAMES), HOME_TEAM))
  results$prescout["next_opponent"] <- list(NULL)
  results$prescout$opponents <- lapply(results$prescout$opponents, function(o) { o$upcoming <- list(); o })
  dir <- build_to_temp(results = results)
  expect_length(page_data(dir, "prescouts.html")$prescout$opponents$WPG$upcoming, 0)
  text <- page_text(dir, "prescouts.html")
  expect_match(text, "No games left on the schedule")
  expect_match(text, "Early in the season")
  expect_match(text, "keys use this season's raw numbers")
})

test_that("the goalie page explains its number and what it counts", {
  dir <- build_to_temp()
  text <- page_text(dir, "goalies.html")
  expect_match(text, "Goals saved above expected \\(GSAx\\)")
  expect_match(text, "shots on goal")
  expect_true(length(page_data(dir, "goalies.html")$goalies$goalies) >= 1)
})

test_that("the studies page doesn't oversell what it found", {
  dir <- build_to_temp()
  text <- page_text(dir, "studies.html")
  expect_match(text, "not causes")
  expect_match(text, "not forecasts")
  d <- page_data(dir, "studies.html")
  expect_length(d$trust$stats, 12)
  expect_true(length(d$wins$headline$effects) > 0)
})
