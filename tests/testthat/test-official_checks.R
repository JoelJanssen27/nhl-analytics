test_that("compare_totals flags gaps and missing teams", {
  r <- compare_totals(
    data.table(team = c("CHI", "UTA"), value = c(103, 90)),
    data.table(team = c("CHI", "UTA", "BOS"), value = c(100, 100, 50)), 0.03
  )
  expect_equal(r[order(team), team], c("BOS", "CHI", "UTA"))
  expect_equal(r[order(team), ok], c(FALSE, TRUE, FALSE))
  expect_equal(r[team == "CHI", pct_off], 3)
})

test_that("official_report asks in the only form the NHL accepts", {
  asked <- character()
  get <- function(url) {
    asked <<- c(asked, utils::URLdecode(url))
    if (grepl("/team$", url)) return(list(data = list(list(id = 16L, triCode = "CHI"))))
    list(data = list(list(teamId = 16L, shots = 2400L)))
  }
  r <- official_report("realtime", "20252026", get)
  expect_equal(r$team, "CHI")
  expect_equal(r$shots, 2400L)
  query <- strsplit(sub(".*?\\?", "", asked[1], perl = TRUE), "&", fixed = TRUE)[[1]]
  expect_setequal(query, c(
    "isAggregate=false", "isGame=false", 'sort=[{"property":"teamId","direction":"ASC"}]', "start=0", "limit=50",
    "cayenneExp=gameTypeId=2 and seasonId<=20252026 and seasonId>=20252026"
  ))
})
