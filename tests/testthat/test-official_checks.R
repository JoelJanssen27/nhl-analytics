test_that("compare_totals flags gaps and missing teams", {
  r <- compare_totals(
    data.table(team = c("CHI", "UTA"), value = c(103, 90)),
    data.table(team = c("CHI", "UTA", "BOS"), value = c(100, 100, 50)), 0.03
  )
  expect_equal(r[order(team), team], c("BOS", "CHI", "UTA"))
  expect_equal(r[order(team), ok], c(FALSE, TRUE, FALSE))
  expect_equal(r[team == "CHI", pct_off], 3)
})
