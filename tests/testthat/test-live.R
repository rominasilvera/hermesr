# Live checks against the real API. Skipped on CRAN and when offline.
test_that("the live API returns a known series", {
  skip_on_cran()
  skip_if_offline("app.bde.es")
  out <- hermes_get("D_1NBAF472", from = 2025, to = 2025)
  expect_identical(nrow(out), 12L)
  expect_identical(out$date[[1]], as.Date("2025-01-01"))
})
