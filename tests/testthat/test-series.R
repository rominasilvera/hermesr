test_that("hermes_latest parses the favoritas response", {
  httr2::local_mocked_responses(function(req) {
    expect_match(req$url, "/favoritas")
    json_response(list(list(
      serie = "D_1NBAF472", descripcionCorta = "One-year Euribor", codFrecuencia = "M",
      decimales = 3L, simbolo = "%", tendencia = "+",
      fechaValor = "2026-11-01T09:15:00Z", valor = 3.314
    )))
  })
  out <- hermes_latest("D_1NBAF472")
  expect_s3_class(out, "tbl_df")
  expect_identical(out$date, as.Date("2026-11-01"))
  expect_equal(out$value, 3.314)
  expect_identical(out$trend, "+")
})

test_that("hermes_info returns metadata and details", {
  httr2::local_mocked_responses(function(req) {
    json_response(list(fake_record("M1", "M", c("2020-01-01", "2020-02-01"))))
  })
  out <- hermes_info("M1")
  expect_identical(out$frequency, "M")
  expect_identical(out$start, as.Date("2020-01-01"))
  expect_identical(out$details[[1]]$field, "Source")
})

# Fake API: one monthly series and one daily series spanning two years.
mock_api <- function(log) {
  monthly <- fake_record("M1", "M", c("2023-01-01", "2023-02-01", "2024-01-01"))
  daily_2023 <- fake_record("D1", "D", c("2023-12-29", "2023-12-28"), c(2, 1))
  daily_2024 <- fake_record("D1", "D", c("2024-01-03", "2024-01-02"), c(4, 3))
  daily_meta <- daily_2024
  daily_meta$fechaInicio <- "2023-12-28T09:15:00Z"
  function(req) {
    series <- strsplit(query_param(req, "series"), ",")[[1]]
    range <- query_param(req, "rango")
    log$calls <- c(log$calls, paste(paste(series, collapse = "+"), range %||% "<none>"))
    records <- list()
    if (is.null(range)) {
      if ("M1" %in% series) records <- c(records, list(monthly))
      if ("D1" %in% series) records <- c(records, list(daily_meta))
    } else if (range == "MAX") {
      if ("D1" %in% series) {
        return(json_response(list(errNum = 412L, errMsgDebug = "El rango MAX no es correcto"), 412L))
      }
      records <- list(monthly)
    } else {
      records <- list(switch(range, "2023" = daily_2023, "2024" = daily_2024))
    }
    json_response(records)
  }
}

`%||%` <- function(x, y) if (is.null(x)) y else x

test_that("hermes_get combines full-range and year-by-year downloads", {
  log <- new.env()
  httr2::local_mocked_responses(mock_api(log))
  out <- hermes_get(c("D1", "M1"))
  expect_identical(names(out), c("series", "date", "value"))
  # Requested order is kept, dates ascending within series.
  expect_identical(out$series, c(rep("D1", 4), rep("M1", 3)))
  expect_identical(out$value[out$series == "D1"], c(1, 2, 3, 4))
  expect_false(is.unsorted(out$date[out$series == "D1"]))
  # Metadata call, then MAX for the monthly series, then one call per year.
  expect_identical(log$calls, c("D1+M1 <none>", "M1 MAX", "D1 2023", "D1 2024"))
})

test_that("hermes_get filters by from/to and skips unneeded years", {
  log <- new.env()
  httr2::local_mocked_responses(mock_api(log))
  out <- hermes_get(c("D1", "M1"), from = 2024)
  expect_true(all(out$date >= as.Date("2024-01-01")))
  expect_false("D1 2023" %in% log$calls)

  out <- hermes_get("M1", to = "2023-01-31")
  expect_identical(out$date, as.Date("2023-01-01"))
})

test_that("null values become NA", {
  rec <- fake_record("M1", "M", c("2020-01-01", "2020-02-01"))
  rec$valores <- list(1.5, NULL)
  obs <- observations_from_records(list(rec))
  expect_identical(obs$value, c(1.5, NA))
})

test_that("period bounds are parsed", {
  expect_identical(as_period_bound(2020, "from"), as.Date("2020-01-01"))
  expect_identical(as_period_bound("2020", "to"), as.Date("2020-12-31"))
  expect_identical(as_period_bound("2020-05-17", "from"), as.Date("2020-05-17"))
  expect_error(as_period_bound("last year", "from"), "from")
  expect_error(hermes_get("X", from = 2024, to = 2023), "later")
})
