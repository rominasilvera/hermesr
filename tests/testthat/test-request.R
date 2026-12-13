test_that("chunk_series keeps each batch under the URL budget", {
  series <- sprintf("SERIES_CODE_%04d", 1:500)
  chunks <- chunk_series(series, max_chars = 300)
  expect_identical(unlist(chunks), series)
  lens <- vapply(chunks, function(s) sum(nchar(utils::URLencode(s, reserved = TRUE)) + 3L), numeric(1))
  expect_true(all(lens <= 300))
  expect_gt(length(chunks), 1)
})

test_that("a single long code still gets its own batch", {
  long <- strrep("X", 400)
  expect_identical(chunk_series(c("A", long, "B"), max_chars = 100), list("A", long, "B"))
})

test_that("special characters in codes are escaped", {
  req <- hermes_request("listaSeries", "DMZ10N0000%.Q#A", range = "MAX")
  expect_match(req$url, "DMZ10N0000%25.Q%23A", fixed = TRUE)
})

test_that("API validation errors surface the API message", {
  httr2::local_mocked_responses(function(req) {
    json_response(
      list(errNum = 412L, errMsgUsr = "Error de validación", errMsgDebug = "La serie NOPE no existe"),
      status = 412L
    )
  })
  expect_error(hermes_latest("NOPE"), "La serie NOPE no existe")
})

test_that("inputs are validated", {
  expect_error(hermes_latest(character()), "series")
  expect_error(hermes_latest(NA_character_), "series")
  expect_error(hermes_latest("X", lang = "fr"), "lang")
})
