fixture <- test_path("fixtures", "catalogo_be.csv")

test_that("catalogue files are read into English columns", {
  cat <- read_catalogue_file(fixture, "be")
  expect_named(cat, c(
    "series", "description", "frequency", "unit", "start", "end", "n_obs",
    "source", "chapter", "chapter_name", "tables", "title", "notes"
  ))
  expect_true(all(cat$frequency %in% c("M", "Q", "A")))
  expect_true(any(grepl("tasación", cat$description)))
})

test_that("series listed in several tables are deduplicated", {
  cat <- combine_catalogues(list(read_catalogue_file(fixture, "be")))
  expect_false(anyDuplicated(cat$series) > 0)
  expect_identical(cat$tables[cat$series == "D_1NBAF472"], "BE_1_15.9, BE_19_1.5")
})

test_that("catalogue dates follow the API convention", {
  expect_identical(
    parse_catalogue_date(
      c("04 ENE 1999", "NOV 2026", "MAR 1995", "DIC 2025", "2024", "...", NA),
      c("D", "M", "Q", "S", "A", "M", "M")
    ),
    as.Date(c("1999-01-04", "2026-11-01", "1995-01-01", "2025-07-01", "2024-01-01", NA, NA))
  )
})

test_that("frequencies are mapped to codes", {
  expect_identical(
    catalogue_frequency(c("LABORABLE", "DIARIA", "MENSUAL", "TRIMESTRAL", "SEMESTRAL", "ANUAL", "")),
    c("D", "D", "M", "Q", "S", "A", NA)
  )
})

test_that("hermes_catalogue uses cached files without downloading", {
  dir <- withr::local_tempdir()
  for (chapter in names(catalogue_chapters)) {
    file.copy(fixture, file.path(dir, sprintf("catalogo_%s.csv", chapter)))
  }
  withr::local_options(hermesr.cache_dir = dir)
  withr::defer(rm(list = "catalogue", envir = the))
  httr2::local_mocked_responses(function(req) stop("no network expected"))
  cat <- hermes_catalogue()
  expect_identical(nrow(cat), 4L)
  expect_identical(hermes_catalogue(), cat)
})

test_that("search matches all terms, ignoring case and accents", {
  cat <- combine_catalogues(list(read_catalogue_file(fixture, "be")))
  expect_identical(hermes_search("EURIBOR", catalogue = cat)$series, "D_1NBAF472")
  expect_identical(hermes_search("tasacion", "numero", catalogue = cat)$series, "D_UST71140020")
  expect_identical(nrow(hermes_search("euribor", "tasaci", catalogue = cat)), 0L)
  expect_identical(hermes_search(frequency = "A", catalogue = cat)$frequency, "A")
  expect_true(all(hermes_search(updated_since = "2026-01-01", catalogue = cat)$end >= as.Date("2026-01-01")))
  expect_identical(nrow(hermes_search(catalogue = cat)), nrow(cat))
})
