#' Latest value of one or more series
#'
#' Retrieves the most recent published observation of each series, using the
#' API's `favoritas` endpoint.
#'
#' @param series Character vector of series codes, as shown in HERMES or in
#'   [hermes_catalogue()] (for example `"D_1NBAF472"`, one-year Euribor).
#' @param lang Language of descriptions: `"en"` (default) or `"es"`.
#'
#' @return A tibble with one row per series and columns `series`,
#'   `description`, `frequency` (`"D"`, `"M"`, `"Q"` or `"A"`), `date`,
#'   `value`, `unit` and `trend` (`"+"`, `"-"` or `"="` relative to the previous
#'   period).
#' @export
#' @examples
#' \dontrun{
#' hermes_latest(c("D_1NBAF472", "DTCCBCEUSDEUR.B"))
#' }
hermes_latest <- function(series, lang = "en") {
  series <- check_series(series)
  lang <- check_lang(lang)
  records <- hermes_fetch("favoritas", series, lang)
  tibble::tibble(
    series = vapply(records, function(r) null_to_na(r$serie), character(1)),
    description = vapply(records, function(r) null_to_na(r$descripcionCorta), character(1)),
    frequency = vapply(records, function(r) null_to_na(r$codFrecuencia), character(1)),
    date = parse_api_date(lapply(records, `[[`, "fechaValor")),
    value = parse_api_number(lapply(records, `[[`, "valor")),
    unit = vapply(records, function(r) null_to_na(r$simbolo), character(1)),
    trend = vapply(records, function(r) null_to_na(r$tendencia), character(1))
  )
}

#' Metadata of one or more series
#'
#' Retrieves the descriptive metadata of each series: description, frequency,
#' unit and available date range, plus the detailed fields shown in the
#' "Information" tab of HERMES (source, notes, etc.).
#'
#' @inheritParams hermes_latest
#'
#' @return A tibble with one row per series and columns `series`,
#'   `description`, `short_description`, `frequency`, `unit`, `decimals`,
#'   `start`, `end` and `details`, a list column holding a tibble of
#'   `field`/`value` pairs.
#' @export
#' @examples
#' \dontrun{
#' info <- hermes_info("D_1NBAF472")
#' info$details[[1]]
#' }
hermes_info <- function(series, lang = "en") {
  series <- check_series(series)
  lang <- check_lang(lang)
  # Without a range, the API returns the shortest range for each frequency,
  # which keeps this metadata request light.
  records <- hermes_fetch("listaSeries", series, lang)
  info_from_records(records)
}

info_from_records <- function(records) {
  tibble::tibble(
    series = vapply(records, function(r) null_to_na(r$serie), character(1)),
    description = vapply(records, function(r) null_to_na(r$descripcion), character(1)),
    short_description = vapply(records, function(r) null_to_na(r$descripcionCorta), character(1)),
    frequency = vapply(records, function(r) null_to_na(r$codFrecuencia), character(1)),
    unit = vapply(records, function(r) null_to_na(r$simbolo), character(1)),
    decimals = vapply(records, function(r) as.integer(null_to_na(r$decimales, NA_integer_)), integer(1)),
    start = parse_api_date(lapply(records, `[[`, "fechaInicio")),
    end = parse_api_date(lapply(records, `[[`, "fechaFin")),
    details = lapply(records, function(r) {
      info <- r$informacion
      tibble::tibble(
        field = vapply(info, function(i) null_to_na(i$titulo), character(1)),
        value = vapply(info, function(i) null_to_na(i$descripcion), character(1))
      )
    })
  )
}

#' Download the observations of one or more series
#'
#' Retrieves the full history of each series (or the part between `from` and
#' `to`) as a tidy, long data frame.
#'
#' The API serves monthly, quarterly and annual series in one request, but
#' limits daily series to at most one calendar year per request. `hermes_get()`
#' handles this for you: daily series are downloaded year by year within their
#' available range. Restricting `from`/`to` therefore makes daily downloads
#' much faster.
#'
#' Dates follow the API convention: each observation is dated on the first day
#' of its period (for example, the second quarter of 2023 is `2023-04-01`).
#'
#' @inheritParams hermes_latest
#' @param from,to Optional start and end of the period to return, as a `Date`,
#'   a `"YYYY-MM-DD"` string or a year (for example `2020`). `to` given as a
#'   year includes the whole year.
#'
#' @return A tibble with columns `series`, `date` and `value`, ordered by
#'   series (in the order requested) and date.
#' @export
#' @examples
#' \dontrun{
#' # One-year Euribor, full history
#' hermes_get("D_1NBAF472")
#'
#' # USD/EUR daily exchange rate since 2024
#' hermes_get("DTCCBCEUSDEUR.B", from = 2024)
#' }
hermes_get <- function(series, from = NULL, to = NULL, lang = "en") {
  series <- check_series(series)
  lang <- check_lang(lang)
  from <- as_period_bound(from, "from")
  to <- as_period_bound(to, "to")
  if (!is.null(from) && !is.null(to) && from > to) {
    cli::cli_abort("{.arg from} must not be later than {.arg to}.")
  }

  meta <- hermes_info(series, lang)
  daily <- meta$frequency %in% "D"
  pieces <- list()

  if (any(!daily)) {
    records <- hermes_fetch("listaSeries", meta$series[!daily], lang, range = "MAX")
    pieces[[length(pieces) + 1L]] <- observations_from_records(records)
  }

  if (any(daily)) {
    d <- meta[daily, ]
    first_year <- as.integer(format(d$start, "%Y"))
    last_year <- as.integer(format(d$end, "%Y"))
    if (!is.null(from)) first_year <- pmax(first_year, as.integer(format(from, "%Y")))
    if (!is.null(to)) last_year <- pmin(last_year, as.integer(format(to, "%Y")))
    years <- sort(unique(unlist(Map(
      function(a, b) if (is.na(a) || is.na(b) || a > b) integer() else seq.int(a, b),
      first_year, last_year
    ))))
    for (year in years) {
      in_year <- d$series[!is.na(first_year) & first_year <= year & last_year >= year]
      records <- hermes_fetch("listaSeries", in_year, lang, range = year)
      pieces[[length(pieces) + 1L]] <- observations_from_records(records)
    }
  }

  obs <- do.call(rbind, c(list(empty_observations()), pieces))
  if (!is.null(from)) obs <- obs[obs$date >= from, ]
  if (!is.null(to)) obs <- obs[obs$date <= to, ]
  obs <- obs[order(match(obs$series, series), obs$date), ]
  obs <- obs[!duplicated(obs[c("series", "date")]), ]
  rownames(obs) <- NULL
  obs
}

empty_observations <- function() {
  tibble::tibble(series = character(), date = as.Date(character()), value = numeric())
}

observations_from_records <- function(records) {
  parts <- lapply(records, function(r) {
    dates <- parse_api_date(r$fechas)
    tibble::tibble(
      series = rep(null_to_na(r$serie), length(dates)),
      date = dates,
      value = parse_api_number(r$valores)
    )
  })
  do.call(rbind, c(list(empty_observations()), parts))
}

# Convert `from`/`to` into a Date. Bare years become the start (from) or the
# end (to) of that year.
as_period_bound <- function(x, which) {
  if (is.null(x)) return(NULL)
  if (length(x) != 1 || is.na(x)) {
    cli::cli_abort("{.arg {which}} must be a single date or year.")
  }
  if (inherits(x, "Date")) return(x)
  if (is.numeric(x) || grepl("^[0-9]{4}$", x)) {
    year <- as.integer(x)
    return(as.Date(if (which == "from") sprintf("%d-01-01", year) else sprintf("%d-12-31", year)))
  }
  out <- tryCatch(as.Date(x), error = function(e) NA)
  if (is.na(out)) {
    cli::cli_abort("{.arg {which}} must be a Date, a {.val YYYY-MM-DD} string or a year.")
  }
  out
}
