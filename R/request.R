# Low-level access to the Bank of Spain statistics API.
#
# The API (https://app.bde.es/bierest/resources/srdatosapp/) exposes two
# endpoints that take a comma-separated list of series codes:
#   * favoritas   -> latest value of each series
#   * listaSeries -> metadata plus observations for a time range
#
# Observed behaviour that shapes this layer:
#   * One unknown code makes the whole request fail with HTTP 412 and a JSON
#     error body.
#   * Requests whose URL exceeds roughly 2,000 characters are rejected with an
#     HTML 400 page, so series are sent in batches sized by URL length.

hermes_base_url <- function() {
  getOption("hermesr.base_url", "https://app.bde.es/bierest/resources/srdatosapp")
}

hermes_user_agent <- function() {
  "hermesr (https://github.com/rominasilvera/hermesr)"
}

# Build a request for one batch of series.
hermes_request <- function(endpoint, series, lang = "en", range = NULL) {
  req <- httr2::request(hermes_base_url())
  req <- httr2::req_url_path_append(req, endpoint)
  req <- httr2::req_url_query(
    req,
    idioma = lang,
    series = paste(series, collapse = ","),
    rango = if (is.null(range)) NULL else as.character(range)
  )
  req <- httr2::req_user_agent(req, hermes_user_agent())
  req <- httr2::req_retry(req, max_tries = 3)
  req <- httr2::req_throttle(req, capacity = 10, fill_time_s = 2)
  httr2::req_error(req, body = hermes_error_body)
}

# Turn an API error response into informative bullets for cli.
hermes_error_body <- function(resp) {
  type <- httr2::resp_content_type(resp)
  if (!is.na(type) && grepl("json", type)) {
    body <- tryCatch(httr2::resp_body_json(resp), error = function(e) NULL)
    if (!is.null(body)) {
      return(c(
        body$errMsgUsr,
        i = body$errMsgDebug
      ))
    }
  }
  if (httr2::resp_status(resp) == 400) {
    return("The API rejected the request; the URL may be too long.")
  }
  NULL
}

# Split series codes into batches whose encoded length stays below `max_chars`.
chunk_series <- function(series, max_chars = getOption("hermesr.max_url_chars", 1500)) {
  # +3 for the URL-encoded comma separator ("%2C").
  len <- nchar(utils::URLencode(series, reserved = TRUE)) + 3L
  chunks <- list()
  current <- character()
  used <- 0L
  for (i in seq_along(series)) {
    if (length(current) > 0 && used + len[[i]] > max_chars) {
      chunks[[length(chunks) + 1L]] <- current
      current <- character()
      used <- 0L
    }
    current <- c(current, series[[i]])
    used <- used + len[[i]]
  }
  if (length(current) > 0) {
    chunks[[length(chunks) + 1L]] <- current
  }
  chunks
}

# Perform one request per batch and return the concatenated list of series
# records, as parsed from JSON without simplification.
hermes_fetch <- function(endpoint, series, lang = "en", range = NULL) {
  chunks <- chunk_series(series)
  records <- lapply(chunks, function(s) {
    resp <- httr2::req_perform(hermes_request(endpoint, s, lang, range))
    httr2::resp_body_json(resp, simplifyVector = FALSE)
  })
  unlist(records, recursive = FALSE)
}

# --- parsing helpers ---------------------------------------------------------

# The API returns timestamps such as "2023-04-01T08:15:00Z"; the date part is
# the reference period (first day of the period for non-daily series).
parse_api_date <- function(x) {
  x <- vapply(x, function(v) if (is.null(v)) NA_character_ else as.character(v), character(1))
  as.Date(substr(x, 1, 10))
}

parse_api_number <- function(x) {
  vapply(x, function(v) if (is.null(v)) NA_real_ else as.numeric(v), numeric(1))
}

null_to_na <- function(x, na = NA_character_) {
  if (is.null(x)) na else x
}

check_series <- function(series) {
  if (!is.character(series) || length(series) == 0 || anyNA(series) || any(!nzchar(series))) {
    cli::cli_abort("{.arg series} must be a non-empty character vector of series codes.")
  }
  unique(trimws(series))
}

check_lang <- function(lang) {
  if (!is.character(lang) || length(lang) != 1 || !lang %in% c("en", "es")) {
    cli::cli_abort("{.arg lang} must be {.val en} or {.val es}.")
  }
  lang
}
