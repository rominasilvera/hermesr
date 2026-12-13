# The Bank of Spain publishes one catalogue CSV per statistical publication
# on its bulk download page
# (https://www.bde.es/webbe/es/estadisticas/recursos/descargas-completas.html).
# The API itself has no search or listing endpoint, so these files are the
# only machine-readable index of series codes.

catalogue_chapters <- c(
  be = "Statistical Bulletin",
  pb = "Bank Lending Survey",
  si = "Summary Indicators",
  tc = "Exchange Rates",
  ti = "Interest Rates"
)

catalogue_url <- function(chapter) {
  sprintf(
    "https://www.bde.es/webbe/es/estadisticas/compartido/datos/csv/catalogo_%s.csv",
    chapter
  )
}

catalogue_cache_dir <- function() {
  getOption("hermesr.cache_dir", tools::R_user_dir("hermesr", which = "cache"))
}

the <- new.env(parent = emptyenv())

#' Catalogue of Bank of Spain series
#'
#' Downloads, caches and combines the official series catalogues published by
#' the Bank of Spain. The catalogue is what makes the API searchable: the API
#' only accepts series codes, and it has no listing or search endpoint.
#'
#' The catalogue files are cached on disk (see [tools::R_user_dir()]) and in
#' memory for the session. Use `refresh = TRUE` to download them again.
#'
#' The published catalogues cover the series of the Bank of Spain's
#' statistical publications (around 13,000 series). Some series available in
#' HERMES, such as much of the detailed financial accounts, are not listed;
#' [hermes_get()] still accepts their codes.
#'
#' @param refresh If `TRUE`, download the catalogue files again even if they
#'   are cached.
#'
#' @return A tibble with one row per series and columns:
#'   * `series`: series code, accepted by [hermes_get()].
#'   * `description`: description of the series (in Spanish).
#'   * `frequency`: `"D"` (daily or business-daily), `"M"`, `"Q"`, `"S"`
#'     (half-yearly) or `"A"`.
#'   * `unit`: unit and scale (for example `"Millones de euros"`).
#'   * `start`, `end`: first and last observation, dated on the first day of
#'     the period like the API.
#'   * `n_obs`: number of observations.
#'   * `source`: original source of the data.
#'   * `chapter`, `chapter_name`: the publication the series belongs to.
#'   * `tables`: aliases of the published tables that include the series.
#'   * `title`: classification of the series (dataset, dimensions).
#'   * `notes`: methodological notes.
#' @export
#' @examples
#' \dontrun{
#' cat <- hermes_catalogue()
#' table(cat$frequency)
#' }
hermes_catalogue <- function(refresh = FALSE) {
  if (!refresh && !is.null(the$catalogue)) {
    return(the$catalogue)
  }
  dir <- catalogue_cache_dir()
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)

  parts <- lapply(names(catalogue_chapters), function(chapter) {
    path <- file.path(dir, sprintf("catalogo_%s.csv", chapter))
    if (refresh || !file.exists(path)) {
      cli::cli_inform("Downloading the {catalogue_chapters[[chapter]]} catalogue.")
      req <- httr2::request(catalogue_url(chapter))
      req <- httr2::req_user_agent(req, hermes_user_agent())
      req <- httr2::req_retry(req, max_tries = 3)
      tmp <- tempfile(fileext = ".csv")
      httr2::req_perform(req, path = tmp)
      file.copy(tmp, path, overwrite = TRUE)
      unlink(tmp)
    }
    read_catalogue_file(path, chapter)
  })

  the$catalogue <- combine_catalogues(parts)
  the$catalogue
}

# Read one catalogue CSV (Latin-1 encoded, Spanish headers) into a tibble with
# English column names. Columns are matched by position because the Spanish
# headers contain accented characters and a trailing space.
read_catalogue_file <- function(path, chapter) {
  raw <- utils::read.csv(
    path,
    fileEncoding = "latin1",
    colClasses = "character",
    check.names = FALSE,
    na.strings = c("", "...")
  )
  if (ncol(raw) < 17) {
    cli::cli_abort("Unexpected format in catalogue file {.file {path}}.")
  }
  frequency <- catalogue_frequency(raw[[11]])
  tibble::tibble(
    series = trimws(raw[[1]]),
    description = raw[[5]],
    frequency = frequency,
    unit = raw[[10]],
    start = parse_catalogue_date(raw[[12]], frequency),
    end = parse_catalogue_date(raw[[13]], frequency),
    n_obs = suppressWarnings(as.integer(raw[[14]])),
    source = raw[[16]],
    chapter = chapter,
    chapter_name = unname(catalogue_chapters[chapter]),
    tables = raw[[3]],
    title = raw[[15]],
    notes = raw[[17]]
  )
}

# A series can appear in several published tables, hence several rows. Keep
# one row per series and collect the table aliases.
combine_catalogues <- function(parts) {
  all <- do.call(rbind, parts)
  all <- all[!is.na(all$series) & nzchar(all$series), ]
  tables <- tapply(all$tables, all$series, function(x) {
    paste(unique(x[!is.na(x)]), collapse = ", ")
  })
  out <- all[!duplicated(all$series), ]
  out$tables <- unname(tables[out$series])
  out$tables[out$tables == ""] <- NA_character_
  rownames(out) <- NULL
  out
}

catalogue_frequency <- function(x) {
  map <- c(
    DIARIA = "D", LABORABLE = "D", MENSUAL = "M", TRIMESTRAL = "Q",
    SEMESTRAL = "S", ANUAL = "A"
  )
  unname(map[toupper(trimws(x))])
}

# Catalogue dates look like "04 ENE 1999" (daily), "MAR 1995" (the last month
# of a monthly, quarterly or half-yearly period) or "2024" (annual). Convert
# them to the first day of the period, which is the convention of the API.
parse_catalogue_date <- function(x, frequency) {
  months <- c(
    ENE = 1L, FEB = 2L, MAR = 3L, ABR = 4L, MAY = 5L, JUN = 6L,
    JUL = 7L, AGO = 8L, SEP = 9L, OCT = 10L, NOV = 11L, DIC = 12L
  )
  parts <- strsplit(toupper(trimws(x)), "\\s+")
  days <- vapply(seq_along(parts), function(i) {
    p <- parts[[i]]
    if (length(p) == 0 || anyNA(p)) return(NA_real_)
    day <- 1L
    month <- 1L
    if (length(p) == 3) {
      day <- suppressWarnings(as.integer(p[[1]]))
      month <- months[p[[2]]]
    } else if (length(p) == 2) {
      month <- months[p[[1]]]
    } else if (length(p) != 1) {
      return(NA_real_)
    }
    year <- suppressWarnings(as.integer(p[[length(p)]]))
    if (is.na(year) || is.na(month) || is.na(day)) return(NA_real_)
    # Quarterly and half-yearly periods are labelled by their last month.
    shift <- if (is.na(frequency[[i]])) 0L else switch(frequency[[i]], Q = 2L, S = 5L, 0L)
    month <- month - shift
    if (month < 1L) {
      month <- month + 12L
      year <- year - 1L
    }
    as.numeric(as.Date(sprintf("%04d-%02d-%02d", year, month, day)))
  }, numeric(1))
  as.Date(days, origin = "1970-01-01")
}

#' Search the series catalogue
#'
#' Finds series whose description, title or code contains every search term.
#' Matching ignores case and accents, so `"tasacion"` matches
#' the accented Spanish word. Descriptions are in Spanish.
#'
#' @param ... One or more search terms (regular expressions). A series must
#'   match all of them.
#' @param frequency Optional frequency codes to keep, for example `"M"` or
#'   `c("M", "Q")`.
#' @param chapter Optional publication codes to keep: `"be"`, `"pb"`, `"si"`,
#'   `"tc"` or `"ti"` (see `chapter_name` in [hermes_catalogue()]).
#' @param updated_since Optional date: keep only series with an observation on
#'   or after this date. Useful to drop discontinued series.
#' @param catalogue The catalogue to search. Defaults to [hermes_catalogue()].
#'
#' @return The matching rows of the catalogue, as a tibble.
#' @export
#' @examples
#' \dontrun{
#' hermes_search("euribor", frequency = "M")
#' hermes_search("tasaci", "numero", updated_since = "2025-01-01")
#' }
hermes_search <- function(..., frequency = NULL, chapter = NULL,
                          updated_since = NULL, catalogue = hermes_catalogue()) {
  terms <- unlist(list(...), use.names = FALSE)
  if (length(terms) > 0 && !is.character(terms)) {
    cli::cli_abort("Search terms must be character strings.")
  }
  keep <- rep(TRUE, nrow(catalogue))
  haystack <- strip_accents(paste(catalogue$series, catalogue$description, catalogue$title))
  for (term in terms) {
    keep <- keep & grepl(strip_accents(term), haystack, ignore.case = TRUE)
  }
  if (!is.null(frequency)) keep <- keep & catalogue$frequency %in% frequency
  if (!is.null(chapter)) keep <- keep & catalogue$chapter %in% chapter
  if (!is.null(updated_since)) {
    keep <- keep & !is.na(catalogue$end) & catalogue$end >= as.Date(updated_since)
  }
  out <- catalogue[keep, ]
  rownames(out) <- NULL
  out
}

strip_accents <- function(x) {
  chartr(
    "\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00f1\u00c1\u00c9\u00cd\u00d3\u00da\u00dc\u00d1",
    "aeiouunAEIOUUN",
    x
  )
}
