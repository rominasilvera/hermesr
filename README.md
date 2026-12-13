# hermesr

<!-- badges: start -->
[![R-CMD-check](https://github.com/rominasilvera/hermesr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/rominasilvera/hermesr/actions/workflows/R-CMD-check.yaml)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

**Search and download Bank of Spain (Banco de España) statistics from R.**

The Bank of Spain publishes over 35,000 time series (interest rates,
exchange rates, financial accounts, credit, public debt, balance of payments
and more) through its
[statistics API](https://www.bde.es/webbe/es/estadisticas/recursos/api-estadisticas-bde.html),
the same data behind the HERMES exploration tool.

The API is useful but bare: it only accepts series codes you already know, it
has no search endpoint, it rejects long requests, and it serves daily data one
year at a time. `hermesr` takes care of all of that:

- **Search** the official series catalogues by keyword, frequency, publication
  or recency. Matching ignores accents and case.
- **Download** full histories of any number of series into one tidy data frame.
  Requests are batched automatically to fit the API's URL limit, and daily
  series are fetched year by year.
- **Inspect** metadata (units, source, notes, available range) and latest
  values.

> *En español:* `hermesr` permite buscar y descargar las series estadísticas
> del Banco de España (las mismas de la herramienta HERMES) desde R, en formato
> tidy.

## Installation

```r
# install.packages("pak")
pak::pak("rominasilvera/hermesr")
```

## Usage

### Find series

```r
library(hermesr)

hermes_search("euribor", frequency = "M")
#> # A tibble: 10 × 13
#>    series     description                                          frequency end
#>    <chr>      <chr>                                                <chr>     <date>
#>  1 D_1NBAF472 Tipos de interés. UEM. Mercado monetario. Euríbor. … M         2026-11-01
#>  ...
```

All search terms must match. Use `updated_since` to drop discontinued series:

```r
# Number of property appraisals reported by appraisal companies
hermes_search("tasacion", "numero de tasaciones", updated_since = "2025-01-01")
```

The first call downloads the official catalogues (about 13,000 series) and
caches them on disk. `hermes_catalogue()` returns the full catalogue.

### Download data

```r
# One-year Euribor, full monthly history
euribor <- hermes_get("D_1NBAF472")

# Several series at once, of different frequencies, from 2020 on
hermes_get(c("D_1NBAF472", "DTCCBCEUSDEUR.B"), from = 2020)
#> # A tibble: ... × 3
#>   series     date       value
#>   <chr>      <date>     <dbl>
#> 1 D_1NBAF472 2020-01-01 -0.253
#> ...
```

Results come in long format (`series`, `date`, `value`), ready for
`tidyr::pivot_wider()`, `ggplot2` or `fable`. Observations are dated on the
first day of their period, so the second quarter of 2023 is `2023-04-01`.

### Metadata and latest values

```r
hermes_info("D_1NBAF472")            # description, unit, range, source, notes
hermes_latest(c("D_1NBAF472", "DTCCBCEUSDEUR.B"))
```

Descriptions are in English by default; use `lang = "es"` for Spanish. The
catalogue descriptions are in Spanish.

## Coverage

The search covers the series in the Bank of Spain's published catalogues: the
Statistical Bulletin, Summary Indicators, Interest Rates, Exchange Rates and
the Bank Lending Survey, about 13,000 series. HERMES offers more, notably
detailed financial accounts. `hermes_get()` accepts any valid code, so you can
copy a code from HERMES and download it.

## Notes

- No API key is needed.
- `hermesr` is not affiliated with or endorsed by the Bank of Spain. Check the
  Bank of Spain's terms of use before redistributing data.
