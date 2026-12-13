# Build fake API records in the shape returned by the listaSeries endpoint.
fake_record <- function(series, frequency, dates, values = seq_along(dates)) {
  list(
    serie = series,
    descripcion = paste("Description of", series),
    descripcionCorta = paste("Short", series),
    codFrecuencia = frequency,
    decimales = 2L,
    simbolo = "%",
    informacion = list(list(titulo = "Source", descripcion = "Test")),
    fechaInicio = paste0(dates[[1]], "T09:15:00Z"),
    fechaFin = paste0(dates[[length(dates)]], "T09:15:00Z"),
    fechas = as.list(paste0(dates, "T09:15:00Z")),
    valores = as.list(values)
  )
}

query_param <- function(req, name) {
  httr2::url_parse(req$url)$query[[name]]
}

json_response <- function(records, status = 200L) {
  httr2::response_json(status_code = status, body = records)
}
