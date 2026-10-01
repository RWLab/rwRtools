#' Fetch any dataset the Robot Wealth API serves
#'
#' Downloads (or serves from the local cache) one dataset cell and reads it
#' into a tibble. Use this for datasets that have no dedicated getter yet;
#' see `rw_datasets()` for what a namespace offers.
#'
#' @param namespace One of `"crypto"`, `"macro"`, `"fx"`, `"equities"`.
#' @param dataset,schema The cell to fetch, as listed by `rw_datasets()`.
#' @param symbol Required for symbol-templated datasets (a ticker, currency or year).
#' @param path Optional directory to also place the file in, named as in the bucket.
#' @param force_update `TRUE` (default) re-downloads when the cached copy is older
#'   than the freshness window (`RW_CACHE_TTL`, default 24 hours); `FALSE` uses any
#'   cached copy.
#'
#' @return A tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' tickers <- rw_get("equities", "tickers", "snapshot")
#' eurusd <- rw_get("fx", "pairs", "ohlcv-1d", symbol = "EURUSD")
#' }
rw_get <- function(namespace, dataset, schema, symbol = NULL, path = NULL, force_update = TRUE) {
  row <- rw_registry_lookup_cell(namespace, dataset, schema)
  if (is.null(row)) {
    rw_config_error(paste0(
      "No registered dataset '", dataset, "' / '", schema, "' in namespace '", namespace, "'. ",
      "See rw_datasets(\"", namespace, "\") for what the API serves; a new dataset needs a registry row in rwRtools."
    ))
  }
  f <- rw_fetch(row, symbol = symbol, path = path, force_update = force_update)
  rw_read(f$file, row$format)
}

#' List the datasets a namespace serves
#'
#' Queries the live Robot Wealth API catalog.
#'
#' @param namespace One of `"crypto"`, `"macro"`, `"fx"`, `"equities"`.
#' @return A tibble with columns `dataset`, `schema`, `format`, `requires_symbol`.
#' @export
#'
#' @examples
#' \dontrun{
#' rw_datasets("macro")
#' }
rw_datasets <- function(namespace) {
  rw_ensure_auth()
  body <- rw_api_datasets(namespace)
  rows <- list()
  for (d in body$datasets) {
    for (s in d$schemas) {
      rows[[length(rows) + 1]] <- data.frame(dataset = d$dataset, schema = s$schema, format = s$format,
                                             requires_symbol = isTRUE(d$requires_symbol), stringsAsFactors = FALSE)
    }
  }
  if (length(rows) == 0) {
    return(dplyr::tibble(dataset = character(), schema = character(), format = character(), requires_symbol = logical()))
  }
  dplyr::as_tibble(do.call(rbind, rows))
}
