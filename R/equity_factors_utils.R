# Equity Factors data utilities. Each getter fetches one registry cell through
# rw_fetch_fn(). The R1000 files have no dedicated getter and are reached with
# load_lab_object("EquityFactors", "R1000_ohlc_1d.feather") or rw_get().

#' Load stat arb spreads data
#'
#' @param path Optional directory to also place the file in. Defaults to the cache only.
#' @param force_update Re-download when the cached copy is older than the freshness window
#'
#' @return The stat arb spreads dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- equity_get_statarb_spreads()
#' }
equity_get_statarb_spreads <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("equity_get_statarb_spreads", path = path, force_update = force_update)
  rw_read_feather(f$file)
}

#' Load stat arb prices data
#'
#' @inheritParams equity_get_statarb_spreads
#' @return The stat arb prices dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- equity_get_statarb_prices()
#' }
equity_get_statarb_prices <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("equity_get_statarb_prices", path = path, force_update = force_update)
  rw_read_feather(f$file)
}

#' Load stat arb acquisitions data
#'
#' @inheritParams equity_get_statarb_spreads
#' @return The stat arb acquisitions dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- equity_get_statarb_acquisitions()
#' }
equity_get_statarb_acquisitions <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("equity_get_statarb_acquisitions", path = path, force_update = force_update)
  rw_read_feather(f$file)
}

#' Load liquid-universe stat arb spreads data
#'
#' The liquid sleeve uses a stricter universe than `equity_get_statarb_spreads()`.
#'
#' @inheritParams equity_get_statarb_spreads
#' @return The liquid-universe stat arb spreads dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- equity_get_statarb_liquid_spreads()
#' }
equity_get_statarb_liquid_spreads <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("equity_get_statarb_liquid_spreads", path = path, force_update = force_update)
  rw_read_feather(f$file)
}

#' Load liquid-universe stat arb prices data
#'
#' @inheritParams equity_get_statarb_spreads
#' @return The liquid-universe stat arb prices dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- equity_get_statarb_liquid_prices()
#' }
equity_get_statarb_liquid_prices <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("equity_get_statarb_liquid_prices", path = path, force_update = force_update)
  rw_read_feather(f$file)
}

#' Load liquid-universe stat arb acquisitions data
#'
#' @inheritParams equity_get_statarb_spreads
#' @return The liquid-universe stat arb acquisitions dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- equity_get_statarb_liquid_acquisitions()
#' }
equity_get_statarb_liquid_acquisitions <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("equity_get_statarb_liquid_acquisitions", path = path, force_update = force_update)
  rw_read_feather(f$file)
}

#' Load equity factors liquid universe data
#'
#' @inheritParams equity_get_statarb_spreads
#' @return The dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- equity_get_liquid_universe()
#' }
equity_get_liquid_universe <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("equity_get_liquid_universe", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(date = as.Date(date))
}

#' Load equity factors sectors data for the liquid universe
#'
#' @inheritParams equity_get_statarb_spreads
#' @return The dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- equity_get_liquid_universe_sectors()
#' }
equity_get_liquid_universe_sectors <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("equity_get_liquid_universe_sectors", path = path, force_update = force_update)
  rw_read_feather(f$file)
}
