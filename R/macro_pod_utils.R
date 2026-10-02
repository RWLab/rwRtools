# Macro Research Pod data utilities. Each getter fetches one registry cell
# through rw_fetch_fn() and applies the same column fix-ups as before.

#' Load main asset classes daily data
#'
#' @param path Optional directory to also place the file in. Defaults to the cache only.
#' @param force_update Re-download when the cached copy is older than the freshness window
#'
#' @return Historical daily data of some of the main asset classes as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_historical_asset_class()
#' }
macro_get_historical_asset_class <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_historical_asset_class", path = path, force_update = force_update)
  df <- readr::read_csv(f$file, guess_max = 500000)
  dplyr::arrange(df, date, ticker)
}

#' Load expiring futures daily OHLC
#'
#' @inheritParams macro_get_historical_asset_class
#' @return The futures dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_expiring_futures()
#' }
macro_get_expiring_futures <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_expiring_futures", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(date = lubridate::as_date(date), expiry = lubridate::as_date(expiry))
}

#' Load RP expiring futures daily OHLC
#'
#' @inheritParams macro_get_historical_asset_class
#' @return The futures dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_expiring_rp_futures()
#' }
macro_get_expiring_rp_futures <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_expiring_rp_futures", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(date = lubridate::as_date(date))
}

#' Load VX expiring futures daily OHLC
#'
#' @inheritParams macro_get_historical_asset_class
#' @return The VX futures dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_expiring_vx_futures()
#' }
macro_get_expiring_vx_futures <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_expiring_vx_futures", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(date = lubridate::as_date(date), expiry = lubridate::as_date(expiry))
}

#' Load T-bill rates
#'
#' @inheritParams macro_get_historical_asset_class
#' @return The rates dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_rates()
#' }
macro_get_rates <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_rates", path = path, force_update = force_update)
  readr::read_csv(f$file)
}

#' Load government bond returns (retired)
#'
#' This dataset is no longer hosted by Robot Wealth. Calling the function
#' raises an error of class `rw_dataset_retired`.
#'
#' @inheritParams macro_get_historical_asset_class
#' @export
macro_get_govt_bond_returns <- function(path = NULL, force_update = TRUE) {
  rw_retired_stop("macro_get_govt_bond_returns")
}

#' Load VIX and VIX3M index daily data
#'
#' @inheritParams macro_get_historical_asset_class
#' @return Historical daily index data of VIX and VIX3M as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_vix_vix3m()
#' }
macro_get_vix_vix3m <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_vix_vix3m", path = path, force_update = force_update)
  df <- readr::read_csv(f$file, guess_max = 500000)
  dplyr::arrange(df, date, ticker)
}

#' Load Interactive Brokers historical short sale data
#'
#' @param year Calendar year of the snapshot to load.
#' @inheritParams macro_get_historical_asset_class
#' @return Historical daily short sale data as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_historical_short_sale(year = 2023)
#' }
macro_get_historical_short_sale <- function(year = 2023, path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_historical_short_sale", symbol = as.character(year), path = path, force_update = force_update)
  df <- readr::read_csv(f$file, guess_max = 500000)
  dplyr::arrange(df, date, ticker) %>%
    dplyr::mutate(date = lubridate::as_date(date)) %>%
    dplyr::mutate(available = as.numeric(stringr::str_remove(available, ">")))
}

#' Load earnings data
#'
#' @inheritParams macro_get_historical_asset_class
#' @return The earnings dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_earnings()
#' }
macro_get_earnings <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_earnings", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(date = lubridate::as_date(date)) %>%
    dplyr::arrange(date, symbol) %>%
    dplyr::select(date, symbol, quarter, year, hour, epsEstimate, epsActual, revenueEstimate, revenueActual)
}

#' Load straddle prices over earnings (retired)
#'
#' This dataset is no longer hosted by Robot Wealth. Calling the function
#' raises an error of class `rw_dataset_retired`.
#'
#' @inheritParams macro_get_historical_asset_class
#' @export
macro_get_straddles_over_earnings <- function(path = NULL, force_update = TRUE) {
  rw_retired_stop("macro_get_straddles_over_earnings")
}

#' Load close price momentum (retired)
#'
#' This dataset is no longer hosted by Robot Wealth. Calling the function
#' raises an error of class `rw_dataset_retired`.
#'
#' @inheritParams macro_get_historical_asset_class
#' @export
macro_get_close_price_momo <- function(path = NULL, force_update = TRUE) {
  rw_retired_stop("macro_get_close_price_momo")
}

#' Load NYSE holidays (retired)
#'
#' This dataset is no longer hosted by Robot Wealth. Calling the function
#' raises an error of class `rw_dataset_retired`.
#'
#' @inheritParams macro_get_historical_asset_class
#' @export
macro_get_nyse_holidays <- function(path = NULL, force_update = TRUE) {
  rw_retired_stop("macro_get_nyse_holidays")
}
