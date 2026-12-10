# Crypto Research Pod data utilities. Served getters fetch one registry cell
# through rw_fetch_fn(); FTX-era getters are retired and raise a classed error.

#' Load Coinmetrics daily data
#'
#' @param path Optional directory to also place the file in. Defaults to the cache only.
#' @param force_update Re-download when the cached copy is older than the freshness window
#'
#' @return The Coinmetrics dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_coinmetrics()
#' }
crypto_get_coinmetrics <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_coinmetrics", path = path, force_update = force_update)
  df <- readr::read_csv(f$file, guess_max = 500000, show_col_types = FALSE)
  dplyr::arrange(df, ticker, date)
}

#' Load CoinCodex market cap data
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The CoinCodex market cap dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_coincodex()
#' }
crypto_get_coincodex <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_coincodex", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(Date = lubridate::as_date(Date)) %>%
    dplyr::arrange(Date, Ticker)
}

#' Load Binance spot daily OHLC
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The Binance spot daily dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_binance_spot_1d()
#' }
crypto_get_binance_spot_1d <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_binance_spot_1d", path = path, force_update = force_update)
  readr::read_csv(f$file) %>%
    dplyr::mutate(date = lubridate::as_datetime(date)) %>%
    dplyr::arrange(date, ticker)
}

#' Load Binance spot hourly OHLC
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The Binance spot hourly dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_binance_spot_1h()
#' }
crypto_get_binance_spot_1h <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_binance_spot_1h", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(Datetime = lubridate::as_datetime(Datetime)) %>%
    dplyr::arrange(Datetime, Ticker)
}

#' Load Binance USDT-margined perpetuals hourly OHLC
#'
#' Returns only tickers quoted in USDT. See `crypto_get_binance_perps_1h_all()` for every ticker.
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The Binance perpetuals hourly dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_binance_perps_1h()
#' }
crypto_get_binance_perps_1h <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_binance_perps_1h", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::filter(stringr::str_ends(Ticker, "USDT")) %>%
    dplyr::mutate(Datetime = lubridate::as_datetime(Datetime)) %>%
    dplyr::arrange(Datetime, Ticker)
}

#' Load Binance perpetuals hourly OHLC for all tickers
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The Binance perpetuals hourly dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_binance_perps_1h_all()
#' }
crypto_get_binance_perps_1h_all <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_binance_perps_1h_all", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(Datetime = lubridate::as_datetime(Datetime)) %>%
    dplyr::arrange(Datetime, Ticker)
}

#' Load Binance perpetuals funding rates
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The Binance funding dataset as a tibble with columns `Ticker`, `funding_time`, `funding_rate`.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_binance_perps_funding()
#' }
crypto_get_binance_perps_funding <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_binance_perps_funding", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::rename("Funding_time_unix" = fundingTime, "funding_time" = fundingTimeHR, "funding_rate" = fundingRate) %>%
    dplyr::select(Ticker, funding_time, funding_rate) %>%
    dplyr::mutate(funding_time = lubridate::as_datetime(funding_time)) %>%
    dplyr::arrange(funding_time, Ticker)
}

#' Load Binance coin-margined perpetuals hourly OHLC
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_binance_coin_m_perps_1h()
#' }
crypto_get_binance_coin_m_perps_1h <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_binance_coin_m_perps_1h", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(Datetime = lubridate::as_datetime(Datetime)) %>%
    dplyr::arrange(Datetime, Ticker)
}

#' Load Binance coin-margined perpetuals funding rates
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The dataset as a tibble with columns `Ticker`, `funding_time`, `funding_rate`.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_binance_coin_m_perps_funding()
#' }
crypto_get_binance_coin_m_perps_funding <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_binance_coin_m_perps_funding", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::rename("Funding_time_unix" = fundingTime, "funding_time" = fundingTimeHR, "funding_rate" = fundingRate) %>%
    dplyr::select(Ticker, funding_time, funding_rate) %>%
    dplyr::mutate(funding_time = lubridate::as_datetime(funding_time)) %>%
    dplyr::arrange(funding_time, Ticker)
}

# ---- FTX-era datasets: retired ----------------------------------------------
# The exchange is defunct and the files are no longer hosted. Each function
# keeps its signature and raises an error of class `rw_dataset_retired`.

#' Load FTX coin lending rates (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_lending_rates <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_lending_rates")

#' Load FTX futures hourly OHLC (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_futures <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_futures")

#' Load FTX index hourly OHLC (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_index <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_index")

#' Load FTX perpetual funding rates (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_perp_rates <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_perp_rates")

#' Load FTX spot hourly OHLC (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_spot <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_spot")

#' Load cleaned FTX spot hourly OHLC (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_clean_spot <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_clean_spot")

#' Load FTX token rebalance trades (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_rebalance_trades <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_rebalance_trades")

#' Load FTX expired futures hourly OHLC (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_expired_futures <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_expired_futures")

#' Load FTX perpetuals minute OHLC (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_minute_perpetuals <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_minute_perpetuals")

#' Load FTX BTC perpetual top-of-book sample (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_top_of_book_sample <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_top_of_book_sample")

#' Load FTX BTC perpetual trades sample (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_trades_sample <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_trades_sample")
