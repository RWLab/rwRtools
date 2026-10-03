# FX Research Pod data utilities. FX pairs and policy rates are one file per
# symbol, so the plural getters fan out through rw_fetch_many_fn(). The
# positional column rename below is the historical behaviour and is kept so
# notebooks that reference Date/Open/.../Ticker keep working.

fx_read_ohlc <- function(file, daily) {
  td <- rw_read_feather(file)
  if (daily) {
    colnames(td) <- c('Date', 'Open', 'High', 'Low', 'Close', 'Volume', 'Ticker')
    td$Date <- lubridate::as_date(as.character(td$Date))
  } else {
    colnames(td) <- c('Datetime', 'Open', 'High', 'Low', 'Close', 'Volume', 'Ticker')
    td$Datetime <- lubridate::as_datetime(as.character(td$Datetime))
  }
  td$Ticker <- as.character(td$Ticker)
  td
}

#' Load a Zorro Assets List (retired)
#'
#' Zorro asset lists are no longer hosted by Robot Wealth. Calling the function
#' raises an error of class `rw_dataset_retired`.
#'
#' @param asset_list The name of the Zorro Asset List, without the file extension.
#' @param path Optional directory to also place the file in. Defaults to the cache only.
#' @param force_update Re-download when the cached copy is older than the freshness window
#' @export
fx_get_asset_list <- function(asset_list, path = NULL, force_update = TRUE) {
  rw_retired_stop("fx_get_asset_list")
}

#' Load historical daily price data of a ticker
#'
#' @param ticker The ticker to load.
#' @inheritParams fx_get_asset_list
#' @return A data.frame with columns Date, Open, High, Low, Close, Volume, Ticker.
#' @keywords internal
fx_get_daily_OHLC_ticker <- function(ticker, path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("fx_get_daily_OHLC", symbol = ticker, path = path, force_update = force_update)
  fx_read_ohlc(f$file, daily = TRUE)
}

#' Load historical hourly price data of a ticker
#'
#' @param ticker The ticker to load.
#' @inheritParams fx_get_asset_list
#' @return A data.frame with columns Datetime, Open, High, Low, Close, Volume, Ticker.
#' @keywords internal
fx_get_hourly_OHLC_ticker <- function(ticker, path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("fx_get_hourly_OHLC", symbol = ticker, path = path, force_update = force_update)
  fx_read_ohlc(f$file, daily = FALSE)
}

#' Load daily market data for multiple tickers
#'
#' Downloads one file per ticker (in parallel, from the cache where fresh) and
#' binds them in the order given.
#'
#' @param tickers A chr vector of the tickers to load. Slashes are removed.
#' @inheritParams fx_get_asset_list
#' @return A long data.frame with columns Date, Open, High, Low, Close, Volume, Ticker.
#' @export
#'
#' @examples
#' \dontrun{
#' fx_get_daily_OHLC(c("EURUSD", "AUDUSD"))
#' }
fx_get_daily_OHLC <- function(tickers, path = NULL, force_update = TRUE) {
  tickers <- gsub('/', '', tickers) # filenames do not have /'s but Zorro assetlists do
  res <- rw_fetch_many_fn("fx_get_daily_OHLC", symbols = tickers, path = path, force_update = force_update, on_error = "stop")
  dplyr::bind_rows(purrr::map(tickers, function(t) fx_read_ohlc(res[[t]]$file, daily = TRUE)))
}

#' Load hourly market data for multiple tickers
#'
#' @inheritParams fx_get_daily_OHLC
#' @return A long data.frame with columns Datetime, Open, High, Low, Close, Volume, Ticker.
#' @export
#'
#' @examples
#' \dontrun{
#' fx_get_hourly_OHLC(c("EURUSD", "AUDUSD"))
#' }
fx_get_hourly_OHLC <- function(tickers, path = NULL, force_update = TRUE) {
  tickers <- gsub('/', '', tickers)
  res <- rw_fetch_many_fn("fx_get_hourly_OHLC", symbols = tickers, path = path, force_update = force_update, on_error = "stop")
  dplyr::bind_rows(purrr::map(tickers, function(t) fx_read_ohlc(res[[t]]$file, daily = FALSE)))
}

#' Load central-bank policy rates
#'
#' One file per currency. A currency with no file contributes no rows and
#' produces a warning, matching the historical behaviour.
#'
#' @param currencies A chr vector of 3-letter currency codes.
#' @inheritParams fx_get_asset_list
#' @return A data.frame with columns Currency, Date, Rate.
#' @export
#'
#' @examples
#' \dontrun{
#' fx_get_policy_rates(c("USD", "EUR"))
#' }
fx_get_policy_rates <- function(currencies, path = NULL, force_update = TRUE) {
  res <- rw_fetch_many_fn("fx_get_policy_rates", symbols = currencies, path = path, force_update = force_update, on_error = "skip")
  l <- purrr::map(currencies, function(currency) {
    td <- data.frame(matrix(ncol = 3, nrow = 0))
    f <- res[[currency]]
    if (!is.null(f)) {
      td <- tryCatch(
        cbind(Currency = currency, readr::read_csv(f$file, col_types = 'Dd')),
        error = function(e) {
          warning("Could not read policy rates for ", currency, ": ", conditionMessage(e), call. = FALSE)
          data.frame(matrix(ncol = 3, nrow = 0))
        }
      )
    }
    colnames(td) <- c('Currency', 'Date', 'Rate')
    td$Date <- lubridate::as_date(as.character(td$Date))
    td$Currency <- as.character(td$Currency)
    td %>%
      stats::na.omit() %>%
      dplyr::arrange(Date)
  })
  dplyr::bind_rows(l)
}

#' Convert FX prices to a common quote currency
#'
#' @param prices_df A data.frame of FX prices with Ticker, Open, High, Low, Close columns.
#' @param quote_currency The 3-letter code of the desired quote currency.
#' @return A data.frame with every pair quoted in `quote_currency`.
#' @export
fx_convert_common_quote_currency <- function(prices_df, quote_currency = "USD") {
  # convert records where the base currency is the desired quote currency
  prices_df %>%
    dplyr::mutate(Base = stringr::str_sub(Ticker, 1, 3)) %>%
    dplyr::mutate(Quote = stringr::str_sub(Ticker, -3)) %>%
    dplyr::filter(Base == quote_currency & Quote != quote_currency) %>%
    dplyr::mutate(
      Ticker = paste0(Quote,Base),
      Open = 1/Open,
      NewHigh = 1/Low,
      Low = 1/High,
      High = NewHigh,
      Close = 1/Close
    ) %>%
    dplyr::select(c(-Base, -Quote, -NewHigh)) %>%
    # append records where the Quote currency is the desired quote currency
    dplyr::bind_rows(
      prices_df %>%
        dplyr::mutate(Base = stringr::str_sub(Ticker, 1, 3)) %>%
        dplyr::mutate(Quote = stringr::str_sub(Ticker, -3)) %>%
        dplyr::filter(Base != quote_currency & Quote == quote_currency) %>%
        dplyr::select(c(-Base, -Quote))
    )
}

#' Calculate currency total return indexes
#'
#' Records without corresponding rate data are removed from returned
#' data.frame.
#'
#' @param prices_df A data.frame of historical spot prices
#' @param policy_rates_df A data.frame of historical central bank policy rates
#'
#' @return A data.frame of index returns: spot, interest and total
#' @export
fx_total_return_index <- function(prices_df, policy_rates_df) {

  # Keep policy-rate input clean to avoid accidental extra columns after joins
  policy_rates_clean <- policy_rates_df %>%
    dplyr::select(Currency, Date, Rate)

  # Build a policy-rate panel over all FX price dates and policy-rate dates.
  # This lets us carry policy rates forward before joining to FX prices.
  all_dates <- dplyr::bind_rows(
    prices_df %>% dplyr::distinct(Date),
    policy_rates_clean %>% dplyr::distinct(Date)
  ) %>%
    dplyr::distinct(Date)

  currencies <- policy_rates_clean %>%
    dplyr::distinct(Currency)

  policy_panel <- tidyr::expand_grid(
    Date = all_dates$Date,
    Currency = currencies$Currency
  ) %>%
    dplyr::left_join(policy_rates_clean, by = c("Currency", "Date")) %>%
    dplyr::arrange(Currency, Date) %>%
    dplyr::group_by(Currency) %>%
    tidyr::fill(Rate, .direction = "down") %>%
    dplyr::ungroup() %>%
    dplyr::mutate(Rate = Rate * 0.01)

  extended_prices <- prices_df %>%
    # split ticker into Base and Quote currencies
    dplyr::mutate(
      Base = stringr::str_sub(Ticker, 1, 3),
      Quote = stringr::str_sub(Ticker, -3)
    ) %>%
    dplyr::left_join(
      policy_panel %>% dplyr::rename(Base_Rate = Rate),
      by = c("Base" = "Currency", "Date" = "Date")
    ) %>%
    dplyr::left_join(
      policy_panel %>% dplyr::rename(Quote_Rate = Rate),
      by = c("Quote" = "Currency", "Date" = "Date")
    ) %>%
    dplyr::group_by(Ticker) %>%
    dplyr::arrange(Ticker, Date) %>%
    dplyr::mutate(
      Rate_Diff = Base_Rate - Quote_Rate,

      Daycount_Fraction =
        (as.numeric(Date) - as.numeric(dplyr::lag(Date))) / 365,

      # Spot return from t-1 to t
      Spot_Returns = Close / dplyr::lag(Close) - 1,

      # Interest return earned over the period from t-1 to t.
      # Use lagged rates because those are the rates known/accruing during the period.
      Interest_Returns =
        (
          (1 + dplyr::lag(Base_Rate) * Daycount_Fraction) /
            (1 + dplyr::lag(Quote_Rate) * Daycount_Fraction)
        ) - 1,

      # Kept for backwards compatibility.
      # Approximate quote-currency interest accrual on one unit of base exposure,
      # using previous spot value as the period's starting capital.
      Interest_Accrual_on_Spot =
        Interest_Returns * dplyr::lag(Close)
    ) %>%
    # Drop only rows needed for return/index construction.
    # Avoid broad na.omit because prices_df may contain unrelated nullable columns.
    tidyr::drop_na(
      Base_Rate,
      Quote_Rate,
      Daycount_Fraction,
      Spot_Returns,
      Interest_Returns,
      Interest_Accrual_on_Spot
    )

  # calculate total return indexes
  extended_prices %>%
    dplyr::group_by(Ticker) %>%
    dplyr::arrange(Ticker, Date) %>%
    dplyr::mutate(
      Spot_Return_Index = cumprod(1 + Spot_Returns),

      # Same column name as original
      Interest_Return_Index = cumprod(1 + Interest_Returns),

      # Exact multiplicative combination of spot and carry
      Total_Return_Index = cumprod(
        (1 + Spot_Returns) * (1 + Interest_Returns)
      )
    ) %>%
    dplyr::ungroup()
}

#' Unique currencies from fx pairs
#'
#' Get unique currencies from a data frame of price data.
#'
#' @param prices_df A data.frame of fx price data
#'
#' @return A chr vector of unique currencies
#' @export
#'
#' @examples
#' \dontrun{
#' fx_get_unique_currencies(prices_df)
#' }
fx_get_unique_currencies <- function(prices_df) {
  base_tickers <- prices_df %>%
    dplyr::mutate(ccy = stringr::str_sub(Ticker, 1, 3)) %>%
    dplyr::distinct(ccy)

  quote_tickers <- prices_df %>%
    dplyr::mutate(ccy = stringr::str_sub(Ticker, -3)) %>%
    dplyr::distinct(ccy)

  as.vector(unique(c(base_tickers$ccy, quote_tickers$ccy)))
}

