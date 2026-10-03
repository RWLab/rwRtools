test_that("fx_get_daily_OHLC fans out, binds in input order and keeps the legacy shape", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  df <- fx_get_daily_OHLC(c("GBP/USD", "EURUSD"))
  expect_equal(names(df), c("Date", "Open", "High", "Low", "Close", "Volume", "Ticker"))
  expect_s3_class(df$Date, "Date")
  expect_equal(unique(df$Ticker), c("GBPUSD", "EURUSD"))
  expect_equal(nrow(df), 10)
  expect_equal(fake_state()$mints, 2)
  fx_get_daily_OHLC(c("EURUSD", "GBPUSD"))
  expect_equal(fake_state()$mints, 2)
})

test_that("single-ticker helpers still work and hourly uses Datetime", {
  local_authed()
  local_fresh_cache()
  eur <- fx_get_daily_OHLC_ticker("EURUSD")
  expect_equal(nrow(eur), 5)
  hourly <- fx_get_hourly_OHLC("EURUSD")
  expect_equal(names(hourly)[1], "Datetime")
  expect_s3_class(hourly$Datetime, "POSIXct")
})

test_that("an unknown ticker fails the call naming the ticker", {
  local_authed()
  local_fresh_cache()
  err <- tryCatch(fx_get_daily_OHLC(c("EURUSD", "NOPE")), rw_api_error = function(e) e)
  expect_s3_class(err, "rw_not_found_error")
  expect_match(conditionMessage(err), "NOPE")
})

test_that("a rejected signed url during fan-out is re-minted", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  fake_config(cdn_fail_remaining = 1, cdn_fail_status = 403)
  withr::defer(fake_reset())
  df <- fx_get_daily_OHLC(c("EURUSD", "GBPUSD"))
  expect_equal(nrow(df), 10)
  expect_equal(fake_state()$mints, 3)
})

test_that("policy rates tolerate a missing currency with a warning", {
  local_authed()
  local_fresh_cache()
  expect_warning(rates <- fx_get_policy_rates(c("USD", "XXX")), "XXX")
  expect_equal(names(rates), c("Currency", "Date", "Rate"))
  expect_equal(unique(rates$Currency), "USD")
  expect_s3_class(rates$Date, "Date")
  expect_equal(nrow(rates), 5)
})

test_that("path materialises each ticker's file", {
  local_authed()
  local_fresh_cache()
  dest <- withr::local_tempdir()
  fx_get_daily_OHLC(c("EURUSD", "GBPUSD"), path = dest)
  expect_true(all(file.exists(file.path(dest, c("EURUSD.feather", "GBPUSD.feather")))))
})

test_that("asset lists are retired and the data-frame helpers are unchanged", {
  expect_error(fx_get_asset_list("AssetsDWX-FX-G8"), class = "rw_dataset_retired")
  prices <- data.frame(Ticker = c("EURUSD", "USDJPY"), Open = c(1, 100), High = c(2, 110), Low = c(0.5, 90), Close = c(1.5, 105))
  expect_equal(sort(fx_get_unique_currencies(prices)), c("EUR", "JPY", "USD"))
  converted <- fx_convert_common_quote_currency(prices, "USD")
  expect_true("JPYUSD" %in% converted$Ticker)
  expect_equal(converted$Close[converted$Ticker == "JPYUSD"], 1 / 105)
})
