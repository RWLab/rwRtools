test_that("crypto getters keep their legacy column names and casing", {
  local_authed()
  local_fresh_cache()
  spot <- crypto_get_binance_spot_1h()
  expect_true(all(c("Datetime", "Ticker", "Open", "High", "Low", "Close", "Volume") %in% names(spot)))
  expect_s3_class(spot$Datetime, "POSIXct")
  funding <- crypto_get_binance_perps_funding()
  expect_equal(names(funding), c("Ticker", "funding_time", "funding_rate"))
  expect_s3_class(funding$funding_time, "POSIXct")
  cc <- crypto_get_coincodex()
  expect_true(all(c("Ticker", "Date", "MarketCapUSD") %in% names(cc)))
  expect_s3_class(cc$Date, "Date")
  cm <- crypto_get_coinmetrics()
  expect_true(all(c("date", "ticker", "price", "marketcap", "is_index") %in% names(cm)))
  expect_equal(cm$ticker[1], "btc")
})

test_that("crypto getters default to cache-only and honour path", {
  local_authed()
  local_fresh_cache()
  expect_null(formals(crypto_get_coincodex)$path)
  dest <- withr::local_tempdir()
  crypto_get_coinmetrics(path = dest)
  expect_true(file.exists(file.path(dest, "coinmetrics.csv")))
})

test_that("quicksetup for Crypto now works end to end", {
  local_authed()
  local_fresh_cache()
  dest <- withr::local_tempdir()
  withr::defer(if (exists("prices", envir = globalenv())) rm("prices", envir = globalenv()))
  capture.output(quicksetup(pod = "Crypto", path = dest))
  prices <- get("prices", envir = globalenv())
  expect_s3_class(prices$date, "Date")
  expect_true("is_index" %in% names(prices))
  expect_true(file.exists(file.path(dest, "coinmetrics.csv")))
})

test_that("every FTX-era getter is retired", {
  retired <- list(crypto_get_spot, crypto_get_clean_spot, crypto_get_index, crypto_get_futures, crypto_get_expired_futures,
                  crypto_get_lending_rates, crypto_get_perp_rates, crypto_get_minute_perpetuals, crypto_get_rebalance_trades,
                  crypto_get_top_of_book_sample, crypto_get_trades_sample)
  for (f in retired) expect_error(f(), class = "rw_dataset_retired")
  expect_error(crypto_get_perp_rates(), "crypto_get_binance_perps_funding\\(\\) instead")
})
