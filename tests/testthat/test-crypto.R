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
})

test_that("coinmetrics is read from the bundled static snapshot with a stale-data warning", {
  rw_reset_state()
  withr::defer(rw_reset_state())
  withr::local_envvar(RW_API_KEY = "", RWPYTOOLS_API_KEY = "")
  mints_before <- fake_state()$mints
  w <- tryCatch(crypto_get_coinmetrics(), rw_static_data_warning = function(w) w)
  expect_s3_class(w, "rw_static_data_warning")
  expect_match(conditionMessage(w), "2022-06-01")
  cm <- suppressWarnings(crypto_get_coinmetrics())
  expect_equal(names(cm), c("ticker", "date", "price_usd", "market_cap"))
  expect_s3_class(cm$date, "Date")
  expect_equal(format(max(cm$date)), rw_registry_lookup_fn("crypto_get_coinmetrics")$asof)
  expect_false(is.unsorted(cm$ticker))
  expect_false(isTRUE(the$authenticated))
  expect_equal(fake_state()$mints, mints_before)
})

test_that("the stale-data warning fires once per session", {
  rw_reset_state()
  withr::defer(rw_reset_state())
  expect_warning(crypto_get_coinmetrics(), class = "rw_static_data_warning")
  expect_no_warning(crypto_get_coinmetrics())
})

test_that("bundled objects work through the legacy object functions and land at path", {
  rw_reset_state()
  withr::defer(rw_reset_state())
  dest <- withr::local_tempdir()
  suppressWarnings(capture.output(cm <- load_lab_object("Crypto", "coinmetrics.csv", path = dest)))
  expect_true("price_usd" %in% names(cm))
  local <- file.path(dest, "coinmetrics.csv")
  expect_true(file.exists(local))
  writeLines("overwritten", local)
  expect_gt(file.size(rw_bundled_file("crypto_research_pod", "coinmetrics.csv")), 1e6)
})

test_that("crypto getters default to cache-only and honour path", {
  local_authed()
  local_fresh_cache()
  expect_null(formals(crypto_get_coincodex)$path)
  dest <- withr::local_tempdir()
  suppressWarnings(crypto_get_coinmetrics(path = dest))
  expect_true(file.exists(file.path(dest, "coinmetrics.csv")))
})

test_that("quicksetup for Crypto now works end to end", {
  local_authed()
  local_fresh_cache()
  dest <- withr::local_tempdir()
  withr::defer(if (exists("prices", envir = globalenv())) rm("prices", envir = globalenv()))
  expect_warning(capture.output(quicksetup(pod = "Crypto", path = dest)), class = "rw_static_data_warning")
  prices <- get("prices", envir = globalenv())
  expect_s3_class(prices$date, "Date")
  expect_true(all(c("ticker", "price_usd", "market_cap") %in% names(prices)))
  expect_true(file.exists(file.path(dest, "coinmetrics.csv")))
})

test_that("every FTX-era getter is retired", {
  retired <- list(crypto_get_spot, crypto_get_clean_spot, crypto_get_index, crypto_get_futures, crypto_get_expired_futures,
                  crypto_get_lending_rates, crypto_get_perp_rates, crypto_get_minute_perpetuals, crypto_get_rebalance_trades,
                  crypto_get_top_of_book_sample, crypto_get_trades_sample)
  for (f in retired) expect_error(f(), class = "rw_dataset_retired")
  expect_error(crypto_get_perp_rates(), "crypto_get_binance_perps_funding\\(\\) instead")
})
