test_that("macro getters default to cache-only and keep their columns", {
  local_authed()
  local_fresh_cache()
  expect_null(formals(macro_get_rates)$path)
  rates <- macro_get_rates()
  expect_true(all(c("date", "series", "value") %in% names(rates)))
  vix <- macro_get_vix_vix3m()
  expect_equal(names(vix), c("date", "ticker", "close"))
  expect_equal(vix$ticker[1], "VIX")
  vx <- macro_get_expiring_vx_futures()
  expect_s3_class(vx$date, "Date")
  expect_s3_class(vx$expiry, "Date")
  ac <- macro_get_historical_asset_class()
  expect_equal(ac$ticker[1], "SPY")
})

test_that("macro_get_historical_short_sale takes a year and cleans the available column", {
  local_authed()
  local_fresh_cache()
  df <- macro_get_historical_short_sale(year = 2023)
  expect_s3_class(df$date, "Date")
  expect_type(df$available, "double")
  expect_equal(df$available[1], 10000000)
})

test_that("a supplied path materialises the legacy file name", {
  local_authed()
  local_fresh_cache()
  dest <- withr::local_tempdir()
  macro_get_rates(path = dest)
  expect_true(file.exists(file.path(dest, "tbill_rates.csv")))
})

test_that("force_update = FALSE never touches the network once cached", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  macro_get_vix_vix3m()
  withr::local_envvar(RW_CACHE_TTL = "0")
  macro_get_vix_vix3m(force_update = FALSE)
  expect_equal(fake_state()$mints, 1)
})

test_that("retired macro getters raise rw_dataset_retired", {
  expect_error(macro_get_govt_bond_returns(), class = "rw_dataset_retired")
  expect_error(macro_get_nyse_holidays(), class = "rw_dataset_retired")
  expect_error(macro_get_close_price_momo(), class = "rw_dataset_retired")
  expect_error(macro_get_straddles_over_earnings(), "macro_get_straddles_over_earnings\\(\\) is retired")
})
