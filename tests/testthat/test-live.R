# Runs only when RW_LIVE_API_KEY is set. Points the package at the real API
# (RW_LIVE_BASE_URL, default production) for the duration of this file.

live_key <- Sys.getenv("RW_LIVE_API_KEY", unset = "")

test_that("live: the registry agrees with the deployed catalog", {
  skip_if(!nzchar(live_key), "RW_LIVE_API_KEY not set")
  withr::local_envvar(RW_API_KEY = live_key, RW_API_BASE_URL = Sys.getenv("RW_LIVE_BASE_URL", "https://api.robotwealth.com"))
  rw_reset_state()
  withr::defer(rw_reset_state())
  drift <- rw_registry_check()
  expect_equal(nrow(drift), 0, info = paste(capture.output(print(drift)), collapse = "\n"))
})

test_that("live: one small fetch per namespace round-trips", {
  skip_if(!nzchar(live_key), "RW_LIVE_API_KEY not set")
  withr::local_envvar(RW_API_KEY = live_key, RW_API_BASE_URL = Sys.getenv("RW_LIVE_BASE_URL", "https://api.robotwealth.com"))
  rw_reset_state()
  withr::defer(rw_reset_state())
  local_fresh_cache()
  expect_gt(nrow(macro_get_rates()), 0)
  expect_gt(nrow(fx_get_daily_OHLC("EURUSD")), 0)
  expect_gt(nrow(equity_get_liquid_universe_sectors()), 0)
  expect_gt(nrow(crypto_get_coincodex()), 0)
})
