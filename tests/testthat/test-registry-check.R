test_that("rw_registry_check reports only mismatches between registry and live catalog", {
  local_authed()
  drift <- rw_registry_check(namespaces = c("crypto", "fx"))
  expect_true(all(c("namespace", "cell", "in_registry", "in_api") %in% names(drift)))
  expect_false(any(drift$in_registry & drift$in_api))
  # the fake serves binance.spot/ohlcv-1h and pairs/ohlcv-1d, both registered: not reported
  expect_false("binance.spot ohlcv-1h" %in% drift$cell)
  expect_false("pairs ohlcv-1d" %in% drift$cell)
  # the registry has coin_m cells the fake does not serve: reported as registry-only
  expect_true(any(drift$cell == "binance.perps.coin_m ohlcv-1h" & drift$in_registry & !drift$in_api))
})
