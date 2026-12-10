test_that("registry has the expected shape and no duplicate served cells", {
  reg <- rw_registry()
  expect_true(all(c("r_function", "pod", "namespace", "dataset", "schema", "requires_symbol",
                    "legacy_object", "bucket", "format", "status", "essential", "prices",
                    "note", "replacement") %in% names(reg)))
  expect_true(all(reg$status %in% c("served", "retired", "public", "bundled")))
  served <- reg[reg$status == "served", ]
  expect_false(any(is.na(served$namespace)))
  expect_true(all(reg$bucket == unname(rw_pod_buckets()[reg$pod])))
  fns <- reg$r_function[!is.na(reg$r_function)]
  expect_equal(anyDuplicated(fns), 0)
})

test_that("every previously exported getter has a registry row", {
  expected <- c(
    "crypto_get_binance_coin_m_perps_1h", "crypto_get_binance_coin_m_perps_funding", "crypto_get_binance_perps_1h",
    "crypto_get_binance_perps_1h_all", "crypto_get_binance_perps_funding", "crypto_get_binance_spot_1d",
    "crypto_get_binance_spot_1h", "crypto_get_clean_spot", "crypto_get_coincodex", "crypto_get_coinmetrics",
    "crypto_get_expired_futures", "crypto_get_futures", "crypto_get_index", "crypto_get_lending_rates",
    "crypto_get_minute_perpetuals", "crypto_get_perp_rates", "crypto_get_rebalance_trades", "crypto_get_spot",
    "crypto_get_top_of_book_sample", "crypto_get_trades_sample",
    "equity_get_liquid_universe", "equity_get_liquid_universe_sectors", "equity_get_statarb_acquisitions",
    "equity_get_statarb_prices", "equity_get_statarb_spreads",
    "equity_get_statarb_liquid_acquisitions", "equity_get_statarb_liquid_prices", "equity_get_statarb_liquid_spreads",
    "fx_get_asset_list", "fx_get_daily_OHLC", "fx_get_hourly_OHLC", "fx_get_policy_rates",
    "macro_get_close_price_momo", "macro_get_earnings", "macro_get_expiring_futures", "macro_get_expiring_rp_futures",
    "macro_get_expiring_vx_futures", "macro_get_govt_bond_returns", "macro_get_historical_asset_class",
    "macro_get_historical_short_sale", "macro_get_nyse_holidays", "macro_get_rates", "macro_get_straddles_over_earnings",
    "macro_get_vix_vix3m"
  )
  reg <- rw_registry()
  missing <- setdiff(expected, reg$r_function)
  expect_equal(missing, character(0))
})

test_that("lookups by function and cell work", {
  row <- rw_registry_lookup_fn("macro_get_rates")
  expect_equal(row$namespace, "macro")
  expect_equal(row$dataset, "tbill")
  expect_equal(row$schema, "rates")
  expect_equal(row$legacy_object, "tbill_rates.csv")
  expect_equal(row$bucket, "macro_research_pod")
  expect_error(rw_registry_lookup_fn("not_a_function"), "no registry row")
  cell <- rw_registry_lookup_cell("equities", "statarb", "spreads")
  expect_equal(cell$legacy_object, "statarb/spreads.feather")
  expect_null(rw_registry_lookup_cell("equities", "nope", "x"))
})

test_that("legacy object names reverse-map, including templated ones", {
  hit <- rw_registry_lookup_object("EquityFactors", "statarb/spreads.feather")
  expect_equal(hit$row$dataset, "statarb")
  expect_null(hit$symbol)
  fx <- rw_registry_lookup_object("FX", "feather/Daily/EURUSD.feather")
  expect_equal(fx$row$schema, "ohlcv-1d")
  expect_equal(fx$symbol, "EURUSD")
  ib <- rw_registry_lookup_object("Macro", "ib_shortstock_2023.csv.gzip")
  expect_equal(ib$symbol, "2023")
  r1000 <- rw_registry_lookup_object("EquityFactors", "R1000_fundamentals_1d.feather")
  expect_equal(r1000$row$schema, "fundamentals-1d")
  expect_null(rw_registry_lookup_object("Crypto", "hyperliquid/hl_yolo_ohlcv_1d.csv"))
  expect_null(rw_registry_lookup_object("FX", "feather/Daily/"))
})

test_that("retired rows are marked and carry notes", {
  reg <- rw_registry()
  ftx <- reg[reg$r_function %in% c("crypto_get_spot", "crypto_get_futures", "crypto_get_perp_rates"), ]
  expect_true(all(ftx$status == "retired"))
  expect_equal(reg$replacement[reg$r_function %in% "crypto_get_perp_rates"], "crypto_get_binance_perps_funding")
  expect_equal(reg$status[reg$r_function %in% "macro_get_nyse_holidays"], "retired")
  expect_equal(reg$status[reg$r_function %in% "fx_get_asset_list"], "retired")
})

test_that("rw_resolve_object substitutes symbols and demands them when required", {
  pairs <- rw_registry_lookup_fn("fx_get_daily_OHLC")
  expect_equal(rw_resolve_object(pairs, "GBPUSD"), "feather/Daily/GBPUSD.feather")
  expect_error(rw_resolve_object(pairs), class = "rw_config_error")
  expect_equal(rw_resolve_object(rw_registry_lookup_fn("macro_get_rates")), "tbill_rates.csv")
})

test_that("pod metadata keeps the legacy shape", {
  pods <- rw_pods()
  expect_equal(names(pods), c("EquityFactors", "FX", "Crypto", "Macro", "TLAQ"))
  expect_equal(pods$Macro$bucket, "macro_research_pod")
  expect_equal(pods$Macro$prices, "main_asset_classes_daily_ohlc.csv")
  expect_equal(pods$Macro$essentials, "main_asset_classes_daily_ohlc.csv")
  expect_true("tbill_rates.csv" %in% pods$Macro$datasets)
  expect_false("bond_returns.csv" %in% pods$Macro$datasets)
  expect_true(is.na(pods$FX$datasets))
  expect_true(is.na(pods$FX$prices))
  expect_equal(pods$Crypto$prices, "coinmetrics.csv")
  expect_equal(pods$EquityFactors$prices, "R1000_ohlc_1d.feather")
  expect_equal(pods$TLAQ$bucket, "tlaq_public")
  expect_equal(pods$TLAQ$prices, "main_asset_classes_daily_ohlc.csv")
})

test_that("every bundled row ships its file and states the last date in the data", {
  reg <- rw_registry()
  bundled <- reg[reg$status == "bundled", ]
  expect_gt(nrow(bundled), 0)
  for (i in seq_len(nrow(bundled))) {
    expect_true(file.exists(rw_bundled_file(bundled$bucket[i], bundled$legacy_object[i])))
    expect_false(is.na(as.Date(bundled$asof[i])))
  }
  expect_true(all(is.na(reg$asof[reg$status != "bundled"])))
})
