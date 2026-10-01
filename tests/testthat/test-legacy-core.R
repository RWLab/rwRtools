test_that("get_pod_meta and list_pods keep their legacy shape", {
  expect_equal(list_pods(), c("EquityFactors", "FX", "Crypto", "Macro", "TLAQ"))
  m <- get_pod_meta("Macro")
  expect_equal(names(m), c("bucket", "datasets", "essentials", "prices"))
  expect_equal(m$bucket, "macro_research_pod")
  expect_equal(m$prices, "main_asset_classes_daily_ohlc.csv")
  expect_true(is.list(get_pod_meta()) && "FX" %in% names(get_pod_meta()))
  expect_error(get_pod_meta("Nope"), "pod not found")
})

test_that("transfer_lab_object places the file at path/basename and returns TRUE", {
  local_authed()
  local_fresh_cache()
  dest <- withr::local_tempdir()
  expect_output(ok <- transfer_lab_object(pod = "EquityFactors", object = "statarb/spreads.feather", path = dest), "transferred")
  expect_true(ok)
  expect_true(file.exists(file.path(dest, "spreads.feather")))
  expect_output(transfer_lab_object(pod = "EquityFactors", object = "statarb/spreads.feather", path = dest), "cached")
})

test_that("force re-downloads even when the cache is fresh", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  dest <- withr::local_tempdir()
  capture.output(transfer_lab_object("Macro", "tbill_rates.csv", path = dest))
  capture.output(transfer_lab_object("Macro", "tbill_rates.csv", path = dest, force = TRUE))
  expect_equal(fake_state()$mints, 2)
})

test_that("load_lab_object reads by the cell's format, including templated names", {
  local_authed()
  local_fresh_cache()
  dest <- withr::local_tempdir()
  spreads <- load_lab_object("EquityFactors", "statarb/spreads.feather", path = dest)
  expect_true("alpha" %in% names(spreads))
  expect_true(file.exists(file.path(dest, "spreads.feather")))
  shorts <- load_lab_object("Macro", "ib_shortstock_2023.csv.gzip", path = dest)
  expect_equal(nrow(shorts), 5)
  eur <- load_lab_object("FX", "feather/Daily/EURUSD.feather", path = dest)
  expect_equal(nrow(eur), 5)
  expect_true(file.exists(file.path(dest, "EURUSD.feather")))
})

test_that("unknown or retired objects raise rw_dataset_retired naming the object", {
  local_authed()
  err <- tryCatch(load_lab_object("Crypto", "hyperliquid/hl_yolo_ohlcv_1d.csv"), rw_dataset_retired = function(e) e)
  expect_match(conditionMessage(err), "hyperliquid/hl_yolo_ohlcv_1d.csv")
  expect_error(transfer_lab_object("Macro", "bond_returns.csv"), class = "rw_dataset_retired")
})

test_that("quicksetup for Macro assigns a Date-typed prices global and writes the file to path", {
  skip_if_not(exists("macro_get_historical_asset_class") && identical(names(formals(macro_get_historical_asset_class))[1], "path") &&
                is.null(formals(macro_get_historical_asset_class)$path), "needs Task 10")
  local_authed()
  local_fresh_cache()
  dest <- withr::local_tempdir()
  withr::defer(if (exists("prices", envir = globalenv())) rm("prices", envir = globalenv()))
  capture.output(quicksetup(pod = "Macro", path = dest))
  expect_true(exists("prices", envir = globalenv()))
  prices <- get("prices", envir = globalenv())
  expect_s3_class(prices$date, "Date")
  expect_true(all(c("ticker", "close") %in% names(prices)))
  expect_true(file.exists(file.path(dest, "main_asset_classes_daily_ohlc.csv")))
})

test_that("quicksetup for EquityFactors reads the R1000 feather", {
  local_authed()
  local_fresh_cache()
  dest <- withr::local_tempdir()
  withr::defer(if (exists("prices", envir = globalenv())) rm("prices", envir = globalenv()))
  capture.output(quicksetup(pod = "EquityFactors", path = dest))
  prices <- get("prices", envir = globalenv())
  expect_s3_class(prices$date, "Date")
  expect_true("dividends" %in% names(prices))
  expect_true(file.exists(file.path(dest, "R1000_ohlc_1d.feather")))
})

test_that("quicksetup for TLAQ works with no api key", {
  rw_reset_state()
  withr::defer(rw_reset_state())
  withr::local_envvar(RW_API_KEY = "", RWPYTOOLS_API_KEY = "")
  local_fresh_cache()
  dest <- withr::local_tempdir()
  withr::defer(if (exists("prices", envir = globalenv())) rm("prices", envir = globalenv()))
  capture.output(quicksetup(pod = "TLAQ", path = dest))
  prices <- get("prices", envir = globalenv())
  expect_s3_class(prices$date, "Date")
  expect_false(isTRUE(the$authenticated))
})

test_that("quicksetup for FX explains it is not bulk-loadable", {
  expect_output(quicksetup(pod = "FX"), "not compatible")
})
