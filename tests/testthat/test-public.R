test_that("rw_get fetches and reads a registered cell", {
  local_authed()
  local_fresh_cache()
  df <- rw_get("macro", "tbill", "rates")
  expect_s3_class(df, "data.frame")
  expect_true(all(c("date", "series", "value") %in% names(df)))
  eur <- rw_get("fx", "pairs", "ohlcv-1d", symbol = "EURUSD")
  expect_equal(nrow(eur), 5)
})

test_that("rw_get rejects unknown cells with a helpful message", {
  local_authed()
  err <- tryCatch(rw_get("macro", "nope", "x"), rw_config_error = function(e) e)
  expect_s3_class(err, "rw_config_error")
  expect_match(conditionMessage(err), "rw_datasets")
})

test_that("rw_datasets returns the live catalog as a tibble", {
  local_authed()
  cat <- rw_datasets("fx")
  expect_true(all(c("dataset", "schema", "format", "requires_symbol") %in% names(cat)))
  expect_true(any(cat$dataset == "pairs" & cat$schema == "ohlcv-1d" & cat$requires_symbol))
})
