test_that("equity getters read their cells and keep columns", {
  local_authed()
  local_fresh_cache()
  spreads <- equity_get_statarb_spreads()
  expect_true(all(c("date", "stock1", "stock2", "alpha") %in% names(spreads)))
  lu <- equity_get_liquid_universe()
  expect_s3_class(lu$date, "Date")
  expect_true("closeadj" %in% names(lu))
})

test_that("statarb prices and liquid universe prices no longer collide on disk", {
  local_authed()
  local_fresh_cache()
  expect_null(formals(equity_get_liquid_universe)$path)
  p_statarb <- rw_cache_paths("equity_factors_research_pod", "statarb/prices.feather")$file
  p_liquid <- rw_cache_paths("equity_factors_research_pod", "equity_factors/prices.feather")$file
  expect_false(identical(p_statarb, p_liquid))
})

test_that("R1000 files are reachable through load_lab_object", {
  local_authed()
  local_fresh_cache()
  r1000 <- load_lab_object("EquityFactors", "R1000_ohlc_1d.feather")
  expect_true(all(c("dividends", "splits") %in% names(r1000)))
})
