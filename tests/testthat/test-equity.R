test_that("equity getters read their cells and keep columns", {
  local_authed()
  local_fresh_cache()
  spreads <- equity_get_statarb_spreads()
  expect_true(all(c("date", "stock1", "stock2", "alpha") %in% names(spreads)))
  lu <- equity_get_liquid_universe()
  expect_s3_class(lu$date, "Date")
  expect_true("closeadj" %in% names(lu))
})

test_that("liquid stat arb getters read their own cells, distinct from the main sleeve", {
  local_authed()
  local_fresh_cache()
  expect_equal(unique(equity_get_statarb_liquid_spreads()$stock1), "C")
  expect_equal(unique(equity_get_statarb_spreads()$stock1), "A")
  expect_equal(unique(equity_get_statarb_liquid_prices()$ticker), "C")
  expect_equal(equity_get_statarb_liquid_acquisitions()$acquirer, "C")
  dest <- withr::local_tempdir()
  capture.output(liq <- load_lab_object("EquityFactors", "statarb_liquid/spreads.feather", path = dest))
  expect_equal(unique(liq$stock1), "C")
  expect_null(formals(equity_get_statarb_liquid_spreads)$path)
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
  r1000 <- load_lab_object("EquityFactors", "R1000_ohlc_1d.feather", path = withr::local_tempdir())
  expect_true(all(c("dividends", "splits") %in% names(r1000)))
})
