test_that("catalog call returns the parsed body", {
  local_authed()
  body <- rw_api_datasets("macro")
  expect_true(isTRUE(body$success))
  expect_true("tbill" %in% vapply(body$datasets, function(d) d$dataset, ""))
})

test_that("a rejected key maps to rw_auth_error", {
  local_authed()
  expect_error(rw_api_datasets("macro", api_key = "wrong"), class = "rw_auth_error")
})

test_that("an unknown cell maps to rw_not_found_error", {
  local_authed()
  expect_error(rw_api_file("macro", "nope", "x"), class = "rw_not_found_error")
})

test_that("bandwidth 403 maps to rw_bandwidth_error with the limit parsed", {
  local_authed()
  fake_config(bandwidth_exceeded = 1)
  withr::defer(fake_reset())
  err <- tryCatch(rw_api_file("macro", "tbill", "rates"), rw_api_error = function(e) e)
  expect_s3_class(err, "rw_bandwidth_error")
  expect_equal(err$limit_gb, 20)
})

test_that("429 responses are retried and then succeed", {
  local_authed()
  fake_reset()
  fake_config(rate_limit_remaining = 2)
  body <- rw_api_datasets("macro")
  expect_true(isTRUE(body$success))
})

test_that("an HTML 500 body becomes rw_server_error once retries are exhausted", {
  local_authed()
  fake_config(html500_remaining = 10)
  withr::defer(fake_reset())
  err <- tryCatch(rw_api_datasets("macro"), rw_api_error = function(e) e)
  expect_s3_class(err, "rw_server_error")
  expect_equal(err$status, 500)
  expect_match(conditionMessage(err), "Server Error")
})

test_that("a connection failure becomes rw_api_error without a status", {
  local_authed()
  err <- tryCatch(rw_api_datasets("macro", base_url = "http://127.0.0.1:1"), rw_api_error = function(e) e)
  expect_s3_class(err, "rw_api_error")
  expect_null(err$status)
})

test_that("rw_api_file returns the data block with a numeric size", {
  local_authed()
  d <- rw_api_file("macro", "tbill", "rates")
  expect_equal(d$object, "tbill_rates.csv")
  expect_type(d$size, "double")
  expect_match(d$url, "^http")
})

test_that("rw_api_symbols returns a character vector", {
  local_authed()
  expect_equal(rw_api_symbols("fx", "pairs"), c("EURUSD", "GBPUSD"))
})

test_that("api_key is scrubbed from urls", {
  expect_equal(rw_scrub_url("https://x/y?dataset=a&api_key=secret123&z=1"), "https://x/y?dataset=a&api_key=***&z=1")
  expect_equal(rw_scrub_url("no key here"), "no key here")
})

test_that("mint pacing sleeps only once the window is full", {
  rw_reset_state()
  withr::defer(rw_reset_state())
  slept <- 0
  fake_sleep <- function(s) slept <<- slept + s
  for (i in 1:35) rw_pace_mint(limit = 35L, window = 60, now = 1000 + i, sleep = fake_sleep)
  expect_equal(slept, 0)
  rw_pace_mint(limit = 35L, window = 60, now = 1036, sleep = fake_sleep)
  expect_equal(slept, 25)
  rw_pace_mint(limit = 35L, window = 60, now = 2000, sleep = fake_sleep)
  expect_equal(slept, 25)
})
