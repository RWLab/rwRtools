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

test_that("the key is scrubbed from a connection failure message", {
  local_authed()
  err <- tryCatch(rw_api_datasets("macro", base_url = "http://127.0.0.1:1"), rw_api_error = function(e) e)
  expect_false(grepl(FAKE_KEY, conditionMessage(err), fixed = TRUE))
})

test_that("server response text is scrubbed of api_key", {
  resp <- httr2::response(
    status_code = 500L, headers = list("Content-Type" = "text/plain"),
    body = charToRaw("upstream failed for https://api.test/v1/x?dataset=a&api_key=SECRET123&schema=b")
  )
  err <- rw_map_api_error(resp)
  expect_s3_class(err, "rw_server_error")
  expect_false(grepl("SECRET123", conditionMessage(err), fixed = TRUE))
  expect_match(conditionMessage(err), "api_key=***", fixed = TRUE)

  resp <- httr2::response(
    status_code = 500L, headers = list("Content-Type" = "application/json"),
    body = charToRaw('{"success": false, "message": "bad request to /v1/x?api_key=SECRET123"}')
  )
  err <- rw_map_api_error(resp)
  expect_false(grepl("SECRET123", conditionMessage(err), fixed = TRUE))
  expect_match(conditionMessage(err), "api_key=***", fixed = TRUE)
})

test_that("Retry-After is honoured, capped and tolerant of bad values", {
  mk <- function(v) httr2::response(status_code = 429L, headers = if (is.null(v)) list() else list("Retry-After" = v))
  expect_equal(rw_retry_after(mk("3")), 3)
  expect_equal(rw_retry_after(mk("120")), 30)
  expect_equal(rw_retry_after(mk("-5")), 0)
  expect_true(is.na(rw_retry_after(mk("Wed, 21 Oct 2015 07:28:00 GMT"))))
  expect_true(is.na(rw_retry_after(mk(NULL))))
})

test_that("backoff is jittered within its exponential bound and capped", {
  d1 <- replicate(20, rw_retry_backoff(1, base = 0.5, cap = 30))
  expect_true(all(d1 >= 0 & d1 <= 0.5))
  d10 <- replicate(20, rw_retry_backoff(10, base = 0.5, cap = 30))
  expect_true(all(d10 >= 0 & d10 <= 30))
})

test_that("retries stop at max_tries", {
  local_authed()
  withr::local_envvar(RW_RETRY_MAX_TRIES = "2")
  withr::defer(fake_reset())
  fake_reset()
  fake_config(rate_limit_remaining = 3)
  expect_error(rw_api_datasets("macro"), class = "rw_rate_limit_error")
  fake_reset()
  fake_config(rate_limit_remaining = 1)
  expect_true(isTRUE(rw_api_datasets("macro")$success))
})
