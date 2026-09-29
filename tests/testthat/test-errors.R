test_that("api conditions map HTTP status to classes", {
  expect_s3_class(rw_api_condition(401, "Invalid token!"), "rw_auth_error")
  bw <- rw_api_condition(403, "Bandwidth limit of 20 GB would be exceeded by issuing this signed URL.")
  expect_s3_class(bw, "rw_bandwidth_error")
  expect_equal(bw$limit_gb, 20)
  expect_s3_class(rw_api_condition(403, "no access to this pod"), "rw_forbidden_error")
  expect_s3_class(rw_api_condition(404, "not found"), "rw_not_found_error")
  rl <- rw_api_condition(429, "ratelimit exceeded", retry_after = 3)
  expect_s3_class(rl, "rw_rate_limit_error")
  expect_equal(rl$retry_after, 3)
  expect_s3_class(rw_api_condition(503, "down"), "rw_server_error")
  expect_s3_class(rw_api_condition(NULL, "transport error"), "rw_api_error")
})

test_that("every api condition carries the shared classes and fields", {
  e <- rw_api_condition(404, "nope", request_id = "rw-123")
  expect_true(all(c("rw_api_error", "rw_error", "error", "condition") %in% class(e)))
  expect_equal(e$status, 404)
  expect_equal(e$request_id, "rw-123")
  expect_match(conditionMessage(e), "HTTP 404")
  expect_match(conditionMessage(e), "request_id=rw-123")
})

test_that("rw_abort raises a classed error", {
  expect_error(rw_abort("rw_config_error", "bad config"), class = "rw_config_error")
  expect_error(rw_abort("rw_config_error", "bad config"), class = "rw_error")
  expect_error(rw_config_error("bad config"), "bad config", class = "rw_config_error")
})

test_that("retired conditions name the function, object and replacement", {
  e <- rw_retired_condition("crypto_get_perp_rates", "ftx_perpetual_funding_rates.feather",
                            note = "FTX defunct", replacement = "crypto_get_binance_perps_funding")
  expect_s3_class(e, "rw_dataset_retired")
  expect_match(conditionMessage(e), "crypto_get_perp_rates\\(\\) is retired")
  expect_match(conditionMessage(e), "FTX defunct")
  expect_match(conditionMessage(e), "crypto_get_binance_perps_funding\\(\\) instead")
  e2 <- rw_retired_condition(NA_character_, "hyperliquid/x.csv", note = "no such object")
  expect_match(conditionMessage(e2), "^'hyperliquid/x.csv' is no longer hosted")
})
