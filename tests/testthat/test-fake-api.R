test_that("the fake answers the catalog route and rejects a bad key", {
  ok <- httr2::request(fake_url("/v1/macro/datasets")) %>% httr2::req_url_query(api_key = FAKE_KEY) %>% httr2::req_perform()
  body <- httr2::resp_body_json(ok)
  expect_true(body$success)
  expect_true("tbill" %in% vapply(body$datasets, function(d) d$dataset, ""))

  bad <- httr2::request(fake_url("/v1/macro/datasets")) %>% httr2::req_url_query(api_key = "nope") %>%
    httr2::req_error(is_error = function(r) FALSE) %>% httr2::req_perform()
  expect_equal(httr2::resp_status(bad), 401)
})

test_that("the fake mints a url whose bytes match the advertised size", {
  fake_reset()
  minted <- httr2::request(fake_url("/v1/macro/file")) %>%
    httr2::req_url_query(api_key = FAKE_KEY, dataset = "tbill", schema = "rates") %>% httr2::req_perform()
  data <- httr2::resp_body_json(minted)$data
  expect_equal(data$object, "tbill_rates.csv")
  expect_equal(fake_state()$mints, 1)
  bytes <- httr2::request(data$url) %>% httr2::req_perform() %>% httr2::resp_body_raw()
  expect_equal(length(bytes), data$size)
})

test_that("the fake lists symbols and serves the public bucket", {
  syms <- httr2::request(fake_url("/v1/fx/symbols")) %>%
    httr2::req_url_query(api_key = FAKE_KEY, dataset = "pairs") %>% httr2::req_perform() %>% httr2::resp_body_json()
  expect_equal(unlist(syms$symbols), c("EURUSD", "GBPUSD"))
  ib <- httr2::request(fake_url("/v1/macro/symbols")) %>%
    httr2::req_url_query(api_key = FAKE_KEY, dataset = "ib.shortstock") %>% httr2::req_perform() %>% httr2::resp_body_json()
  expect_equal(unlist(ib$symbols), "2023")
  pub <- httr2::request(fake_url("/public/tlaq_public/main_asset_classes_daily_ohlc.csv")) %>% httr2::req_perform()
  expect_equal(httr2::resp_status(pub), 200)
})
