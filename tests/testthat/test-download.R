mint_tbill <- function() rw_api_file("macro", "tbill", "rates")

test_that("a signed url streams to the part file with the advertised size", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  signed <- mint_tbill()
  part <- file.path(rw_cache_dir(), "x", "tbill_rates.csv.part")
  written <- rw_download_to_part(signed$url, part, expected_size = signed$size)
  expect_equal(written, signed$size)
  expect_equal(file.size(part), signed$size)
  expect_equal(fake_state()$downloads, 1)
})

test_that("a rejected signed url raises rw_signed_url_expired and removes the part", {
  local_authed()
  local_fresh_cache()
  signed <- mint_tbill()
  fake_config(cdn_fail_remaining = 1, cdn_fail_status = 403)
  withr::defer(fake_reset())
  part <- file.path(rw_cache_dir(), "tbill_rates.csv.part")
  expect_error(rw_download_to_part(signed$url, part, expected_size = signed$size), class = "rw_signed_url_expired")
  expect_false(file.exists(part))
})

test_that("a 410 also counts as expired and a 404 is a plain api error", {
  local_authed()
  local_fresh_cache()
  signed <- mint_tbill()
  fake_config(cdn_fail_remaining = 1, cdn_fail_status = 410)
  withr::defer(fake_reset())
  part <- file.path(rw_cache_dir(), "p.part")
  expect_error(rw_download_to_part(signed$url, part), class = "rw_signed_url_expired")
  err <- tryCatch(rw_download_to_part(sub("tbill_rates.csv", "missing.csv", signed$url), part), rw_api_error = function(e) e)
  expect_s3_class(err, "rw_api_error")
  expect_false(inherits(err, "rw_signed_url_expired"))
  expect_equal(err$status, 404)
})

test_that("a truncated download is refused with both byte counts in the message", {
  local_authed()
  local_fresh_cache()
  signed <- mint_tbill()
  part <- file.path(rw_cache_dir(), "t.part")
  err <- tryCatch(rw_download_to_part(signed$url, part, expected_size = signed$size + 100), rw_api_error = function(e) e)
  expect_s3_class(err, "rw_api_error")
  expect_match(conditionMessage(err), as.character(signed$size))
  expect_match(conditionMessage(err), as.character(signed$size + 100))
  expect_false(file.exists(part))
})

test_that("many downloads run and report per item", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  eur <- rw_api_file("fx", "pairs", "ohlcv-1d", "EURUSD")
  gbp <- rw_api_file("fx", "pairs", "ohlcv-1d", "GBPUSD")
  parts <- file.path(rw_cache_dir(), c("eur.part", "gbp.part"))
  res <- rw_download_many(c(eur$url, gbp$url), parts, c(eur$size, gbp$size), concurrency = 1)
  expect_true(res[[1]]$ok)
  expect_true(res[[2]]$ok)
  expect_equal(file.size(parts), c(eur$size, gbp$size))
})

test_that("a failing item in a batch is reported without failing the others", {
  local_authed()
  local_fresh_cache()
  eur <- rw_api_file("fx", "pairs", "ohlcv-1d", "EURUSD")
  gbp <- rw_api_file("fx", "pairs", "ohlcv-1d", "GBPUSD")
  fake_config(cdn_fail_remaining = 1, cdn_fail_status = 403)
  withr::defer(fake_reset())
  parts <- file.path(rw_cache_dir(), c("eur.part", "gbp.part"))
  res <- rw_download_many(c(eur$url, gbp$url), parts, c(eur$size, gbp$size), concurrency = 1)
  statuses <- vapply(res, function(r) r$status, numeric(1))
  expect_true(403 %in% statuses)
  expect_equal(sum(vapply(res, function(r) r$ok, logical(1))), 1)
  failed <- which(!vapply(res, function(r) r$ok, logical(1)))
  expect_false(file.exists(parts[failed]))
})

test_that("chunked fan-out keeps order and per-item results when n > concurrency > 1", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  cells <- list(rw_api_file("fx", "pairs", "ohlcv-1d", "EURUSD"),
                rw_api_file("fx", "pairs", "ohlcv-1d", "GBPUSD"),
                rw_api_file("fx", "pairs", "ohlcv-1h", "EURUSD"))
  urls <- vapply(cells, function(x) x$url, character(1))
  sizes <- vapply(cells, function(x) as.numeric(x$size), numeric(1))
  parts <- file.path(rw_cache_dir(), c("a.part", "b.part", "c.part"))
  res <- rw_download_many(urls, parts, sizes, concurrency = 2)
  expect_length(res, 3)
  expect_true(all(vapply(res, function(r) r$ok, logical(1))))
  expect_equal(file.size(parts), sizes)
})

test_that("one failure in a multi-item chunk leaves the others intact", {
  local_authed()
  local_fresh_cache()
  cells <- list(rw_api_file("fx", "pairs", "ohlcv-1d", "EURUSD"),
                rw_api_file("fx", "pairs", "ohlcv-1d", "GBPUSD"),
                rw_api_file("fx", "pairs", "ohlcv-1h", "EURUSD"))
  urls <- vapply(cells, function(x) x$url, character(1))
  sizes <- vapply(cells, function(x) as.numeric(x$size), numeric(1))
  fake_config(cdn_fail_remaining = 1, cdn_fail_status = 403)
  withr::defer(fake_reset())
  parts <- file.path(rw_cache_dir(), c("a.part", "b.part", "c.part"))
  res <- rw_download_many(urls, parts, sizes, concurrency = 2)
  ok <- vapply(res, function(r) r$ok, logical(1))
  expect_equal(sum(!ok), 1)
  expect_equal(res[[which(!ok)]]$status, 403)
  expect_false(file.exists(parts[!ok]))
  expect_equal(file.size(parts[ok]), sizes[ok])
})

test_that("rw_parse_content_length accepts only positive numbers", {
  expect_true(is.na(rw_parse_content_length(NULL)))
  expect_true(is.na(rw_parse_content_length("")))
  expect_true(is.na(rw_parse_content_length("abc")))
  expect_true(is.na(rw_parse_content_length("0")))
  expect_true(is.na(rw_parse_content_length("-3")))
  expect_equal(rw_parse_content_length("1234"), 1234)
})

test_that("head size returns the Content-Length, and NA when it is missing or zero", {
  head_resp <- function(headers) function(...) httr2::response(status_code = 200L, headers = headers)
  url <- "https://cdn.example.test/tlaq_public/x.csv"
  testthat::local_mocked_bindings(req_perform = head_resp(list("Content-Length" = "208")), .package = "httr2")
  expect_equal(rw_head_size(url), 208)
  testthat::local_mocked_bindings(req_perform = head_resp(list("Content-Length" = "0")), .package = "httr2")
  expect_true(is.na(rw_head_size(url)))
  testthat::local_mocked_bindings(req_perform = head_resp(list()), .package = "httr2")
  expect_true(is.na(rw_head_size(url)))
})

test_that("head size against the fake public bucket: unknown length is NA, missing object is NA", {
  base <- rw_public_base_url()
  # webfakes always answers HEAD with Content-Length 0, which counts as unknown
  expect_true(is.na(rw_head_size(paste0(base, "/tlaq_public/main_asset_classes_daily_ohlc.csv"))))
  expect_true(is.na(rw_head_size(paste0(base, "/tlaq_public/nope.csv"))))
})

test_that("a fan-out error string is scrubbed of api_key", {
  local_authed()
  local_fresh_cache()
  url <- paste0("http://127.0.0.1:1/x.csv?api_key=SECRETKEY123")
  parts <- file.path(rw_cache_dir(), "s.part")
  res <- rw_download_many(url, parts, NA_real_, concurrency = 1)
  expect_false(res[[1]]$ok)
  expect_false(grepl("SECRETKEY123", res[[1]]$error))
})
