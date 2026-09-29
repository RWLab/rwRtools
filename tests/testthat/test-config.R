test_that("settings resolve environment variables over defaults", {
  withr::local_envvar(RW_API_BASE_URL = "https://example.test", RW_CACHE_TTL = "6", RW_CACHE_DIR = "C:/tmp/rw-cache-test")
  withr::local_options(rwRtools.cache_ttl = NULL)
  rw_reset_state()
  expect_equal(rw_base_url(), "https://example.test")
  expect_equal(rw_cache_ttl_hours(), 6)
  expect_equal(rw_cache_dir(), "C:/tmp/rw-cache-test")
})

test_that("defaults apply when environment variables are empty", {
  withr::local_envvar(RW_API_BASE_URL = "", RW_CACHE_TTL = "", RW_CACHE_MAX_BYTES = "", RW_DOWNLOAD_CONCURRENCY = "")
  withr::local_options(rwRtools.cache_ttl = NULL)
  rw_reset_state()
  expect_equal(rw_base_url(), "https://api.robotwealth.com")
  expect_equal(rw_cache_ttl_hours(), 24)
  expect_equal(rw_cache_max_bytes(), 10 * 1024^3)
  expect_equal(rw_download_concurrency(), 8L)
})

test_that("the cache ttl option beats the environment variable", {
  withr::local_envvar(RW_CACHE_TTL = "6")
  withr::local_options(rwRtools.cache_ttl = 1)
  expect_equal(rw_cache_ttl_hours(), 1)
})

test_that("a non-numeric cache ttl is a configuration error", {
  withr::local_envvar(RW_CACHE_TTL = "abc")
  withr::local_options(rwRtools.cache_ttl = NULL)
  expect_error(rw_cache_ttl_hours(), class = "rw_config_error")
})

test_that("session state base url wins over the environment", {
  withr::local_envvar(RW_API_BASE_URL = "https://env.test")
  rw_reset_state()
  withr::defer(rw_reset_state())
  the$base_url <- "https://state.test"
  expect_equal(rw_base_url(), "https://state.test")
})

test_that("rw_mask_key hides everything but the ends", {
  expect_equal(rw_mask_key("abcdefgh"), "ab...gh")
  expect_equal(rw_mask_key("abc"), "***")
  expect_equal(rw_mask_key(""), "***")
  expect_equal(rw_mask_key(NULL), "***")
})

test_that("rw_user_agent names the package and version", {
  expect_match(rw_user_agent(), "^rwRtools/[0-9.]+$")
})
