# rwRtools 1.0 API-Key Auth and CDN Downloads Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Replace rwRtools' GCS OAuth transport with Robot Wealth API keys and rw-api signed-URL downloads behind an on-disk cache, keeping every existing exported function and legacy object name working unchanged.

**Architecture:** New internal layers (config, errors, http, registry, cache, download, auth, fetch) sit under the existing public surface. A static registry tibble maps every R function and legacy GCS object name to an rw-api `(namespace, dataset, schema)` cell, and every getter becomes a thin wrapper over one `rw_fetch()` that checks the cache, mints a signed URL, streams to a `.part` file, commits atomically and materialises into a caller-supplied `path`. Tests run against a local webfakes stand-in for rw-api and the CDN.

**Tech Stack:** R package (roxygen2, testthat 3e, devtools), httr2, curl, jsonlite, rappdirs, askpass, arrow, readr, dplyr; webfakes and withr for tests.

**Spec:** `docs/superpowers/specs/2026-09-29-api-key-auth-cdn-downloads-design.md`

## Global Constraints

- Branch: all work on `feature/api-key-auth`. Never commit to `master` in this plan.
- Version: `DESCRIPTION` `Version: 1.0.0`.
- Every existing exported function keeps its name and argument names. The only default that changes is getters' `path` from a per-pod folder to `NULL`. `quicksetup()`, `transfer_lab_object()`, `load_lab_object()` keep `path = "."`.
- Returned column names, casing and types are unchanged from the current getters.
- `NAMESPACE` imports only `%>%`. All other calls are fully qualified (`dplyr::mutate`, `readr::read_csv`, ...). Package code uses `%>%`, never the native pipe.
- Cache layout is `<cache_dir>/<bucket>/<object>` plus `<object>.meta.json` with keys `schema_version` (1), `bucket`, `object`, `size`, `fetched_at`, identical to rwPyTools.
- Freshness window default 24 hours from `RW_CACHE_TTL` or `options(rwRtools.cache_ttl = )`. `force_update = TRUE` reuses a fresh cached file; `force_update = FALSE` reuses any cached file; window 0 always downloads.
- Mint pacing: at most 35 `/file` calls per rolling 60 seconds.
- API key never appears in messages, errors, or logs; `api_key=` is scrubbed from any URL in text.
- Removed dependencies: gargle, googleAuthR, googleCloudStorageR, httr, R.utils, zoo, TTR, doParallel. Added: httr2, curl, jsonlite, rappdirs, askpass, tidyr (already used with `::` by `fx_total_return_index()` but never declared), utils, stats.
- R is not on PATH in this shell. Every command below uses `RSCRIPT="/c/Program Files/R/R-4.5.2/bin/Rscript.exe"` and runs from the package root `C:/Users/USER/Documents/RobotWealth/projects/RWLab/rwRtools`.
- Run tests with `"$RSCRIPT" -e 'devtools::test(filter = "<name>")'` where `<name>` matches `tests/testthat/test-<name>.R`. Keep each `-e` argument on one line; multi-line `-e` arguments break on Windows.
- Commit after every task with the message given, ending with the trailer `Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>`.
- Feather and parquet reads go through `rw_read_feather()` / `rw_read_parquet()` in `R/feather_io.R` only.

## Review Focus

1. A `path` argument naming a directory that does not exist yet, including nested ones like `data/fx`, must be created rather than error. Pinned in Task 5 (`rw_cache_materialise` nested-dir test).
2. A cache directory where the sidecar exists but the object file was deleted, or the reverse, must count as a miss and re-download, never crash. Pinned in Task 5 (orphan tests).
3. A CDN response shorter than the advertised size must leave no cache entry and raise a clear error naming both byte counts. Pinned in Task 6 (truncated download test).
4. A key read from a file or environment variable with surrounding whitespace or a trailing newline must be trimmed before use. Pinned in Task 7 (whitespace key test).
5. `RW_CACHE_TTL` set to a non-numeric string must raise a configuration error rather than silently disabling the cache through `NA` comparisons. Pinned in Task 1 (non-numeric TTL test).

---

### Task 1: Package scaffolding, configuration and error classes

**Files:**
- Modify: `DESCRIPTION`
- Modify: `tests/testthat.R`
- Create: `R/rw_config.R`
- Create: `R/rw_errors.R`
- Create: `tests/testthat/test-config.R`
- Create: `tests/testthat/test-errors.R`

**Interfaces:**
- Produces: `the` (package state environment); `rw_or(x, y)`; `rw_env(var, default, coerce)`; `rw_base_url()`, `rw_default_base_url()`, `rw_public_base_url()`, `rw_cache_dir()`, `rw_config_dir()`, `rw_cache_ttl_hours()`, `rw_cache_max_bytes()`, `rw_download_concurrency()`, `rw_request_timeout()`, `rw_retry_max_tries()`, `rw_retry_backoff_base()`, `rw_retry_backoff_cap()`, `rw_user_agent()`, `rw_mask_key(key)`, `rw_reset_state()`.
- Produces: `rw_condition(class, message, ...)`, `rw_abort(class, message, ...)`, `rw_config_error(message)`, `rw_api_condition(status, message, request_id = NULL, retry_after = NULL)` returning a condition with classes per status (401 `rw_auth_error`, 403 `rw_forbidden_error` or `rw_bandwidth_error` with `limit_gb`, 404 `rw_not_found_error`, 429 `rw_rate_limit_error`, 5xx `rw_server_error`, all also `rw_api_error`), `rw_retired_condition(fn, object, note = NULL, replacement = NULL)` with class `rw_dataset_retired`. Every condition also carries classes `rw_error`, `error`, `condition`.

- [ ] **Step 1: Install the test-only dependency**

Run: `"$RSCRIPT" -e 'install.packages("webfakes", repos = "https://cloud.r-project.org")'`
Expected: ends with `package 'webfakes' successfully unpacked and MD5 sums checked` (or "already installed").

- [ ] **Step 2: Rewrite DESCRIPTION**

Replace the whole file with:

```
Package: rwRtools
Title: R Tools For Working In The Lab
Version: 1.0.0
Authors@R: 
    person(given = "Kris", family = "Longmore", role = c("aut", "cre"), email = "kris@robotwealth.com")
Description: The Lab is Robot Wealth's hub for community-driven research and collaboration. rwRtools makes it easy to access The Lab's datasets and get started with quantitative research.
License: MIT + file LICENSE
Encoding: UTF-8
Roxygen: list(markdown = TRUE)
RoxygenNote: 7.3.3
Depends:
    R (>= 4.1)
Imports: 
    arrow,
    askpass,
    curl,
    dplyr,
    glue,
    httr2,
    jsonlite,
    lubridate,
    magrittr,
    purrr,
    rappdirs,
    readr,
    stats,
    stringr,
    tidyr,
    utils
Suggests: 
    testthat (>= 3.0.0),
    webfakes,
    withr
Config/testthat/edition: 3
```

`LazyData: true` is dropped because the package has no `data/` directory and R CMD check warns about it.

- [ ] **Step 3: Enable the test runner**

Replace `tests/testthat.R` with:

```r
library(testthat)
library(rwRtools)

test_check("rwRtools")
```

- [ ] **Step 4: Write the failing config tests**

Create `tests/testthat/test-config.R`:

```r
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
```

- [ ] **Step 5: Write the failing error tests**

Create `tests/testthat/test-errors.R`:

```r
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
```

- [ ] **Step 6: Run the tests to verify they fail**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "config|errors")'`
Expected: failures with `could not find function "rw_reset_state"` and `could not find function "rw_api_condition"`.

- [ ] **Step 7: Create R/rw_config.R**

```r
# Package state and configuration resolution.
#
# Precedence everywhere is: function argument, then environment variable,
# then default. `the` holds per-session state: the API key and base URL set
# by rwlab_data_auth(), recent mint timestamps for rate-limit pacing, and the
# lazily built registry.

the <- new.env(parent = emptyenv())

rw_or <- function(x, y) if (is.null(x)) y else x

rw_env <- function(var, default, coerce = identity) {
  value <- Sys.getenv(var, unset = "")
  if (!nzchar(value)) return(default)
  coerce(value)
}

rw_num_env <- function(var, default) {
  value <- rw_env(var, default, function(x) suppressWarnings(as.numeric(x)))
  if (is.na(value)) rw_config_error(paste0(var, " must be a number; got '", Sys.getenv(var), "'."))
  value
}

rw_default_base_url <- function() "https://api.robotwealth.com"

rw_base_url <- function() {
  rw_or(the$base_url, rw_env("RW_API_BASE_URL", rw_default_base_url()))
}

rw_public_base_url <- function() {
  rw_env("RW_PUBLIC_BASE_URL", "https://storage.googleapis.com")
}

rw_cache_dir <- function() {
  rw_env("RW_CACHE_DIR", rappdirs::user_cache_dir("rwRtools", "robotwealth"))
}

rw_config_dir <- function() {
  rw_env("RW_CONFIG_DIR", rappdirs::user_config_dir("rwRtools", "robotwealth"))
}

rw_cache_ttl_hours <- function() {
  opt <- getOption("rwRtools.cache_ttl")
  if (!is.null(opt)) {
    value <- suppressWarnings(as.numeric(opt))
    if (is.na(value)) rw_config_error("options(rwRtools.cache_ttl) must be a number of hours.")
    return(value)
  }
  rw_num_env("RW_CACHE_TTL", 24)
}

rw_cache_max_bytes <- function() rw_num_env("RW_CACHE_MAX_BYTES", 10 * 1024^3)

rw_download_concurrency <- function() as.integer(rw_num_env("RW_DOWNLOAD_CONCURRENCY", 8))

rw_request_timeout <- function() rw_num_env("RW_REQUEST_TIMEOUT", 30)

rw_retry_max_tries <- function() as.integer(rw_num_env("RW_RETRY_MAX_TRIES", 4))

rw_retry_backoff_base <- function() rw_num_env("RW_RETRY_BACKOFF_BASE", 0.5)

rw_retry_backoff_cap <- function() 30

rw_user_agent <- function() {
  paste0("rwRtools/", as.character(utils::packageVersion("rwRtools")))
}

rw_mask_key <- function(key) {
  if (is.null(key) || length(key) != 1 || is.na(key) || nchar(key) <= 4) return("***")
  paste0(substr(key, 1, 2), "...", substr(key, nchar(key) - 1, nchar(key)))
}

rw_reset_state <- function() {
  rm(list = ls(the, all.names = TRUE), envir = the)
  invisible(NULL)
}
```

- [ ] **Step 8: Create R/rw_errors.R**

```r
# Condition constructors. Every error this package raises inherits from
# `rw_error`; API failures also inherit from `rw_api_error` plus one class
# per HTTP status so callers can handle them selectively.

rw_condition <- function(class, message, ..., call = NULL) {
  structure(
    class = unique(c(class, "rw_error", "error", "condition")),
    list(message = message, call = call, ...)
  )
}

rw_abort <- function(class, message, ...) {
  stop(rw_condition(class, message, ...))
}

rw_config_error <- function(message) rw_abort("rw_config_error", message)

rw_api_error_class <- function(status, message) {
  if (is.null(status) || is.na(status)) return("rw_api_error")
  if (status == 401) return(c("rw_auth_error", "rw_api_error"))
  if (status == 403) {
    if (grepl("bandwidth", message, ignore.case = TRUE)) return(c("rw_bandwidth_error", "rw_api_error"))
    return(c("rw_forbidden_error", "rw_api_error"))
  }
  if (status == 404) return(c("rw_not_found_error", "rw_api_error"))
  if (status == 429) return(c("rw_rate_limit_error", "rw_api_error"))
  if (status >= 500) return(c("rw_server_error", "rw_api_error"))
  "rw_api_error"
}

rw_api_condition <- function(status, message, request_id = NULL, retry_after = NULL) {
  message <- if (is.null(message) || length(message) == 0) "" else as.character(message)[1]
  class <- rw_api_error_class(status, message)
  limit_gb <- NULL
  if ("rw_bandwidth_error" %in% class) {
    m <- regmatches(message, regexec("bandwidth limit of\\s*([0-9.]+)", message, ignore.case = TRUE))[[1]]
    if (length(m) == 2) limit_gb <- as.numeric(m[2])
  }
  full <- if (is.null(status) || is.na(status)) message else paste0("Robot Wealth API error (HTTP ", status, "): ", message)
  if (!is.null(request_id)) full <- paste0(full, " [request_id=", request_id, "]")
  rw_condition(class, full,
               status = status, request_id = request_id, retry_after = retry_after,
               limit_gb = limit_gb, server_message = message)
}

rw_retired_condition <- function(fn, object, note = NULL, replacement = NULL) {
  has <- function(x) !is.null(x) && length(x) == 1 && !is.na(x) && nzchar(x)
  msg <- if (has(fn)) paste0(fn, "() is retired: '", object, "' is no longer hosted by Robot Wealth")
         else paste0("'", object, "' is no longer hosted by Robot Wealth")
  if (has(note)) msg <- paste0(msg, " (", note, ")")
  msg <- paste0(msg, ".")
  if (has(replacement)) msg <- paste0(msg, " Use ", replacement, "() instead.")
  rw_condition("rw_dataset_retired", msg, fn = fn, object = object, replacement = replacement)
}
```

- [ ] **Step 9: Run the tests to verify they pass**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "config|errors")'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 0 | PASS 11 ]` or higher, no failures.

- [ ] **Step 10: Commit**

```bash
git add DESCRIPTION tests/testthat.R R/rw_config.R R/rw_errors.R tests/testthat/test-config.R tests/testthat/test-errors.R
git commit -m "Add configuration resolution, package state and error classes for 1.0" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

### Task 2: Local fake of rw-api and the CDN for tests

**Files:**
- Create: `tests/testthat/helper-fake-api.R`
- Create: `tests/testthat/test-fake-api.R`

**Interfaces:**
- Consumes: `the`, `rw_base_url()`, `rw_reset_state()` from Task 1.
- Produces (test-only): `FAKE_KEY` (64-char key the fake accepts); `fake_url(path)`; `fake_state()` returning `list(mints, downloads)`; `fake_config(...)` accepting `reset = 1`, `cdn_fail_remaining`, `cdn_fail_status`, `html500_remaining`, `rate_limit_remaining`, `bandwidth_exceeded = 1/0`; `fake_reset()`; `local_fresh_cache()` (fresh temp cache dir for one test); `local_authed()` (marks the session authenticated with `FAKE_KEY`). The helper sets `RW_API_BASE_URL`, `RW_PUBLIC_BASE_URL`, `RW_CACHE_DIR`, `RW_API_KEY`, `RW_RETRY_BACKOFF_BASE=0.01`, `RW_CACHE_TTL=24` for the whole test run.
- Fake server routes: `GET /v1/:ns/datasets`, `GET /v1/:ns/file`, `GET /v1/:ns/symbols`, `GET /cdn/:pod/<object>`, `GET|HEAD /public/:bucket/<object>`, `GET /_state`, `GET /_config`. Fixture buckets under `tempdir()/rw-fake-buckets/<bucket>/<object>`.

- [ ] **Step 1: Write the helper**

Create `tests/testthat/helper-fake-api.R`:

```r
# A local stand-in for rw-api, the Cloud CDN and the public TLAQ bucket. It
# runs in one webfakes background process for the whole test run. Behaviour
# toggles live in `state` (set through GET /_config, read through GET /_state).

FAKE_KEY <- strrep("ab", 32)

fake_pod_bucket <- c(
  crypto = "crypto_research_pod",
  macro = "macro_research_pod",
  fx = "fx_research_pod",
  equity_factors = "equity_factors_research_pod"
)

fake_cells <- function() {
  cell <- function(dataset, schema, pod, template, fmt, requires_symbol = FALSE) {
    list(dataset = dataset, schema = schema, pod = pod, template = template, fmt = fmt, requires_symbol = requires_symbol)
  }
  list(
    crypto = list(
      cell("binance.spot", "ohlcv-1h", "crypto", "binance_spot_1h.feather", "feather"),
      cell("binance.perps", "funding", "crypto", "binance_perps_funding.feather", "feather"),
      cell("coinmetrics", "snapshot", "crypto", "coinmetrics.csv", "csv"),
      cell("coincodex.marketcap", "snapshot", "crypto", "coincodex_marketcap.feather", "feather")
    ),
    macro = list(
      cell("tbill", "rates", "macro", "tbill_rates.csv", "csv"),
      cell("vix", "ohlcv-1d", "macro", "vix_vix3m.csv", "csv"),
      cell("asset_classes", "ohlcv-1d", "macro", "main_asset_classes_daily_ohlc.csv", "csv"),
      cell("ib.shortstock", "yearly", "macro", "ib_shortstock_{symbol}.csv.gzip", "csv.gz", TRUE),
      cell("vix.futures", "ohlcv-1d", "macro", "vx_futures_1d_ohlc.feather", "feather")
    ),
    fx = list(
      cell("pairs", "ohlcv-1d", "fx", "feather/Daily/{symbol}.feather", "feather", TRUE),
      cell("pairs", "ohlcv-1h", "fx", "feather/Hourly/{symbol}.feather", "feather", TRUE),
      cell("policy.rates", "daily", "fx", "feather/Policy-Rates/{symbol}.csv", "csv", TRUE)
    ),
    equities = list(
      cell("statarb", "spreads", "equity_factors", "statarb/spreads.feather", "feather"),
      cell("equity.factors", "prices", "equity_factors", "equity_factors/prices.feather", "feather"),
      cell("r1000", "ohlcv-1d", "equity_factors", "R1000_ohlc_1d.feather", "feather")
    )
  )
}

fake_write_fixtures <- function(root) {
  w <- function(bucket, object, writer) {
    p <- file.path(root, bucket, object)
    dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
    writer(p)
  }
  csv <- function(df) function(p) readr::write_csv(df, p)
  csv_gz <- function(df) function(p) {
    con <- gzfile(p, "wb")
    on.exit(close(con))
    writeLines(readr::format_csv(df), con)
  }
  feather <- function(df) function(p) arrow::write_feather(df, p)
  dates <- as.Date("2024-01-01") + 0:4
  dts <- as.POSIXct(dates, tz = "UTC")

  w("macro_research_pod", "tbill_rates.csv", csv(data.frame(date = dates, series = "DTB3", value = c(5.2, 5.21, 5.19, 5.2, 5.18))))
  w("macro_research_pod", "vix_vix3m.csv", csv(data.frame(date = rep(dates, 2), ticker = rep(c("VIX", "VIX3M"), each = 5), close = 15:24)))
  w("macro_research_pod", "main_asset_classes_daily_ohlc.csv", csv(data.frame(date = rep(dates, 2), ticker = rep(c("SPY", "TLT"), each = 5), open = 1, high = 2, low = 0.5, close = 1.5, volume = 100)))
  w("macro_research_pod", "ib_shortstock_2023.csv.gzip", csv_gz(data.frame(date = dates, ticker = "AAPL", available = c(">10000000", "5000", "6000", "7000", "8000"))))
  w("macro_research_pod", "vx_futures_1d_ohlc.feather", feather(data.frame(date = dates, ticker = "VXF24", close = 14:18, expiry = as.Date("2024-01-17"))))
  w("crypto_research_pod", "binance_spot_1h.feather", feather(data.frame(Datetime = dts, Ticker = "BTCUSDT", Open = 1, High = 2, Low = 0.5, Close = 1.5, Volume = 10)))
  w("crypto_research_pod", "binance_perps_funding.feather", feather(data.frame(Ticker = "BTCUSDT", fundingTime = 1:5, fundingTimeHR = dts, fundingRate = 0.0001)))
  w("crypto_research_pod", "coinmetrics.csv", csv(data.frame(date = rep(dates, 2), ticker = rep(c("btc", "eth"), each = 5), price = 1:10, marketcap = 1:10, is_index = FALSE)))
  w("crypto_research_pod", "coincodex_marketcap.feather", feather(data.frame(Date = dates, Ticker = "BTC", MarketCapUSD = 1e12)))
  w("equity_factors_research_pod", "statarb/spreads.feather", feather(data.frame(date = dates, stock1 = "A", stock2 = "B", alpha = 0.1)))
  w("equity_factors_research_pod", "equity_factors/prices.feather", feather(data.frame(date = dts, ticker = "AAPL", close = 1:5, closeadj = 1:5)))
  w("equity_factors_research_pod", "R1000_ohlc_1d.feather", feather(data.frame(date = dates, ticker = "AAPL", open = 1, high = 2, low = 0.5, close = 1.5, volume = 1, dividends = 0, splits = 1)))
  w("fx_research_pod", "feather/Daily/EURUSD.feather", feather(data.frame(Date = dates, Open = 1.1, High = 1.2, Low = 1.0, Close = 1.15, Volume = 0, Ticker = "EURUSD")))
  w("fx_research_pod", "feather/Daily/GBPUSD.feather", feather(data.frame(Date = dates, Open = 1.3, High = 1.4, Low = 1.2, Close = 1.35, Volume = 0, Ticker = "GBPUSD")))
  w("fx_research_pod", "feather/Hourly/EURUSD.feather", feather(data.frame(Datetime = dts, Open = 1.1, High = 1.2, Low = 1.0, Close = 1.15, Volume = 0, Ticker = "EURUSD")))
  w("fx_research_pod", "feather/Policy-Rates/USD.csv", csv(data.frame(Date = dates, Rate = 5.25)))
  w("tlaq_public", "main_asset_classes_daily_ohlc.csv", csv(data.frame(date = rep(dates, 2), ticker = rep(c("SPY", "TLT"), each = 5), close = 1.5)))
  invisible(root)
}

fake_app <- function(root) {
  cells <- fake_cells()
  state <- new.env()
  reset <- function() {
    state$mints <- 0L
    state$downloads <- 0L
    state$cdn_fail_remaining <- 0L
    state$cdn_fail_status <- 403L
    state$html500_remaining <- 0L
    state$rate_limit_remaining <- 0L
    state$bandwidth_exceeded <- FALSE
  }
  reset()

  json <- function(res, status, body) {
    res$set_status(status)
    res$send_json(body, auto_unbox = TRUE)
  }
  find_cell <- function(ns, dataset, schema) {
    for (c in cells[[ns]]) if (identical(c$dataset, dataset) && identical(c$schema, schema)) return(c)
    NULL
  }
  # Returns TRUE when it has already answered the request.
  gate <- function(req, res) {
    if (state$html500_remaining > 0L) {
      state$html500_remaining <- state$html500_remaining - 1L
      res$set_status(500L)
      res$set_type("text/html")
      res$send("<html><head><title>500 Server Error</title></head><body><h1>Error: Server Error</h1></body></html>")
      return(TRUE)
    }
    if (state$rate_limit_remaining > 0L) {
      state$rate_limit_remaining <- state$rate_limit_remaining - 1L
      res$set_header("Retry-After", "0")
      json(res, 429L, list(success = FALSE, message = "ratelimit exceeded 40 per 1 minute"))
      return(TRUE)
    }
    if (!identical(req$query$api_key, FAKE_KEY)) {
      json(res, 401L, list(success = "false", message = "Invalid token!"))
      return(TRUE)
    }
    FALSE
  }

  app <- webfakes::new_app()

  app$get("/v1/:ns/datasets", function(req, res) {
    if (gate(req, res)) return()
    ns <- req$params$ns
    if (is.null(cells[[ns]])) return(json(res, 404L, list(success = FALSE, message = "namespace not found")))
    by_ds <- list()
    for (c in cells[[ns]]) {
      e <- by_ds[[c$dataset]]
      if (is.null(e)) e <- list(dataset = c$dataset, requires_symbol = c$requires_symbol, schemas = list())
      e$schemas[[length(e$schemas) + 1]] <- list(schema = c$schema, format = c$fmt)
      by_ds[[c$dataset]] <- e
    }
    json(res, 200L, list(success = TRUE, namespace = ns, datasets = unname(by_ds)))
  })

  app$get("/v1/:ns/file", function(req, res) {
    if (gate(req, res)) return()
    ns <- req$params$ns
    dataset <- req$query$dataset
    schema <- req$query$schema
    symbol <- req$query$symbol
    cell <- find_cell(ns, dataset, schema)
    if (is.null(cell)) return(json(res, 404L, list(success = FALSE, message = sprintf("Unknown (dataset, schema) for namespace '%s'", ns))))
    if (cell$requires_symbol) {
      if (is.null(symbol) || !grepl("^[A-Za-z0-9._-]{1,32}$", symbol)) return(json(res, 400L, list(success = FALSE, message = "Dataset requires a symbol parameter")))
      object <- sub("{symbol}", symbol, cell$template, fixed = TRUE)
    } else {
      if (!is.null(symbol)) return(json(res, 400L, list(success = FALSE, message = "Dataset does not accept a symbol parameter")))
      object <- cell$template
    }
    bucket <- fake_pod_bucket[[cell$pod]]
    file <- file.path(root, bucket, object)
    if (!file.exists(file)) return(json(res, 404L, list(success = FALSE, message = sprintf("Object '%s' not found in bucket '%s'", object, bucket))))
    if (isTRUE(state$bandwidth_exceeded)) return(json(res, 403L, list(success = FALSE, message = "Bandwidth limit of 20 GB would be exceeded by issuing this signed URL. Please contact support to upgrade access.")))
    state$mints <- state$mints + 1L
    url <- sprintf("http://%s/cdn/%s/%s?Expires=9999999999&KeyName=rw-cdn-key-1&Signature=sig", req$get_header("host"), cell$pod, object)
    data <- list(namespace = ns, dataset = dataset, schema = schema, format = cell$fmt, bucket = bucket,
                 object = object, size = file.size(file), expires_in = 300L, url = url)
    if (!is.null(symbol)) data$symbol <- symbol
    json(res, 200L, list(success = TRUE, data = data))
  })

  app$get("/v1/:ns/symbols", function(req, res) {
    if (gate(req, res)) return()
    ns <- req$params$ns
    dataset <- req$query$dataset
    cell <- NULL
    for (c in cells[[ns]]) if (identical(c$dataset, dataset) && c$requires_symbol) { cell <- c; break }
    if (is.null(cell)) return(json(res, 404L, list(success = FALSE, message = "Unknown symbol-templated dataset")))
    parts <- strsplit(cell$template, "{symbol}", fixed = TRUE)[[1]]
    prefix <- parts[1]
    suffix <- if (length(parts) > 1) parts[2] else ""
    files <- list.files(file.path(root, fake_pod_bucket[[cell$pod]], prefix))
    files <- files[endsWith(files, suffix)]
    symbols <- sort(substr(files, 1, nchar(files) - nchar(suffix)))
    json(res, 200L, list(success = TRUE, namespace = ns, dataset = dataset, schema = cell$schema, symbols = I(symbols), count = length(symbols)))
  })

  app$get(webfakes::new_regexp("^/cdn/(?<pod>[^/]+)/(?<object>.+)$"), function(req, res) {
    if (state$cdn_fail_remaining > 0L) {
      state$cdn_fail_remaining <- state$cdn_fail_remaining - 1L
      res$set_status(state$cdn_fail_status)
      return(res$send("denied"))
    }
    bucket <- fake_pod_bucket[[req$params$pod]]
    if (is.null(bucket) || !file.exists(file.path(root, bucket, req$params$object))) {
      res$set_status(404L)
      return(res$send("not found"))
    }
    state$downloads <- state$downloads + 1L
    res$send_file(req$params$object, root = file.path(root, bucket))
  })

  serve_public <- function(req, res) {
    file <- file.path(root, req$params$bucket, req$params$object)
    if (!file.exists(file)) {
      res$set_status(404L)
      return(res$send("not found"))
    }
    if (identical(req$method, "HEAD")) {
      res$set_header("Content-Length", as.character(file.size(file)))
      res$set_status(200L)
      return(res$send(""))
    }
    state$downloads <- state$downloads + 1L
    res$send_file(req$params$object, root = file.path(root, req$params$bucket))
  }
  app$get(webfakes::new_regexp("^/public/(?<bucket>[^/]+)/(?<object>.+)$"), serve_public)
  app$head(webfakes::new_regexp("^/public/(?<bucket>[^/]+)/(?<object>.+)$"), serve_public)

  app$get("/_state", function(req, res) {
    json(res, 200L, list(mints = state$mints, downloads = state$downloads))
  })
  app$get("/_config", function(req, res) {
    q <- req$query
    if (!is.null(q$reset)) reset()
    if (!is.null(q$cdn_fail_remaining)) state$cdn_fail_remaining <- as.integer(q$cdn_fail_remaining)
    if (!is.null(q$cdn_fail_status)) state$cdn_fail_status <- as.integer(q$cdn_fail_status)
    if (!is.null(q$html500_remaining)) state$html500_remaining <- as.integer(q$html500_remaining)
    if (!is.null(q$rate_limit_remaining)) state$rate_limit_remaining <- as.integer(q$rate_limit_remaining)
    if (!is.null(q$bandwidth_exceeded)) state$bandwidth_exceeded <- identical(q$bandwidth_exceeded, "1")
    json(res, 200L, list(ok = TRUE))
  })
  app
}

fake_root <- fake_write_fixtures(file.path(tempdir(), "rw-fake-buckets"))
fake_proc <- webfakes::new_app_process(fake_app(fake_root))
withr::defer(fake_proc$stop(), teardown_env())

fake_url <- function(path = "") fake_proc$url(path)

fake_get <- function(path) {
  resp <- httr2::req_perform(httr2::request(fake_url(path)))
  jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = TRUE)
}
fake_state <- function() fake_get("/_state")
fake_config <- function(...) {
  req <- httr2::req_url_query(httr2::request(fake_url("/_config")), !!!list(...))
  invisible(httr2::req_perform(req))
}
fake_reset <- function() fake_config(reset = 1)

# Point the package at the fake for the whole run. Individual tests that need
# an empty cache call local_fresh_cache().
fake_base <- sub("/$", "", fake_url(""))
Sys.setenv(
  RW_API_BASE_URL = fake_base,
  RW_PUBLIC_BASE_URL = paste0(fake_base, "/public"),
  RW_CACHE_DIR = file.path(tempdir(), "rw-fake-cache"),
  RW_CONFIG_DIR = file.path(tempdir(), "rw-fake-config"),
  RW_API_KEY = FAKE_KEY,
  RW_RETRY_BACKOFF_BASE = "0.01",
  RW_CACHE_TTL = "24"
)

local_fresh_cache <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(RW_CACHE_DIR = dir, .local_envir = env)
  dir
}

local_authed <- function(env = parent.frame()) {
  rw_reset_state()
  withr::defer(rw_reset_state(), envir = env)
  the$api_key <- FAKE_KEY
  the$base_url <- rw_base_url()
  the$authenticated <- TRUE
  invisible(TRUE)
}
```

- [ ] **Step 2: Write the smoke test for the fake**

Create `tests/testthat/test-fake-api.R`:

```r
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
  pub <- httr2::request(fake_url("/public/tlaq_public/main_asset_classes_daily_ohlc.csv")) %>% httr2::req_perform()
  expect_equal(httr2::resp_status(pub), 200)
})
```

- [ ] **Step 3: Run the smoke test**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "fake-api")'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 0 | PASS 8 ]`. If `req$get_header` errors, replace it with `req$headers$host`; if `res$send_file` needs a leading `./`, prefix the object with it. Fix the helper until the three tests pass; every later task depends on it.

- [ ] **Step 4: Commit**

```bash
git add tests/testthat/helper-fake-api.R tests/testthat/test-fake-api.R
git commit -m "Add a webfakes stand-in for rw-api, the CDN and the public bucket" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

### Task 3: HTTP transport, error mapping and mint pacing

**Files:**
- Create: `R/rw_http.R`
- Create: `tests/testthat/test-http.R`

**Interfaces:**
- Consumes: Task 1 config and error constructors; Task 2 fake.
- Produces: `rw_scrub_url(url)`; `rw_req(path, query = list(), api_key = the$api_key, base_url = rw_base_url())` returning an httr2 request; `rw_perform_json(req)` returning the parsed body list or raising an `rw_api_error` condition; `rw_api_datasets(namespace, api_key = the$api_key, base_url = rw_base_url())`; `rw_api_symbols(namespace, dataset, schema = NULL)` returning a character vector; `rw_api_file(namespace, dataset, schema, symbol = NULL)` returning the `data` list with numeric `size`; `rw_pace_mint(limit = 35L, window = 60, now = as.numeric(Sys.time()), sleep = Sys.sleep)`.

- [ ] **Step 1: Write the failing tests**

Create `tests/testthat/test-http.R`:

```r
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
```

- [ ] **Step 2: Run the tests to verify they fail**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "http")'`
Expected: failures with `could not find function "rw_api_datasets"`.

- [ ] **Step 3: Create R/rw_http.R**

```r
# HTTP transport for rw-api: request construction, retries, error mapping and
# the three bulk routes. Everything is keyed off HTTP status; bodies are
# optional because Cloud Run can answer with HTML error pages.

rw_scrub_url <- function(url) {
  gsub("(api_key=)[^&[:space:]]+", "\\1***", url)
}

rw_req <- function(path, query = list(), api_key = the$api_key, base_url = rw_base_url()) {
  query <- c(list(api_key = api_key), query)
  query <- query[!vapply(query, is.null, logical(1))]
  req <- httr2::request(base_url)
  req <- httr2::req_url_path_append(req, path)
  req <- httr2::req_url_query(req, !!!query)
  req <- httr2::req_user_agent(req, rw_user_agent())
  req <- httr2::req_timeout(req, rw_request_timeout())
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  base <- rw_retry_backoff_base()
  cap <- rw_retry_backoff_cap()
  httr2::req_retry(
    req,
    max_tries = rw_retry_max_tries(),
    retry_on_failure = TRUE,
    is_transient = function(resp) httr2::resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L),
    backoff = function(i) min(cap, stats::runif(1, 0, base * 2^(i - 1))),
    after = function(resp) {
      ra <- httr2::resp_header(resp, "Retry-After")
      if (is.null(ra)) return(NA_real_)
      ra <- suppressWarnings(as.numeric(ra))
      if (is.na(ra)) NA_real_ else min(ra, cap)
    }
  )
}

rw_body_message <- function(resp) {
  body <- tryCatch(httr2::resp_body_json(resp, check_type = FALSE, simplifyVector = TRUE), error = function(e) NULL)
  if (is.list(body)) {
    msg <- body$message
    if (is.null(msg)) msg <- body$error
    if (!is.null(msg) && length(msg) == 1) return(as.character(msg))
  }
  txt <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
  txt <- gsub("<[^>]+>", " ", txt)
  txt <- trimws(gsub("[[:space:]]+", " ", txt))
  if (nzchar(txt)) substr(txt, 1, 200) else httr2::resp_status_desc(resp)
}

rw_map_api_error <- function(resp) {
  ra <- httr2::resp_header(resp, "Retry-After")
  rw_api_condition(
    status = httr2::resp_status(resp),
    message = rw_body_message(resp),
    request_id = httr2::resp_header(resp, "X-Request-ID"),
    retry_after = if (is.null(ra)) NULL else suppressWarnings(as.numeric(ra))
  )
}

rw_perform_json <- function(req) {
  resp <- tryCatch(
    httr2::req_perform(req),
    httr2_failure = function(e) {
      rw_abort("rw_api_error", paste0("Could not reach the Robot Wealth API: ", rw_scrub_url(conditionMessage(e))),
               status = NULL, request_id = NULL)
    }
  )
  if (httr2::resp_status(resp) >= 400) stop(rw_map_api_error(resp))
  body <- tryCatch(httr2::resp_body_json(resp, check_type = FALSE, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(body)) {
    rw_abort("rw_api_error", "The Robot Wealth API returned a body that is not JSON.",
             status = httr2::resp_status(resp), request_id = NULL)
  }
  body
}

rw_api_datasets <- function(namespace, api_key = the$api_key, base_url = rw_base_url()) {
  rw_perform_json(rw_req(paste0("/v1/", namespace, "/datasets"), api_key = api_key, base_url = base_url))
}

rw_api_symbols <- function(namespace, dataset, schema = NULL) {
  body <- rw_perform_json(rw_req(paste0("/v1/", namespace, "/symbols"), query = list(dataset = dataset, schema = schema)))
  as.character(unlist(body$symbols))
}

rw_api_file <- function(namespace, dataset, schema, symbol = NULL) {
  rw_pace_mint()
  body <- rw_perform_json(rw_req(paste0("/v1/", namespace, "/file"),
                                 query = list(dataset = dataset, schema = schema, symbol = symbol)))
  d <- body$data
  if (is.null(d) || is.null(d$url) || is.null(d$size) || is.null(d$bucket) || is.null(d$object)) {
    rw_abort("rw_api_error", "The Robot Wealth API file response is missing url, size, bucket or object.",
             status = NULL, request_id = NULL)
  }
  d$size <- as.numeric(d$size)
  d
}

# Keep /file calls under the server's 40-per-minute limit. `now` and `sleep`
# are injectable for tests.
rw_pace_mint <- function(limit = 35L, window = 60, now = as.numeric(Sys.time()), sleep = Sys.sleep) {
  times <- rw_or(the$mint_times, numeric(0))
  times <- times[times > now - window]
  if (length(times) >= limit) {
    wait <- min(times) + window - now
    if (wait > 0) {
      sleep(wait)
      now <- now + wait
    }
    times <- times[times > now - window]
  }
  the$mint_times <- c(times, now)
  invisible(now)
}
```

- [ ] **Step 4: Run the tests to verify they pass**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "http")'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 0 | PASS 22 ]` or higher.

- [ ] **Step 5: Commit**

```bash
git add R/rw_http.R tests/testthat/test-http.R
git commit -m "Add httr2 transport for rw-api with retries, error mapping and mint pacing" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

### Task 4: The static registry

**Files:**
- Create: `R/rw_registry.R`
- Create: `tests/testthat/test-registry.R`

**Interfaces:**
- Consumes: `the`, `rw_config_error()` from Task 1.
- Produces: `rw_pod_buckets()` named character (EquityFactors, FX, Crypto, Macro, TLAQ in that order); `rw_pod_namespaces()`; `rw_registry()` tibble with columns `r_function`, `pod`, `namespace`, `dataset`, `schema`, `requires_symbol`, `legacy_object`, `bucket`, `format`, `status` (`served`/`retired`/`public`), `essential`, `prices`, `note`, `replacement`; `rw_registry_lookup_fn(fn)` one-row tibble (errors if missing); `rw_registry_lookup_cell(namespace, dataset, schema)` one-row tibble or `NULL`; `rw_registry_lookup_object(pod, object)` returning `list(row, symbol)` or `NULL`; `rw_resolve_object(row, symbol = NULL)` returning the object name; `rw_pods()` list of per-pod `list(bucket, datasets, essentials, prices)`.

- [ ] **Step 1: Write the failing tests**

Create `tests/testthat/test-registry.R`:

```r
test_that("registry has the expected shape and no duplicate served cells", {
  reg <- rw_registry()
  expect_true(all(c("r_function", "pod", "namespace", "dataset", "schema", "requires_symbol",
                    "legacy_object", "bucket", "format", "status", "essential", "prices",
                    "note", "replacement") %in% names(reg)))
  expect_true(all(reg$status %in% c("served", "retired", "public")))
  served <- reg[reg$status == "served", ]
  expect_false(any(is.na(served$namespace)))
  expect_true(all(reg$bucket == unname(rw_pod_buckets()[reg$pod])))
  fns <- reg$r_function[!is.na(reg$r_function)]
  expect_equal(anyDuplicated(fns), 0)
})

test_that("every previously exported getter has a registry row", {
  expected <- c(
    "crypto_get_binance_coin_m_perps_1h", "crypto_get_binance_coin_m_perps_funding", "crypto_get_binance_perps_1h",
    "crypto_get_binance_perps_1h_all", "crypto_get_binance_perps_funding", "crypto_get_binance_spot_1d",
    "crypto_get_binance_spot_1h", "crypto_get_clean_spot", "crypto_get_coincodex", "crypto_get_coinmetrics",
    "crypto_get_expired_futures", "crypto_get_futures", "crypto_get_index", "crypto_get_lending_rates",
    "crypto_get_minute_perpetuals", "crypto_get_perp_rates", "crypto_get_rebalance_trades", "crypto_get_spot",
    "crypto_get_top_of_book_sample", "crypto_get_trades_sample",
    "equity_get_liquid_universe", "equity_get_liquid_universe_sectors", "equity_get_statarb_acquisitions",
    "equity_get_statarb_prices", "equity_get_statarb_spreads",
    "fx_get_asset_list", "fx_get_daily_OHLC", "fx_get_hourly_OHLC", "fx_get_policy_rates",
    "macro_get_close_price_momo", "macro_get_earnings", "macro_get_expiring_futures", "macro_get_expiring_rp_futures",
    "macro_get_expiring_vx_futures", "macro_get_govt_bond_returns", "macro_get_historical_asset_class",
    "macro_get_historical_short_sale", "macro_get_nyse_holidays", "macro_get_rates", "macro_get_straddles_over_earnings",
    "macro_get_vix_vix3m"
  )
  reg <- rw_registry()
  missing <- setdiff(expected, reg$r_function)
  expect_equal(missing, character(0))
})

test_that("lookups by function and cell work", {
  row <- rw_registry_lookup_fn("macro_get_rates")
  expect_equal(row$namespace, "macro")
  expect_equal(row$dataset, "tbill")
  expect_equal(row$schema, "rates")
  expect_equal(row$legacy_object, "tbill_rates.csv")
  expect_equal(row$bucket, "macro_research_pod")
  expect_error(rw_registry_lookup_fn("not_a_function"), "no registry row")
  cell <- rw_registry_lookup_cell("equities", "statarb", "spreads")
  expect_equal(cell$legacy_object, "statarb/spreads.feather")
  expect_null(rw_registry_lookup_cell("equities", "nope", "x"))
})

test_that("legacy object names reverse-map, including templated ones", {
  hit <- rw_registry_lookup_object("EquityFactors", "statarb/spreads.feather")
  expect_equal(hit$row$dataset, "statarb")
  expect_null(hit$symbol)
  fx <- rw_registry_lookup_object("FX", "feather/Daily/EURUSD.feather")
  expect_equal(fx$row$schema, "ohlcv-1d")
  expect_equal(fx$symbol, "EURUSD")
  ib <- rw_registry_lookup_object("Macro", "ib_shortstock_2023.csv.gzip")
  expect_equal(ib$symbol, "2023")
  r1000 <- rw_registry_lookup_object("EquityFactors", "R1000_fundamentals_1d.feather")
  expect_equal(r1000$row$schema, "fundamentals-1d")
  expect_null(rw_registry_lookup_object("Crypto", "hyperliquid/hl_yolo_ohlcv_1d.csv"))
  expect_null(rw_registry_lookup_object("FX", "feather/Daily/"))
})

test_that("retired rows are marked and carry notes", {
  reg <- rw_registry()
  ftx <- reg[reg$r_function %in% c("crypto_get_spot", "crypto_get_futures", "crypto_get_perp_rates"), ]
  expect_true(all(ftx$status == "retired"))
  expect_equal(reg$replacement[reg$r_function == "crypto_get_perp_rates"], "crypto_get_binance_perps_funding")
  expect_equal(reg$status[reg$r_function == "macro_get_nyse_holidays"], "retired")
  expect_equal(reg$status[reg$r_function == "fx_get_asset_list"], "retired")
})

test_that("rw_resolve_object substitutes symbols and demands them when required", {
  pairs <- rw_registry_lookup_fn("fx_get_daily_OHLC")
  expect_equal(rw_resolve_object(pairs, "GBPUSD"), "feather/Daily/GBPUSD.feather")
  expect_error(rw_resolve_object(pairs), class = "rw_config_error")
  expect_equal(rw_resolve_object(rw_registry_lookup_fn("macro_get_rates")), "tbill_rates.csv")
})

test_that("pod metadata keeps the legacy shape", {
  pods <- rw_pods()
  expect_equal(names(pods), c("EquityFactors", "FX", "Crypto", "Macro", "TLAQ"))
  expect_equal(pods$Macro$bucket, "macro_research_pod")
  expect_equal(pods$Macro$prices, "main_asset_classes_daily_ohlc.csv")
  expect_equal(pods$Macro$essentials, "main_asset_classes_daily_ohlc.csv")
  expect_true("tbill_rates.csv" %in% pods$Macro$datasets)
  expect_false("bond_returns.csv" %in% pods$Macro$datasets)
  expect_true(is.na(pods$FX$datasets))
  expect_true(is.na(pods$FX$prices))
  expect_equal(pods$Crypto$prices, "coinmetrics.csv")
  expect_equal(pods$EquityFactors$prices, "R1000_ohlc_1d.feather")
  expect_equal(pods$TLAQ$bucket, "tlaq_public")
  expect_equal(pods$TLAQ$prices, "main_asset_classes_daily_ohlc.csv")
})
```

- [ ] **Step 2: Run the tests to verify they fail**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "registry")'`
Expected: failures with `could not find function "rw_registry"`.

- [ ] **Step 3: Create R/rw_registry.R**

```r
# The static registry: one row per dataset cell. Every legacy behaviour in
# the package (getters, load_lab_object() reverse mapping, quicksetup(),
# get_pod_meta(), retirement messages) is derived from this table.
#
# Adding a dataset to rw-api means adding one row here, and a thin getter if
# it deserves one. rw_registry_check() (Task 14) reports drift against the
# live catalog.

rw_pod_buckets <- function() {
  c(EquityFactors = "equity_factors_research_pod",
    FX = "fx_research_pod",
    Crypto = "crypto_research_pod",
    Macro = "macro_research_pod",
    TLAQ = "tlaq_public")
}

rw_pod_namespaces <- function() {
  c(EquityFactors = "equities", FX = "fx", Crypto = "crypto", Macro = "macro", TLAQ = NA_character_)
}

rw_reg_row <- function(r_function = NA_character_, pod, dataset = NA_character_, schema = NA_character_,
                       legacy_object, format, requires_symbol = FALSE, status = "served",
                       essential = FALSE, prices = FALSE, note = NA_character_, replacement = NA_character_) {
  data.frame(
    r_function = r_function, pod = pod, namespace = unname(rw_pod_namespaces()[[pod]]),
    dataset = dataset, schema = schema, requires_symbol = requires_symbol,
    legacy_object = legacy_object, bucket = unname(rw_pod_buckets()[[pod]]), format = format,
    status = status, essential = essential, prices = prices, note = note, replacement = replacement,
    stringsAsFactors = FALSE
  )
}

rw_build_registry <- function() {
  r <- rw_reg_row
  ftx <- "FTX defunct"
  rows <- list(
    # ---- crypto: served ------------------------------------------------------
    r("crypto_get_binance_spot_1h", "Crypto", "binance.spot", "ohlcv-1h", "binance_spot_1h.feather", "feather"),
    r("crypto_get_binance_spot_1d", "Crypto", "binance.spot", "ohlcv-1d", "binance_spot_production_1d_ohlc.csv", "csv"),
    r("crypto_get_binance_perps_1h", "Crypto", "binance.perps", "ohlcv-1h", "binance_perps_1h.feather", "feather"),
    r("crypto_get_binance_perps_1h_all", "Crypto", "binance.perps", "ohlcv-1h", "binance_perps_1h.feather", "feather"),
    r("crypto_get_binance_perps_funding", "Crypto", "binance.perps", "funding", "binance_perps_funding.feather", "feather"),
    r("crypto_get_binance_coin_m_perps_1h", "Crypto", "binance.perps.coin_m", "ohlcv-1h", "binance_perps_coin_m_1h.feather", "feather"),
    r("crypto_get_binance_coin_m_perps_funding", "Crypto", "binance.perps.coin_m", "funding", "binance_perps_coin_m_funding.feather", "feather"),
    r("crypto_get_coincodex", "Crypto", "coincodex.marketcap", "snapshot", "coincodex_marketcap.feather", "feather"),
    r("crypto_get_coinmetrics", "Crypto", "coinmetrics", "snapshot", "coinmetrics.csv", "csv", essential = TRUE, prices = TRUE),
    # ---- crypto: retired (FTX era) ------------------------------------------
    r("crypto_get_spot", "Crypto", legacy_object = "ftx_spot_ohlc_1h.feather", format = "feather", status = "retired", note = ftx),
    r("crypto_get_clean_spot", "Crypto", legacy_object = "ftx_clean_spot_ohlc_1h.feather", format = "feather", status = "retired", note = ftx),
    r("crypto_get_index", "Crypto", legacy_object = "ftx_index_ohlc_1h.feather", format = "feather", status = "retired", note = ftx),
    r("crypto_get_futures", "Crypto", legacy_object = "ftx_futures_ohlc_1h.feather", format = "feather", status = "retired", note = ftx),
    r("crypto_get_expired_futures", "Crypto", legacy_object = "ftx_expired_futures_1h_ohlc.feather", format = "feather", status = "retired", note = ftx),
    r("crypto_get_lending_rates", "Crypto", legacy_object = "ftx_coin_lending_rates.feather", format = "feather", status = "retired", note = ftx),
    r("crypto_get_perp_rates", "Crypto", legacy_object = "ftx_perpetual_funding_rates.feather", format = "feather", status = "retired", note = ftx, replacement = "crypto_get_binance_perps_funding"),
    r("crypto_get_minute_perpetuals", "Crypto", legacy_object = "ftx_perps_1m_ohlc.feather", format = "feather", status = "retired", note = ftx),
    r("crypto_get_rebalance_trades", "Crypto", legacy_object = "ftx_token_rebalance_trades.feather", format = "feather", status = "retired", note = ftx),
    r("crypto_get_top_of_book_sample", "Crypto", legacy_object = "ftx_btc_perp_bbo_sample.feather", format = "feather", status = "retired", note = ftx),
    r("crypto_get_trades_sample", "Crypto", legacy_object = "ftx_btc_perp_trades_sample.feather", format = "feather", status = "retired", note = ftx),
    # ---- macro: served -------------------------------------------------------
    r("macro_get_earnings", "Macro", "earnings", "calendar", "earnings.feather", "feather"),
    r("macro_get_vix_vix3m", "Macro", "vix", "ohlcv-1d", "vix_vix3m.csv", "csv"),
    r("macro_get_historical_asset_class", "Macro", "asset_classes", "ohlcv-1d", "main_asset_classes_daily_ohlc.csv", "csv", essential = TRUE, prices = TRUE),
    r("macro_get_historical_short_sale", "Macro", "ib.shortstock", "yearly", "ib_shortstock_{symbol}.csv.gzip", "csv.gz", requires_symbol = TRUE),
    r("macro_get_rates", "Macro", "tbill", "rates", "tbill_rates.csv", "csv"),
    r("macro_get_expiring_rp_futures", "Macro", "rp.futures", "ohlcv-1d", "rp_futures_1d_ohlc.feather", "feather"),
    r("macro_get_expiring_futures", "Macro", "futures", "ohlcv-1d", "futures_1d_ohlc.feather", "feather"),
    r("macro_get_expiring_vx_futures", "Macro", "vix.futures", "ohlcv-1d", "vx_futures_1d_ohlc.feather", "feather"),
    # ---- macro: retired ------------------------------------------------------
    r("macro_get_govt_bond_returns", "Macro", legacy_object = "bond_returns.csv", format = "csv", status = "retired", note = "not hosted by the Robot Wealth API"),
    r("macro_get_straddles_over_earnings", "Macro", legacy_object = "earnings_straddles.feather", format = "feather", status = "retired", note = "not hosted by the Robot Wealth API"),
    r("macro_get_close_price_momo", "Macro", legacy_object = "close_momentum.feather", format = "feather", status = "retired", note = "not hosted by the Robot Wealth API"),
    r("macro_get_nyse_holidays", "Macro", legacy_object = "nyse_holidays.csv", format = "csv", status = "retired", note = "not hosted by the Robot Wealth API"),
    r(NA_character_, "Macro", legacy_object = "us_equity_bond_etfs.feather", format = "feather", status = "retired", note = "not hosted by the Robot Wealth API"),
    r(NA_character_, "Macro", legacy_object = "AssetsSeasonality.csv", format = "csv", status = "retired", note = "not hosted by the Robot Wealth API"),
    # ---- fx: served ----------------------------------------------------------
    r("fx_get_daily_OHLC", "FX", "pairs", "ohlcv-1d", "feather/Daily/{symbol}.feather", "feather", requires_symbol = TRUE),
    r("fx_get_hourly_OHLC", "FX", "pairs", "ohlcv-1h", "feather/Hourly/{symbol}.feather", "feather", requires_symbol = TRUE),
    r("fx_get_policy_rates", "FX", "policy.rates", "daily", "feather/Policy-Rates/{symbol}.csv", "csv", requires_symbol = TRUE),
    # ---- fx: retired ---------------------------------------------------------
    r("fx_get_asset_list", "FX", legacy_object = "feather/Zorro-Assets-Lists/{symbol}.csv", format = "csv", requires_symbol = TRUE, status = "retired", note = "Zorro asset lists are not hosted by the Robot Wealth API"),
    # ---- equities: served ----------------------------------------------------
    r(NA_character_, "EquityFactors", "tickers", "snapshot", "sharadar/ticker_metadata.parquet", "parquet"),
    r(NA_character_, "EquityFactors", "streaks", "factors", "extended_streak_factors.feather", "feather"),
    r("equity_get_statarb_spreads", "EquityFactors", "statarb", "spreads", "statarb/spreads.feather", "feather"),
    r("equity_get_statarb_prices", "EquityFactors", "statarb", "prices", "statarb/prices.feather", "feather"),
    r("equity_get_statarb_acquisitions", "EquityFactors", "statarb", "acquisitions", "statarb/acquisitions.feather", "feather"),
    r("equity_get_liquid_universe", "EquityFactors", "equity.factors", "prices", "equity_factors/prices.feather", "feather"),
    r("equity_get_liquid_universe_sectors", "EquityFactors", "equity.factors", "sectors", "equity_factors/sectors.feather", "feather"),
    r(NA_character_, "EquityFactors", "earnings", "surprises", "earnings/surprises.feather", "feather"),
    r(NA_character_, "EquityFactors", "r1000", "ohlcv-1d", "R1000_ohlc_1d.feather", "feather", essential = TRUE, prices = TRUE),
    r(NA_character_, "EquityFactors", "r1000", "metadata", "R1000_metadata.feather", "feather"),
    r(NA_character_, "EquityFactors", "r1000", "fundamentals-1d", "R1000_fundamentals_1d.feather", "feather"),
    r(NA_character_, "EquityFactors", "r1000", "fundamentals-snapshot", "R1000_fundamentals_snapshot.feather", "feather"),
    # ---- equities: retired ---------------------------------------------------
    r(NA_character_, "EquityFactors", legacy_object = "streaks_factor_dataset.feather", format = "feather", status = "retired", note = "superseded by extended_streak_factors.feather"),
    # ---- tlaq: public bucket, no API ----------------------------------------
    r(NA_character_, "TLAQ", legacy_object = "VVIX_History.csv", format = "csv", status = "public"),
    r(NA_character_, "TLAQ", legacy_object = "main_asset_classes_daily_ohlc.csv", format = "csv", status = "public", essential = TRUE, prices = TRUE),
    r(NA_character_, "TLAQ", legacy_object = "vol.csv", format = "csv", status = "public"),
    r(NA_character_, "TLAQ", legacy_object = "FTX_PERPETUALS_OHLC.csv", format = "csv", status = "public"),
    r(NA_character_, "TLAQ", legacy_object = "FTX_PERPETUAL_FUNDING_RATES.csv", format = "csv", status = "public"),
    r(NA_character_, "TLAQ", legacy_object = "FTX_SPOT_1H_CLEAN.csv", format = "csv", status = "public")
  )
  dplyr::as_tibble(do.call(rbind, rows))
}

rw_registry <- function() {
  if (is.null(the$registry)) the$registry <- rw_build_registry()
  the$registry
}

rw_registry_lookup_fn <- function(fn) {
  reg <- rw_registry()
  row <- reg[!is.na(reg$r_function) & reg$r_function == fn, , drop = FALSE]
  if (nrow(row) == 0) stop("rwRtools internal error: no registry row for ", fn)
  row[1, , drop = FALSE]
}

rw_registry_lookup_cell <- function(namespace, dataset, schema) {
  reg <- rw_registry()
  row <- reg[!is.na(reg$namespace) & reg$namespace == namespace & reg$dataset == dataset &
               reg$schema == schema & reg$status == "served", , drop = FALSE]
  if (nrow(row) == 0) return(NULL)
  row[1, , drop = FALSE]
}

# Reverse-map a legacy GCS object name (as passed to load_lab_object()) to a
# registry row, extracting the symbol for templated objects.
rw_registry_lookup_object <- function(pod, object) {
  reg <- rw_registry()
  rows <- reg[reg$pod == pod, , drop = FALSE]
  exact <- rows[!rows$requires_symbol & rows$legacy_object == object, , drop = FALSE]
  if (nrow(exact) > 0) return(list(row = exact[1, , drop = FALSE], symbol = NULL))
  templ <- rows[rows$requires_symbol, , drop = FALSE]
  for (i in seq_len(nrow(templ))) {
    parts <- strsplit(templ$legacy_object[i], "{symbol}", fixed = TRUE)[[1]]
    prefix <- parts[1]
    suffix <- if (length(parts) > 1) parts[2] else ""
    if (startsWith(object, prefix) && endsWith(object, suffix) &&
        nchar(object) > nchar(prefix) + nchar(suffix)) {
      symbol <- substr(object, nchar(prefix) + 1, nchar(object) - nchar(suffix))
      if (grepl("^[A-Za-z0-9._-]+$", symbol)) return(list(row = templ[i, , drop = FALSE], symbol = symbol))
    }
  }
  NULL
}

rw_resolve_object <- function(row, symbol = NULL) {
  if (isTRUE(row$requires_symbol)) {
    if (is.null(symbol) || !nzchar(symbol)) {
      rw_config_error(paste0("Dataset '", row$dataset, "' requires a symbol (for example a ticker, currency or year)."))
    }
    return(sub("{symbol}", as.character(symbol), row$legacy_object, fixed = TRUE))
  }
  row$legacy_object
}

# Legacy pod metadata in the shape get_pod_meta() has always returned.
rw_pods <- function() {
  reg <- rw_registry()
  buckets <- rw_pod_buckets()
  out <- list()
  for (pod in names(buckets)) {
    rows <- reg[reg$pod == pod & reg$status != "retired", , drop = FALSE]
    plain <- unique(rows$legacy_object[!rows$requires_symbol])
    ess <- unique(rows$legacy_object[rows$essential])
    pr <- rows$legacy_object[rows$prices]
    out[[pod]] <- list(
      bucket = unname(buckets[[pod]]),
      datasets = if (length(plain)) plain else NA,
      essentials = if (length(ess)) ess else NA,
      prices = if (length(pr)) pr[1] else NA
    )
  }
  out
}
```

- [ ] **Step 4: Run the tests to verify they pass**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "registry")'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 0 | PASS 40 ]` or higher.

- [ ] **Step 5: Commit**

```bash
git add R/rw_registry.R tests/testthat/test-registry.R
git commit -m "Add the static dataset registry mapping R functions and legacy objects to API cells" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

### Task 5: Filesystem cache

**Files:**
- Create: `R/rw_cache.R`
- Create: `tests/testthat/test-cache.R`

**Interfaces:**
- Consumes: `rw_cache_dir()`, `rw_cache_max_bytes()`, `rw_abort()` from Task 1.
- Produces: `rw_cache_paths(bucket, object)` → `list(file, meta, part)`; `rw_cache_read_meta(meta_path)` → `list(bucket, object, size, fetched_at)` or `NULL`; `rw_cache_lookup(bucket, object)` → meta list or `NULL` (validates file+sidecar exist and sizes agree; evicts orphans); `rw_cache_is_fresh(meta, ttl_hours)`; `rw_cache_write_meta(bucket, object, size, fetched_at = as.numeric(Sys.time()))`; `rw_cache_commit(bucket, object, part, expected_size = NULL)` → cache file path; `rw_cache_evict(bucket, object)`; `rw_cache_entries()` data.frame `bucket, object, size, fetched_at, file`; `rw_cache_make_room(incoming_bytes)`; `rw_cache_materialise(bucket, object, path, force = FALSE)` → destination path; exported `rw_cache_info()` tibble with `age_hours`, exported `rw_cache_clear(bucket = NULL)`.

- [ ] **Step 1: Write the failing tests**

Create `tests/testthat/test-cache.R`:

```r
write_cached <- function(bucket, object, content = "a,b\n1,2\n", fetched_at = as.numeric(Sys.time())) {
  p <- rw_cache_paths(bucket, object)
  dir.create(dirname(p$file), recursive = TRUE, showWarnings = FALSE)
  writeLines(content, p$file, sep = "")
  rw_cache_write_meta(bucket, object, file.size(p$file), fetched_at = fetched_at)
  p
}

test_that("cache paths preserve the object's directory structure", {
  local_fresh_cache()
  p <- rw_cache_paths("equity_factors_research_pod", "statarb/spreads.feather")
  expect_equal(basename(p$file), "spreads.feather")
  expect_equal(basename(dirname(p$file)), "statarb")
  expect_equal(p$meta, paste0(p$file, ".meta.json"))
  expect_equal(p$part, paste0(p$file, ".part"))
})

test_that("lookup returns meta for a valid entry and NULL for a miss", {
  local_fresh_cache()
  expect_null(rw_cache_lookup("b", "o.csv"))
  write_cached("b", "o.csv")
  meta <- rw_cache_lookup("b", "o.csv")
  expect_equal(meta$size, 8)
  expect_equal(meta$object, "o.csv")
})

test_that("a sidecar written by rwPyTools is understood", {
  local_fresh_cache()
  p <- rw_cache_paths("b", "o.csv")
  dir.create(dirname(p$file), recursive = TRUE, showWarnings = FALSE)
  writeLines("abc", p$file, sep = "")
  writeLines('{"bucket": "b", "fetched_at": 1700000000.5, "object": "o.csv", "schema_version": 1, "size": 3}', p$meta)
  meta <- rw_cache_lookup("b", "o.csv")
  expect_equal(meta$fetched_at, 1700000000.5)
  expect_equal(meta$size, 3)
})

test_that("orphans and corrupt sidecars are misses and get cleaned up", {
  local_fresh_cache()
  p <- write_cached("b", "orphan-file.csv")
  unlink(p$meta)
  expect_null(rw_cache_lookup("b", "orphan-file.csv"))
  expect_false(file.exists(p$file))

  p2 <- write_cached("b", "orphan-meta.csv")
  unlink(p2$file)
  expect_null(rw_cache_lookup("b", "orphan-meta.csv"))
  expect_false(file.exists(p2$meta))

  p3 <- write_cached("b", "corrupt.csv")
  writeLines("{not json", p3$meta)
  expect_null(rw_cache_lookup("b", "corrupt.csv"))
  expect_false(file.exists(p3$file))

  p4 <- write_cached("b", "wrong-version.csv")
  writeLines('{"bucket":"b","object":"wrong-version.csv","size":8,"fetched_at":1,"schema_version":2}', p4$meta)
  expect_null(rw_cache_lookup("b", "wrong-version.csv"))
})

test_that("a size mismatch between file and sidecar is a miss", {
  local_fresh_cache()
  p <- write_cached("b", "o.csv")
  writeLines("truncated", p$file, sep = "")
  expect_null(rw_cache_lookup("b", "o.csv"))
})

test_that("freshness respects the window", {
  now <- as.numeric(Sys.time())
  expect_true(rw_cache_is_fresh(list(fetched_at = now - 3600), ttl_hours = 24))
  expect_false(rw_cache_is_fresh(list(fetched_at = now - 25 * 3600), ttl_hours = 24))
  expect_false(rw_cache_is_fresh(list(fetched_at = now), ttl_hours = 0))
})

test_that("commit verifies size, renames atomically and writes the sidecar", {
  local_fresh_cache()
  p <- rw_cache_paths("b", "dir/o.csv")
  dir.create(dirname(p$part), recursive = TRUE, showWarnings = FALSE)
  writeLines("12345", p$part, sep = "")
  out <- rw_cache_commit("b", "dir/o.csv", p$part, expected_size = 5)
  expect_equal(out, p$file)
  expect_false(file.exists(p$part))
  expect_true(file.exists(p$meta))
  expect_equal(rw_cache_lookup("b", "dir/o.csv")$size, 5)
  meta <- jsonlite::read_json(p$meta)
  expect_equal(meta$schema_version, 1)
  expect_equal(names(meta)[order(names(meta))], c("bucket", "fetched_at", "object", "schema_version", "size"))
})

test_that("commit refuses a truncated download and leaves no entry", {
  local_fresh_cache()
  p <- rw_cache_paths("b", "o.csv")
  dir.create(dirname(p$part), recursive = TRUE, showWarnings = FALSE)
  writeLines("123", p$part, sep = "")
  err <- tryCatch(rw_cache_commit("b", "o.csv", p$part, expected_size = 10), rw_api_error = function(e) e)
  expect_s3_class(err, "rw_api_error")
  expect_match(conditionMessage(err), "3 bytes")
  expect_match(conditionMessage(err), "10")
  expect_false(file.exists(p$part))
  expect_false(file.exists(p$file))
  expect_null(rw_cache_lookup("b", "o.csv"))
})

test_that("commit replaces an existing entry", {
  local_fresh_cache()
  write_cached("b", "o.csv", content = "old")
  p <- rw_cache_paths("b", "o.csv")
  writeLines("newer", p$part, sep = "")
  rw_cache_commit("b", "o.csv", p$part, expected_size = 5)
  expect_equal(readLines(p$file), "newer")
})

test_that("make_room evicts least recently fetched first", {
  local_fresh_cache()
  withr::local_envvar(RW_CACHE_MAX_BYTES = "20")
  write_cached("b", "old.csv", content = strrep("x", 8), fetched_at = 1000)
  write_cached("b", "mid.csv", content = strrep("x", 8), fetched_at = 2000)
  write_cached("b", "new.csv", content = strrep("x", 4), fetched_at = 3000)
  rw_cache_make_room(8)
  expect_null(rw_cache_lookup("b", "old.csv"))
  expect_false(is.null(rw_cache_lookup("b", "mid.csv")))
  expect_false(is.null(rw_cache_lookup("b", "new.csv")))
})

test_that("make_room is a no-op when the cap is zero", {
  local_fresh_cache()
  withr::local_envvar(RW_CACHE_MAX_BYTES = "0")
  write_cached("b", "a.csv", fetched_at = 1)
  rw_cache_make_room(1e12)
  expect_false(is.null(rw_cache_lookup("b", "a.csv")))
})

test_that("materialise places a copy at path/basename, creating nested dirs", {
  local_fresh_cache()
  write_cached("b", "statarb/spreads.csv", content = "spread")
  dest_root <- withr::local_tempdir()
  dest <- rw_cache_materialise("b", "statarb/spreads.csv", file.path(dest_root, "data", "fx"))
  expect_equal(dest, file.path(dest_root, "data", "fx", "spreads.csv"))
  expect_true(file.exists(dest))
  expect_equal(readLines(dest), "spread")
})

test_that("materialise refreshes when forced or when sizes differ", {
  local_fresh_cache()
  p <- write_cached("b", "o.csv", content = "abc")
  dest_root <- withr::local_tempdir()
  dest <- rw_cache_materialise("b", "o.csv", dest_root)
  writeLines("zzz", dest, sep = "")
  expect_equal(readLines(rw_cache_materialise("b", "o.csv", dest_root)), "zzz")
  writeLines("abcdef", p$file, sep = "")
  rw_cache_write_meta("b", "o.csv", 6)
  expect_equal(readLines(rw_cache_materialise("b", "o.csv", dest_root)), "abcdef")
  writeLines("qqqqqq", dest, sep = "")
  expect_equal(readLines(rw_cache_materialise("b", "o.csv", dest_root, force = TRUE)), "abcdef")
})

test_that("cache info and clear work", {
  local_fresh_cache()
  write_cached("b1", "a.csv", fetched_at = as.numeric(Sys.time()) - 7200)
  write_cached("b2", "c.csv")
  info <- rw_cache_info()
  expect_equal(nrow(info), 2)
  expect_true(all(c("bucket", "object", "size", "fetched_at", "age_hours") %in% names(info)))
  expect_true(info$age_hours[info$bucket == "b1"] >= 1.9)
  rw_cache_clear(bucket = "b1")
  expect_equal(rw_cache_info()$bucket, "b2")
  rw_cache_clear()
  expect_equal(nrow(rw_cache_info()), 0)
})
```

- [ ] **Step 2: Run the tests to verify they fail**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "cache")'`
Expected: failures with `could not find function "rw_cache_paths"`.

- [ ] **Step 3: Create R/rw_cache.R**

```r
# Filesystem cache. Layout and sidecar schema are identical to rwPyTools so
# one directory can serve both packages:
#
#   <cache_dir>/<bucket>/<object>
#   <cache_dir>/<bucket>/<object>.meta.json
#     {"schema_version":1,"bucket":..,"object":..,"size":..,"fetched_at":..}
#
# Downloads land in <object>.part and are renamed into place only after the
# byte count matches; the sidecar is written last. A hit needs both files
# present with agreeing sizes.

rw_cache_meta_version <- 1L

rw_cache_paths <- function(bucket, object) {
  if (grepl("(^|/)\\.\\.(/|$)", object)) stop("object name must not contain '..': ", object)
  file <- file.path(rw_cache_dir(), bucket, object)
  list(file = file, meta = paste0(file, ".meta.json"), part = paste0(file, ".part"))
}

rw_cache_read_meta <- function(meta_path) {
  meta <- tryCatch(jsonlite::read_json(meta_path, simplifyVector = TRUE), error = function(e) NULL)
  if (!is.list(meta)) return(NULL)
  version <- suppressWarnings(as.integer(meta$schema_version))
  if (length(version) != 1 || is.na(version) || version != rw_cache_meta_version) return(NULL)
  if (is.null(meta$bucket) || is.null(meta$object) || is.null(meta$size) || is.null(meta$fetched_at)) return(NULL)
  list(bucket = as.character(meta$bucket), object = as.character(meta$object),
       size = as.numeric(meta$size), fetched_at = as.numeric(meta$fetched_at))
}

rw_cache_lookup <- function(bucket, object) {
  p <- rw_cache_paths(bucket, object)
  if (!file.exists(p$file) || !file.exists(p$meta)) {
    rw_cache_evict(bucket, object)
    return(NULL)
  }
  meta <- rw_cache_read_meta(p$meta)
  if (is.null(meta) || file.size(p$file) != meta$size) {
    rw_cache_evict(bucket, object)
    return(NULL)
  }
  meta
}

rw_cache_is_fresh <- function(meta, ttl_hours) {
  if (is.null(meta) || is.na(ttl_hours) || ttl_hours <= 0) return(FALSE)
  (as.numeric(Sys.time()) - meta$fetched_at) < ttl_hours * 3600
}

rw_cache_write_meta <- function(bucket, object, size, fetched_at = as.numeric(Sys.time())) {
  p <- rw_cache_paths(bucket, object)
  dir.create(dirname(p$meta), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(p$meta, ".tmp")
  jsonlite::write_json(
    list(schema_version = rw_cache_meta_version, bucket = bucket, object = object,
         size = as.numeric(size), fetched_at = as.numeric(fetched_at)),
    tmp, auto_unbox = TRUE, digits = NA
  )
  if (file.exists(p$meta)) unlink(p$meta)
  if (!file.rename(tmp, p$meta)) {
    unlink(tmp)
    stop("could not write cache sidecar for ", object)
  }
  invisible(p$meta)
}

rw_cache_commit <- function(bucket, object, part, expected_size = NULL) {
  p <- rw_cache_paths(bucket, object)
  if (!file.exists(part)) stop("rwRtools internal error: no downloaded file at ", part)
  actual <- file.size(part)
  if (!is.null(expected_size) && !is.na(expected_size) && actual != expected_size) {
    unlink(part)
    rw_abort("rw_api_error",
             paste0("Download of '", object, "' returned ", actual, " bytes but the API advertised ",
                    expected_size, "; not caching a truncated object."),
             status = NULL, request_id = NULL)
  }
  if (file.exists(p$file)) unlink(p$file)
  if (!file.rename(part, p$file)) {
    unlink(part)
    stop("could not move the downloaded file into the cache: ", p$file)
  }
  tryCatch(rw_cache_write_meta(bucket, object, actual), error = function(e) {
    unlink(p$file)
    stop(e)
  })
  invisible(p$file)
}

rw_cache_evict <- function(bucket, object) {
  p <- rw_cache_paths(bucket, object)
  unlink(c(p$file, p$meta, p$part, paste0(p$meta, ".tmp")))
  invisible(NULL)
}

rw_cache_entries <- function() {
  empty <- data.frame(bucket = character(), object = character(), size = numeric(),
                      fetched_at = numeric(), file = character(), stringsAsFactors = FALSE)
  root <- rw_cache_dir()
  if (!dir.exists(root)) return(empty)
  metas <- list.files(root, pattern = "\\.meta\\.json$", recursive = TRUE, full.names = TRUE)
  rows <- lapply(metas, function(m) {
    meta <- rw_cache_read_meta(m)
    file <- sub("\\.meta\\.json$", "", m)
    if (is.null(meta) || !file.exists(file)) return(NULL)
    data.frame(bucket = meta$bucket, object = meta$object, size = file.size(file),
               fetched_at = meta$fetched_at, file = file, stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) return(empty)
  do.call(rbind, rows)
}

rw_cache_make_room <- function(incoming_bytes) {
  max_bytes <- rw_cache_max_bytes()
  if (is.na(max_bytes) || max_bytes <= 0) return(invisible(NULL))
  entries <- rw_cache_entries()
  total <- sum(entries$size)
  if (total + incoming_bytes <= max_bytes) return(invisible(NULL))
  entries <- entries[order(entries$fetched_at), , drop = FALSE]
  for (i in seq_len(nrow(entries))) {
    if (total + incoming_bytes <= max_bytes) break
    rw_cache_evict(entries$bucket[i], entries$object[i])
    total <- total - entries$size[i]
  }
  invisible(NULL)
}

# Place the cached object at path/basename(object), where legacy callers
# expect it. Hard link when the filesystem allows, copy otherwise.
rw_cache_materialise <- function(bucket, object, path, force = FALSE) {
  src <- rw_cache_paths(bucket, object)$file
  if (!file.exists(src)) stop("rwRtools internal error: cache file missing for ", object)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  dest <- file.path(path, basename(object))
  if (normalizePath(dest, mustWork = FALSE) == normalizePath(src, mustWork = FALSE)) return(dest)
  if (!force && file.exists(dest) && file.size(dest) == file.size(src)) return(dest)
  if (file.exists(dest)) unlink(dest)
  linked <- suppressWarnings(tryCatch(file.link(src, dest), error = function(e) FALSE))
  if (!isTRUE(linked) && !file.copy(src, dest, overwrite = TRUE)) {
    stop("could not place ", basename(object), " in ", path)
  }
  dest
}

#' Inspect the local data cache
#'
#' Lists every object rwRtools has cached, with its size and age. The cache
#' lives at `RW_CACHE_DIR` (default: the platform cache directory) and is
#' shared with rwPyTools when both point at the same directory.
#'
#' @return A tibble with columns `bucket`, `object`, `size`, `fetched_at`,
#'   `age_hours` and `file`.
#' @export
#'
#' @examples
#' rw_cache_info()
rw_cache_info <- function() {
  entries <- rw_cache_entries()
  entries$age_hours <- (as.numeric(Sys.time()) - entries$fetched_at) / 3600
  dplyr::as_tibble(entries[, c("bucket", "object", "size", "fetched_at", "age_hours", "file")])
}

#' Clear the local data cache
#'
#' Removes cached objects and their sidecars, for every bucket or for one.
#' The next call to a data function re-downloads.
#'
#' @param bucket Optional bucket name (see `rw_cache_info()`) to restrict the clear to.
#' @return Invisibly, the number of objects removed.
#' @export
#'
#' @examples
#' \dontrun{
#' rw_cache_clear()
#' rw_cache_clear(bucket = "macro_research_pod")
#' }
rw_cache_clear <- function(bucket = NULL) {
  entries <- rw_cache_entries()
  if (!is.null(bucket)) entries <- entries[entries$bucket == bucket, , drop = FALSE]
  for (i in seq_len(nrow(entries))) rw_cache_evict(entries$bucket[i], entries$object[i])
  invisible(nrow(entries))
}
```

- [ ] **Step 4: Run the tests to verify they pass**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "cache")'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 0 | PASS 45 ]` or higher. If `file.link()` is unavailable on the test filesystem the copy fallback still satisfies every test.

- [ ] **Step 5: Commit**

```bash
git add R/rw_cache.R tests/testthat/test-cache.R
git commit -m "Add the rwPyTools-compatible filesystem cache with atomic commits and eviction" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

### Task 6: CDN downloads

**Files:**
- Create: `R/rw_download.R`
- Create: `tests/testthat/test-download.R`

**Interfaces:**
- Consumes: `rw_user_agent()`, `rw_request_timeout()`, `rw_download_concurrency()`, `rw_abort()`, `rw_scrub_url()`, `rw_api_condition()`; Task 3 `rw_api_file()` and Task 2 `local_authed()` in tests.
- Produces: `rw_download_to_part(url, part, expected_size = NULL)` → bytes written, raising `rw_signed_url_expired` on CDN 401/403/410 and `rw_api_error` on other failures or size mismatch, never leaving a `.part` behind on failure; `rw_download_many(urls, parts, expected_sizes, concurrency = rw_download_concurrency())` → list of `list(ok, status, error)` in input order; `rw_head_size(url)` → numeric size or `NA`.

- [ ] **Step 1: Write the failing tests**

Create `tests/testthat/test-download.R`:

```r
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

test_that("head size reads the public bucket or returns NA", {
  size <- rw_head_size(paste0(rw_public_base_url(), "/tlaq_public/main_asset_classes_daily_ohlc.csv"))
  expect_true(is.na(size) || size > 0)
  expect_true(is.na(rw_head_size(paste0(rw_public_base_url(), "/tlaq_public/nope.csv"))))
})
```

- [ ] **Step 2: Run the tests to verify they fail**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "download")'`
Expected: failures with `could not find function "rw_download_to_part"`.

- [ ] **Step 3: Create R/rw_download.R**

```r
# Streaming downloads from the CDN. Single downloads use httr2 and stream to
# a .part file; fan-out uses curl::multi_download in bounded chunks. Both
# verify the byte count against the size rw-api advertised.

rw_download_request <- function(url) {
  req <- httr2::request(url)
  req <- httr2::req_user_agent(req, rw_user_agent())
  req <- httr2::req_options(req, connecttimeout = 30L, low_speed_limit = 1024L, low_speed_time = 120L)
  httr2::req_error(req, is_error = function(resp) FALSE)
}

rw_download_to_part <- function(url, part, expected_size = NULL) {
  dir.create(dirname(part), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(part)) unlink(part)
  fail <- function(class, message, status = NULL) {
    unlink(part)
    rw_abort(class, message, status = status, request_id = NULL)
  }
  resp <- tryCatch(
    httr2::req_perform(rw_download_request(url), path = part),
    httr2_failure = function(e) fail("rw_api_error", paste0("Download failed: ", rw_scrub_url(conditionMessage(e))))
  )
  status <- httr2::resp_status(resp)
  if (status %in% c(401L, 403L, 410L)) {
    fail(c("rw_signed_url_expired", "rw_api_error"),
         paste0("The CDN rejected the signed URL (HTTP ", status, "); it has probably expired."), status)
  }
  if (status >= 400) fail("rw_api_error", paste0("CDN download failed with HTTP ", status, "."), status)
  written <- file.size(part)
  if (!is.null(expected_size) && !is.na(expected_size)) {
    cl <- suppressWarnings(as.numeric(httr2::resp_header(resp, "Content-Length")))
    if (length(cl) == 1 && !is.na(cl) && cl != expected_size) {
      fail("rw_api_error", paste0("CDN Content-Length ", cl, " does not match the advertised size ", expected_size, "."), status)
    }
    if (written != expected_size) {
      fail("rw_api_error", paste0("Download ended after ", written, " bytes but the API advertised ", expected_size, " bytes."), status)
    }
  }
  written
}

rw_download_many <- function(urls, parts, expected_sizes, concurrency = rw_download_concurrency()) {
  n <- length(urls)
  results <- vector("list", n)
  if (n == 0) return(results)
  for (p in unique(dirname(parts))) dir.create(p, recursive = TRUE, showWarnings = FALSE)
  unlink(parts[file.exists(parts)])
  chunks <- split(seq_len(n), ceiling(seq_len(n) / max(1L, concurrency)))
  for (chunk in chunks) {
    res <- curl::multi_download(urls[chunk], destfiles = parts[chunk], resume = FALSE, progress = FALSE,
                                multiplex = TRUE, useragent = rw_user_agent())
    for (k in seq_along(chunk)) {
      i <- chunk[k]
      status <- suppressWarnings(as.numeric(res$status_code[k]))
      ok <- isTRUE(res$success[k]) && !is.na(status) && status == 200 &&
        file.exists(parts[i]) &&
        (is.na(expected_sizes[i]) || file.size(parts[i]) == expected_sizes[i])
      err <- NULL
      if (!ok) {
        err <- if (!is.na(res$error[k]) && nzchar(res$error[k])) res$error[k]
               else if (!is.na(status) && status != 200) paste0("HTTP ", status)
               else paste0("size mismatch: got ", file.size(parts[i]), " bytes, expected ", expected_sizes[i])
        unlink(parts[i])
      }
      results[[i]] <- list(ok = ok, status = status, error = err)
    }
  }
  results
}

rw_head_size <- function(url) {
  req <- httr2::req_method(rw_download_request(url), "HEAD")
  req <- httr2::req_timeout(req, rw_request_timeout())
  resp <- tryCatch(httr2::req_perform(req), httr2_failure = function(e) NULL)
  if (is.null(resp) || httr2::resp_status(resp) >= 400) return(NA_real_)
  cl <- httr2::resp_header(resp, "Content-Length")
  if (is.null(cl)) return(NA_real_)
  size <- suppressWarnings(as.numeric(cl))
  if (is.na(size) || size <= 0) NA_real_ else size
}
```

- [ ] **Step 4: Run the tests to verify they pass**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "download")'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 0 | PASS 20 ]` or higher. If `curl::multi_download()` rejects `useragent`, drop that argument; the user agent on fan-out downloads is not load-bearing.

- [ ] **Step 5: Commit**

```bash
git add R/rw_download.R tests/testthat/test-download.R
git commit -m "Add verified streaming downloads from the CDN, single and fan-out" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

### Task 7: Authentication and key discovery

**Files:**
- Create: `R/rw_auth.R`
- Create: `tests/testthat/test-auth.R`

**Interfaces:**
- Consumes: Task 1 config/state, Task 3 `rw_api_datasets()`.
- Produces: exported `rwlab_data_auth(api_key = NULL, env_file = NULL, base_url = NULL, prompt = interactive(), ...)` returning `TRUE` invisibly; `rw_resolve_key(api_key = NULL, env_file = NULL, prompt = FALSE)` → key string or `NULL` (`env_file = FALSE` skips re-reading `.Renviron` files); `rw_key_file_path()`, `rw_read_key_file()`, `rw_write_key_file(key)`; `rw_prompt_key()`; `rw_offer_save_key(key)`; `rw_validate_key(key, base_url)`; `rw_set_auth(key, base_url)`; `rw_ensure_auth()`; `rw_no_key_message()`.

- [ ] **Step 1: Write the failing tests**

Create `tests/testthat/test-auth.R`:

```r
no_ambient_key <- function(env = parent.frame()) {
  withr::local_envvar(RW_API_KEY = "", RWPYTOOLS_API_KEY = "", RW_CONFIG_DIR = withr::local_tempdir(.local_envir = env), .local_envir = env)
  rw_reset_state()
  withr::defer(rw_reset_state(), envir = env)
}

test_that("an explicit key wins and is trimmed", {
  no_ambient_key()
  expect_equal(rw_resolve_key(api_key = "  k1\n", env_file = FALSE), "k1")
})

test_that("RW_API_KEY then RWPYTOOLS_API_KEY are read from the environment", {
  no_ambient_key()
  withr::local_envvar(RW_API_KEY = " k2 ")
  expect_equal(rw_resolve_key(env_file = FALSE), "k2")
  withr::local_envvar(RW_API_KEY = "", RWPYTOOLS_API_KEY = "k3")
  expect_equal(rw_resolve_key(env_file = FALSE), "k3")
})

test_that("env_file is loaded before the lookup", {
  no_ambient_key()
  f <- withr::local_tempfile(fileext = ".Renviron")
  writeLines("RW_API_KEY=k4", f)
  expect_equal(rw_resolve_key(env_file = f), "k4")
  expect_error(rw_resolve_key(env_file = file.path(tempdir(), "does-not-exist.Renviron")), class = "rw_config_error")
})

test_that("the key file is read with whitespace trimmed", {
  no_ambient_key()
  rw_write_key_file("k5")
  expect_true(file.exists(rw_key_file_path()))
  writeLines("  k5  \n", rw_key_file_path())
  expect_equal(rw_resolve_key(env_file = FALSE), "k5")
})

test_that("no key and no prompt resolves to NULL", {
  no_ambient_key()
  expect_null(rw_resolve_key(env_file = FALSE, prompt = FALSE))
})

test_that("the prompt path stores the key for the session", {
  no_ambient_key()
  testthat::local_mocked_bindings(rw_prompt_key = function() FAKE_KEY, rw_offer_save_key = function(key) invisible(NULL))
  expect_equal(rw_resolve_key(env_file = FALSE, prompt = TRUE), FAKE_KEY)
  expect_equal(Sys.getenv("RW_API_KEY"), FAKE_KEY)
})

test_that("rwlab_data_auth authenticates against the api and masks the key", {
  no_ambient_key()
  expect_message(rwlab_data_auth(api_key = FAKE_KEY, env_file = FALSE, prompt = FALSE), "ab...ab")
  expect_true(isTRUE(the$authenticated))
  expect_equal(the$api_key, FAKE_KEY)
  expect_equal(the$base_url, Sys.getenv("RW_API_BASE_URL"))
})

test_that("rwlab_data_auth rejects a bad key with rw_auth_error and does not leak it", {
  no_ambient_key()
  err <- tryCatch(rwlab_data_auth(api_key = "deadbeefdeadbeef", env_file = FALSE, prompt = FALSE), rw_auth_error = function(e) e)
  expect_s3_class(err, "rw_auth_error")
  expect_false(grepl("deadbeefdeadbeef", conditionMessage(err), fixed = TRUE))
  expect_false(isTRUE(the$authenticated))
})

test_that("rwlab_data_auth with no key available explains what to do", {
  no_ambient_key()
  err <- tryCatch(rwlab_data_auth(env_file = FALSE, prompt = FALSE), rw_config_error = function(e) e)
  expect_s3_class(err, "rw_config_error")
  expect_match(conditionMessage(err), "RW_API_KEY")
  expect_match(conditionMessage(err), "\\.Renviron")
})

test_that("oauth_email is accepted and ignored with a message; other extras error", {
  no_ambient_key()
  expect_message(rwlab_data_auth(api_key = FAKE_KEY, env_file = FALSE, prompt = FALSE, oauth_email = "x@y.z"), "oauth_email")
  expect_error(rwlab_data_auth(api_key = FAKE_KEY, env_file = FALSE, prompt = FALSE, bogus = 1), "unused argument")
})

test_that("base_url argument overrides the environment", {
  no_ambient_key()
  err <- tryCatch(rwlab_data_auth(api_key = FAKE_KEY, env_file = FALSE, prompt = FALSE, base_url = "http://127.0.0.1:1"), rw_api_error = function(e) e)
  expect_s3_class(err, "rw_api_error")
})

test_that("rw_ensure_auth authenticates implicitly from the environment", {
  no_ambient_key()
  withr::local_envvar(RW_API_KEY = FAKE_KEY)
  expect_true(rw_ensure_auth())
  expect_true(isTRUE(the$authenticated))
  expect_true(rw_ensure_auth())
})

test_that("rw_ensure_auth fails clearly without any key", {
  no_ambient_key()
  testthat::local_mocked_bindings(rw_resolve_key = function(...) NULL)
  expect_error(rw_ensure_auth(), class = "rw_config_error")
})
```

- [ ] **Step 2: Run the tests to verify they fail**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "auth")'`
Expected: failures with `could not find function "rw_resolve_key"`.

- [ ] **Step 3: Create R/rw_auth.R**

```r
#' Authenticate to the Robot Wealth API
#'
#' Finds your Robot Wealth API key, checks it against the API and stores it
#' for the session. Existing notebooks that call `rwlab_data_auth()` with no
#' arguments keep working: the key is looked up, in order, from the `api_key`
#' argument, the `RW_API_KEY` environment variable (`RWPYTOOLS_API_KEY` is
#' also accepted), a key file saved by an earlier prompt, and finally an
#' interactive prompt.
#'
#' The simplest durable setup is a line `RW_API_KEY=<your key>` in your
#' `.Renviron` (`usethis::edit_r_environ()`), which R loads at startup.
#'
#' Data functions authenticate on demand when a key is discoverable without a
#' prompt, so calling this function first is optional but gives an immediate
#' error if the key is wrong.
#'
#' @param api_key Your API key. Prefer the environment variable over pasting
#'   keys into notebooks.
#' @param env_file Path to a `.Renviron`-style file to load before looking the
#'   key up (useful in Colab: upload a file and point at it). `NULL` (default)
#'   re-reads `./.Renviron` and `~/.Renviron`; `FALSE` skips that.
#' @param base_url API base URL. Defaults to `RW_API_BASE_URL` or production.
#' @param prompt Whether to prompt for a key when none is found. Defaults to
#'   `interactive()`.
#' @param ... Ignored. `oauth_email`, used by the retired Google OAuth flow, is
#'   accepted for backwards compatibility and produces a message.
#'
#' @return `TRUE`, invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' rwlab_data_auth()
#' rwlab_data_auth(env_file = "/content/drive/MyDrive/.Renviron")
#' }
rwlab_data_auth <- function(api_key = NULL, env_file = NULL, base_url = NULL, prompt = interactive(), ...) {
  dots <- list(...)
  if ("oauth_email" %in% names(dots)) {
    message("rwlab_data_auth(): `oauth_email` is no longer used. Authentication is by Robot Wealth API key; see ?rwlab_data_auth.")
    dots$oauth_email <- NULL
  }
  if (length(dots) > 0) {
    stop("unused argument(s) in rwlab_data_auth(): ", paste(names(dots), collapse = ", "), call. = FALSE)
  }
  key <- rw_resolve_key(api_key = api_key, env_file = env_file, prompt = prompt)
  if (is.null(key)) rw_config_error(rw_no_key_message())
  url <- rw_or(base_url, rw_env("RW_API_BASE_URL", rw_default_base_url()))
  rw_validate_key(key, url)
  rw_set_auth(key, url)
  message("Authenticated to the Robot Wealth API (key ", rw_mask_key(key), ").")
  invisible(TRUE)
}

rw_no_key_message <- function() {
  paste0(
    "No Robot Wealth API key found. Copy your key from your Robot Wealth member dashboard, then either\n",
    "  * add the line RW_API_KEY=<your key> to your .Renviron (usethis::edit_r_environ()) and restart R, or\n",
    "  * call rwlab_data_auth(api_key = \"<your key>\"), or\n",
    "  * call rwlab_data_auth(env_file = \"path/to/.Renviron\") to load a key from a file."
  )
}

rw_resolve_key <- function(api_key = NULL, env_file = NULL, prompt = FALSE) {
  if (!is.null(api_key) && nzchar(trimws(api_key))) return(trimws(api_key))
  if (is.character(env_file)) {
    if (!file.exists(env_file)) rw_config_error(paste0("env_file not found: ", env_file))
    readRenviron(env_file)
  } else if (is.null(env_file)) {
    for (f in c(".Renviron", path.expand("~/.Renviron"))) if (file.exists(f)) readRenviron(f)
  }
  for (var in c("RW_API_KEY", "RWPYTOOLS_API_KEY")) {
    value <- trimws(Sys.getenv(var, unset = ""))
    if (nzchar(value)) return(value)
  }
  from_file <- rw_read_key_file()
  if (!is.null(from_file)) return(from_file)
  if (isTRUE(prompt)) {
    key <- rw_prompt_key()
    if (!is.null(key) && nzchar(key)) {
      Sys.setenv(RW_API_KEY = key)
      rw_offer_save_key(key)
      return(key)
    }
  }
  NULL
}

rw_key_file_path <- function() file.path(rw_config_dir(), "api_key")

rw_read_key_file <- function() {
  p <- rw_key_file_path()
  if (!file.exists(p)) return(NULL)
  lines <- trimws(readLines(p, n = 1, warn = FALSE))
  if (length(lines) == 1 && nzchar(lines)) lines else NULL
}

rw_write_key_file <- function(key) {
  p <- rw_key_file_path()
  dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
  writeLines(key, p)
  Sys.chmod(p, mode = "0600", use_umask = FALSE)
  invisible(p)
}

rw_prompt_key <- function() {
  msg <- paste0("Paste your Robot Wealth API key. Input is hidden where the console supports it; ",
                "Colab echoes it, so there prefer rwlab_data_auth(env_file = ...): ")
  key <- tryCatch(askpass::askpass(msg), error = function(e) NULL)
  if (is.null(key)) key <- readline(msg)
  trimws(key)
}

rw_offer_save_key <- function(key) {
  question <- paste0("Save this key to ", rw_key_file_path(), " so future sessions on this machine need no prompt? [y/N] ")
  answer <- tryCatch(readline(question), error = function(e) "")
  if (tolower(substr(trimws(answer), 1, 1)) == "y") {
    rw_write_key_file(key)
    message("Key saved.")
  }
  invisible(NULL)
}

rw_validate_key <- function(key, base_url) {
  tryCatch(
    rw_api_datasets("macro", api_key = key, base_url = base_url),
    rw_auth_error = function(e) {
      rw_abort(c("rw_auth_error", "rw_api_error"),
               paste0("The Robot Wealth API rejected this API key (", rw_mask_key(key), "). Check RW_API_KEY or the key you passed."),
               status = 401L, request_id = e$request_id)
    }
  )
  invisible(TRUE)
}

rw_set_auth <- function(key, base_url) {
  the$api_key <- key
  the$base_url <- base_url
  the$authenticated <- TRUE
  invisible(TRUE)
}

rw_ensure_auth <- function() {
  if (isTRUE(the$authenticated)) return(invisible(TRUE))
  key <- rw_resolve_key(prompt = FALSE)
  if (is.null(key)) rw_config_error(rw_no_key_message())
  url <- rw_base_url()
  rw_validate_key(key, url)
  rw_set_auth(key, url)
  invisible(TRUE)
}
```

- [ ] **Step 4: Run the tests to verify they pass**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "auth")'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 0 | PASS 22 ]` or higher.

- [ ] **Step 5: Commit**

```bash
git add R/rw_auth.R tests/testthat/test-auth.R
git commit -m "Add API-key discovery, validation and session auth for rwlab_data_auth" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

### Task 8: Fetch orchestration, readers and the new public functions

**Files:**
- Create: `R/rw_fetch.R`
- Create: `R/rw_public.R`
- Modify: `R/feather_io.R` (add `rw_read_parquet()`)
- Create: `tests/testthat/test-fetch.R`
- Create: `tests/testthat/test-public.R`

**Interfaces:**
- Consumes: everything from Tasks 1 to 7.
- Produces: `rw_fetch(row, symbol = NULL, path = NULL, force_update = TRUE, ttl_hours = rw_cache_ttl_hours())` → `list(file, local, bucket, object, format, from_cache)`; `rw_fetch_fn(fn, symbol = NULL, path = NULL, force_update = TRUE)`; `rw_fetch_many(row, symbols, path = NULL, force_update = TRUE, ttl_hours = rw_cache_ttl_hours(), on_error = c("stop", "skip"))` → named list keyed by symbol of the same result shape (failed symbols dropped when `on_error = "skip"`); `rw_fetch_many_fn(fn, symbols, path = NULL, force_update = TRUE, on_error = "stop")`; `rw_retired_stop(fn)`; `rw_read(file, format)`; `rw_read_parquet(path, ...)`; exported `rw_get(namespace, dataset, schema, symbol = NULL, path = NULL, force_update = TRUE)` and `rw_datasets(namespace)`.

- [ ] **Step 1: Write the failing fetch tests**

Create `tests/testthat/test-fetch.R`:

```r
stale_sidecar <- function(bucket, object, hours = 48) {
  meta <- rw_cache_lookup(bucket, object)
  rw_cache_write_meta(bucket, object, meta$size, fetched_at = as.numeric(Sys.time()) - hours * 3600)
}

test_that("first fetch mints and downloads, second fetch within the window is served from cache", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  row <- rw_registry_lookup_fn("macro_get_rates")
  first <- rw_fetch(row)
  expect_false(first$from_cache)
  expect_true(file.exists(first$file))
  expect_equal(first$object, "tbill_rates.csv")
  expect_equal(first$bucket, "macro_research_pod")
  expect_equal(first$format, "csv")
  expect_null(first$local)
  expect_equal(fake_state()$mints, 1)
  second <- rw_fetch(row)
  expect_true(second$from_cache)
  expect_equal(fake_state()$mints, 1)
})

test_that("a stale entry is refreshed and force_update = FALSE reuses any entry", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  row <- rw_registry_lookup_fn("macro_get_rates")
  rw_fetch(row)
  stale_sidecar(row$bucket, row$legacy_object)
  expect_true(rw_fetch(row, force_update = FALSE)$from_cache)
  expect_equal(fake_state()$mints, 1)
  expect_false(rw_fetch(row, force_update = TRUE)$from_cache)
  expect_equal(fake_state()$mints, 2)
})

test_that("a zero window always downloads", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  withr::local_envvar(RW_CACHE_TTL = "0")
  row <- rw_registry_lookup_fn("macro_get_rates")
  rw_fetch(row)
  rw_fetch(row)
  expect_equal(fake_state()$mints, 2)
})

test_that("an expired signed url is re-minted exactly once", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  fake_config(cdn_fail_remaining = 1, cdn_fail_status = 403)
  withr::defer(fake_reset())
  res <- rw_fetch(rw_registry_lookup_fn("macro_get_rates"))
  expect_false(res$from_cache)
  expect_equal(fake_state()$mints, 2)
  fake_config(cdn_fail_remaining = 5, cdn_fail_status = 403)
  local_fresh_cache()
  expect_error(rw_fetch(rw_registry_lookup_fn("macro_get_rates")), class = "rw_signed_url_expired")
})

test_that("path materialises the file where legacy callers expect it", {
  local_authed()
  local_fresh_cache()
  dest <- withr::local_tempdir()
  row <- rw_registry_lookup_cell("equities", "statarb", "spreads")
  res <- rw_fetch(row, path = dest)
  expect_equal(res$local, file.path(dest, "spreads.feather"))
  expect_true(file.exists(res$local))
  expect_equal(file.size(res$local), file.size(res$file))
})

test_that("symbol-templated rows need a symbol and cache per symbol", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  row <- rw_registry_lookup_fn("macro_get_historical_short_sale")
  expect_error(rw_fetch(row), class = "rw_config_error")
  res <- rw_fetch(row, symbol = "2023")
  expect_equal(res$object, "ib_shortstock_2023.csv.gzip")
  expect_equal(res$format, "csv.gz")
  df <- rw_read(res$file, res$format)
  expect_equal(nrow(df), 5)
})

test_that("retired rows raise rw_dataset_retired without touching the network", {
  local_authed()
  fake_reset()
  expect_error(rw_fetch(rw_registry_lookup_fn("crypto_get_futures")), class = "rw_dataset_retired")
  expect_error(rw_retired_stop("macro_get_nyse_holidays"), "macro_get_nyse_holidays\\(\\) is retired", class = "rw_dataset_retired")
  expect_equal(fake_state()$mints, 0)
})

test_that("public TLAQ objects download without a key and without minting", {
  rw_reset_state()
  withr::defer(rw_reset_state())
  local_fresh_cache()
  fake_reset()
  reg <- rw_registry()
  row <- reg[reg$pod == "TLAQ" & reg$prices, ][1, ]
  res <- rw_fetch(row)
  expect_true(file.exists(res$file))
  expect_equal(fake_state()$mints, 0)
  expect_true(rw_fetch(row)$from_cache)
})

test_that("rw_fetch_many partitions cache hits from misses and keeps input order", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  row <- rw_registry_lookup_fn("fx_get_daily_OHLC")
  res <- rw_fetch_many(row, c("GBPUSD", "EURUSD"))
  expect_equal(names(res), c("GBPUSD", "EURUSD"))
  expect_equal(fake_state()$mints, 2)
  expect_true(all(file.exists(vapply(res, function(r) r$file, ""))))
  again <- rw_fetch_many(row, c("EURUSD", "GBPUSD"))
  expect_equal(fake_state()$mints, 2)
  expect_true(all(vapply(again, function(r) r$from_cache, logical(1))))
})

test_that("rw_fetch_many re-mints once for a rejected url and honours on_error", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  row <- rw_registry_lookup_fn("fx_get_daily_OHLC")
  fake_config(cdn_fail_remaining = 1, cdn_fail_status = 403)
  res <- rw_fetch_many(row, c("EURUSD", "GBPUSD"))
  expect_equal(length(res), 2)
  expect_equal(fake_state()$mints, 3)
  fake_reset()
  err <- tryCatch(rw_fetch_many(row, c("EURUSD", "NOPE")), rw_api_error = function(e) e)
  expect_s3_class(err, "rw_not_found_error")
  expect_match(conditionMessage(err), "NOPE")
  expect_warning(skipped <- rw_fetch_many(row, c("EURUSD", "NOPE"), on_error = "skip"), "NOPE")
  expect_equal(names(skipped), "EURUSD")
})

test_that("rw_read dispatches on format", {
  d <- withr::local_tempdir()
  csv <- file.path(d, "a.csv"); readr::write_csv(data.frame(x = 1:2), csv)
  expect_equal(nrow(rw_read(csv, "csv")), 2)
  fe <- file.path(d, "a.feather"); arrow::write_feather(data.frame(x = 1:3), fe)
  expect_equal(nrow(rw_read(fe, "feather")), 3)
  pq <- file.path(d, "a.parquet"); arrow::write_parquet(data.frame(x = 1:4), pq)
  expect_equal(nrow(rw_read(pq, "parquet")), 4)
  expect_error(rw_read(csv, "xml"), "does not know how to read")
})
```

- [ ] **Step 2: Write the failing public-function tests**

Create `tests/testthat/test-public.R`:

```r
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
```

- [ ] **Step 3: Run the tests to verify they fail**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "fetch|public")'`
Expected: failures with `could not find function "rw_fetch"`.

- [ ] **Step 4: Add rw_read_parquet to R/feather_io.R**

Append to the end of `R/feather_io.R`:

```r

# Same ALTREP handling for parquet, which arrow reads through the same path.
rw_read_parquet <- function(path, ...) {
  old <- options(arrow.use_altrep = FALSE)
  on.exit(options(old), add = TRUE)
  arrow::read_parquet(path, ...)
}
```

- [ ] **Step 5: Create R/rw_fetch.R**

```r
# The fetch pipeline every data function runs through:
#   registry row -> cache check -> mint signed URL -> stream to .part ->
#   verify + commit -> materialise into `path` -> read.
# rw_fetch() handles one object; rw_fetch_many() handles symbol fan-out.

rw_fetch <- function(row, symbol = NULL, path = NULL, force_update = TRUE, ttl_hours = rw_cache_ttl_hours()) {
  if (identical(row$status, "retired")) {
    stop(rw_retired_condition(row$r_function, row$legacy_object, row$note, row$replacement))
  }
  object <- rw_resolve_object(row, symbol)
  bucket <- row$bucket
  meta <- rw_cache_lookup(bucket, object)
  from_cache <- !is.null(meta) && (!isTRUE(force_update) || rw_cache_is_fresh(meta, ttl_hours))
  if (!from_cache) {
    if (identical(row$status, "public")) rw_fetch_public(bucket, object) else rw_fetch_api(row, symbol, bucket, object)
  }
  local <- if (!is.null(path)) rw_cache_materialise(bucket, object, path, force = !from_cache) else NULL
  list(file = rw_cache_paths(bucket, object)$file, local = local, bucket = bucket, object = object,
       format = row$format, from_cache = from_cache)
}

rw_fetch_api <- function(row, symbol, bucket, object) {
  rw_ensure_auth()
  mint <- function() {
    signed <- rw_api_file(row$namespace, row$dataset, row$schema, symbol)
    if (!identical(signed$bucket, bucket) || !identical(signed$object, object)) {
      stop("rwRtools internal error: the API served ", signed$bucket, "/", signed$object,
           " but the registry expected ", bucket, "/", object, ". Update the registry row.")
    }
    signed
  }
  attempt <- function(signed) {
    rw_cache_make_room(signed$size)
    p <- rw_cache_paths(bucket, object)
    rw_download_to_part(signed$url, p$part, expected_size = signed$size)
    rw_cache_commit(bucket, object, p$part, expected_size = signed$size)
  }
  signed <- mint()
  tryCatch(attempt(signed), rw_signed_url_expired = function(e) attempt(mint()))
  invisible(TRUE)
}

rw_fetch_public <- function(bucket, object) {
  url <- paste0(rw_public_base_url(), "/", bucket, "/", utils::URLencode(object))
  size <- rw_head_size(url)
  if (!is.na(size)) rw_cache_make_room(size)
  p <- rw_cache_paths(bucket, object)
  rw_download_to_part(url, p$part, expected_size = NULL)
  rw_cache_commit(bucket, object, p$part, expected_size = NULL)
  invisible(TRUE)
}

rw_fetch_fn <- function(fn, symbol = NULL, path = NULL, force_update = TRUE) {
  rw_fetch(rw_registry_lookup_fn(fn), symbol = symbol, path = path, force_update = force_update)
}

rw_retired_stop <- function(fn) {
  row <- rw_registry_lookup_fn(fn)
  stop(rw_retired_condition(fn, row$legacy_object, row$note, row$replacement))
}

rw_fetch_many_fail <- function(symbol, cond, on_error) {
  msg <- paste0("Symbol '", symbol, "': ", conditionMessage(cond))
  if (on_error == "stop") {
    classes <- setdiff(class(cond), c("rw_error", "error", "condition"))
    stop(rw_condition(classes, msg, symbol = symbol, status = cond$status, request_id = cond$request_id))
  }
  warning(msg, call. = FALSE)
  invisible(NULL)
}

rw_fetch_many <- function(row, symbols, path = NULL, force_update = TRUE, ttl_hours = rw_cache_ttl_hours(),
                          on_error = c("stop", "skip")) {
  on_error <- match.arg(on_error)
  if (!isTRUE(row$requires_symbol)) stop("rwRtools internal error: rw_fetch_many() needs a symbol-templated registry row")
  if (identical(row$status, "retired")) {
    stop(rw_retired_condition(row$r_function, row$legacy_object, row$note, row$replacement))
  }
  symbols <- unique(as.character(symbols))
  bucket <- row$bucket
  objects <- vapply(symbols, function(s) rw_resolve_object(row, s), character(1), USE.NAMES = FALSE)
  from_cache <- vapply(seq_along(symbols), function(i) {
    meta <- rw_cache_lookup(bucket, objects[i])
    !is.null(meta) && (!isTRUE(force_update) || rw_cache_is_fresh(meta, ttl_hours))
  }, logical(1))
  failed <- character(0)

  misses <- which(!from_cache)
  if (length(misses) > 0) {
    rw_ensure_auth()
    signed <- lapply(misses, function(i) {
      tryCatch(rw_api_file(row$namespace, row$dataset, row$schema, symbols[i]), rw_api_error = function(e) e)
    })
    is_err <- vapply(signed, inherits, logical(1), what = "condition")
    for (k in which(is_err)) {
      rw_fetch_many_fail(symbols[misses[k]], signed[[k]], on_error)
      failed <- c(failed, symbols[misses[k]])
    }
    todo <- which(!is_err)
    if (length(todo) > 0) {
      rw_cache_make_room(sum(vapply(signed[todo], function(s) s$size, numeric(1))))
      parts <- vapply(todo, function(k) rw_cache_paths(bucket, objects[misses[k]])$part, character(1))
      urls <- vapply(todo, function(k) signed[[k]]$url, character(1))
      sizes <- vapply(todo, function(k) signed[[k]]$size, numeric(1))
      dl <- rw_download_many(urls, parts, sizes)
      rejected <- which(vapply(dl, function(d) !d$ok && !is.na(d$status) && d$status %in% c(401, 403, 410), logical(1)))
      if (length(rejected) > 0) {
        for (j in rejected) {
          k <- todo[j]
          signed[[k]] <- rw_api_file(row$namespace, row$dataset, row$schema, symbols[misses[k]])
          urls[j] <- signed[[k]]$url
          sizes[j] <- signed[[k]]$size
        }
        dl[rejected] <- rw_download_many(urls[rejected], parts[rejected], sizes[rejected])
      }
      for (j in seq_along(todo)) {
        k <- todo[j]
        sym <- symbols[misses[k]]
        if (dl[[j]]$ok) {
          rw_cache_commit(bucket, objects[misses[k]], parts[j], expected_size = sizes[j])
        } else {
          rw_fetch_many_fail(sym, rw_api_condition(dl[[j]]$status, dl[[j]]$error), on_error)
          failed <- c(failed, sym)
        }
      }
    }
  }

  results <- list()
  for (i in seq_along(symbols)) {
    sym <- symbols[i]
    if (sym %in% failed) next
    local <- if (!is.null(path)) rw_cache_materialise(bucket, objects[i], path, force = !from_cache[i]) else NULL
    results[[sym]] <- list(file = rw_cache_paths(bucket, objects[i])$file, local = local, bucket = bucket,
                           object = objects[i], format = row$format, from_cache = from_cache[i])
  }
  results
}

rw_fetch_many_fn <- function(fn, symbols, path = NULL, force_update = TRUE, on_error = "stop") {
  rw_fetch_many(rw_registry_lookup_fn(fn), symbols, path = path, force_update = force_update, on_error = on_error)
}

# Generic reader used by load_lab_object() and rw_get(). Getters keep their
# own per-dataset read calls.
rw_read <- function(file, format) {
  switch(format,
    feather = rw_read_feather(file),
    parquet = rw_read_parquet(file),
    csv = readr::read_csv(file, guess_max = 500000),
    "csv.gz" = readr::read_csv(file, guess_max = 500000),
    stop("rwRtools does not know how to read format '", format, "'")
  )
}
```

- [ ] **Step 6: Create R/rw_public.R**

```r
#' Fetch any dataset the Robot Wealth API serves
#'
#' Downloads (or serves from the local cache) one dataset cell and reads it
#' into a tibble. Use this for datasets that have no dedicated getter yet;
#' see `rw_datasets()` for what a namespace offers.
#'
#' @param namespace One of `"crypto"`, `"macro"`, `"fx"`, `"equities"`.
#' @param dataset,schema The cell to fetch, as listed by `rw_datasets()`.
#' @param symbol Required for symbol-templated datasets (a ticker, currency or year).
#' @param path Optional directory to also place the file in, named as in the bucket.
#' @param force_update `TRUE` (default) re-downloads when the cached copy is older
#'   than the freshness window (`RW_CACHE_TTL`, default 24 hours); `FALSE` uses any
#'   cached copy.
#'
#' @return A tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' tickers <- rw_get("equities", "tickers", "snapshot")
#' eurusd <- rw_get("fx", "pairs", "ohlcv-1d", symbol = "EURUSD")
#' }
rw_get <- function(namespace, dataset, schema, symbol = NULL, path = NULL, force_update = TRUE) {
  row <- rw_registry_lookup_cell(namespace, dataset, schema)
  if (is.null(row)) {
    rw_config_error(paste0(
      "No registered dataset '", dataset, "' / '", schema, "' in namespace '", namespace, "'. ",
      "See rw_datasets(\"", namespace, "\") for what the API serves; a new dataset needs a registry row in rwRtools."
    ))
  }
  f <- rw_fetch(row, symbol = symbol, path = path, force_update = force_update)
  rw_read(f$file, row$format)
}

#' List the datasets a namespace serves
#'
#' Queries the live Robot Wealth API catalog.
#'
#' @param namespace One of `"crypto"`, `"macro"`, `"fx"`, `"equities"`.
#' @return A tibble with columns `dataset`, `schema`, `format`, `requires_symbol`.
#' @export
#'
#' @examples
#' \dontrun{
#' rw_datasets("macro")
#' }
rw_datasets <- function(namespace) {
  rw_ensure_auth()
  body <- rw_api_datasets(namespace)
  rows <- list()
  for (d in body$datasets) {
    for (s in d$schemas) {
      rows[[length(rows) + 1]] <- data.frame(dataset = d$dataset, schema = s$schema, format = s$format,
                                             requires_symbol = isTRUE(d$requires_symbol), stringsAsFactors = FALSE)
    }
  }
  if (length(rows) == 0) {
    return(dplyr::tibble(dataset = character(), schema = character(), format = character(), requires_symbol = logical()))
  }
  dplyr::as_tibble(do.call(rbind, rows))
}
```

- [ ] **Step 7: Run the tests to verify they pass**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "fetch|public")'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 0 | PASS 45 ]` or higher.

- [ ] **Step 8: Commit**

```bash
git add R/rw_fetch.R R/rw_public.R R/feather_io.R tests/testthat/test-fetch.R tests/testthat/test-public.R
git commit -m "Add the fetch pipeline with cache, re-mint and fan-out, plus rw_get and rw_datasets" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

### Task 9: Legacy core: pod metadata, transfer, load and quicksetup

**Files:**
- Rewrite: `R/rwlab_gcs.R`
- Create: `tests/testthat/test-legacy-core.R`

**Interfaces:**
- Consumes: `rw_pods()`, `rw_registry()`, `rw_registry_lookup_object()`, `rw_fetch()`, `rw_read()`, `rw_cache_ttl_hours()`, `rw_retired_condition()`. Also calls `crypto_get_coinmetrics()` and `macro_get_historical_asset_class()`, which Tasks 10 and 11 rewrite; until then the old definitions still exist and the Crypto/Macro quicksetup tests are marked to skip.
- Produces: exported `get_pod_meta(pod = NA)`, `list_pods()`, `load_lab_object(pod, object, path = ".", force = FALSE)`, `quicksetup(pod, path = ".")`; internal `transfer_lab_object(pod, object, path = ".", force = FALSE)` returning `TRUE`, `transfer_pod_data(pod, path = ".")`.

- [ ] **Step 1: Write the failing tests**

Create `tests/testthat/test-legacy-core.R`:

```r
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
```

- [ ] **Step 2: Run the tests to verify they fail**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "legacy-core")'`
Expected: failures such as `pod not found` mismatches or `could not find function "rw_fetch"` paths inside the old implementations.

- [ ] **Step 3: Rewrite R/rwlab_gcs.R**

Replace the whole file with:

```r
# Legacy core: pod metadata and the object-level functions that predate the
# per-pod getters. All of it is driven by the registry and rw_fetch(), so the
# on-disk behaviour (files landing at path/basename(object)) is unchanged.

#' Get Research Pod metadata
#'
#' Returns bucket and dataset names for a specified pod, or all pods if `pod`
#' is unspecified. `datasets` lists the legacy object names the Robot Wealth
#' API still serves for that pod.
#'
#' @param pod string, The name of the Research Pod. If NA, data for all pods is returned.
#'
#' @return List of metadata for the specified Research Pod, or list of lists of metadata for all Pods if `pod` is NA.
#' @export
#'
#' @examples
#' bucket = get_pod_meta("EquityFactors")[["bucket"]]
#' datasets = get_pod_meta("EquityFactors")[["datasets"]]
#' all_pods_meta = get_pod_meta()
get_pod_meta <- function(pod = NA) {
  pods <- rw_pods()
  if (length(pod) == 1 && is.na(pod)) return(pods)
  if (is.null(pods[[pod]])) stop("pod not found in list of Research Pods.")
  pods[[pod]]
}

#' Get the names of The Lab's Research Pods
#'
#' @return A character vector of the names of The Lab's Research Pods
#' @export
#'
#' @examples
#' list_pods()
list_pods <- function() {
  names(rw_pods())
}

#' Transfer all essential Research Pod data to disk
#'
#' @param pod string, The name of the research pod
#' @param path string, Path to the folder where data will be saved. Defaults to the working directory
#' @return `TRUE` on success, or `NULL` (with a message) for pods with no essential datasets.
#' @keywords internal
transfer_pod_data <- function(pod, path = ".") {
  reg <- rw_registry()
  rows <- reg[reg$pod == pod & reg$essential & reg$status != "retired", , drop = FALSE]
  if (nrow(rows) == 0) {
    cat("Pod not compatible with bulk transfer of data. Transfer objects individually.")
    return(invisible(NULL))
  }
  cat("Attempting download of ", rows$legacy_object, "...\n")
  for (i in seq_len(nrow(rows))) {
    res <- rw_fetch(rows[i, , drop = FALSE], path = path, force_update = TRUE)
    cat(rows$legacy_object[i], if (res$from_cache) "served from cache\n" else "successfully transferred\n")
  }
  TRUE
}

rw_legacy_lookup <- function(pod, object) {
  hit <- rw_registry_lookup_object(pod, object)
  if (is.null(hit)) {
    stop(rw_retired_condition(NA_character_, object, note = paste0("no such object is served for pod '", pod, "'")))
  }
  hit
}

#' Transfer a single object from the data library to disk
#'
#' Downloads (or serves from the local cache) one object by its legacy name and
#' places it at `path/basename(object)`.
#'
#' @param pod string, Name of the Research Pod
#' @param object string, Name of the object to transfer
#' @param path string, Local path for saving object, defaults to "."
#' @param force logical, re-download even when a fresh cached copy exists. Defaults to FALSE.
#'
#' @return `TRUE` on success. Errors with class `rw_dataset_retired` for objects
#'   the API no longer serves.
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' transfer_lab_object(pod = "EquityFactors", object = "statarb/spreads.feather", path = ".")
#' }
transfer_lab_object <- function(pod, object, path = ".", force = FALSE) {
  hit <- rw_legacy_lookup(pod, object)
  ttl <- if (isTRUE(force)) 0 else rw_cache_ttl_hours()
  res <- rw_fetch(hit$row, symbol = hit$symbol, path = path, force_update = TRUE, ttl_hours = ttl)
  if (res$from_cache) cat("Using cached", basename(object), "\n") else cat("File successfully transferred\n")
  TRUE
}

#' Transfer an object from the data library and return it as a `data.frame`
#'
#' @param pod string, The name of the Research Pod
#' @param object string, The name of the data object
#' @param path string, The local path to the directory to save the data object. defaults to "."
#' @param force logical, re-download even when a fresh cached copy exists. Defaults to FALSE.
#'
#' @return `object` as a tibble, read according to its format.
#' @export
#'
#' @examples
#' \dontrun{
#' load_lab_object("EquityFactors", "statarb/spreads.feather")
#' }
load_lab_object <- function(pod, object, path = ".", force = FALSE) {
  hit <- rw_legacy_lookup(pod, object)
  ttl <- if (isTRUE(force)) 0 else rw_cache_ttl_hours()
  res <- rw_fetch(hit$row, symbol = hit$symbol, path = path, force_update = TRUE, ttl_hours = ttl)
  rw_read(res$file, hit$row$format)
}

#' Transfer a Research Pod's prices data and load it into the Global Environment
#'
#' Downloads the pod's essential datasets to `path` and assigns the prices
#' dataset to `prices` in the Global Environment with a `Date`-typed `date`
#' column. Overwrites any existing `prices` object.
#'
#' @param pod string, The name of the Research Pod
#' @param path string, The path to the local directory to save the transferred data
#'
#' @return nothing, but saves Research Pod price data locally and populates Global Env with a `data.frame`
#' @export
#'
#' @examples
#' \dontrun{
#' quicksetup("Macro")
#' }
quicksetup <- function(pod, path = ".") {
  pod_meta <- get_pod_meta(pod)
  if (length(pod_meta[["essentials"]]) == 1 && is.na(pod_meta[["essentials"]])) {
    cat("Pod not compatible with bulk transfer of data. Transfer objects individually.")
    return(invisible(NULL))
  }
  if (!isTRUE(transfer_pod_data(pod, path = path))) {
    cat("Nothing added to Global Env\n")
    return(invisible(NULL))
  }
  reg <- rw_registry()
  prices_row <- reg[reg$pod == pod & reg$prices, , drop = FALSE][1, , drop = FALSE]
  f <- rw_fetch(prices_row, path = path, force_update = TRUE)
  prices <- switch(pod,
    Crypto = crypto_get_coinmetrics(path = path, force_update = FALSE),
    Macro = macro_get_historical_asset_class(path = path, force_update = FALSE),
    TLAQ = dplyr::arrange(readr::read_csv(f$file, guess_max = 500000), date, ticker),
    rw_read(f$file, prices_row$format)
  )
  prices$date <- lubridate::date(prices$date)
  assign("prices", prices, envir = .GlobalEnv)
  cat("prices data object transferred and loaded as data.frame to Global Env\n")
  invisible(NULL)
}
```

- [ ] **Step 4: Run the tests to verify they pass**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "legacy-core")'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 1 | PASS 28 ]` or higher. The Macro quicksetup test skips until Task 10.

- [ ] **Step 5: Commit**

```bash
git add R/rwlab_gcs.R tests/testthat/test-legacy-core.R
git commit -m "Reimplement pod metadata, transfer/load_lab_object and quicksetup over the registry and fetch pipeline" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

### Task 10: Macro getters

**Files:**
- Rewrite: `R/macro_pod_utils.R`
- Create: `tests/testthat/test-macro.R`

**Interfaces:**
- Consumes: `rw_fetch_fn()`, `rw_retired_stop()`, `rw_read_feather()`.
- Produces: the twelve exported `macro_get_*()` functions with signatures `(path = NULL, force_update = TRUE)` except `macro_get_historical_short_sale(year = 2023, path = NULL, force_update = TRUE)`. Retired: `macro_get_govt_bond_returns`, `macro_get_straddles_over_earnings`, `macro_get_close_price_momo`, `macro_get_nyse_holidays`.

- [ ] **Step 1: Write the failing tests**

Create `tests/testthat/test-macro.R`:

```r
test_that("macro getters default to cache-only and keep their columns", {
  local_authed()
  local_fresh_cache()
  expect_null(formals(macro_get_rates)$path)
  rates <- macro_get_rates()
  expect_true(all(c("date", "series", "value") %in% names(rates)))
  vix <- macro_get_vix_vix3m()
  expect_equal(names(vix), c("date", "ticker", "close"))
  expect_equal(vix$ticker[1], "VIX")
  vx <- macro_get_expiring_vx_futures()
  expect_s3_class(vx$date, "Date")
  expect_s3_class(vx$expiry, "Date")
  ac <- macro_get_historical_asset_class()
  expect_equal(ac$ticker[1], "SPY")
})

test_that("macro_get_historical_short_sale takes a year and cleans the available column", {
  local_authed()
  local_fresh_cache()
  df <- macro_get_historical_short_sale(year = 2023)
  expect_s3_class(df$date, "Date")
  expect_type(df$available, "double")
  expect_equal(df$available[1], 10000000)
})

test_that("a supplied path materialises the legacy file name", {
  local_authed()
  local_fresh_cache()
  dest <- withr::local_tempdir()
  macro_get_rates(path = dest)
  expect_true(file.exists(file.path(dest, "tbill_rates.csv")))
})

test_that("force_update = FALSE never touches the network once cached", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  macro_get_vix_vix3m()
  withr::local_envvar(RW_CACHE_TTL = "0")
  macro_get_vix_vix3m(force_update = FALSE)
  expect_equal(fake_state()$mints, 1)
})

test_that("retired macro getters raise rw_dataset_retired", {
  expect_error(macro_get_govt_bond_returns(), class = "rw_dataset_retired")
  expect_error(macro_get_nyse_holidays(), class = "rw_dataset_retired")
  expect_error(macro_get_close_price_momo(), class = "rw_dataset_retired")
  expect_error(macro_get_straddles_over_earnings(), "macro_get_straddles_over_earnings\\(\\) is retired")
})
```

- [ ] **Step 2: Run the tests to verify they fail**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "^macro$")'`
Expected: failures: `formals(macro_get_rates)$path` is `"macropod"`, and the old bodies call the removed GCS path.

- [ ] **Step 3: Rewrite R/macro_pod_utils.R**

Replace the whole file with:

```r
# Macro Research Pod data utilities. Each getter fetches one registry cell
# through rw_fetch_fn() and applies the same column fix-ups as before.

#' Load main asset classes daily data
#'
#' @param path Optional directory to also place the file in. Defaults to the cache only.
#' @param force_update Re-download when the cached copy is older than the freshness window
#'
#' @return Historical daily data of some of the main asset classes as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_historical_asset_class()
#' }
macro_get_historical_asset_class <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_historical_asset_class", path = path, force_update = force_update)
  df <- readr::read_csv(f$file, guess_max = 500000)
  dplyr::arrange(df, date, ticker)
}

#' Load expiring futures daily OHLC
#'
#' @inheritParams macro_get_historical_asset_class
#' @return The futures dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_expiring_futures()
#' }
macro_get_expiring_futures <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_expiring_futures", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(date = lubridate::as_date(date), expiry = lubridate::as_date(expiry))
}

#' Load RP expiring futures daily OHLC
#'
#' @inheritParams macro_get_historical_asset_class
#' @return The futures dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_expiring_rp_futures()
#' }
macro_get_expiring_rp_futures <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_expiring_rp_futures", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(date = lubridate::as_date(date))
}

#' Load VX expiring futures daily OHLC
#'
#' @inheritParams macro_get_historical_asset_class
#' @return The VX futures dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_expiring_vx_futures()
#' }
macro_get_expiring_vx_futures <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_expiring_vx_futures", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(date = lubridate::as_date(date), expiry = lubridate::as_date(expiry))
}

#' Load T-bill rates
#'
#' @inheritParams macro_get_historical_asset_class
#' @return The rates dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_rates()
#' }
macro_get_rates <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_rates", path = path, force_update = force_update)
  readr::read_csv(f$file)
}

#' Load government bond returns (retired)
#'
#' This dataset is no longer hosted by Robot Wealth. Calling the function
#' raises an error of class `rw_dataset_retired`.
#'
#' @inheritParams macro_get_historical_asset_class
#' @export
macro_get_govt_bond_returns <- function(path = NULL, force_update = TRUE) {
  rw_retired_stop("macro_get_govt_bond_returns")
}

#' Load VIX and VIX3M index daily data
#'
#' @inheritParams macro_get_historical_asset_class
#' @return Historical daily index data of VIX and VIX3M as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_vix_vix3m()
#' }
macro_get_vix_vix3m <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_vix_vix3m", path = path, force_update = force_update)
  df <- readr::read_csv(f$file, guess_max = 500000)
  dplyr::arrange(df, date, ticker)
}

#' Load Interactive Brokers historical short sale data
#'
#' @param year Calendar year of the snapshot to load.
#' @inheritParams macro_get_historical_asset_class
#' @return Historical daily short sale data as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_historical_short_sale(year = 2023)
#' }
macro_get_historical_short_sale <- function(year = 2023, path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_historical_short_sale", symbol = as.character(year), path = path, force_update = force_update)
  df <- readr::read_csv(f$file, guess_max = 500000)
  dplyr::arrange(df, date, ticker) %>%
    dplyr::mutate(date = lubridate::as_date(date)) %>%
    dplyr::mutate(available = as.numeric(stringr::str_remove(available, ">")))
}

#' Load earnings data
#'
#' @inheritParams macro_get_historical_asset_class
#' @return The earnings dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- macro_get_earnings()
#' }
macro_get_earnings <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("macro_get_earnings", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(date = lubridate::as_date(date)) %>%
    dplyr::arrange(date, symbol) %>%
    dplyr::select(date, symbol, quarter, year, hour, epsEstimate, epsActual, revenueEstimate, revenueActual)
}

#' Load straddle prices over earnings (retired)
#'
#' This dataset is no longer hosted by Robot Wealth. Calling the function
#' raises an error of class `rw_dataset_retired`.
#'
#' @inheritParams macro_get_historical_asset_class
#' @export
macro_get_straddles_over_earnings <- function(path = NULL, force_update = TRUE) {
  rw_retired_stop("macro_get_straddles_over_earnings")
}

#' Load close price momentum (retired)
#'
#' This dataset is no longer hosted by Robot Wealth. Calling the function
#' raises an error of class `rw_dataset_retired`.
#'
#' @inheritParams macro_get_historical_asset_class
#' @export
macro_get_close_price_momo <- function(path = NULL, force_update = TRUE) {
  rw_retired_stop("macro_get_close_price_momo")
}

#' Load NYSE holidays (retired)
#'
#' This dataset is no longer hosted by Robot Wealth. Calling the function
#' raises an error of class `rw_dataset_retired`.
#'
#' @inheritParams macro_get_historical_asset_class
#' @export
macro_get_nyse_holidays <- function(path = NULL, force_update = TRUE) {
  rw_retired_stop("macro_get_nyse_holidays")
}
```

- [ ] **Step 4: Run the tests to verify they pass**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "^macro$|legacy-core")'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 0 | PASS 48 ]` or higher; the Macro quicksetup test now runs.

- [ ] **Step 5: Commit**

```bash
git add R/macro_pod_utils.R tests/testthat/test-macro.R
git commit -m "Rewrite macro getters over the fetch pipeline and retire unhosted datasets" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

### Task 11: Crypto getters

**Files:**
- Rewrite: `R/crypto_data_utils.R`
- Create: `tests/testthat/test-crypto.R`

**Interfaces:**
- Consumes: `rw_fetch_fn()`, `rw_retired_stop()`, `rw_read_feather()`.
- Produces: the twenty exported `crypto_get_*()` functions with signatures `(path = NULL, force_update = TRUE)`. Served: `coinmetrics`, `coincodex`, `binance_spot_1d`, `binance_spot_1h`, `binance_perps_1h`, `binance_perps_1h_all`, `binance_perps_funding`, `binance_coin_m_perps_1h`, `binance_coin_m_perps_funding`. Retired: the eleven FTX-era functions.

- [ ] **Step 1: Write the failing tests**

Create `tests/testthat/test-crypto.R`:

```r
test_that("crypto getters keep their legacy column names and casing", {
  local_authed()
  local_fresh_cache()
  spot <- crypto_get_binance_spot_1h()
  expect_true(all(c("Datetime", "Ticker", "Open", "High", "Low", "Close", "Volume") %in% names(spot)))
  expect_s3_class(spot$Datetime, "POSIXct")
  funding <- crypto_get_binance_perps_funding()
  expect_equal(names(funding), c("Ticker", "funding_time", "funding_rate"))
  expect_s3_class(funding$funding_time, "POSIXct")
  cc <- crypto_get_coincodex()
  expect_true(all(c("Ticker", "Date", "MarketCapUSD") %in% names(cc)))
  expect_s3_class(cc$Date, "Date")
  cm <- crypto_get_coinmetrics()
  expect_true(all(c("date", "ticker", "price", "marketcap", "is_index") %in% names(cm)))
  expect_equal(cm$ticker[1], "btc")
})

test_that("crypto getters default to cache-only and honour path", {
  local_authed()
  local_fresh_cache()
  expect_null(formals(crypto_get_coincodex)$path)
  dest <- withr::local_tempdir()
  crypto_get_coinmetrics(path = dest)
  expect_true(file.exists(file.path(dest, "coinmetrics.csv")))
})

test_that("quicksetup for Crypto now works end to end", {
  local_authed()
  local_fresh_cache()
  dest <- withr::local_tempdir()
  withr::defer(if (exists("prices", envir = globalenv())) rm("prices", envir = globalenv()))
  capture.output(quicksetup(pod = "Crypto", path = dest))
  prices <- get("prices", envir = globalenv())
  expect_s3_class(prices$date, "Date")
  expect_true("is_index" %in% names(prices))
  expect_true(file.exists(file.path(dest, "coinmetrics.csv")))
})

test_that("every FTX-era getter is retired", {
  retired <- list(crypto_get_spot, crypto_get_clean_spot, crypto_get_index, crypto_get_futures, crypto_get_expired_futures,
                  crypto_get_lending_rates, crypto_get_perp_rates, crypto_get_minute_perpetuals, crypto_get_rebalance_trades,
                  crypto_get_top_of_book_sample, crypto_get_trades_sample)
  for (f in retired) expect_error(f(), class = "rw_dataset_retired")
  expect_error(crypto_get_perp_rates(), "crypto_get_binance_perps_funding\\(\\) instead")
})
```

- [ ] **Step 2: Run the tests to verify they fail**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "crypto")'`
Expected: failures: `formals(crypto_get_coincodex)$path` is `"coincodex"` and the old bodies fail.

- [ ] **Step 3: Rewrite R/crypto_data_utils.R**

Replace the whole file with:

```r
# Crypto Research Pod data utilities. Served getters fetch one registry cell
# through rw_fetch_fn(); FTX-era getters are retired and raise a classed error.

#' Load Coinmetrics daily data
#'
#' @param path Optional directory to also place the file in. Defaults to the cache only.
#' @param force_update Re-download when the cached copy is older than the freshness window
#'
#' @return The Coinmetrics dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_coinmetrics()
#' }
crypto_get_coinmetrics <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_coinmetrics", path = path, force_update = force_update)
  df <- readr::read_csv(f$file, guess_max = 500000)
  dplyr::arrange(df, ticker, date)
}

#' Load CoinCodex market cap data
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The CoinCodex market cap dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_coincodex()
#' }
crypto_get_coincodex <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_coincodex", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(Date = lubridate::as_date(Date)) %>%
    dplyr::arrange(Date, Ticker)
}

#' Load Binance spot daily OHLC
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The Binance spot daily dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_binance_spot_1d()
#' }
crypto_get_binance_spot_1d <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_binance_spot_1d", path = path, force_update = force_update)
  readr::read_csv(f$file) %>%
    dplyr::mutate(date = lubridate::as_datetime(date)) %>%
    dplyr::arrange(date, ticker)
}

#' Load Binance spot hourly OHLC
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The Binance spot hourly dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_binance_spot_1h()
#' }
crypto_get_binance_spot_1h <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_binance_spot_1h", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(Datetime = lubridate::as_datetime(Datetime)) %>%
    dplyr::arrange(Datetime, Ticker)
}

#' Load Binance USDT-margined perpetuals hourly OHLC
#'
#' Returns only tickers quoted in USDT. See `crypto_get_binance_perps_1h_all()` for every ticker.
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The Binance perpetuals hourly dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_binance_perps_1h()
#' }
crypto_get_binance_perps_1h <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_binance_perps_1h", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::filter(stringr::str_ends(Ticker, "USDT")) %>%
    dplyr::mutate(Datetime = lubridate::as_datetime(Datetime)) %>%
    dplyr::arrange(Datetime, Ticker)
}

#' Load Binance perpetuals hourly OHLC for all tickers
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The Binance perpetuals hourly dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_binance_perps_1h_all()
#' }
crypto_get_binance_perps_1h_all <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_binance_perps_1h_all", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(Datetime = lubridate::as_datetime(Datetime)) %>%
    dplyr::arrange(Datetime, Ticker)
}

#' Load Binance perpetuals funding rates
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The Binance funding dataset as a tibble with columns `Ticker`, `funding_time`, `funding_rate`.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_binance_perps_funding()
#' }
crypto_get_binance_perps_funding <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_binance_perps_funding", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::rename("Funding_time_unix" = fundingTime, "funding_time" = fundingTimeHR, "funding_rate" = fundingRate) %>%
    dplyr::select(Ticker, funding_time, funding_rate) %>%
    dplyr::mutate(funding_time = lubridate::as_datetime(funding_time)) %>%
    dplyr::arrange(funding_time, Ticker)
}

#' Load Binance coin-margined perpetuals hourly OHLC
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_binance_coin_m_perps_1h()
#' }
crypto_get_binance_coin_m_perps_1h <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_binance_coin_m_perps_1h", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(Datetime = lubridate::as_datetime(Datetime)) %>%
    dplyr::arrange(Datetime, Ticker)
}

#' Load Binance coin-margined perpetuals funding rates
#'
#' @inheritParams crypto_get_coinmetrics
#' @return The dataset as a tibble with columns `Ticker`, `funding_time`, `funding_rate`.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- crypto_get_binance_coin_m_perps_funding()
#' }
crypto_get_binance_coin_m_perps_funding <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("crypto_get_binance_coin_m_perps_funding", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::rename("Funding_time_unix" = fundingTime, "funding_time" = fundingTimeHR, "funding_rate" = fundingRate) %>%
    dplyr::select(Ticker, funding_time, funding_rate) %>%
    dplyr::mutate(funding_time = lubridate::as_datetime(funding_time)) %>%
    dplyr::arrange(funding_time, Ticker)
}

# ---- FTX-era datasets: retired ----------------------------------------------
# The exchange is defunct and the files are no longer hosted. Each function
# keeps its signature and raises an error of class `rw_dataset_retired`.

#' Load FTX coin lending rates (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_lending_rates <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_lending_rates")

#' Load FTX futures hourly OHLC (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_futures <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_futures")

#' Load FTX index hourly OHLC (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_index <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_index")

#' Load FTX perpetual funding rates (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_perp_rates <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_perp_rates")

#' Load FTX spot hourly OHLC (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_spot <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_spot")

#' Load cleaned FTX spot hourly OHLC (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_clean_spot <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_clean_spot")

#' Load FTX token rebalance trades (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_rebalance_trades <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_rebalance_trades")

#' Load FTX expired futures hourly OHLC (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_expired_futures <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_expired_futures")

#' Load FTX perpetuals minute OHLC (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_minute_perpetuals <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_minute_perpetuals")

#' Load FTX BTC perpetual top-of-book sample (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_top_of_book_sample <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_top_of_book_sample")

#' Load FTX BTC perpetual trades sample (retired)
#' @inheritParams crypto_get_coinmetrics
#' @export
crypto_get_trades_sample <- function(path = NULL, force_update = TRUE) rw_retired_stop("crypto_get_trades_sample")
```

- [ ] **Step 4: Run the tests to verify they pass**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "crypto")'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 0 | PASS 25 ]` or higher.

- [ ] **Step 5: Commit**

```bash
git add R/crypto_data_utils.R tests/testthat/test-crypto.R
git commit -m "Rewrite crypto getters over the fetch pipeline and retire the FTX-era datasets" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

### Task 12: Equity getters

**Files:**
- Rewrite: `R/equity_factors_utils.R`
- Create: `tests/testthat/test-equity.R`

**Interfaces:**
- Consumes: `rw_fetch_fn()`, `rw_read_feather()`.
- Produces: `equity_get_statarb_spreads`, `equity_get_statarb_prices`, `equity_get_statarb_acquisitions`, `equity_get_liquid_universe`, `equity_get_liquid_universe_sectors`, all `(path = NULL, force_update = TRUE)`.

- [ ] **Step 1: Write the failing tests**

Create `tests/testthat/test-equity.R`:

```r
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
```

- [ ] **Step 2: Run the tests to verify they fail**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "equity")'`
Expected: failures: `formals(equity_get_liquid_universe)$path` is `"equityfactors"` and old bodies fail.

- [ ] **Step 3: Rewrite R/equity_factors_utils.R**

Replace the whole file with:

```r
# Equity Factors data utilities. Each getter fetches one registry cell through
# rw_fetch_fn(). The R1000 files have no dedicated getter and are reached with
# load_lab_object("EquityFactors", "R1000_ohlc_1d.feather") or rw_get().

#' Load stat arb spreads data
#'
#' @param path Optional directory to also place the file in. Defaults to the cache only.
#' @param force_update Re-download when the cached copy is older than the freshness window
#'
#' @return The stat arb spreads dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- equity_get_statarb_spreads()
#' }
equity_get_statarb_spreads <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("equity_get_statarb_spreads", path = path, force_update = force_update)
  rw_read_feather(f$file)
}

#' Load stat arb prices data
#'
#' @inheritParams equity_get_statarb_spreads
#' @return The stat arb prices dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- equity_get_statarb_prices()
#' }
equity_get_statarb_prices <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("equity_get_statarb_prices", path = path, force_update = force_update)
  rw_read_feather(f$file)
}

#' Load stat arb acquisitions data
#'
#' @inheritParams equity_get_statarb_spreads
#' @return The stat arb acquisitions dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- equity_get_statarb_acquisitions()
#' }
equity_get_statarb_acquisitions <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("equity_get_statarb_acquisitions", path = path, force_update = force_update)
  rw_read_feather(f$file)
}

#' Load equity factors liquid universe data
#'
#' @inheritParams equity_get_statarb_spreads
#' @return The dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- equity_get_liquid_universe()
#' }
equity_get_liquid_universe <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("equity_get_liquid_universe", path = path, force_update = force_update)
  rw_read_feather(f$file) %>%
    dplyr::mutate(date = as.Date(date))
}

#' Load equity factors sectors data for the liquid universe
#'
#' @inheritParams equity_get_statarb_spreads
#' @return The dataset as a tibble.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- equity_get_liquid_universe_sectors()
#' }
equity_get_liquid_universe_sectors <- function(path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("equity_get_liquid_universe_sectors", path = path, force_update = force_update)
  rw_read_feather(f$file)
}
```

- [ ] **Step 4: Run the tests to verify they pass**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "equity")'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 0 | PASS 8 ]` or higher.

- [ ] **Step 5: Commit**

```bash
git add R/equity_factors_utils.R tests/testthat/test-equity.R
git commit -m "Rewrite equity getters over the fetch pipeline" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

### Task 13: FX getters with symbol fan-out

**Files:**
- Rewrite: `R/fx_data_utils.R`
- Create: `tests/testthat/test-fx.R`

**Interfaces:**
- Consumes: `rw_fetch_fn()`, `rw_fetch_many_fn()`, `rw_retired_stop()`, `rw_read_feather()`.
- Produces: exported `fx_get_daily_OHLC(tickers, path = NULL, force_update = TRUE)`, `fx_get_hourly_OHLC(tickers, path = NULL, force_update = TRUE)`, `fx_get_policy_rates(currencies, path = NULL, force_update = TRUE)`, `fx_get_asset_list(asset_list, path = NULL, force_update = TRUE)` (retired), unchanged `fx_convert_common_quote_currency()`, `fx_total_return_index()`, `fx_get_unique_currencies()`; internal `fx_get_daily_OHLC_ticker(ticker, path = NULL, force_update = TRUE)`, `fx_get_hourly_OHLC_ticker(...)`, `fx_read_ohlc(file, daily)`.

- [ ] **Step 1: Write the failing tests**

Create `tests/testthat/test-fx.R`:

```r
test_that("fx_get_daily_OHLC fans out, binds in input order and keeps the legacy shape", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  df <- fx_get_daily_OHLC(c("GBP/USD", "EURUSD"))
  expect_equal(names(df), c("Date", "Open", "High", "Low", "Close", "Volume", "Ticker"))
  expect_s3_class(df$Date, "Date")
  expect_equal(unique(df$Ticker), c("GBPUSD", "EURUSD"))
  expect_equal(nrow(df), 10)
  expect_equal(fake_state()$mints, 2)
  fx_get_daily_OHLC(c("EURUSD", "GBPUSD"))
  expect_equal(fake_state()$mints, 2)
})

test_that("single-ticker helpers still work and hourly uses Datetime", {
  local_authed()
  local_fresh_cache()
  eur <- fx_get_daily_OHLC_ticker("EURUSD")
  expect_equal(nrow(eur), 5)
  hourly <- fx_get_hourly_OHLC("EURUSD")
  expect_equal(names(hourly)[1], "Datetime")
  expect_s3_class(hourly$Datetime, "POSIXct")
})

test_that("an unknown ticker fails the call naming the ticker", {
  local_authed()
  local_fresh_cache()
  err <- tryCatch(fx_get_daily_OHLC(c("EURUSD", "NOPE")), rw_api_error = function(e) e)
  expect_s3_class(err, "rw_not_found_error")
  expect_match(conditionMessage(err), "NOPE")
})

test_that("a rejected signed url during fan-out is re-minted", {
  local_authed()
  local_fresh_cache()
  fake_reset()
  fake_config(cdn_fail_remaining = 1, cdn_fail_status = 403)
  withr::defer(fake_reset())
  df <- fx_get_daily_OHLC(c("EURUSD", "GBPUSD"))
  expect_equal(nrow(df), 10)
  expect_equal(fake_state()$mints, 3)
})

test_that("policy rates tolerate a missing currency with a warning", {
  local_authed()
  local_fresh_cache()
  expect_warning(rates <- fx_get_policy_rates(c("USD", "XXX")), "XXX")
  expect_equal(names(rates), c("Currency", "Date", "Rate"))
  expect_equal(unique(rates$Currency), "USD")
  expect_s3_class(rates$Date, "Date")
  expect_equal(nrow(rates), 5)
})

test_that("path materialises each ticker's file", {
  local_authed()
  local_fresh_cache()
  dest <- withr::local_tempdir()
  fx_get_daily_OHLC(c("EURUSD", "GBPUSD"), path = dest)
  expect_true(all(file.exists(file.path(dest, c("EURUSD.feather", "GBPUSD.feather")))))
})

test_that("asset lists are retired and the data-frame helpers are unchanged", {
  expect_error(fx_get_asset_list("AssetsDWX-FX-G8"), class = "rw_dataset_retired")
  prices <- data.frame(Ticker = c("EURUSD", "USDJPY"), Open = c(1, 100), High = c(2, 110), Low = c(0.5, 90), Close = c(1.5, 105))
  expect_equal(sort(fx_get_unique_currencies(prices)), c("EUR", "JPY", "USD"))
  converted <- fx_convert_common_quote_currency(prices, "USD")
  expect_true("JPYUSD" %in% converted$Ticker)
  expect_equal(converted$Close[converted$Ticker == "JPYUSD"], 1 / 105)
})
```

- [ ] **Step 2: Run the tests to verify they fail**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "^fx$")'`
Expected: failures from the old GCS-based implementations.

- [ ] **Step 3: Rewrite R/fx_data_utils.R**

Replace the whole file with the following. The three data-frame helpers at the end are copied verbatim from the current file.

```r
# FX Research Pod data utilities. FX pairs and policy rates are one file per
# symbol, so the plural getters fan out through rw_fetch_many_fn(). The
# positional column rename below is the historical behaviour and is kept so
# notebooks that reference Date/Open/.../Ticker keep working.

fx_read_ohlc <- function(file, daily) {
  td <- rw_read_feather(file)
  if (daily) {
    colnames(td) <- c('Date', 'Open', 'High', 'Low', 'Close', 'Volume', 'Ticker')
    td$Date <- lubridate::as_date(as.character(td$Date))
  } else {
    colnames(td) <- c('Datetime', 'Open', 'High', 'Low', 'Close', 'Volume', 'Ticker')
    td$Datetime <- lubridate::as_datetime(as.character(td$Datetime))
  }
  td$Ticker <- as.character(td$Ticker)
  td
}

#' Load a Zorro Assets List (retired)
#'
#' Zorro asset lists are no longer hosted by Robot Wealth. Calling the function
#' raises an error of class `rw_dataset_retired`.
#'
#' @param asset_list The name of the Zorro Asset List, without the file extension.
#' @param path Optional directory to also place the file in. Defaults to the cache only.
#' @param force_update Re-download when the cached copy is older than the freshness window
#' @export
fx_get_asset_list <- function(asset_list, path = NULL, force_update = TRUE) {
  rw_retired_stop("fx_get_asset_list")
}

#' Load historical daily price data of a ticker
#'
#' @param ticker The ticker to load.
#' @inheritParams fx_get_asset_list
#' @return A data.frame with columns Date, Open, High, Low, Close, Volume, Ticker.
#' @keywords internal
fx_get_daily_OHLC_ticker <- function(ticker, path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("fx_get_daily_OHLC", symbol = ticker, path = path, force_update = force_update)
  fx_read_ohlc(f$file, daily = TRUE)
}

#' Load historical hourly price data of a ticker
#'
#' @param ticker The ticker to load.
#' @inheritParams fx_get_asset_list
#' @return A data.frame with columns Datetime, Open, High, Low, Close, Volume, Ticker.
#' @keywords internal
fx_get_hourly_OHLC_ticker <- function(ticker, path = NULL, force_update = TRUE) {
  f <- rw_fetch_fn("fx_get_hourly_OHLC", symbol = ticker, path = path, force_update = force_update)
  fx_read_ohlc(f$file, daily = FALSE)
}

#' Load daily market data for multiple tickers
#'
#' Downloads one file per ticker (in parallel, from the cache where fresh) and
#' binds them in the order given.
#'
#' @param tickers A chr vector of the tickers to load. Slashes are removed.
#' @inheritParams fx_get_asset_list
#' @return A long data.frame with columns Date, Open, High, Low, Close, Volume, Ticker.
#' @export
#'
#' @examples
#' \dontrun{
#' fx_get_daily_OHLC(c("EURUSD", "AUDUSD"))
#' }
fx_get_daily_OHLC <- function(tickers, path = NULL, force_update = TRUE) {
  tickers <- gsub('/', '', tickers) # filenames do not have /'s but Zorro assetlists do
  res <- rw_fetch_many_fn("fx_get_daily_OHLC", symbols = tickers, path = path, force_update = force_update, on_error = "stop")
  dplyr::bind_rows(purrr::map(tickers, function(t) fx_read_ohlc(res[[t]]$file, daily = TRUE)))
}

#' Load hourly market data for multiple tickers
#'
#' @inheritParams fx_get_daily_OHLC
#' @return A long data.frame with columns Datetime, Open, High, Low, Close, Volume, Ticker.
#' @export
#'
#' @examples
#' \dontrun{
#' fx_get_hourly_OHLC(c("EURUSD", "AUDUSD"))
#' }
fx_get_hourly_OHLC <- function(tickers, path = NULL, force_update = TRUE) {
  tickers <- gsub('/', '', tickers)
  res <- rw_fetch_many_fn("fx_get_hourly_OHLC", symbols = tickers, path = path, force_update = force_update, on_error = "stop")
  dplyr::bind_rows(purrr::map(tickers, function(t) fx_read_ohlc(res[[t]]$file, daily = FALSE)))
}

#' Load central-bank policy rates
#'
#' One file per currency. A currency with no file contributes no rows and
#' produces a warning, matching the historical behaviour.
#'
#' @param currencies A chr vector of 3-letter currency codes.
#' @inheritParams fx_get_asset_list
#' @return A data.frame with columns Currency, Date, Rate.
#' @export
#'
#' @examples
#' \dontrun{
#' fx_get_policy_rates(c("USD", "EUR"))
#' }
fx_get_policy_rates <- function(currencies, path = NULL, force_update = TRUE) {
  res <- rw_fetch_many_fn("fx_get_policy_rates", symbols = currencies, path = path, force_update = force_update, on_error = "skip")
  l <- purrr::map(currencies, function(currency) {
    td <- data.frame(matrix(ncol = 3, nrow = 0))
    f <- res[[currency]]
    if (!is.null(f)) {
      td <- tryCatch(
        cbind(Currency = currency, readr::read_csv(f$file, col_types = 'Dd')),
        error = function(e) {
          warning("Could not read policy rates for ", currency, ": ", conditionMessage(e), call. = FALSE)
          data.frame(matrix(ncol = 3, nrow = 0))
        }
      )
    }
    colnames(td) <- c('Currency', 'Date', 'Rate')
    td$Date <- lubridate::as_date(as.character(td$Date))
    td$Currency <- as.character(td$Currency)
    td %>%
      stats::na.omit() %>%
      dplyr::arrange(Date)
  })
  dplyr::bind_rows(l)
}

#' Convert FX prices to a common quote currency
#'
#' @param prices_df A data.frame of FX prices with Ticker, Open, High, Low, Close columns.
#' @param quote_currency The 3-letter code of the desired quote currency.
#' @return A data.frame with every pair quoted in `quote_currency`.
#' @export
fx_convert_common_quote_currency <- function(prices_df, quote_currency = "USD") {
  # convert records where the base currency is the desired quote currency
  prices_df %>%
    dplyr::mutate(Base = stringr::str_sub(Ticker, 1, 3)) %>%
    dplyr::mutate(Quote = stringr::str_sub(Ticker, -3)) %>%
    dplyr::filter(Base == quote_currency & Quote != quote_currency) %>%
    dplyr::mutate(
      Ticker = paste0(Quote,Base),
      Open = 1/Open,
      NewHigh = 1/Low,
      Low = 1/High,
      High = NewHigh,
      Close = 1/Close
    ) %>%
    dplyr::select(c(-Base, -Quote, -NewHigh)) %>%
    # append records where the Quote currency is the desired quote currency
    dplyr::bind_rows(
      prices_df %>%
        dplyr::mutate(Base = stringr::str_sub(Ticker, 1, 3)) %>%
        dplyr::mutate(Quote = stringr::str_sub(Ticker, -3)) %>%
        dplyr::filter(Base != quote_currency & Quote == quote_currency) %>%
        dplyr::select(c(-Base, -Quote))
    )
}
```

Then append the current `fx_total_return_index()` and `fx_get_unique_currencies()` definitions, with their roxygen blocks, copied unchanged from the existing `R/fx_data_utils.R` (they are pure data-frame helpers that already use fully qualified `dplyr::`, `tidyr::` and `stringr::` calls). Retrieve them before overwriting with `git show HEAD:R/fx_data_utils.R`.

- [ ] **Step 4: Run the tests to verify they pass**

Run: `"$RSCRIPT" -e 'devtools::test(filter = "^fx$")'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 0 | PASS 24 ]` or higher.

- [ ] **Step 5: Commit**

```bash
git add R/fx_data_utils.R tests/testthat/test-fx.R
git commit -m "Rewrite FX getters with cached, paced fan-out and retire Zorro asset lists" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

### Task 14: Remove the OAuth remnants, add registry drift checking, regenerate docs, pass R CMD check

**Files:**
- Delete: `R/rwlab_lab_auth.R`, `R/app.R`, `R/sysdata.rda`
- Modify: `R/rw_registry.R` (add `rw_registry_check()`)
- Create: `tests/testthat/test-registry-check.R`
- Create: `tests/testthat/test-live.R`
- Create: `inst/scripts/staging_smoke.R`
- Regenerate: `NAMESPACE`, `man/`

**Interfaces:**
- Produces: exported `rw_registry_check(namespaces = c("crypto", "macro", "fx", "equities"))` returning a tibble `namespace, cell, in_registry, in_api` containing only mismatches (zero rows means the registry and the live catalog agree).

- [ ] **Step 1: Delete the OAuth files**

```bash
git rm R/rwlab_lab_auth.R R/app.R R/sysdata.rda
```

`rwlab_data_auth()` now lives in `R/rw_auth.R`. `get_lab_app()` called an undefined `gla()` and `sysdata.rda` held an unused OAuth client blob.

- [ ] **Step 2: Write the failing registry-check test**

Create `tests/testthat/test-registry-check.R`:

```r
test_that("rw_registry_check reports only mismatches between registry and live catalog", {
  local_authed()
  drift <- rw_registry_check(namespaces = c("crypto", "fx"))
  expect_true(all(c("namespace", "cell", "in_registry", "in_api") %in% names(drift)))
  expect_false(any(drift$in_registry & drift$in_api))
  # the fake serves binance.spot/ohlcv-1h and pairs/ohlcv-1d, both registered: not reported
  expect_false("binance.spot ohlcv-1h" %in% drift$cell)
  expect_false("pairs ohlcv-1d" %in% drift$cell)
  # the registry has coin_m cells the fake does not serve: reported as registry-only
  expect_true(any(drift$cell == "binance.perps.coin_m ohlcv-1h" & drift$in_registry & !drift$in_api))
})
```

- [ ] **Step 3: Add rw_registry_check to R/rw_registry.R**

Append to the end of `R/rw_registry.R`:

```r

#' Compare the registry with the live API catalog
#'
#' Every dataset rw-api serves needs a row in rwRtools' registry, and every
#' served registry row should exist on the API. This reports the cells present
#' on one side only. Zero rows means they agree.
#'
#' @param namespaces API namespaces to check.
#' @return A tibble with columns `namespace`, `cell` (dataset and schema),
#'   `in_registry`, `in_api`, one row per mismatch.
#' @export
#'
#' @examples
#' \dontrun{
#' rw_registry_check()
#' }
rw_registry_check <- function(namespaces = c("crypto", "macro", "fx", "equities")) {
  reg <- rw_registry()
  out <- list()
  for (ns in namespaces) {
    api <- rw_datasets(ns)
    api_keys <- paste(api$dataset, api$schema)
    local <- reg[!is.na(reg$namespace) & reg$namespace == ns & reg$status == "served", , drop = FALSE]
    local_keys <- unique(paste(local$dataset, local$schema))
    keys <- union(local_keys, api_keys)
    out[[ns]] <- data.frame(namespace = ns, cell = keys, in_registry = keys %in% local_keys,
                            in_api = keys %in% api_keys, stringsAsFactors = FALSE)
  }
  res <- dplyr::as_tibble(do.call(rbind, out))
  res[!(res$in_registry & res$in_api), , drop = FALSE]
}
```

- [ ] **Step 4: Write the live test file (skipped without credentials)**

Create `tests/testthat/test-live.R`:

```r
# Runs only when RW_LIVE_API_KEY is set. Points the package at the real API
# (RW_LIVE_BASE_URL, default production) for the duration of this file.

live_key <- Sys.getenv("RW_LIVE_API_KEY", unset = "")

test_that("live: the registry agrees with the deployed catalog", {
  skip_if(!nzchar(live_key), "RW_LIVE_API_KEY not set")
  withr::local_envvar(RW_API_KEY = live_key, RW_API_BASE_URL = Sys.getenv("RW_LIVE_BASE_URL", "https://api.robotwealth.com"))
  rw_reset_state()
  withr::defer(rw_reset_state())
  drift <- rw_registry_check()
  expect_equal(nrow(drift), 0, info = paste(capture.output(print(drift)), collapse = "\n"))
})

test_that("live: one small fetch per namespace round-trips", {
  skip_if(!nzchar(live_key), "RW_LIVE_API_KEY not set")
  withr::local_envvar(RW_API_KEY = live_key, RW_API_BASE_URL = Sys.getenv("RW_LIVE_BASE_URL", "https://api.robotwealth.com"))
  rw_reset_state()
  withr::defer(rw_reset_state())
  local_fresh_cache()
  expect_gt(nrow(macro_get_rates()), 0)
  expect_gt(nrow(fx_get_daily_OHLC("EURUSD")), 0)
  expect_gt(nrow(equity_get_liquid_universe_sectors()), 0)
  expect_gt(nrow(crypto_get_coincodex()), 0)
})
```

- [ ] **Step 5: Write the staging smoke script**

Create `inst/scripts/staging_smoke.R`:

```r
# End-to-end smoke test against a deployed rw-api. Usage from the package root:
#   RW_API_KEY=... RW_API_BASE_URL=https://rw-api-staging-753338737340.us-central1.run.app \
#     Rscript inst/scripts/staging_smoke.R
# Mints, downloads and reads one small file per namespace, then prints cache state.

suppressPackageStartupMessages(library(rwRtools))
options(rwRtools.cache_ttl = 0)  # force real downloads

rwlab_data_auth(prompt = FALSE)
cat("base url:", rwRtools:::rw_base_url(), "\n\n")

cat("registry drift:\n")
print(rw_registry_check())

step <- function(label, expr) {
  t <- system.time(res <- tryCatch(expr, error = function(e) e))
  if (inherits(res, "error")) {
    cat(sprintf("FAIL  %-40s %s\n", label, conditionMessage(res)))
  } else {
    cat(sprintf("ok    %-40s %d rows in %.1fs\n", label, nrow(res), t[["elapsed"]]))
  }
}
step("macro_get_rates()", macro_get_rates())
step("macro_get_vix_vix3m()", macro_get_vix_vix3m())
step("crypto_get_coincodex()", crypto_get_coincodex())
step("fx_get_daily_OHLC(EURUSD, GBPUSD)", fx_get_daily_OHLC(c("EURUSD", "GBPUSD")))
step("fx_get_policy_rates(USD)", fx_get_policy_rates("USD"))
step("equity_get_liquid_universe_sectors()", equity_get_liquid_universe_sectors())
step("load_lab_object(EquityFactors, statarb/spreads)", load_lab_object("EquityFactors", "statarb/spreads.feather", path = tempdir()))

cat("\ncache:\n")
print(rw_cache_info())
```

- [ ] **Step 6: Regenerate documentation and NAMESPACE**

Run: `"$RSCRIPT" -e 'devtools::document()'`
Expected: `Writing NAMESPACE` and new `man/*.Rd` files for `rw_get`, `rw_datasets`, `rw_cache_info`, `rw_cache_clear`, `rw_registry_check`; `man/get_lab_app.Rd` removed.

Then verify the export list is exactly the old one plus the new functions:

Run: `"$RSCRIPT" -e 'ex <- grep("^export\\(", readLines("NAMESPACE"), value = TRUE); cat(length(ex), "exports\n"); cat(grep("rw_|rwlab", ex, value = TRUE), sep = "\n")'`
Expected: 54 exports (48 legacy functions plus `%>%`, `rw_get`, `rw_datasets`, `rw_cache_info`, `rw_cache_clear`, `rw_registry_check`), and no export of `get_lab_app`, `transfer_lab_object` or `transfer_pod_data`.

- [ ] **Step 7: Run the whole suite**

Run: `"$RSCRIPT" -e 'devtools::test()'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 2 | PASS <n> ]` where the two skips are the live tests.

- [ ] **Step 8: Run R CMD check**

Run: `"$RSCRIPT" -e 'devtools::check(document = FALSE, args = "--no-manual")'`
Expected: `0 errors | 0 warnings`. Acceptable NOTEs: none about undefined globals from package code. If check reports `no visible binding for global variable` for dplyr column names (`date`, `ticker`, `Ticker`, `Datetime`, ...), add a file `R/globals.R` containing `utils::globalVariables(c("date", "ticker", "Ticker", "Datetime", "Date", "Base", "Quote", "Open", "High", "Low", "Close", "NewHigh", "symbol", "quarter", "year", "hour", "epsEstimate", "epsActual", "revenueEstimate", "revenueActual", "fundingTime", "fundingTimeHR", "fundingRate", "funding_time", "funding_rate", "available", "expiry", "Rate", "Currency", "Base_Rate", "Quote_Rate", "Spot_Returns", "Interest_Returns", "Interest_Accrual_on_Spot", "Daycount_Fraction", "ccy"))` and re-run.

- [ ] **Step 9: Commit**

```bash
git add -A R/ NAMESPACE man/ tests/testthat/test-registry-check.R tests/testthat/test-live.R inst/scripts/staging_smoke.R
git commit -m "Remove the OAuth remnants, add registry drift checking, live tests and a staging smoke script" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

### Task 15: Colab loader, README, CLAUDE.md and the release tag

**Files:**
- Modify: `examples/colab/load_libraries.R`
- Modify: `README.Rmd`, `README.md`
- Modify: `CLAUDE.md`
- Git: tag `v0.1.14` on master

- [ ] **Step 1: Update the Colab loader's package list**

In `examples/colab/load_libraries.R`, replace the `core_packages` vector with:

```r
  core_packages <- c(
    'httr2', 'curl', 'jsonlite', 'rappdirs', 'askpass', 'tidyr',
    'assertthat', 'R.oo', 'R.utils', 'foreach', 'doParallel', 'xts', 'Rcpp', 'TTR', 'arrow', 'gtable'
  )
```

`googleCloudStorageR`, `googleAuthR` and `feather` are gone; `httr2`, `curl`, `jsonlite`, `rappdirs`, `askpass` and `tidyr` are new. Every one is available as an r2u binary. Keep the function name, signature and the `p_load_gh("RWLab/rwRtools", dependencies = FALSE, update = FALSE)` line unchanged. Add this paragraph to the header docstring:

```
Authentication: rwRtools 1.0 uses your Robot Wealth API key instead of Google
OAuth. Call rwlab_data_auth() as before; in Colab it will prompt for the key
once per runtime, or upload a .Renviron containing RW_API_KEY=... and call
rwlab_data_auth(env_file = "/content/.Renviron").
```

- [ ] **Step 2: Test the loader from the branch**

In a fresh Google Colab R runtime, run:

```r
source('https://raw.githubusercontent.com/RWLab/rwRtools/feature/api-key-auth/examples/colab/load_libraries.R')
load_libraries(load_rsims = FALSE, extra_libraries = c())
pacman::p_load_gh("RWLab/rwRtools@feature/api-key-auth", dependencies = FALSE, update = FALSE)
rwlab_data_auth()
quicksetup(pod = "Macro", path = ".")
head(prices)
```

Expected: the prompt appears once, `prices` loads, and `main_asset_classes_daily_ohlc.csv` appears in `/content`. Record in the PR whether `askpass` masked the input or fell back to `readline`. This step needs the branch pushed and cannot be automated here; if Colab is not available at execution time, mark the step as pending and continue.

- [ ] **Step 3: Rewrite README.Rmd**

Replace the body of `README.Rmd` (keep the YAML header and the knitr setup chunk) with the following, and set every code chunk to `eval = FALSE`:

````markdown
# rwRtools

The goal of `rwRtools` is to make it easy to access The Lab's datasets and get
started with research.

## What is The Lab?

The Lab is [Robot Wealth's](https://robotwealth.com/) portal for collaborative
research, organised around **Research Pods** that contain data, ideas, research
and peer-reviewed edges for a given market question.

## Install and load

```{r, eval = FALSE}
if(!require("pacman")) install.packages("pacman")
pacman::p_load_current_gh("RWLab/rwRtools", dependencies = TRUE)
```

In Google Colab, source the loader instead:

```{r, eval = FALSE}
source('https://raw.githubusercontent.com/RWLab/rwRtools/master/examples/colab/load_libraries.R')
load_libraries(load_rsims = FALSE, extra_libraries = c())
```

## Authenticate

rwRtools uses your Robot Wealth API key. Copy it from your member dashboard, then
add one line to your `.Renviron` (`usethis::edit_r_environ()`) and restart R:

```
RW_API_KEY=your-key-here
```

Every data function then authenticates on its own. To check the key up front:

```{r, eval = FALSE}
rwlab_data_auth()
```

Without a key in the environment, `rwlab_data_auth()` prompts for one. In Colab
the prompt echoes what you type, so prefer uploading a `.Renviron` and calling
`rwlab_data_auth(env_file = "/content/.Renviron")`.

## Quickstart

```{r, eval = FALSE}
list_pods()
quicksetup(pod = "Macro", path = ".")   # loads `prices` into the Global Environment
prices %>% head()

rates <- macro_get_rates()
eurusd <- fx_get_daily_OHLC(c("EURUSD", "GBPUSD"))
```

## Cache

Downloads are cached under the platform cache directory (override with
`RW_CACHE_DIR`). A cached file is reused for 24 hours (`RW_CACHE_TTL`, in hours;
`0` forces a download every call). `force_update = FALSE` on any getter reuses a
cached file regardless of age. Inspect and clear with `rw_cache_info()` and
`rw_cache_clear()`. Pointing `RW_CACHE_DIR` at rwPyTools' cache directory shares
downloads between R and Python.

## Any dataset the API serves

```{r, eval = FALSE}
rw_datasets("equities")
rw_get("equities", "tickers", "snapshot")
```

## Retired datasets

FTX-era crypto datasets, government bond returns, NYSE holidays, earnings
straddles, close-price momentum and Zorro asset lists are no longer hosted.
Their functions remain and raise an error of class `rw_dataset_retired`.

## Upgrading from 0.1.x

Nothing to change in notebooks: `rwlab_data_auth()` and every getter keep
their signatures. Set `RW_API_KEY` once. To stay on the old OAuth flow,
install the last 0.1 release with
`pacman::p_load_gh("RWLab/rwRtools@v0.1.14")`.
````

Then regenerate `README.md`:

Run: `"$RSCRIPT" -e 'devtools::build_readme()'`
Expected: `README.md` rewritten with the same content. If `rmarkdown` is not installed, copy the text into `README.md` by hand, keeping the generated-file comment at the top.

- [ ] **Step 4: Rewrite CLAUDE.md**

Replace the sections **Overview**, **Development Commands**, **Architecture** and **Code Conventions** of `CLAUDE.md` so they describe the new layout. The remaining sections (Data Conventions, Colab Integration, Local-only Files) stay. Required content:

```markdown
## Overview

rwRtools is the R client for Robot Wealth's research data, served by rw-api
(`projects/infrastructure/rw-api`) as short-lived signed Cloud CDN URLs behind
member API keys. Version 1.0 replaced the Google OAuth / GCS flow; the public
function surface is unchanged and notebooks written for 0.1.x still work.

Members install straight from GitHub `master`, so `master` is production. Bump
`Version` in `DESCRIPTION` when shipping a change. `v0.1.14` is the last OAuth release.

## Development Commands

devtools::load_all(); devtools::document(); devtools::test(); devtools::check()

Tests run against a local webfakes stand-in for rw-api (`tests/testthat/helper-fake-api.R`),
so they need no key and no network. `filter = "cache"` runs one file. Live tests in
`test-live.R` run only when `RW_LIVE_API_KEY` is set. `inst/scripts/staging_smoke.R`
exercises a deployed API end to end.

R is not on PATH in the shell: use "/c/Program Files/R/R-4.5.2/bin/Rscript.exe".

## Architecture

Request flow for `macro_get_rates()`: registry row (`R/rw_registry.R`) -> `rw_fetch()`
(`R/rw_fetch.R`) -> cache lookup and freshness check (`R/rw_cache.R`) -> mint a signed URL
(`R/rw_http.R`, paced under 40/min) -> stream to `.part`, verify size, commit atomically
(`R/rw_download.R`, `R/rw_cache.R`) -> materialise into `path` if given -> read by format.
Auth (`R/rw_auth.R`) resolves the key from argument, `RW_API_KEY`, key file or prompt and
validates it once per session; getters authenticate implicitly.

### The registry is the single source of truth

`rw_build_registry()` has one row per dataset cell: R function, pod, namespace, dataset,
schema, symbol-templated flag, legacy GCS object name, bucket, format, status
(`served`/`retired`/`public`). Everything legacy derives from it: getters,
`load_lab_object()` reverse mapping, `quicksetup()` prices files, `get_pod_meta()`,
retirement messages. **Adding a dataset to rw-api means adding one row here** (and a
thin getter if it deserves one); `rw_registry_check()` reports drift against the live catalog.

### Cache and freshness

Layout and sidecar are byte-identical to rwPyTools (`<cache>/<bucket>/<object>` +
`.meta.json`). `force_update = TRUE` (default) reuses a file fetched within
`RW_CACHE_TTL` hours (default 24); `FALSE` reuses any cached file; TTL 0 always downloads.
Bandwidth is charged at mint time, so the freshness window is what keeps re-running a
notebook from burning a member's 20 GiB cap. When `path` is supplied the file is also
placed at `path/basename(object)` (hard link or copy), which is where legacy callers read it.

### Getter defaults

Getters default to `path = NULL` (cache only). `quicksetup()`, `transfer_lab_object()`
and `load_lab_object()` keep `path = "."`. Retired functions call `rw_retired_stop()`.

## Code Conventions

- Naming: `pod_get_noun_timeframe()`; new primitives are `rw_*`.
- `NAMESPACE` imports only `%>%`; everything else is fully qualified. No native pipe.
- All feather/parquet reads go through `rw_read_feather()` / `rw_read_parquet()`.
- Never print or log the API key; scrub `api_key=` from URLs in messages.
- Errors are classed conditions (`rw_api_error` and per-status subclasses,
  `rw_dataset_retired`, `rw_config_error`); tests assert on class, not message text.
```

- [ ] **Step 5: Tag the last OAuth release on master**

```bash
git tag -a v0.1.14 master -m "Last release using the Google OAuth / GCS flow. Install with pacman::p_load_gh('RWLab/rwRtools@v0.1.14')."
git tag -l "v0.1.*"
```

Expected: `v0.1.14` listed. Pushing the tag (`git push origin v0.1.14`) is part of the rollout and is the user's call.

- [ ] **Step 6: Final verification**

Run: `"$RSCRIPT" -e 'devtools::document(); devtools::test()'`
Expected: `[ FAIL 0 | WARN 0 | SKIP 2 | PASS <n> ]`.

Run: `"$RSCRIPT" -e 'devtools::check(document = FALSE, args = "--no-manual")'`
Expected: `0 errors | 0 warnings`.

Run: `"$RSCRIPT" -e 'cat(read.dcf("DESCRIPTION", "Version"), "\n")'`
Expected: `1.0.0`.

- [ ] **Step 7: Commit**

```bash
git add examples/colab/load_libraries.R README.Rmd README.md CLAUDE.md
git commit -m "Update the Colab loader, README and CLAUDE.md for API-key authentication" -m "Co-Authored-By: Claude Fable 5.1 <noreply@anthropic.com>"
```

## After the plan

Merging `feature/api-key-auth` into `master` is the cutover for every Colab notebook. Before merging, in this order: the rw-api registry rows from spec section 12.1 deployed to production and `rw_registry_check()` returning zero rows against it; the Colab loader exercised from the branch (Task 15 Step 2); `inst/scripts/staging_smoke.R` green against production with a real key; `git push origin v0.1.14`. Then merge, push, and announce to members where to find their API key and what was retired.
