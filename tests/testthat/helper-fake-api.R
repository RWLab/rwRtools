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
      cell("policy.rates", "history", "fx", "feather/Policy-Rates/{symbol}.csv", "csv", TRUE)
    ),
    equities = list(
      cell("statarb", "spreads", "equity_factors", "statarb/spreads.feather", "feather"),
      cell("statarb.liquid", "spreads", "equity_factors", "statarb_liquid/spreads.feather", "feather"),
      cell("statarb.liquid", "prices", "equity_factors", "statarb_liquid/prices.feather", "feather"),
      cell("statarb.liquid", "acquisitions", "equity_factors", "statarb_liquid/acquisitions.feather", "feather"),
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
  w("crypto_research_pod", "coincodex_marketcap.feather", feather(data.frame(Date = dates, Ticker = "BTC", MarketCapUSD = 1e12)))
  w("equity_factors_research_pod", "statarb/spreads.feather", feather(data.frame(date = dates, stock1 = "A", stock2 = "B", alpha = 0.1)))
  w("equity_factors_research_pod", "statarb_liquid/spreads.feather", feather(data.frame(date = dates, stock1 = "C", stock2 = "D", alpha = 0.2)))
  w("equity_factors_research_pod", "statarb_liquid/prices.feather", feather(data.frame(date = dates, ticker = "C", close = 1:5)))
  w("equity_factors_research_pod", "statarb_liquid/acquisitions.feather", feather(data.frame(date = dates[1], ticker = "D", acquirer = "C")))
  w("equity_factors_research_pod", "equity_factors/prices.feather", feather(data.frame(date = dts, ticker = "AAPL", close = 1:5, closeadj = 1:5)))
  w("equity_factors_research_pod", "R1000_ohlc_1d.feather", feather(data.frame(date = dates, ticker = "AAPL", open = 1, high = 2, low = 0.5, close = 1.5, volume = 1, dividends = 0, splits = 1)))
  w("fx_research_pod", "feather/Daily/EURUSD.feather", feather(data.frame(Date = dates, Open = 1.1, High = 1.2, Low = 1.0, Close = 1.15, Volume = 0, Ticker = "EURUSD")))
  w("fx_research_pod", "feather/Daily/GBPUSD.feather", feather(data.frame(Date = dates, Open = 1.3, High = 1.4, Low = 1.2, Close = 1.35, Volume = 0, Ticker = "GBPUSD")))
  w("fx_research_pod", "feather/Hourly/EURUSD.feather", feather(data.frame(Datetime = dts, Open = 1.1, High = 1.2, Low = 1.0, Close = 1.15, Volume = 0, Ticker = "EURUSD")))
  w("fx_research_pod", "feather/Policy-Rates/USD.csv", csv(data.frame(Date = dates, Rate = 5.25)))
  w("tlaq_public", "main_asset_classes_daily_ohlc.csv", csv(data.frame(date = rep(dates, 2), ticker = rep(c("SPY", "TLT"), each = 5), close = 1.5)))
  invisible(root)
}

fake_app <- function(root, FAKE_KEY, fake_pod_bucket, cells) {
  # Args are forced so the app carries them into the background process.
  force(root); force(FAKE_KEY); force(fake_pod_bucket); force(cells)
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
    # List by string prefix, as the real server does: split into directory and filename stem.
    dir <- if (grepl("/", prefix, fixed = TRUE)) sub("/[^/]*$", "", prefix) else "."
    stem <- sub("^.*/", "", prefix)
    files <- list.files(file.path(root, fake_pod_bucket[[cell$pod]], dir))
    files <- files[startsWith(files, stem) & endsWith(files, suffix)]
    symbols <- sort(substr(files, nchar(stem) + 1, nchar(files) - nchar(suffix)))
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
fake_proc <- webfakes::new_app_process(fake_app(fake_root, FAKE_KEY, fake_pod_bucket, fake_cells()))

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
