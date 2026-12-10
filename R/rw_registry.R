# The static registry: one row per dataset cell. Every legacy behaviour in
# the package (getters, load_lab_object() reverse mapping, quicksetup(),
# get_pod_meta(), retirement messages) is derived from this table.
#
# Adding a dataset to rw-api means adding one row here, and a thin getter if
# it deserves one. rw_registry_check() (Task 14) reports drift against the
# live catalog.
#
# status: "served" (rw-api), "public" (public bucket, no key), "retired", or
# "bundled" (a static snapshot shipped in inst/extdata/static/<bucket>/<object>,
# read with no network and a warning giving the last date, `asof`).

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
                       essential = FALSE, prices = FALSE, note = NA_character_, replacement = NA_character_,
                       asof = NA_character_) {
  data.frame(
    r_function = r_function, pod = pod, namespace = unname(rw_pod_namespaces()[[pod]]),
    dataset = dataset, schema = schema, requires_symbol = requires_symbol,
    legacy_object = legacy_object, bucket = unname(rw_pod_buckets()[[pod]]), format = format,
    status = status, essential = essential, prices = prices, note = note, replacement = replacement,
    asof = asof,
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
    # ---- crypto: bundled static snapshot (not served by the API) -------------
    r("crypto_get_coinmetrics", "Crypto", "coinmetrics", "snapshot", "coinmetrics.csv", "csv", status = "bundled", essential = TRUE, prices = TRUE, asof = "2022-06-01"),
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
    r("fx_get_policy_rates", "FX", "policy.rates", "history", "feather/Policy-Rates/{symbol}.csv", "csv", requires_symbol = TRUE),
    # ---- fx: retired ---------------------------------------------------------
    r("fx_get_asset_list", "FX", legacy_object = "feather/Zorro-Assets-Lists/{symbol}.csv", format = "csv", requires_symbol = TRUE, status = "retired", note = "Zorro asset lists are not hosted by the Robot Wealth API"),
    # ---- equities: served ----------------------------------------------------
    r(NA_character_, "EquityFactors", "tickers", "snapshot", "sharadar/ticker_metadata.parquet", "parquet"),
    r(NA_character_, "EquityFactors", "streaks", "factors", "extended_streak_factors.feather", "feather"),
    r("equity_get_statarb_spreads", "EquityFactors", "statarb", "spreads", "statarb/spreads.feather", "feather"),
    r("equity_get_statarb_prices", "EquityFactors", "statarb", "prices", "statarb/prices.feather", "feather"),
    r("equity_get_statarb_acquisitions", "EquityFactors", "statarb", "acquisitions", "statarb/acquisitions.feather", "feather"),
    r("equity_get_statarb_liquid_spreads", "EquityFactors", "statarb.liquid", "spreads", "statarb_liquid/spreads.feather", "feather"),
    r("equity_get_statarb_liquid_prices", "EquityFactors", "statarb.liquid", "prices", "statarb_liquid/prices.feather", "feather"),
    r("equity_get_statarb_liquid_acquisitions", "EquityFactors", "statarb.liquid", "acquisitions", "statarb_liquid/acquisitions.feather", "feather"),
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
