# rwRtools 1.0: API-key authentication and CDN downloads

**Date:** 2026-09-29
**Status:** approved design, pending implementation plan
**Branch:** `feature/api-key-auth`
**Design basis:** rwPyTools (`../rwPyTools`) and the rw-api bulk-file contract (`projects/infrastructure/rw-api/api-paths/app/gcs.py`)

## 1. Goal

Replace rwRtools' browser OAuth flow against Google Cloud Storage with Robot Wealth API keys and rw-api's signed-URL download flow, add a real on-disk cache, and do it without editing any of the roughly 220 existing research notebooks that call rwRtools.

### Non-goals

- The rw-api live JSON endpoints (yolo, statarb top spreads, IB shorts, forex daily, acquisitions, earnings surprises). Additive later.
- An R6 client object mirroring `rwpytools.Client`. Additive later.
- Any GCS or OAuth fallback. The old path is removed entirely.
- Changing any returned column names or types.

## 2. Context

### 2.1 Server contract (rw-api, already deployed to production)

| Route | Purpose | Cost |
|---|---|---|
| `GET /v1/{ns}/datasets` | Catalog of `(dataset, schema, format, requires_symbol)` for a namespace | free |
| `GET /v1/{ns}/file?dataset=&schema=[&symbol=]` | Mint a signed Cloud CDN URL; response carries `bucket`, `object`, `size`, `format`, `url`, `expires_in` | object size charged to the key's 20 GiB cap at mint time |
| `GET /v1/{ns}/symbols?dataset=[&schema=]` | List symbols for a symbol-templated dataset (registered only where one exists; fx today) | free |
| `GET /v1/status` | Liveness | free, no key |

- Namespaces: `crypto`, `macro`, `fx`, `equities`. There is no `tlaq` namespace.
- Auth is the `api_key` query parameter only. Keys are 64 hex characters. A wrong or missing key returns 401 with body `{"success": "false", "message": "Invalid token!"}` (note the string `"false"`).
- Rate limit: 40 requests per minute per key, and the same per IP, on every bulk route. 429 bodies are JSON with a `message`.
- Signed URLs live 300 seconds; the server ignores any caller-supplied TTL. The CDN answers 401, 403 or 410 for an expired or bad signature.
- Error bodies are normally `{"success": false, "message": "..."}`, but Cloud Run itself can return HTML 500 pages, as staging did during design.
- Production base URL `https://api.robotwealth.com`. Staging is the Cloud Run URL `https://rw-api-staging-753338737340.us-central1.run.app` (`staging.api.robotwealth.com` does not resolve).
- Bandwidth is charged before the client can check any cache. This is the reason for the client-side freshness window in section 6.

### 2.2 How notebooks use rwRtools today (survey of all pods, 222 files)

- About 180 files call `rwlab_data_auth()` with no arguments. One passes `oauth_email =`.
- About 150 files load the package by sourcing `examples/colab/load_libraries.R` from the `master` raw URL and calling `load_libraries(load_rsims, extra_libraries, extra_dependencies)`. The rest use `pacman::p_load_current_gh("RWLab/rwRtools")` or `library(rwRtools)`. Nothing pins a version.
- Calls are unqualified, so the package must stay attached by those loaders.
- `quicksetup(pod = ..., path = ".")` is called 70 times (Macro 43, EquityFactors 16, Crypto 11) and 66 of those read the global `prices` it creates on the next line. 28 files never assign `prices` themselves.
- `rwRtools:::transfer_lab_object(pod, object, path = ".")` and `rwRtools:::load_lab_object(pod, object)` are called with raw GCS object names in about 20 files, including from the shared `rwlab-helpers` repo.
- Several notebooks read files straight off disk after a call, always with `path = "."`: `main_asset_classes_daily_ohlc.csv`, `R1000_ohlc_1d.feather`, Hyperliquid CSVs, an `.RData` file.
- Column names are hard-coded downstream, including crypto `Ticker`/`Datetime`/`MarketCapUSD`/`funding_time`, backticked Binance columns, and macro `date`/`ticker`/`series`.
- `path =` values are almost always `"."`; a few local scripts pass absolute Windows paths or `../data/...`. No notebook passes a Google Drive path.
- `force_update` is passed literally, `TRUE` 17 times and `FALSE` 18 times, mostly on FX getters.
- Roughly 80% of files are Colab-first; 20% are local RStudio or Quarto, concentrated in equity-factors stat-arb work and `rw-portfolio-src`.
- The `tlaq_public` bucket is publicly readable over plain HTTPS. No notebook or bootcamp material uses the TLAQ pod through rwRtools.

## 3. Decisions taken during design

| Question | Decision |
|---|---|
| Datasets the R loaders read today but rw-api does not serve | Register **coinmetrics**, the **R1000** files and **FX policy rates** in rw-api. Retire everything else unserved (FTX-era crypto, bond returns, NYSE holidays, earnings straddles, close-price momentum, Zorro asset lists). Retired functions keep existing and raise a clear error. |
| Bandwidth charged on every mint, even cache hits | Client-side freshness window only. No server metadata endpoint. |
| Architecture | Rewrite the transport, keep the public surface. Static registry maps legacy names to API cells. |
| Branch and version | Build on `feature/api-key-auth`. Tag `v0.1.14` on master as the last OAuth release. Ship as **1.0.0**. |
| Registry maintenance | Every new dataset added to rw-api also gets a row in the static registry here. Expected and accepted. |

## 4. Architecture

Every exported function keeps its exact signature and becomes a thin wrapper over one internal fetch. New internal layers, one file each under `R/`:

| File | Responsibility |
|---|---|
| `rw_config.R` | Resolve settings from argument, then environment variable, then default. Package-level state environment. |
| `rw_auth.R` | `rwlab_data_auth()`, key discovery chain, masked prompt, validation call, key masking. |
| `rw_errors.R` | Condition constructors for the error classes in section 5.2. |
| `rw_http.R` | httr2 request builder, retries, JSON helpers, error mapping, the three rw-api calls (catalog, file, symbols), mint pacing. |
| `rw_download.R` | Streaming CDN download to a `.part` file with size verification; parallel download for fan-out. |
| `rw_cache.R` | Cache layout, sidecars, lookup, freshness test, commit, eviction, materialisation into `path`, `rw_cache_info()`, `rw_cache_clear()`. |
| `rw_registry.R` | The static registry tibble and lookups by function, by cell, and by legacy object name. `rw_registry_check()`. |
| `rw_fetch.R` | `rw_fetch()`: registry lookup, cache check, mint, download, commit, materialise, read. `rw_read()` dispatch by format. |
| `rw_public.R` | `rw_datasets()`, `rw_get()`. |
| `feather_io.R` | Unchanged. `rw_read_feather()` remains the only feather reader. |
| `rwlab_gcs.R` | Keeps `get_pod_meta()`, `list_pods()`, `quicksetup()`, `load_lab_object()`, `transfer_lab_object()`, all reimplemented over `rw_fetch()`. |
| `crypto_data_utils.R`, `fx_data_utils.R`, `macro_pod_utils.R`, `equity_factors_utils.R` | Getters become wrappers over `rw_fetch()`, keeping their column fix-ups. |
| `rwlab_lab_auth.R`, `app.R`, `sysdata.rda` | Deleted. |

Request flow for `macro_get_rates()`:

1. Registry lookup: `macro_get_rates` maps to cell `macro / tbill / rates`, legacy object `tbill_rates.csv`, status `served`.
2. `rw_ensure_auth()`: use the session key, or resolve one silently, or error.
3. Cache lookup under `<cache_dir>/macro_research_pod/tbill_rates.csv`. If present and fresh per section 6.2, skip to step 7.
4. Mint: `GET /v1/macro/file?dataset=tbill&schema=rates`, paced under the rate limit.
5. Stream the URL into `tbill_rates.csv.part`, verify byte count against the advertised `size`, rename atomically, write the sidecar. On CDN 401/403/410 re-mint exactly once.
6. Evict least-recently-fetched entries if the cache exceeds its cap.
7. If `path` was supplied, materialise the file at `path/tbill_rates.csv`.
8. Read by format, apply the getter's existing column fix-ups, return a tibble.

## 5. Authentication

### 5.1 `rwlab_data_auth()`

```r
rwlab_data_auth(api_key = NULL, env_file = NULL, base_url = NULL,
                prompt = interactive(), ...)
```

Resolution order for the key:

1. `api_key` argument.
2. If `env_file` is given, `readRenviron(env_file)` first. Otherwise re-read `./.Renviron` and `~/.Renviron` now, so a file created after R started (for example uploaded to Colab) is picked up.
3. `RW_API_KEY` environment variable, then `RWPYTOOLS_API_KEY` as a fallback for members who configured Python first.
4. A key file at `rappdirs::user_config_dir("rwRtools", "robotwealth")/api_key`, one line, created with mode 600 where the platform supports it.
5. If `prompt` is `TRUE` and the session is interactive: masked prompt via `askpass::askpass()`, falling back to `readline()` where masking is unavailable. The prompt text states that Colab echoes input and points at the `env_file` route. An entered key is stored with `Sys.setenv(RW_API_KEY = )` for the session so re-running the cell does not re-prompt, and the user is offered a one-time save to the key file.
6. Otherwise raise `rw_config_error` telling the user where to obtain a key (the member dashboard) and how to set `RW_API_KEY` in `.Renviron`.

Validation: one `GET /v1/macro/datasets`, which costs no bandwidth. A 401 raises `rw_auth_error` immediately. Success stores key and base URL in package state, prints one line with the key masked to its first and last two characters, and returns `TRUE` invisibly.

Base URL: `base_url` argument, then `RW_API_BASE_URL`, then production.

Legacy: `oauth_email` arrives through `...` and is ignored with a one-line message. Any other unknown argument is an error.

### 5.2 Implicit authentication

Every getter calls `rw_ensure_auth()`. If no explicit `rwlab_data_auth()` call has happened but a key resolves silently through steps 2 to 4, it authenticates then. If it cannot, the getter raises the same `rw_config_error` as step 6. This keeps `library(rwRtools); equity_get_liquid_universe()` working for scripts that rely on ambient credentials.

### 5.3 Secret handling

The key never appears in output, logs, or condition messages. URLs in error text have the `api_key` query parameter stripped. `print()` of any object holding configuration shows the masked key.

## 6. Transport, cache and freshness

### 6.1 HTTP

- httr2 for all rw-api calls: `api_key` as a query parameter, user agent `rwRtools/<version>`, connect and total timeouts from config, retries with exponential backoff plus full jitter on 429 and 5xx and on transport errors, honouring `Retry-After`. Only GET is retried. Defaults: 3 retries, base 0.5 s, cap 30 s.
- Error mapping is keyed on HTTP status. The body is parsed as JSON when possible and its `message` used; otherwise the status text is used. Condition classes, all inheriting from `rw_error`:

| Class | When | Extra fields |
|---|---|---|
| `rw_api_error` | any rw-api or CDN HTTP failure | `status`, `request_id`, `message` |
| `rw_auth_error` | 401 | |
| `rw_forbidden_error` | 403 without "bandwidth" in the message | |
| `rw_bandwidth_error` | 403 with "bandwidth" in the message | `limit_gb` parsed from the message |
| `rw_not_found_error` | 404 | |
| `rw_rate_limit_error` | 429 after retries are exhausted | `retry_after` |
| `rw_server_error` | 5xx after retries are exhausted | |
| `rw_signed_url_expired` | CDN 401, 403 or 410 | |
| `rw_dataset_retired` | client side, see section 7.3 | `dataset`, `object`, `replacement` |
| `rw_config_error` | missing or invalid configuration | |

- Mint pacing: a token bucket in package state allows at most 35 mint calls per rolling minute, below the server's 40. Callers block briefly rather than receive 429s. 429 handling remains as the safety net.

### 6.2 Cache layout and freshness

Cache root: `RW_CACHE_DIR`, else `rappdirs::user_cache_dir("rwRtools", "robotwealth")`. Layout inside it is identical to rwPyTools:

```
<cache_dir>/<bucket>/<object>            # bytes exactly as served, path preserved
<cache_dir>/<bucket>/<object>.meta.json  # {"schema_version":1,"bucket":...,"object":...,"size":...,"fetched_at":...}
```

The sidecar schema matches rwPyTools `CACHE_META_SCHEMA_VERSION = 1` field for field, so pointing both packages at one directory shares downloads. A sidecar that fails to parse or has another schema version is treated as a miss and the entry evicted.

Freshness window: `RW_CACHE_TTL` in hours, or `options(rwRtools.cache_ttl = )`, default 24. Mapped onto the existing `force_update` argument so no getter signature changes:

| Call | Behaviour |
|---|---|
| `force_update = TRUE` (default) | Reuse the cached file if `fetched_at` is within the window. Otherwise mint and download. |
| `force_update = FALSE` | Reuse any cached file regardless of age. Download only if missing. |
| window set to 0 | Always mint and download. |

A cache hit requires both the object file and its sidecar to exist and the file's size on disk to equal the sidecar's `size`. A size mismatch is treated as a miss.

Eviction: least recently fetched first, over total object bytes, until `current + incoming <= RW_CACHE_MAX_BYTES` (default 10 GiB, 0 disables). Runs only at insertion time.

Writes: stream into `<object>.part`, verify `Content-Length` when present and the final byte count against the advertised `size`, `file.rename()` into place, then write the sidecar. Any failure removes the `.part` and leaves the cache unchanged. If the sidecar write fails the object file is removed too, so the cache never holds an orphan.

Helpers: `rw_cache_info()` returns a tibble of cached objects with bucket, object, size, fetched time and age. `rw_cache_clear(bucket = NULL)` removes everything or one bucket's entries.

### 6.3 The `path` argument

The cache is canonical. When a caller supplies `path`, the file is additionally materialised at `path/basename(object)`, exactly where it landed before this change. Materialisation always copies (`file.copy()`); it never hard-links, because a hard link would make the file at `path` the cache file itself, so a notebook that overwrites its local copy would corrupt the cache. The copy at `path` is written when it is absent or its size differs from the cache entry, so a re-downloaded object always refreshes it and an unchanged one costs nothing.

Defaults change as follows:

| Function family | Old default | New default | Effect |
|---|---|---|---|
| `*_get_*()` getters | per-pod folder such as `"macropod"` | `NULL` | cache only, no local copy |
| `quicksetup()` | `"."` | `"."` unchanged | prices file still lands in the working directory |
| `transfer_lab_object()`, `load_lab_object()` | `"."` | `"."` unchanged | file still lands in the working directory |
| `rw_get()` (new) | `NULL` | | |

No surveyed notebook reads from the per-pod default folders, so the getter default change is safe. `transfer_lab_object()` returns `TRUE` on success as before.

### 6.4 Reading

`rw_read()` dispatches on the `format` the API reported, falling back to the object suffix: feather through `rw_read_feather()`, csv through `readr::read_csv()`, csv.gz through `readr::read_csv()` (which handles gzip), parquet through `arrow::read_parquet()`. Getters keep their existing per-dataset `col_types`, `guess_max`, renames and date coercions.

### 6.5 Configuration summary

| Setting | Argument | Environment variable | Default |
|---|---|---|---|
| API key | `api_key` | `RW_API_KEY`, then `RWPYTOOLS_API_KEY` | none |
| Base URL | `base_url` | `RW_API_BASE_URL` | `https://api.robotwealth.com` |
| Cache directory | | `RW_CACHE_DIR` | platform cache dir |
| Freshness window (hours) | option `rwRtools.cache_ttl` | `RW_CACHE_TTL` | 24 |
| Cache cap (bytes) | | `RW_CACHE_MAX_BYTES` | 10 GiB |
| Download concurrency | | `RW_DOWNLOAD_CONCURRENCY` | 8 |
| Request timeout (seconds) | | `RW_REQUEST_TIMEOUT` | 30 |

## 7. Compatibility layer

### 7.1 The static registry

One tibble in `rw_registry.R`, one row per dataset cell. Columns: `r_function` (may be `NA` for cells without a dedicated getter), `pod` (rwRtools pod name), `namespace`, `dataset`, `schema`, `requires_symbol`, `legacy_object` (the GCS object name or template, used for reverse lookup), `bucket`, `format`, `status` (`served`, `retired`, `public`), `retirement_note`.

Every legacy behaviour is derived from this table: getter cells, `load_lab_object()` reverse mapping, `quicksetup()` prices files, `get_pod_meta()` dataset lists, and the retired-dataset messages. Adding a dataset to rw-api means adding one row here and, if it deserves one, one thin getter.

### 7.2 Served cells

| Namespace | Dataset / schema | Symbol | Legacy object | R functions |
|---|---|---|---|---|
| crypto | binance.spot / ohlcv-1h | | binance_spot_1h.feather | crypto_get_binance_spot_1h |
| crypto | binance.spot / ohlcv-1d | | binance_spot_production_1d_ohlc.csv | crypto_get_binance_spot_1d |
| crypto | binance.perps / ohlcv-1h | | binance_perps_1h.feather | crypto_get_binance_perps_1h (USDT filter), crypto_get_binance_perps_1h_all |
| crypto | binance.perps / funding | | binance_perps_funding.feather | crypto_get_binance_perps_funding |
| crypto | binance.perps.coin_m / ohlcv-1h | | binance_perps_coin_m_1h.feather | crypto_get_binance_coin_m_perps_1h |
| crypto | binance.perps.coin_m / funding | | binance_perps_coin_m_funding.feather | crypto_get_binance_coin_m_perps_funding |
| crypto | coincodex.marketcap / snapshot | | coincodex_marketcap.feather | crypto_get_coincodex |
| crypto | coinmetrics / snapshot **(new server row)** | | coinmetrics.csv | crypto_get_coinmetrics, quicksetup("Crypto") |
| macro | earnings / calendar | | earnings.feather | macro_get_earnings |
| macro | vix / ohlcv-1d | | vix_vix3m.csv | macro_get_vix_vix3m |
| macro | asset_classes / ohlcv-1d | | main_asset_classes_daily_ohlc.csv | macro_get_historical_asset_class, quicksetup("Macro") |
| macro | ib.shortstock / yearly | year | ib_shortstock_{symbol}.csv.gzip | macro_get_historical_short_sale(year) |
| macro | tbill / rates | | tbill_rates.csv | macro_get_rates |
| macro | rp.futures / ohlcv-1d | | rp_futures_1d_ohlc.feather | macro_get_expiring_rp_futures |
| macro | futures / ohlcv-1d | | futures_1d_ohlc.feather | macro_get_expiring_futures |
| macro | vix.futures / ohlcv-1d | | vx_futures_1d_ohlc.feather | macro_get_expiring_vx_futures |
| fx | pairs / ohlcv-1d | ticker | feather/Daily/{symbol}.feather | fx_get_daily_OHLC, fx_get_daily_OHLC_ticker |
| fx | pairs / ohlcv-1h | ticker | feather/Hourly/{symbol}.feather | fx_get_hourly_OHLC, fx_get_hourly_OHLC_ticker |
| fx | policy.rates / daily **(new server row)** | currency | feather/Policy-Rates/{symbol}.csv | fx_get_policy_rates |
| equities | tickers / snapshot | | sharadar/ticker_metadata.parquet | none (via `rw_get()`) |
| equities | streaks / factors | | extended_streak_factors.feather | none (legacy `load_lab_object()` name) |
| equities | statarb / spreads | | statarb/spreads.feather | equity_get_statarb_spreads |
| equities | statarb / prices | | statarb/prices.feather | equity_get_statarb_prices |
| equities | statarb / acquisitions | | statarb/acquisitions.feather | equity_get_statarb_acquisitions |
| equities | equity.factors / prices | | equity_factors/prices.feather | equity_get_liquid_universe |
| equities | equity.factors / sectors | | equity_factors/sectors.feather | equity_get_liquid_universe_sectors |
| equities | earnings / surprises | | earnings/surprises.feather | none (via `rw_get()`) |
| equities | r1000 / ohlcv-1d **(new server row)** | | R1000_ohlc_1d.feather | quicksetup("EquityFactors"), legacy `load_lab_object()` |
| equities | r1000 / metadata **(new server row)** | | R1000_metadata.feather | legacy `load_lab_object()` |
| equities | r1000 / fundamentals-1d **(new server row)** | | R1000_fundamentals_1d.feather | legacy `load_lab_object()` |
| equities | r1000 / fundamentals-snapshot **(new server row)** | | R1000_fundamentals_snapshot.feather | legacy `load_lab_object()` |

TLAQ (status `public`): `VVIX_History.csv`, `main_asset_classes_daily_ohlc.csv`, `vol.csv`, `FTX_PERPETUALS_OHLC.csv`, `FTX_PERPETUAL_FUNDING_RATES.csv`, `FTX_SPOT_1H_CLEAN.csv` in bucket `tlaq_public`, fetched anonymously from `https://storage.googleapis.com/tlaq_public/<object>`. Size for the cache check comes from a free HEAD. No key, no bandwidth accounting, same cache and freshness rules. Served by `quicksetup("TLAQ")` and `load_lab_object("TLAQ", ...)`.

### 7.3 Retired cells

Functions stay exported so notebooks fail at the call with a precise message rather than with "could not find function". Each raises `rw_dataset_retired` naming the function, the dataset, why, and a replacement when one exists.

| R function | Legacy object | Note |
|---|---|---|
| crypto_get_spot | ftx_spot_ohlc_1h.feather | FTX defunct |
| crypto_get_clean_spot | ftx_clean_spot_ohlc_1h.feather | FTX defunct |
| crypto_get_index | ftx_index_ohlc_1h.feather | FTX defunct |
| crypto_get_futures | ftx_futures_ohlc_1h.feather | FTX defunct |
| crypto_get_expired_futures | ftx_expired_futures_1h_ohlc.feather | FTX defunct |
| crypto_get_lending_rates | ftx_coin_lending_rates.feather | FTX defunct |
| crypto_get_perp_rates | ftx_perpetual_funding_rates.feather | FTX defunct; replacement crypto_get_binance_perps_funding |
| crypto_get_minute_perpetuals | ftx_perps_1m_ohlc.feather | FTX defunct |
| crypto_get_rebalance_trades | ftx_token_rebalance_trades.feather | FTX defunct |
| crypto_get_top_of_book_sample | ftx_btc_perp_bbo_sample.feather | FTX defunct |
| crypto_get_trades_sample | ftx_btc_perp_trades_sample.feather | FTX defunct |
| fx_get_asset_list | feather/Zorro-Assets-Lists/{name}.csv | not hosted |
| macro_get_govt_bond_returns | bond_returns.csv | not hosted |
| macro_get_straddles_over_earnings | earnings_straddles.feather | not hosted |
| macro_get_close_price_momo | close_momentum.feather | not hosted |
| macro_get_nyse_holidays | nyse_holidays.csv | not hosted |

Legacy object names with no cell and no function, seen in notebooks via `transfer_lab_object()`: `hyperliquid/*.csv`, `original_rp.RData`, `unravel/retail_flow.csv`, `streaks_factor_dataset.feather`, `us_equity_bond_etfs.feather`, `AssetsSeasonality.csv`. These raise `rw_dataset_retired` naming the object.

### 7.4 Legacy functions

- `transfer_lab_object(pod, object, path = ".", force = FALSE)`: reverse-map `object` through `legacy_object` (templates match on their fixed prefix and suffix, capturing the symbol), fetch, materialise at `path/basename(object)`, return `TRUE`. `force = TRUE` sets the freshness window to zero for that call. Remains unexported and reachable via `:::`.
- `load_lab_object(pod, object, path = ".", force = FALSE)`: same, then read. Reads by the cell's format rather than assuming feather.
- `quicksetup(pod, path = ".")`: fetches the pod's prices cell, coerces `date` with `lubridate::as_date()`, assigns `prices` into `.GlobalEnv`, prints the same confirmation line. Works for Macro, Crypto, EquityFactors and TLAQ. FX has no prices file and prints the same "not compatible with bulk transfer" message as today.
- `get_pod_meta(pod)`: same list shape (`bucket`, `datasets`, `essentials`, `prices`), now derived from the registry so `datasets` lists the served legacy object names. `bucket` values unchanged.
- `list_pods()`: unchanged.
- FX data-frame helpers `fx_total_return_index()`, `fx_convert_common_quote_currency()`, `fx_get_unique_currencies()`: unchanged.

### 7.5 New public functions

- `rw_datasets(namespace)`: the live catalog as a tibble (`dataset`, `schema`, `format`, `requires_symbol`).
- `rw_get(namespace, dataset, schema, symbol = NULL, path = NULL, force_update = TRUE)`: fetch and read any served cell in an API namespace (`crypto`, `macro`, `fx`, `equities`). This is how cells without a dedicated getter (equities tickers, earnings surprises) are reached, and how future datasets can be used before a getter exists. TLAQ objects are not API cells and are reached through `quicksetup()` and `load_lab_object()` only.
- `rw_cache_info()`, `rw_cache_clear()`.
- `rw_registry_check()`: compares the static registry against the live catalog for every namespace and reports cells present on one side only. Used by the test suite when a key is available.

## 8. Symbol-templated datasets and fan-out

`fx_get_daily_OHLC(tickers)`, `fx_get_hourly_OHLC(tickers)` and `fx_get_policy_rates(currencies)`:

1. Strip `/` from tickers as today.
2. Partition symbols into cache hits (fresh per section 6.2, no network) and misses.
3. Mint one URL per miss through the paced mint call.
4. Download misses in parallel with `curl::multi_download()`, bounded by `RW_DOWNLOAD_CONCURRENCY`, each into its own `.part`, verified and committed individually.
5. Read every symbol, apply the existing positional column rename and coercions, bind rows in the caller's input order.

Failure semantics match today's: for the OHLC getters one failing ticker fails the call with a message naming the ticker; for `fx_get_policy_rates()` a currency whose file does not exist contributes no rows and a warning names it, because the current code tolerates missing currencies. `macro_get_historical_short_sale(year)` is a single-symbol fetch through the same path.

## 9. Dependencies

| Change | Packages |
|---|---|
| Remove | gargle, googleAuthR, googleCloudStorageR, httr, R.utils, zoo, TTR, doParallel, glue |
| Add | httr2, curl, jsonlite, rappdirs, askpass |
| Keep | arrow, lubridate, readr, stringr, dplyr, purrr, magrittr |

`glue` turned out to be unused after the rewrite and was removed in implementation.

`NAMESPACE` keeps importing only the pipe. New code uses fully qualified calls and the magrittr pipe already imported, not the native pipe. Existing unqualified dplyr verbs in the getters are qualified as those functions are rewritten. `Version` becomes 1.0.0. The minimum R version in `DESCRIPTION` is raised to the highest minimum among the dependencies (recorded during implementation) and checked against the Colab R runtime.

## 10. Testing

Unit tests with testthat, no network, against a local fake of rw-api and the CDN using `webfakes`:

- Key resolution order, including `env_file`, the two environment variables, the key file, the `oauth_email` no-op, and the non-interactive error.
- Validation call success and 401.
- Error mapping for JSON bodies, HTML bodies, 403 with and without "bandwidth", 429 with `Retry-After`, and retry exhaustion.
- Mint response parsing and query scrubbing in error text.
- Download: size verification, `.part` cleanup on failure, atomic commit, one re-mint on CDN 403.
- Cache: hit, miss, size mismatch, corrupt sidecar, eviction order, `force_update` semantics for both values and a zero window, sidecar compatibility with a fixture written by rwPyTools.
- `path` materialisation via link and via copy.
- Registry: every served row resolves; every retired function raises `rw_dataset_retired`; reverse mapping of legacy names including templated ones; `quicksetup()` assigns `prices` with a `Date` column for all four pods.
- Fan-out ordering and single-symbol failure.

Live tests, skipped without `RW_API_KEY`: `rw_registry_check()` against the configured base URL, and one small fetch per namespace.

A staging smoke script under `inst/scripts/` mints, downloads and reads one file per namespace and prints cache state. Staging returned HTML 500 on every route during design, so this runs before merge rather than now.

## 11. Rollout

1. All work on `feature/api-key-auth`. Commit the spec and the plan there.
2. Tag `v0.1.14` on master as the last OAuth release, installable with `pacman::p_load_gh("RWLab/rwRtools@v0.1.14")`.
3. rw-api registry rows (section 12.1) merged and deployed to staging and production; confirmed with `rw_registry_check()`.
4. Colab loader exercised from the branch raw URL in a fresh Colab runtime, including the prompt path.
5. Staging smoke script green.
6. Update `README.md` / `README.Rmd`, `CLAUDE.md`, roxygen docs; `devtools::document()`; `devtools::check()` clean of new NOTEs.
7. Merge to master. This is the cutover for every Colab notebook, because they install from master and source the loader from the master raw URL. Problems after merge are fixed forward on master; see the hard-cutover risk below for why there is no rollback.
8. Announce to members: where to find their API key, how to set `RW_API_KEY`, what was retired.

## 12. Prerequisites and follow-ups outside this repo

### 12.1 rw-api (before merge)

In `api-paths/app/gcs.py`, add to `_FILES`:

- `crypto`: `("coinmetrics", "snapshot")` → `coinmetrics.csv`, fmt `csv`.
- `fx`: `("policy.rates", "daily")` → `feather/Policy-Rates/{symbol}.csv`, fmt `csv`, `requires_symbol=True`. The `/v1/fx/symbols` route then lists currencies for it automatically.
- `equities`: `("r1000", "ohlcv-1d")` → `R1000_ohlc_1d.feather`; `("r1000", "metadata")` → `R1000_metadata.feather`; `("r1000", "fundamentals-1d")` → `R1000_fundamentals_1d.feather`; `("r1000", "fundamentals-snapshot")` → `R1000_fundamentals_snapshot.feather`; all fmt `feather`, pod `equity_factors`.

In `api-paths/app/test_gcs.py`, add `"coinmetrics"` to the expected set in `test_datasets_crypto_lists_all_registered_datasets`, and add happy-path tests for `policy.rates` file and symbols with fake blobs under `feather/Policy-Rates/`. In `openapi.yaml`, extend the dataset-id example lists for crypto, fx and equities. Confirm the six objects exist in their buckets before merging. No Terraform, IAM or route changes are needed.

### 12.2 Colab loader (this repo, part of the implementation)

`examples/colab/load_libraries.R` keeps its URL and signature. `core_packages` gains `httr2`, `curl`, `jsonlite`, `rappdirs`, `askpass` and drops `googleCloudStorageR`, `googleAuthR`, `feather`.

### 12.3 rwlab-helpers

`R/statarb_helpers.R::load_statarb_data()` currently branches on `auth_method` and can call `googleCloudStorageR::gcs_auth()` directly, and loads data through `rwRtools::load_lab_object()` with raw object names. Update it to call `rwRtools::rwlab_data_auth()` unconditionally and use `equity_get_statarb_spreads()`, `equity_get_statarb_prices()` and `equity_get_statarb_acquisitions()`, dropping the `auth_method` and `local_json_path` arguments. Two notebooks source it from a `main` branch URL that may not exist; fix or leave, but note it.

### 12.4 rwPyTools (optional)

Flip the `get_coinmetrics` stub live (names already match). Change the `get_policy_rates` stub to `policy.rates` / `daily` with `symbol=currency` and add rows to `test_pod_object_mapping.py`. Consider accepting `RW_API_KEY` alongside `RWPYTOOLS_API_KEY`.

## 13. Risks and open items

- **Staging is down** (HTML 500 on every route at design time). End-to-end verification waits on it.
- **Colab prompt behaviour** for `askpass::askpass()` under IRkernel is unverified; the `readline()` fallback and the `env_file` route are the safety net.
- **Object existence** for the six new server rows is unconfirmed (the `gsutil` listing hung). Any missing R1000 file is dropped and marked retired.
- **Freshness window default** of 24 hours means a member can see up to a day-old file after a pipeline update. Adjustable with `RW_CACHE_TTL`.
- **Getter default `path` change** to cache-only is safe per the survey but is the one behavioural change on disk.
- **Untracked test artefacts:** running the old getters' tests during the rewrite left `binance/`, `equityfactors/`, `macropod/`, `Daily/`, `Hourly/`, `Policy-Rates/` and `R1000_ohlc_1d.feather` under `tests/testthat/`. They are untracked and must be deleted by hand before merge.
- **Hard cutover, fix forward:** merging to master switches every Colab notebook at once. There is no member-facing rollback: the Colab loader installs `RWLab/rwRtools` from master with no ref (the loader at the `v0.1.14` tag does the same), so a notebook cannot reach the old release. Decision (2026-10-25): do not add a version selector to the loader. If the cutover breaks, fix forward on master and have members re-run the loader. `v0.1.14` remains installable by hand for the team's own diagnosis while the GCS buckets exist; the team will remove the bucket data only after 1.0 is confirmed working in production.
- **Member keys:** assumes every Pro member already holds an API key via the existing n8n issuance flow.
