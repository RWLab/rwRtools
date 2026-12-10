# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Overview

rwRtools is the R client for Robot Wealth's research data, served by rw-api
(`projects/infrastructure/rw-api`) as short-lived signed Cloud CDN URLs behind
member API keys. Version 1.0 replaced the Google OAuth / GCS flow; the public
function surface is unchanged and notebooks written for 0.1.x still work.

Members install straight from GitHub `master`, so `master` is production. Bump
`Version` in `DESCRIPTION` when shipping a change. `v0.1.14` is the last OAuth release.

Rollback policy (decided 2026-10-25): there is none for members. The Colab loader installs
from `master` with no ref, so a broken release is fixed forward on `master`. `v0.1.14` is
for the team's own local diagnosis only, and stops working once the GCS buckets are
removed after the 1.0 cutover is confirmed.

Imports (must match `DESCRIPTION`): arrow, askpass, curl, dplyr, httr2 (>= 1.0.0),
jsonlite, lubridate, magrittr, purrr, rappdirs, readr, stats, stringr, tidyr, utils.
`tidyr` is required by `fx_total_return_index()`. Any new dependency must also be added to
the Colab loader's `core_packages`.

## Development Commands

```r
devtools::load_all()      # Load package locally
devtools::document()      # Regenerate man/ and NAMESPACE from roxygen2 comments
devtools::test()          # Run the testthat suite
devtools::check()         # Full R CMD check
```

Tests run against a local webfakes stand-in for rw-api (`tests/testthat/helper-fake-api.R`),
so they need no key and no network. `filter = "cache"` runs one file. Live tests in
`test-live.R` run only when `RW_LIVE_API_KEY` is set. `inst/scripts/staging_smoke.R`
exercises a deployed API end to end.

R is not on PATH in the shell: use `"/c/Program Files/R/R-4.5.2/bin/Rscript.exe"`.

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
(`served`/`retired`/`public`/`bundled`). Everything legacy derives from it: getters,
`load_lab_object()` reverse mapping, `quicksetup()` prices files, `get_pod_meta()`,
retirement messages. **Adding a dataset to rw-api means adding one row here** (and a
thin getter if it deserves one); `rw_registry_check()` reports drift against the live catalog.

A `bundled` row is a static snapshot shipped in `inst/extdata/static/<bucket>/<object>`:
`rw_fetch()` reads it with no network or key and warns once per session (class
`rw_static_data_warning`) with the row's `asof` last date. Only small files can be bundled;
members install from GitHub on every Colab session.

### Cache and freshness

Layout and sidecar are byte-identical to rwPyTools (`<cache>/<bucket>/<object>` +
`.meta.json`). `force_update = TRUE` (default) reuses a file fetched within
`RW_CACHE_TTL` hours (default 24); `FALSE` reuses any cached file; TTL 0 always downloads.
Bandwidth is charged at mint time, so the freshness window is what keeps re-running a
notebook from burning a member's 20 GiB cap. When `path` is supplied the file is also
copied to `path/basename(object)` (never hard-linked, so overwriting the local copy cannot
corrupt the cache), which is where legacy callers read it.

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

## Data Conventions

- Hyperliquid timestamps are at bar close; Binance timestamps are at bar open — lag HL by one bar to align.
- FTX datasets are historical only (exchange defunct).
- Date columns should be type `Date` via `lubridate::as_date()`; datetime columns via `lubridate::as_datetime()`.
- FX loaders strip `/` from tickers (`EUR/USD` → `EURUSD`) because Zorro asset lists use slashes but GCS filenames do not.

## Colab Integration

`examples/colab/load_libraries.R` is sourced from the raw GitHub URL inside Colab. It writes and runs a bspm/r2u apt setup script, installs binaries via `pacman`, then installs rwRtools from GitHub with `dependencies = FALSE`. Any new package dependency must also be added to its `core_packages` vector or Colab installs will break. GitHub caches raw content for ~5 minutes after a push.

```r
source('https://raw.githubusercontent.com/RWLab/rwRtools/master/examples/colab/load_libraries.R')
load_libraries(load_rsims = FALSE, extra_libraries = c('patchwork'))
```

## Local-only Files

`feature-requests/` is gitignored and holds informal specs for new loader functions. `.superpowers/` is git-ignored scratch for the plan workspace. `.claude/settings.local.json` is also local.
