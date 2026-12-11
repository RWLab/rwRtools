<!-- README.md is generated from README.Rmd. Please edit that file -->

# rwRtools

The goal of `rwRtools` is to make it easy to access The Lab's datasets and get
started with research.

## What is The Lab?

The Lab is [Robot Wealth's](https://robotwealth.com/) portal for collaborative
research, organised around **Research Pods** that contain data, ideas, research
and peer-reviewed edges for a given market question.

## Install and load

```r
if(!require("pacman")) install.packages("pacman")
pacman::p_load_current_gh("RWLab/rwRtools", dependencies = TRUE)
```

In Google Colab, source the loader instead:

```r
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

```r
rwlab_data_auth()
```

Without a key in the environment, `rwlab_data_auth()` prompts for one. In Colab
the prompt echoes what you type, so prefer uploading a `.Renviron` with the Files
panel's upload button. `rwlab_data_auth()` reads it from the working directory.

## Quickstart

```r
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

```r
rw_datasets("equities")
rw_get("equities", "tickers", "snapshot")
```

## Static datasets

CoinMetrics (`crypto_get_coinmetrics()`, and `quicksetup("Crypto")`) is no
longer updated. A snapshot ships inside the package and loads with no download,
with a warning giving the last date in the data (2022-06-01).

## Retired datasets

FTX-era crypto datasets, government bond returns, NYSE holidays, earnings
straddles, close-price momentum and Zorro asset lists are no longer hosted.
Their functions remain and raise an error of class `rw_dataset_retired`.

## Upgrading from 0.1.x

Nothing to change in notebooks: `rwlab_data_auth()` and every getter keep
their signatures. Set `RW_API_KEY` once.

The last OAuth release is tagged `v0.1.14` and can be installed locally with
`pacman::p_load_gh("RWLab/rwRtools@v0.1.14")`. It is not a supported fallback:
the Colab loader always installs the current release from `master`, and the
Google Cloud Storage buckets the 0.1 series reads from will be removed once
the 1.0 cutover is confirmed. If something breaks after upgrading, report it
and re-run the loader once a fix lands on `master`.
