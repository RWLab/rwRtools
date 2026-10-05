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
