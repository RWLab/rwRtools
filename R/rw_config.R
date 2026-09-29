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
