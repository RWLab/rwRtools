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
