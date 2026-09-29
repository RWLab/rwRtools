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
  httr2::req_retry(
    req,
    max_tries = rw_retry_max_tries(),
    retry_on_failure = TRUE,
    is_transient = function(resp) httr2::resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L),
    backoff = function(i) rw_retry_backoff(i),
    after = function(resp) rw_retry_after(resp)
  )
}

# Seconds to wait from a numeric Retry-After header, capped and clamped at 0;
# NA when the header is missing or not numeric (e.g. an HTTP date).
rw_retry_after <- function(resp, cap = rw_retry_backoff_cap()) {
  ra <- httr2::resp_header(resp, "Retry-After")
  if (is.null(ra)) return(NA_real_)
  ra <- suppressWarnings(as.numeric(ra))
  if (is.na(ra)) NA_real_ else max(0, min(ra, cap))
}

# Jittered exponential backoff in [0, min(cap, base * 2^(i - 1))].
rw_retry_backoff <- function(i, base = rw_retry_backoff_base(), cap = rw_retry_backoff_cap()) {
  stats::runif(1, 0, min(cap, base * 2^(i - 1)))
}

rw_body_message <- function(resp) rw_scrub_url(rw_body_message_raw(resp))

rw_body_message_raw <- function(resp) {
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
