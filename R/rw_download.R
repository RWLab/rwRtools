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
    cl <- rw_parse_content_length(httr2::resp_header(resp, "Content-Length"))
    if (!is.na(cl) && cl != expected_size) {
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
        err <- if (!is.na(res$error[k]) && nzchar(res$error[k])) rw_scrub_url(res$error[k])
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
  rw_parse_content_length(httr2::resp_header(resp, "Content-Length"))
}

rw_parse_content_length <- function(cl) {
  if (is.null(cl) || length(cl) != 1) return(NA_real_)
  size <- suppressWarnings(as.numeric(cl))
  if (is.na(size) || size <= 0) NA_real_ else size
}
