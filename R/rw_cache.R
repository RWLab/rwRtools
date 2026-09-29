# Filesystem cache. Layout and sidecar schema are identical to rwPyTools so
# one directory can serve both packages:
#
#   <cache_dir>/<bucket>/<object>
#   <cache_dir>/<bucket>/<object>.meta.json
#     {"schema_version":1,"bucket":..,"object":..,"size":..,"fetched_at":..}
#
# Downloads land in <object>.part and are renamed into place only after the
# byte count matches; the sidecar is written last. A hit needs both files
# present with agreeing sizes.

rw_cache_meta_version <- 1L

rw_cache_paths <- function(bucket, object) {
  if (grepl("(^|/)\\.\\.(/|$)", object)) stop("object name must not contain '..': ", object)
  file <- file.path(rw_cache_dir(), bucket, object)
  list(file = file, meta = paste0(file, ".meta.json"), part = paste0(file, ".part"))
}

rw_cache_read_meta <- function(meta_path) {
  meta <- tryCatch(jsonlite::read_json(meta_path, simplifyVector = TRUE), error = function(e) NULL)
  if (!is.list(meta)) return(NULL)
  version <- suppressWarnings(as.integer(meta$schema_version))
  if (length(version) != 1 || is.na(version) || version != rw_cache_meta_version) return(NULL)
  if (is.null(meta$bucket) || is.null(meta$object) || is.null(meta$size) || is.null(meta$fetched_at)) return(NULL)
  list(bucket = as.character(meta$bucket), object = as.character(meta$object),
       size = as.numeric(meta$size), fetched_at = as.numeric(meta$fetched_at))
}

rw_cache_lookup <- function(bucket, object) {
  p <- rw_cache_paths(bucket, object)
  if (!file.exists(p$file) || !file.exists(p$meta)) {
    rw_cache_evict(bucket, object)
    return(NULL)
  }
  meta <- rw_cache_read_meta(p$meta)
  if (is.null(meta) || file.size(p$file) != meta$size) {
    rw_cache_evict(bucket, object)
    return(NULL)
  }
  meta
}

rw_cache_is_fresh <- function(meta, ttl_hours) {
  if (is.null(meta) || is.na(ttl_hours) || ttl_hours <= 0) return(FALSE)
  (as.numeric(Sys.time()) - meta$fetched_at) < ttl_hours * 3600
}

rw_cache_write_meta <- function(bucket, object, size, fetched_at = as.numeric(Sys.time())) {
  p <- rw_cache_paths(bucket, object)
  dir.create(dirname(p$meta), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(p$meta, ".tmp")
  jsonlite::write_json(
    list(schema_version = rw_cache_meta_version, bucket = bucket, object = object,
         size = as.numeric(size), fetched_at = as.numeric(fetched_at)),
    tmp, auto_unbox = TRUE, digits = NA
  )
  if (file.exists(p$meta)) unlink(p$meta)
  if (!file.rename(tmp, p$meta)) {
    unlink(tmp)
    stop("could not write cache sidecar for ", object)
  }
  invisible(p$meta)
}

rw_cache_commit <- function(bucket, object, part, expected_size = NULL) {
  p <- rw_cache_paths(bucket, object)
  if (!file.exists(part)) stop("rwRtools internal error: no downloaded file at ", part)
  actual <- file.size(part)
  if (!is.null(expected_size) && !is.na(expected_size) && actual != expected_size) {
    unlink(part)
    rw_abort("rw_api_error",
             paste0("Download of '", object, "' returned ", actual, " bytes but the API advertised ",
                    expected_size, "; not caching a truncated object."),
             status = NULL, request_id = NULL)
  }
  if (file.exists(p$file)) unlink(p$file)
  if (!file.rename(part, p$file)) {
    unlink(part)
    stop("could not move the downloaded file into the cache: ", p$file)
  }
  tryCatch(rw_cache_write_meta(bucket, object, actual), error = function(e) {
    unlink(p$file)
    stop(e)
  })
  invisible(p$file)
}

rw_cache_evict <- function(bucket, object) {
  p <- rw_cache_paths(bucket, object)
  unlink(c(p$file, p$meta, p$part, paste0(p$meta, ".tmp")))
  invisible(NULL)
}

rw_cache_entries <- function() {
  empty <- data.frame(bucket = character(), object = character(), size = numeric(),
                      fetched_at = numeric(), file = character(), stringsAsFactors = FALSE)
  root <- rw_cache_dir()
  if (!dir.exists(root)) return(empty)
  metas <- list.files(root, pattern = "\\.meta\\.json$", recursive = TRUE, full.names = TRUE)
  rows <- lapply(metas, function(m) {
    meta <- rw_cache_read_meta(m)
    file <- sub("\\.meta\\.json$", "", m)
    if (is.null(meta) || !file.exists(file)) return(NULL)
    data.frame(bucket = meta$bucket, object = meta$object, size = file.size(file),
               fetched_at = meta$fetched_at, file = file, stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) return(empty)
  do.call(rbind, rows)
}

rw_cache_make_room <- function(incoming_bytes) {
  max_bytes <- rw_cache_max_bytes()
  if (is.na(max_bytes) || max_bytes <= 0) return(invisible(NULL))
  entries <- rw_cache_entries()
  total <- sum(entries$size)
  if (total + incoming_bytes <= max_bytes) return(invisible(NULL))
  entries <- entries[order(entries$fetched_at), , drop = FALSE]
  for (i in seq_len(nrow(entries))) {
    if (total + incoming_bytes <= max_bytes) break
    rw_cache_evict(entries$bucket[i], entries$object[i])
    total <- total - entries$size[i]
  }
  invisible(NULL)
}

# Place the cached object at path/basename(object), where legacy callers
# expect it. Always a copy: a hard link would let a caller writing to their
# copy silently corrupt the cache.
rw_cache_materialise <- function(bucket, object, path, force = FALSE) {
  src <- rw_cache_paths(bucket, object)$file
  if (!file.exists(src)) stop("rwRtools internal error: cache file missing for ", object)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  dest <- file.path(path, basename(object))
  if (normalizePath(dest, mustWork = FALSE) == normalizePath(src, mustWork = FALSE)) return(dest)
  if (!force && file.exists(dest) && file.size(dest) == file.size(src)) return(dest)
  if (file.exists(dest)) unlink(dest)
  if (!file.copy(src, dest, overwrite = TRUE)) {
    stop("could not place ", basename(object), " in ", path)
  }
  dest
}

#' Inspect the local data cache
#'
#' Lists every object rwRtools has cached, with its size and age. The cache
#' lives at `RW_CACHE_DIR` (default: the platform cache directory) and is
#' shared with rwPyTools when both point at the same directory.
#'
#' @return A tibble with columns `bucket`, `object`, `size`, `fetched_at`,
#'   `age_hours` and `file`.
#' @export
#'
#' @examples
#' rw_cache_info()
rw_cache_info <- function() {
  entries <- rw_cache_entries()
  entries$age_hours <- (as.numeric(Sys.time()) - entries$fetched_at) / 3600
  dplyr::as_tibble(entries[, c("bucket", "object", "size", "fetched_at", "age_hours", "file")])
}

#' Clear the local data cache
#'
#' Removes cached objects and their sidecars, for every bucket or for one.
#' The next call to a data function re-downloads.
#'
#' @param bucket Optional bucket name (see `rw_cache_info()`) to restrict the clear to.
#' @return Invisibly, the number of objects removed.
#' @export
#'
#' @examples
#' \dontrun{
#' rw_cache_clear()
#' rw_cache_clear(bucket = "macro_research_pod")
#' }
rw_cache_clear <- function(bucket = NULL) {
  entries <- rw_cache_entries()
  if (!is.null(bucket)) entries <- entries[entries$bucket == bucket, , drop = FALSE]
  for (i in seq_len(nrow(entries))) rw_cache_evict(entries$bucket[i], entries$object[i])
  invisible(nrow(entries))
}
