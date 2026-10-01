# The fetch pipeline every data function runs through:
#   registry row -> cache check -> mint signed URL -> stream to .part ->
#   verify + commit -> materialise into `path` -> read.
# rw_fetch() handles one object; rw_fetch_many() handles symbol fan-out.

rw_fetch <- function(row, symbol = NULL, path = NULL, force_update = TRUE, ttl_hours = rw_cache_ttl_hours()) {
  if (identical(row$status, "retired")) {
    stop(rw_retired_condition(row$r_function, row$legacy_object, row$note, row$replacement))
  }
  object <- rw_resolve_object(row, symbol)
  bucket <- row$bucket
  meta <- rw_cache_lookup(bucket, object)
  from_cache <- !is.null(meta) && (!isTRUE(force_update) || rw_cache_is_fresh(meta, ttl_hours))
  if (!from_cache) {
    if (identical(row$status, "public")) rw_fetch_public(bucket, object) else rw_fetch_api(row, symbol, bucket, object)
  }
  local <- if (!is.null(path)) rw_cache_materialise(bucket, object, path, force = !from_cache) else NULL
  list(file = rw_cache_paths(bucket, object)$file, local = local, bucket = bucket, object = object,
       format = row$format, from_cache = from_cache)
}

rw_fetch_api <- function(row, symbol, bucket, object) {
  rw_ensure_auth()
  mint <- function() {
    signed <- rw_api_file(row$namespace, row$dataset, row$schema, symbol)
    if (!identical(signed$bucket, bucket) || !identical(signed$object, object)) {
      stop("rwRtools internal error: the API served ", signed$bucket, "/", signed$object,
           " but the registry expected ", bucket, "/", object, ". Update the registry row.")
    }
    signed
  }
  attempt <- function(signed) {
    rw_cache_make_room(signed$size)
    p <- rw_cache_paths(bucket, object)
    rw_download_to_part(signed$url, p$part, expected_size = signed$size)
    rw_cache_commit(bucket, object, p$part, expected_size = signed$size)
  }
  signed <- mint()
  tryCatch(attempt(signed), rw_signed_url_expired = function(e) attempt(mint()))
  invisible(TRUE)
}

rw_fetch_public <- function(bucket, object) {
  url <- paste0(rw_public_base_url(), "/", bucket, "/", utils::URLencode(object))
  size <- rw_head_size(url)
  if (!is.na(size)) rw_cache_make_room(size)
  p <- rw_cache_paths(bucket, object)
  rw_download_to_part(url, p$part, expected_size = NULL)
  rw_cache_commit(bucket, object, p$part, expected_size = NULL)
  invisible(TRUE)
}

rw_fetch_fn <- function(fn, symbol = NULL, path = NULL, force_update = TRUE) {
  rw_fetch(rw_registry_lookup_fn(fn), symbol = symbol, path = path, force_update = force_update)
}

rw_retired_stop <- function(fn) {
  row <- rw_registry_lookup_fn(fn)
  stop(rw_retired_condition(fn, row$legacy_object, row$note, row$replacement))
}

rw_fetch_many_fail <- function(symbol, cond, on_error) {
  msg <- paste0("Symbol '", symbol, "': ", conditionMessage(cond))
  if (on_error == "stop") {
    classes <- setdiff(class(cond), c("rw_error", "error", "condition"))
    stop(rw_condition(classes, msg, symbol = symbol, status = cond$status, request_id = cond$request_id))
  }
  warning(msg, call. = FALSE)
  invisible(NULL)
}

rw_fetch_many <- function(row, symbols, path = NULL, force_update = TRUE, ttl_hours = rw_cache_ttl_hours(),
                          on_error = c("stop", "skip")) {
  on_error <- match.arg(on_error)
  if (!isTRUE(row$requires_symbol)) stop("rwRtools internal error: rw_fetch_many() needs a symbol-templated registry row")
  if (identical(row$status, "retired")) {
    stop(rw_retired_condition(row$r_function, row$legacy_object, row$note, row$replacement))
  }
  symbols <- unique(as.character(symbols))
  bucket <- row$bucket
  objects <- vapply(symbols, function(s) rw_resolve_object(row, s), character(1), USE.NAMES = FALSE)
  from_cache <- vapply(seq_along(symbols), function(i) {
    meta <- rw_cache_lookup(bucket, objects[i])
    !is.null(meta) && (!isTRUE(force_update) || rw_cache_is_fresh(meta, ttl_hours))
  }, logical(1))
  failed <- character(0)

  misses <- which(!from_cache)
  if (length(misses) > 0) {
    rw_ensure_auth()
    signed <- lapply(misses, function(i) {
      tryCatch(rw_api_file(row$namespace, row$dataset, row$schema, symbols[i]), rw_api_error = function(e) e)
    })
    is_err <- vapply(signed, inherits, logical(1), what = "condition")
    for (k in which(is_err)) {
      rw_fetch_many_fail(symbols[misses[k]], signed[[k]], on_error)
      failed <- c(failed, symbols[misses[k]])
    }
    todo <- which(!is_err)
    if (length(todo) > 0) {
      rw_cache_make_room(sum(vapply(signed[todo], function(s) s$size, numeric(1))))
      parts <- vapply(todo, function(k) rw_cache_paths(bucket, objects[misses[k]])$part, character(1))
      urls <- vapply(todo, function(k) signed[[k]]$url, character(1))
      sizes <- vapply(todo, function(k) signed[[k]]$size, numeric(1))
      dl <- rw_download_many(urls, parts, sizes)
      rejected <- which(vapply(dl, function(d) !d$ok && !is.na(d$status) && d$status %in% c(401, 403, 410), logical(1)))
      if (length(rejected) > 0) {
        for (j in rejected) {
          k <- todo[j]
          signed[[k]] <- rw_api_file(row$namespace, row$dataset, row$schema, symbols[misses[k]])
          urls[j] <- signed[[k]]$url
          sizes[j] <- signed[[k]]$size
        }
        dl[rejected] <- rw_download_many(urls[rejected], parts[rejected], sizes[rejected])
      }
      for (j in seq_along(todo)) {
        k <- todo[j]
        sym <- symbols[misses[k]]
        if (dl[[j]]$ok) {
          rw_cache_commit(bucket, objects[misses[k]], parts[j], expected_size = sizes[j])
        } else {
          rw_fetch_many_fail(sym, rw_api_condition(dl[[j]]$status, dl[[j]]$error), on_error)
          failed <- c(failed, sym)
        }
      }
    }
  }

  results <- list()
  for (i in seq_along(symbols)) {
    sym <- symbols[i]
    if (sym %in% failed) next
    local <- if (!is.null(path)) rw_cache_materialise(bucket, objects[i], path, force = !from_cache[i]) else NULL
    results[[sym]] <- list(file = rw_cache_paths(bucket, objects[i])$file, local = local, bucket = bucket,
                           object = objects[i], format = row$format, from_cache = from_cache[i])
  }
  results
}

rw_fetch_many_fn <- function(fn, symbols, path = NULL, force_update = TRUE, on_error = "stop") {
  rw_fetch_many(rw_registry_lookup_fn(fn), symbols, path = path, force_update = force_update, on_error = on_error)
}

# Generic reader used by load_lab_object() and rw_get(). Getters keep their
# own per-dataset read calls.
rw_read <- function(file, format) {
  switch(format,
    feather = rw_read_feather(file),
    parquet = rw_read_parquet(file),
    csv = readr::read_csv(file, guess_max = 500000, show_col_types = FALSE),
    "csv.gz" = readr::read_csv(file, guess_max = 500000, show_col_types = FALSE),
    stop("rwRtools does not know how to read format '", format, "'")
  )
}
