write_cached <- function(bucket, object, content = "a,b\n1,2\n", fetched_at = as.numeric(Sys.time())) {
  p <- rw_cache_paths(bucket, object)
  dir.create(dirname(p$file), recursive = TRUE, showWarnings = FALSE)
  writeBin(charToRaw(content), p$file)
  rw_cache_write_meta(bucket, object, file.size(p$file), fetched_at = fetched_at)
  p
}

test_that("cache paths preserve the object's directory structure", {
  local_fresh_cache()
  p <- rw_cache_paths("equity_factors_research_pod", "statarb/spreads.feather")
  expect_equal(basename(p$file), "spreads.feather")
  expect_equal(basename(dirname(p$file)), "statarb")
  expect_equal(p$meta, paste0(p$file, ".meta.json"))
  expect_equal(p$part, paste0(p$file, ".part"))
})

test_that("lookup returns meta for a valid entry and NULL for a miss", {
  local_fresh_cache()
  expect_null(rw_cache_lookup("b", "o.csv"))
  write_cached("b", "o.csv")
  meta <- rw_cache_lookup("b", "o.csv")
  expect_equal(meta$size, 8)
  expect_equal(meta$object, "o.csv")
})

test_that("a sidecar written by rwPyTools is understood", {
  local_fresh_cache()
  p <- rw_cache_paths("b", "o.csv")
  dir.create(dirname(p$file), recursive = TRUE, showWarnings = FALSE)
  writeLines("abc", p$file, sep = "")
  writeLines('{"bucket": "b", "fetched_at": 1700000000.5, "object": "o.csv", "schema_version": 1, "size": 3}', p$meta)
  meta <- rw_cache_lookup("b", "o.csv")
  expect_equal(meta$fetched_at, 1700000000.5)
  expect_equal(meta$size, 3)
})

test_that("orphans and corrupt sidecars are misses and get cleaned up", {
  local_fresh_cache()
  p <- write_cached("b", "orphan-file.csv")
  unlink(p$meta)
  expect_null(rw_cache_lookup("b", "orphan-file.csv"))
  expect_false(file.exists(p$file))

  p2 <- write_cached("b", "orphan-meta.csv")
  unlink(p2$file)
  expect_null(rw_cache_lookup("b", "orphan-meta.csv"))
  expect_false(file.exists(p2$meta))

  p3 <- write_cached("b", "corrupt.csv")
  writeLines("{not json", p3$meta)
  expect_null(rw_cache_lookup("b", "corrupt.csv"))
  expect_false(file.exists(p3$file))

  p4 <- write_cached("b", "wrong-version.csv")
  writeLines('{"bucket":"b","object":"wrong-version.csv","size":8,"fetched_at":1,"schema_version":2}', p4$meta)
  expect_null(rw_cache_lookup("b", "wrong-version.csv"))
})

test_that("a size mismatch between file and sidecar is a miss", {
  local_fresh_cache()
  p <- write_cached("b", "o.csv")
  writeLines("truncated", p$file, sep = "")
  expect_null(rw_cache_lookup("b", "o.csv"))
})

test_that("freshness respects the window", {
  now <- as.numeric(Sys.time())
  expect_true(rw_cache_is_fresh(list(fetched_at = now - 3600), ttl_hours = 24))
  expect_false(rw_cache_is_fresh(list(fetched_at = now - 25 * 3600), ttl_hours = 24))
  expect_false(rw_cache_is_fresh(list(fetched_at = now), ttl_hours = 0))
})

test_that("commit verifies size, renames atomically and writes the sidecar", {
  local_fresh_cache()
  p <- rw_cache_paths("b", "dir/o.csv")
  dir.create(dirname(p$part), recursive = TRUE, showWarnings = FALSE)
  writeLines("12345", p$part, sep = "")
  out <- rw_cache_commit("b", "dir/o.csv", p$part, expected_size = 5)
  expect_equal(out, p$file)
  expect_false(file.exists(p$part))
  expect_true(file.exists(p$meta))
  expect_equal(rw_cache_lookup("b", "dir/o.csv")$size, 5)
  meta <- jsonlite::read_json(p$meta)
  expect_equal(meta$schema_version, 1)
  expect_equal(names(meta)[order(names(meta))], c("bucket", "fetched_at", "object", "schema_version", "size"))
})

test_that("commit refuses a truncated download and leaves no entry", {
  local_fresh_cache()
  p <- rw_cache_paths("b", "o.csv")
  dir.create(dirname(p$part), recursive = TRUE, showWarnings = FALSE)
  writeLines("123", p$part, sep = "")
  err <- tryCatch(rw_cache_commit("b", "o.csv", p$part, expected_size = 10), rw_api_error = function(e) e)
  expect_s3_class(err, "rw_api_error")
  expect_match(conditionMessage(err), "3 bytes")
  expect_match(conditionMessage(err), "10")
  expect_false(file.exists(p$part))
  expect_false(file.exists(p$file))
  expect_null(rw_cache_lookup("b", "o.csv"))
})

test_that("commit replaces an existing entry", {
  local_fresh_cache()
  write_cached("b", "o.csv", content = "old")
  p <- rw_cache_paths("b", "o.csv")
  writeLines("newer", p$part, sep = "")
  rw_cache_commit("b", "o.csv", p$part, expected_size = 5)
  expect_equal(readLines(p$file, warn = FALSE), "newer")
})

test_that("make_room evicts least recently fetched first", {
  local_fresh_cache()
  withr::local_envvar(RW_CACHE_MAX_BYTES = "20")
  write_cached("b", "old.csv", content = strrep("x", 8), fetched_at = 1000)
  write_cached("b", "mid.csv", content = strrep("x", 8), fetched_at = 2000)
  write_cached("b", "new.csv", content = strrep("x", 4), fetched_at = 3000)
  rw_cache_make_room(8)
  expect_null(rw_cache_lookup("b", "old.csv"))
  expect_false(is.null(rw_cache_lookup("b", "mid.csv")))
  expect_false(is.null(rw_cache_lookup("b", "new.csv")))
})

test_that("make_room is a no-op when the cap is zero", {
  local_fresh_cache()
  withr::local_envvar(RW_CACHE_MAX_BYTES = "0")
  write_cached("b", "a.csv", fetched_at = 1)
  rw_cache_make_room(1e12)
  expect_false(is.null(rw_cache_lookup("b", "a.csv")))
})

test_that("materialise places a copy at path/basename, creating nested dirs", {
  local_fresh_cache()
  write_cached("b", "statarb/spreads.csv", content = "spread")
  dest_root <- withr::local_tempdir()
  dest <- rw_cache_materialise("b", "statarb/spreads.csv", file.path(dest_root, "data", "fx"))
  expect_equal(dest, file.path(dest_root, "data", "fx", "spreads.csv"))
  expect_true(file.exists(dest))
  expect_equal(readLines(dest, warn = FALSE), "spread")
})

test_that("materialise refreshes when forced or when sizes differ", {
  local_fresh_cache()
  p <- write_cached("b", "o.csv", content = "abc")
  dest_root <- withr::local_tempdir()
  dest <- rw_cache_materialise("b", "o.csv", dest_root)
  writeLines("zzz", dest, sep = "")
  expect_equal(readLines(rw_cache_materialise("b", "o.csv", dest_root), warn = FALSE), "zzz")
  writeLines("abcdef", p$file, sep = "")
  rw_cache_write_meta("b", "o.csv", 6)
  expect_equal(readLines(rw_cache_materialise("b", "o.csv", dest_root), warn = FALSE), "abcdef")
  writeLines("qqqqqq", dest, sep = "")
  expect_equal(readLines(rw_cache_materialise("b", "o.csv", dest_root, force = TRUE), warn = FALSE), "abcdef")
})

test_that("cache info and clear work", {
  local_fresh_cache()
  write_cached("b1", "a.csv", fetched_at = as.numeric(Sys.time()) - 7200)
  write_cached("b2", "c.csv")
  info <- rw_cache_info()
  expect_equal(nrow(info), 2)
  expect_true(all(c("bucket", "object", "size", "fetched_at", "age_hours") %in% names(info)))
  expect_true(info$age_hours[info$bucket == "b1"] >= 1.9)
  rw_cache_clear(bucket = "b1")
  expect_equal(rw_cache_info()$bucket, "b2")
  rw_cache_clear()
  expect_equal(nrow(rw_cache_info()), 0)
})
