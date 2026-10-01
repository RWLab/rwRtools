# Legacy core: pod metadata and the object-level functions that predate the
# per-pod getters. All of it is driven by the registry and rw_fetch(), so the
# on-disk behaviour (files landing at path/basename(object)) is unchanged.

#' Get Research Pod metadata
#'
#' Returns bucket and dataset names for a specified pod, or all pods if `pod`
#' is unspecified. `datasets` lists the legacy object names the Robot Wealth
#' API still serves for that pod.
#'
#' @param pod string, The name of the Research Pod. If NA, data for all pods is returned.
#'
#' @return List of metadata for the specified Research Pod, or list of lists of metadata for all Pods if `pod` is NA.
#' @export
#'
#' @examples
#' bucket = get_pod_meta("EquityFactors")[["bucket"]]
#' datasets = get_pod_meta("EquityFactors")[["datasets"]]
#' all_pods_meta = get_pod_meta()
get_pod_meta <- function(pod = NA) {
  pods <- rw_pods()
  if (length(pod) == 1 && is.na(pod)) return(pods)
  if (is.null(pods[[pod]])) stop("pod not found in list of Research Pods.")
  pods[[pod]]
}

#' Get the names of The Lab's Research Pods
#'
#' @return A character vector of the names of The Lab's Research Pods
#' @export
#'
#' @examples
#' list_pods()
list_pods <- function() {
  names(rw_pods())
}

#' Transfer all essential Research Pod data to disk
#'
#' @param pod string, The name of the research pod
#' @param path string, Path to the folder where data will be saved. Defaults to the working directory
#' @return `TRUE` on success, or `NULL` (with a message) for pods with no essential datasets.
#' @keywords internal
transfer_pod_data <- function(pod, path = ".") {
  reg <- rw_registry()
  rows <- reg[reg$pod == pod & reg$essential & reg$status != "retired", , drop = FALSE]
  if (nrow(rows) == 0) {
    cat("Pod not compatible with bulk transfer of data. Transfer objects individually.")
    return(invisible(NULL))
  }
  cat("Attempting download of ", rows$legacy_object, "...\n")
  for (i in seq_len(nrow(rows))) {
    res <- rw_fetch(rows[i, , drop = FALSE], path = path, force_update = TRUE)
    cat(rows$legacy_object[i], if (res$from_cache) "served from cache\n" else "successfully transferred\n")
  }
  TRUE
}

rw_legacy_lookup <- function(pod, object) {
  hit <- rw_registry_lookup_object(pod, object)
  if (is.null(hit)) {
    stop(rw_retired_condition(NA_character_, object, note = paste0("no such object is served for pod '", pod, "'")))
  }
  hit
}

#' Transfer a single object from the data library to disk
#'
#' Downloads (or serves from the local cache) one object by its legacy name and
#' places it at `path/basename(object)`.
#'
#' @param pod string, Name of the Research Pod
#' @param object string, Name of the object to transfer
#' @param path string, Local path for saving object, defaults to "."
#' @param force logical, re-download even when a fresh cached copy exists. Defaults to FALSE.
#'
#' @return `TRUE` on success. Errors with class `rw_dataset_retired` for objects
#'   the API no longer serves.
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' transfer_lab_object(pod = "EquityFactors", object = "statarb/spreads.feather", path = ".")
#' }
transfer_lab_object <- function(pod, object, path = ".", force = FALSE) {
  hit <- rw_legacy_lookup(pod, object)
  ttl <- if (isTRUE(force)) 0 else rw_cache_ttl_hours()
  res <- rw_fetch(hit$row, symbol = hit$symbol, path = path, force_update = TRUE, ttl_hours = ttl)
  if (res$from_cache) cat("Using cached", basename(object), "\n") else cat("File successfully transferred\n")
  TRUE
}

#' Transfer an object from the data library and return it as a `data.frame`
#'
#' @param pod string, The name of the Research Pod
#' @param object string, The name of the data object
#' @param path string, The local path to the directory to save the data object. defaults to "."
#' @param force logical, re-download even when a fresh cached copy exists. Defaults to FALSE.
#'
#' @return `object` as a tibble, read according to its format.
#' @export
#'
#' @examples
#' \dontrun{
#' load_lab_object("EquityFactors", "statarb/spreads.feather")
#' }
load_lab_object <- function(pod, object, path = ".", force = FALSE) {
  hit <- rw_legacy_lookup(pod, object)
  ttl <- if (isTRUE(force)) 0 else rw_cache_ttl_hours()
  res <- rw_fetch(hit$row, symbol = hit$symbol, path = path, force_update = TRUE, ttl_hours = ttl)
  rw_read(res$file, hit$row$format)
}

#' Transfer a Research Pod's prices data and load it into the Global Environment
#'
#' Downloads the pod's essential datasets to `path` and assigns the prices
#' dataset to `prices` in the Global Environment with a `Date`-typed `date`
#' column. Overwrites any existing `prices` object.
#'
#' @param pod string, The name of the Research Pod
#' @param path string, The path to the local directory to save the transferred data
#'
#' @return nothing, but saves Research Pod price data locally and populates Global Env with a `data.frame`
#' @export
#'
#' @examples
#' \dontrun{
#' quicksetup("Macro")
#' }
quicksetup <- function(pod, path = ".") {
  pod_meta <- get_pod_meta(pod)
  if (length(pod_meta[["essentials"]]) == 1 && is.na(pod_meta[["essentials"]])) {
    cat("Pod not compatible with bulk transfer of data. Transfer objects individually.")
    return(invisible(NULL))
  }
  if (!isTRUE(transfer_pod_data(pod, path = path))) {
    cat("Nothing added to Global Env\n")
    return(invisible(NULL))
  }
  reg <- rw_registry()
  prices_row <- reg[reg$pod == pod & reg$prices, , drop = FALSE][1, , drop = FALSE]
  f <- rw_fetch(prices_row, path = path, force_update = TRUE)
  prices <- switch(pod,
    Crypto = crypto_get_coinmetrics(path = path, force_update = FALSE),
    Macro = macro_get_historical_asset_class(path = path, force_update = FALSE),
    TLAQ = dplyr::arrange(readr::read_csv(f$file, guess_max = 500000, show_col_types = FALSE), date, ticker),
    rw_read(f$file, prices_row$format)
  )
  prices$date <- lubridate::date(prices$date)
  assign("prices", prices, envir = .GlobalEnv)
  cat("prices data object transferred and loaded as data.frame to Global Env\n")
  invisible(NULL)
}
