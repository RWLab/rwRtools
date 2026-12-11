#' Authenticate to the Robot Wealth API
#'
#' Finds your Robot Wealth API key, checks it against the API and stores it
#' for the session. Existing notebooks that call `rwlab_data_auth()` with no
#' arguments keep working: the key is looked up, in order, from the `api_key`
#' argument, the `RW_API_KEY` environment variable (`RWPYTOOLS_API_KEY` is
#' also accepted), a key file saved by an earlier prompt, and finally an
#' interactive prompt.
#'
#' The simplest durable setup is a line `RW_API_KEY=<your key>` in your
#' `.Renviron` (`usethis::edit_r_environ()`), which R loads at startup.
#'
#' Data functions authenticate on demand when a key is discoverable without a
#' prompt, so calling this function first is optional but gives an immediate
#' error if the key is wrong.
#'
#' @param api_key Your API key. Prefer the environment variable over pasting
#'   keys into notebooks.
#' @param env_file Path to a `.Renviron`-style file to load before looking the
#'   key up (useful in Colab: upload a file and point at it). `NULL` (default)
#'   re-reads `./.Renviron` and `~/.Renviron`; `FALSE` skips that.
#' @param base_url API base URL. Defaults to `RW_API_BASE_URL` or production.
#' @param prompt Whether to prompt for a key when none is found. Defaults to
#'   `interactive()`.
#' @param ... Ignored. `oauth_email`, used by the retired Google OAuth flow, is
#'   accepted for backwards compatibility and produces a message.
#'
#' @return `TRUE`, invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' rwlab_data_auth()
#' rwlab_data_auth(env_file = "/content/drive/MyDrive/.Renviron")
#' }
rwlab_data_auth <- function(api_key = NULL, env_file = NULL, base_url = NULL, prompt = interactive(), ...) {
  dots <- list(...)
  if ("oauth_email" %in% names(dots)) {
    message("rwlab_data_auth(): `oauth_email` is no longer used. Authentication is by Robot Wealth API key; see ?rwlab_data_auth.")
    dots$oauth_email <- NULL
  }
  if (length(dots) > 0) {
    stop("unused argument(s) in rwlab_data_auth(): ", paste(names(dots), collapse = ", "), call. = FALSE)
  }
  key <- rw_resolve_key(api_key = api_key, env_file = env_file, prompt = prompt)
  if (is.null(key)) rw_config_error(rw_no_key_message())
  url <- rw_or(base_url, rw_env("RW_API_BASE_URL", rw_default_base_url()))
  from_prompt <- identical(attr(key, "source"), "prompt")
  key <- as.character(key)
  rw_validate_key(key, url)
  rw_set_auth(key, url)
  if (from_prompt) {
    Sys.setenv(RW_API_KEY = key)
    rw_offer_save_key(key)
  }
  message("Authenticated to the Robot Wealth API (key ", rw_mask_key(key), ").")
  invisible(TRUE)
}

rw_is_colab <- function() {
  any(nzchar(Sys.getenv(c("COLAB_RELEASE_TAG", "COLAB_GPU", "COLAB_JUPYTER_IP"), unset = "")))
}

rw_no_key_message <- function() {
  if (rw_is_colab()) {
    return(paste0(
      "No Robot Wealth API key found. Copy your key from your Robot Wealth member dashboard, then in Colab either\n",
      "  * run rwlab_data_auth(api_key = \"<your key>\") (delete the key from the cell before sharing the notebook), or\n",
      "  * upload a file named .Renviron containing the line RW_API_KEY=<your key> with the Files panel's upload\n",
      "    button, then run rwlab_data_auth() again. It reads .Renviron from the working directory."
    ))
  }
  paste0(
    "No Robot Wealth API key found. Copy your key from your Robot Wealth member dashboard, then either\n",
    "  * add the line RW_API_KEY=<your key> to your .Renviron (usethis::edit_r_environ()) and restart R, or\n",
    "  * call rwlab_data_auth(api_key = \"<your key>\"), or\n",
    "  * call rwlab_data_auth(env_file = \"path/to/.Renviron\") to load a key from a file."
  )
}

rw_env_key <- function() {
  for (var in c("RW_API_KEY", "RWPYTOOLS_API_KEY")) {
    value <- trimws(Sys.getenv(var, unset = ""))
    if (nzchar(value)) return(value)
  }
  NULL
}

rw_resolve_key <- function(api_key = NULL, env_file = NULL, prompt = FALSE) {
  if (!is.null(api_key) && nzchar(trimws(api_key))) return(trimws(api_key))
  if (is.character(env_file)) {
    if (!file.exists(env_file)) rw_config_error(paste0("env_file not found: ", env_file))
    readRenviron(env_file)
  }
  from_env <- rw_env_key()
  if (!is.null(from_env)) return(from_env)
  if (is.null(env_file)) {
    for (f in c(".Renviron", path.expand("~/.Renviron"))) if (file.exists(f)) readRenviron(f)
    from_env <- rw_env_key()
    if (!is.null(from_env)) return(from_env)
  }
  from_file <- rw_read_key_file()
  if (!is.null(from_file)) return(from_file)
  if (isTRUE(prompt)) {
    key <- rw_prompt_key()
    if (!is.null(key) && nzchar(key)) return(structure(key, source = "prompt"))
  }
  NULL
}

rw_key_file_path <- function() file.path(rw_config_dir(), "api_key")

rw_read_key_file <- function() {
  p <- rw_key_file_path()
  if (!file.exists(p)) return(NULL)
  lines <- trimws(readLines(p, n = 1, warn = FALSE))
  if (length(lines) == 1 && nzchar(lines)) lines else NULL
}

rw_write_key_file <- function(key) {
  p <- rw_key_file_path()
  dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
  writeLines(key, p)
  Sys.chmod(p, mode = "0600", use_umask = FALSE)
  invisible(p)
}

rw_prompt_key <- function() {
  msg <- paste0("Paste your Robot Wealth API key. Input is hidden where the console supports it; ",
                "Colab echoes it, so there prefer rwlab_data_auth(env_file = ...): ")
  key <- tryCatch(askpass::askpass(msg), error = function(e) NULL)
  if (is.null(key)) key <- readline(msg)
  trimws(key)
}

rw_offer_save_key <- function(key) {
  question <- paste0("Save this key to ", rw_key_file_path(), " so future sessions on this machine need no prompt? [y/N] ")
  answer <- tryCatch(readline(question), error = function(e) "")
  if (tolower(substr(trimws(answer), 1, 1)) == "y") {
    rw_write_key_file(key)
    message("Key saved.")
  }
  invisible(NULL)
}

rw_validate_key <- function(key, base_url) {
  tryCatch(
    rw_api_datasets("macro", api_key = key, base_url = base_url),
    rw_auth_error = function(e) {
      rw_abort(c("rw_auth_error", "rw_api_error"),
               paste0("The Robot Wealth API rejected this API key (", rw_mask_key(key), "). Check RW_API_KEY or the key you passed."),
               status = 401L, request_id = e$request_id)
    }
  )
  invisible(TRUE)
}

rw_set_auth <- function(key, base_url) {
  the$api_key <- key
  the$base_url <- base_url
  the$authenticated <- TRUE
  invisible(TRUE)
}

rw_ensure_auth <- function() {
  if (isTRUE(the$authenticated)) return(invisible(TRUE))
  key <- rw_resolve_key(prompt = FALSE)
  if (is.null(key)) rw_config_error(rw_no_key_message())
  url <- rw_base_url()
  rw_validate_key(key, url)
  rw_set_auth(key, url)
  invisible(TRUE)
}
