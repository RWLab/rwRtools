no_ambient_key <- function(env = parent.frame()) {
  withr::local_envvar(RW_API_KEY = "", RWPYTOOLS_API_KEY = "", RW_CONFIG_DIR = withr::local_tempdir(.local_envir = env), .local_envir = env)
  rw_reset_state()
  withr::defer(rw_reset_state(), envir = env)
}

test_that("an explicit key wins and is trimmed", {
  no_ambient_key()
  expect_equal(rw_resolve_key(api_key = "  k1\n", env_file = FALSE), "k1")
})

test_that("RW_API_KEY then RWPYTOOLS_API_KEY are read from the environment", {
  no_ambient_key()
  withr::local_envvar(RW_API_KEY = " k2 ")
  expect_equal(rw_resolve_key(env_file = FALSE), "k2")
  withr::local_envvar(RW_API_KEY = "", RWPYTOOLS_API_KEY = "k3")
  expect_equal(rw_resolve_key(env_file = FALSE), "k3")
})

test_that("env_file is loaded before the lookup", {
  no_ambient_key()
  f <- withr::local_tempfile(fileext = ".Renviron")
  writeLines("RW_API_KEY=k4", f)
  expect_equal(rw_resolve_key(env_file = f), "k4")
  expect_error(rw_resolve_key(env_file = file.path(tempdir(), "does-not-exist.Renviron")), class = "rw_config_error")
})

test_that("the key file is read with whitespace trimmed", {
  no_ambient_key()
  rw_write_key_file("k5")
  expect_true(file.exists(rw_key_file_path()))
  writeLines("  k5  \n", rw_key_file_path())
  expect_equal(rw_resolve_key(env_file = FALSE), "k5")
})

test_that("no key and no prompt resolves to NULL", {
  no_ambient_key()
  expect_null(rw_resolve_key(env_file = FALSE, prompt = FALSE))
})

test_that("resolve returns a prompted key marked as prompt-sourced without storing it", {
  no_ambient_key()
  testthat::local_mocked_bindings(rw_prompt_key = function() FAKE_KEY, rw_offer_save_key = function(key) stop("must not be called"))
  key <- rw_resolve_key(env_file = FALSE, prompt = TRUE)
  expect_equal(as.character(key), FAKE_KEY)
  expect_identical(attr(key, "source"), "prompt")
  expect_equal(Sys.getenv("RW_API_KEY"), "")
})

test_that("a validated prompted key is stashed and offered for saving", {
  no_ambient_key()
  offered <- NULL
  testthat::local_mocked_bindings(rw_prompt_key = function() FAKE_KEY, rw_offer_save_key = function(key) { offered <<- key; invisible(NULL) })
  suppressMessages(rwlab_data_auth(env_file = FALSE, prompt = TRUE))
  expect_equal(Sys.getenv("RW_API_KEY"), FAKE_KEY)
  expect_equal(offered, FAKE_KEY)
  expect_null(attributes(the$api_key))
})

test_that("a bad prompted key is neither stashed nor offered for saving", {
  no_ambient_key()
  offered <- FALSE
  testthat::local_mocked_bindings(rw_prompt_key = function() "deadbeefdeadbeef", rw_offer_save_key = function(key) { offered <<- TRUE; invisible(NULL) })
  expect_error(rwlab_data_auth(env_file = FALSE, prompt = TRUE), class = "rw_auth_error")
  expect_equal(Sys.getenv("RW_API_KEY"), "")
  expect_false(offered)
})

test_that("a key already in the environment is not overridden by a .Renviron in the cwd", {
  no_ambient_key()
  d <- withr::local_tempdir()
  writeLines("RW_API_KEY=file-key", file.path(d, ".Renviron"))
  withr::local_dir(d)
  withr::local_envvar(RW_API_KEY = "session-key")
  expect_equal(rw_resolve_key(env_file = NULL), "session-key")
  expect_equal(Sys.getenv("RW_API_KEY"), "session-key")
})

test_that("with no key in the environment the cwd .Renviron is read", {
  no_ambient_key()
  d <- withr::local_tempdir()
  writeLines("RW_API_KEY=file-key", file.path(d, ".Renviron"))
  withr::local_dir(d)
  expect_equal(rw_resolve_key(env_file = NULL), "file-key")
})

test_that("rwlab_data_auth authenticates against the api and masks the key", {
  no_ambient_key()
  expect_message(rwlab_data_auth(api_key = FAKE_KEY, env_file = FALSE, prompt = FALSE), "ab...ab")
  expect_true(isTRUE(the$authenticated))
  expect_equal(the$api_key, FAKE_KEY)
  expect_equal(the$base_url, Sys.getenv("RW_API_BASE_URL"))
})

test_that("rwlab_data_auth rejects a bad key with rw_auth_error and does not leak it", {
  no_ambient_key()
  err <- tryCatch(rwlab_data_auth(api_key = "deadbeefdeadbeef", env_file = FALSE, prompt = FALSE), rw_auth_error = function(e) e)
  expect_s3_class(err, "rw_auth_error")
  expect_false(grepl("deadbeefdeadbeef", conditionMessage(err), fixed = TRUE))
  expect_false(isTRUE(the$authenticated))
})

test_that("rwlab_data_auth with no key available explains what to do", {
  no_ambient_key()
  err <- tryCatch(rwlab_data_auth(env_file = FALSE, prompt = FALSE), rw_config_error = function(e) e)
  expect_s3_class(err, "rw_config_error")
  expect_match(conditionMessage(err), "RW_API_KEY")
  expect_match(conditionMessage(err), "[.]Renviron")
})

test_that("oauth_email is accepted and ignored with a message; other extras error", {
  no_ambient_key()
  expect_message(expect_message(rwlab_data_auth(api_key = FAKE_KEY, env_file = FALSE, prompt = FALSE, oauth_email = "x@y.z"), "oauth_email"), "Authenticated")
  expect_error(rwlab_data_auth(api_key = FAKE_KEY, env_file = FALSE, prompt = FALSE, bogus = 1), "unused argument")
})

test_that("base_url argument overrides the environment", {
  no_ambient_key()
  err <- tryCatch(rwlab_data_auth(api_key = FAKE_KEY, env_file = FALSE, prompt = FALSE, base_url = "http://127.0.0.1:1"), rw_api_error = function(e) e)
  expect_s3_class(err, "rw_api_error")
})

test_that("rw_ensure_auth authenticates implicitly from the environment", {
  no_ambient_key()
  withr::local_envvar(RW_API_KEY = FAKE_KEY)
  expect_true(rw_ensure_auth())
  expect_true(isTRUE(the$authenticated))
  expect_true(rw_ensure_auth())
})

test_that("rw_ensure_auth fails clearly without any key", {
  no_ambient_key()
  testthat::local_mocked_bindings(rw_resolve_key = function(...) NULL)
  expect_error(rw_ensure_auth(), class = "rw_config_error")
})

test_that("the no-key error gives Colab instructions when running in Colab", {
  withr::local_envvar(COLAB_RELEASE_TAG = "", COLAB_GPU = "", COLAB_JUPYTER_IP = "")
  expect_match(rw_no_key_message(), "restart R")
  withr::local_envvar(COLAB_RELEASE_TAG = "release-colab_20261201")
  expect_match(rw_no_key_message(), "/content/.Renviron", fixed = TRUE)
  expect_no_match(rw_no_key_message(), "restart R")
})
