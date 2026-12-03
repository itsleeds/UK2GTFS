test_that("httr2 check_data and download_data fail gracefully offline/on HTTP errors", {
  old_dir <- Sys.getenv("UK2GTFS_DATA_DIR", unset = NA_character_)
  on.exit({
    if (is.na(old_dir)) Sys.unsetenv("UK2GTFS_DATA_DIR") else Sys.setenv(UK2GTFS_DATA_DIR = old_dir)
  }, add = TRUE)

  tmp_cache <- tempfile("uk2gtfs_httr2_cache_")
  dir.create(tmp_cache, recursive = TRUE)
  on.exit(unlink(tmp_cache, recursive = TRUE), add = TRUE)
  Sys.setenv(UK2GTFS_DATA_DIR = tmp_cache)

  testthat::local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) {
      httr2::response(status_code = 404L, url = req$url)
    },
    .package = "httr2"
  )

  expect_message(res <- check_data(timeout = 1), "Unable to check for latest data")
  expect_equal(res$status, "error")

  expect_message(
    ok <- download_data("v0.0.0", tmp_cache, as.Date("2026-01-01")),
    "Unable to download UK2GTFS data"
  )
  expect_false(ok)
})

test_that("httr2 nrdp_authenticate and nrdp_timetable handle HTTP errors gracefully", {
  tmp_zip <- tempfile(fileext = ".zip")
  on.exit(unlink(tmp_zip), add = TRUE)

  testthat::local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) {
      httr2::response(status_code = 401L, url = req$url)
    },
    .package = "httr2"
  )

  expect_warning(tok <- nrdp_authenticate("u", "p", timeout = 1), "status code: 401")
  expect_null(tok)

  warns <- character(0)
  withCallingHandlers(
    nrdp_timetable(destfile = tmp_zip, username = "u", password = "p"),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("401", warns)))
  expect_true(any(grepl("authentication failed", warns)))
  expect_false(file.exists(tmp_zip))
})
