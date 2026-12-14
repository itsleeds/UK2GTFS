test_that("makeCalendar with ncores > 1 matches single-core output and restores state", {
  sched <- data.table::data.table(
    "Train UID" = c("C10001", "C10001", "C10001", "C10002", "C10003"),
    "Date Runs From" = as.Date(c("2026-01-05", "2026-01-12", "2026-01-15", "2026-01-05", "2026-01-05")),
    "Date Runs To" = as.Date(c("2026-01-25", "2026-01-18", "2026-01-15", "2026-01-25", "2026-01-25")),
    "Days Run" = c("1111100", "1111100", "0001000", "1111100", "1111100"),
    "STP indicator" = c("P", "O", "C", "P", "P"),
    rowID = 1:5
  )

  old_plan <- future::plan()
  old_env <- Sys.getenv("UK2GTFS_NO_AUTO_UPDATE", unset = NA_character_)

  res1 <- makeCalendar(sched, ncores = 1)
  res2 <- makeCalendar(sched, ncores = 2)

  expect_identical(res1, res2)
  expect_identical(class(future::plan()), class(old_plan))
  expect_identical(Sys.getenv("UK2GTFS_NO_AUTO_UPDATE", unset = NA_character_), old_env)
})

test_that("uk2gtfs_map handles empty and single-element inputs sequentially", {
  calls <- 0L
  expect_identical(
    uk2gtfs_map(list(), function(x) { calls <<- calls + 1L; x }, ncores = 4),
    list()
  )
  expect_equal(calls, 0L)

  expect_identical(
    uk2gtfs_map(list(10L), function(x) x + 1L, ncores = 4),
    list(11L)
  )
})

test_that(".onLoad suppresses update_data when UK2GTFS_NO_AUTO_UPDATE is set", {
  old_opt <- getOption("UK2GTFS_opt_updateCachedDataOnLibaryLoad")
  old_env <- Sys.getenv("UK2GTFS_NO_AUTO_UPDATE", unset = NA_character_)
  on.exit({
    options(UK2GTFS_opt_updateCachedDataOnLibaryLoad = old_opt)
    if (is.na(old_env)) {
      Sys.unsetenv("UK2GTFS_NO_AUTO_UPDATE")
    } else {
      Sys.setenv(UK2GTFS_NO_AUTO_UPDATE = old_env)
    }
  }, add = TRUE)

  update_calls <- 0L
  testthat::with_mocked_bindings(
    update_data = function(timeout = 60) {
      update_calls <<- update_calls + 1L
      invisible(NULL)
    },
    {
      options(UK2GTFS_opt_updateCachedDataOnLibaryLoad = TRUE)
      Sys.setenv(UK2GTFS_NO_AUTO_UPDATE = "1")
      .onLoad(NULL, "UK2GTFS")
      expect_equal(update_calls, 0L)

      Sys.unsetenv("UK2GTFS_NO_AUTO_UPDATE")
      .onLoad(NULL, "UK2GTFS")
      expect_equal(update_calls, 1L)
    }
  )
})

test_that("multisession workers inherit UK2GTFS_NO_AUTO_UPDATE and perform zero network calls", {
  old_opt <- getOption("UK2GTFS_opt_updateCachedDataOnLibaryLoad")
  old_dir <- Sys.getenv("UK2GTFS_DATA_DIR", unset = NA_character_)
  tmp_cache <- tempfile("uk2gtfs_issue61_cache_")
  dir.create(tmp_cache, recursive = TRUE)
  on.exit({
    options(UK2GTFS_opt_updateCachedDataOnLibaryLoad = old_opt)
    if (is.na(old_dir)) {
      Sys.unsetenv("UK2GTFS_DATA_DIR")
    } else {
      Sys.setenv(UK2GTFS_DATA_DIR = old_dir)
    }
    unlink(tmp_cache, recursive = TRUE)
  }, add = TRUE)

  Sys.setenv(UK2GTFS_DATA_DIR = tmp_cache)
  options(UK2GTFS_opt_updateCachedDataOnLibaryLoad = TRUE)

  flags <- uk2gtfs_with_multisession(2L, {
    furrr::future_map(1:2, function(i) {
      list(
        pid = Sys.getpid(),
        no_auto = Sys.getenv("UK2GTFS_NO_AUTO_UPDATE", unset = "")
      )
    })
  })
  expect_true(all(vapply(flags, function(x) identical(x$no_auto, "1"), logical(1))))

  sched <- data.table::data.table(
    "Train UID" = c("C20001", "C20002", "C20003"),
    "Date Runs From" = as.Date(c("2026-02-02", "2026-02-02", "2026-02-02")),
    "Date Runs To" = as.Date(c("2026-02-15", "2026-02-15", "2026-02-15")),
    "Days Run" = c("1111100", "1111100", "0000011"),
    "STP indicator" = c("P", "P", "P"),
    rowID = 1:3
  )

  testthat::local_mocked_bindings(
    req_perform = function(...) {
      stop("Unexpected network call in parent process")
    },
    .package = "httr2"
  )

  res <- makeCalendar(sched, ncores = 2)
  expect_equal(nrow(res[[1]]), 3L)
  expect_equal(length(list.files(tmp_cache, all.files = TRUE, no.. = TRUE)), 0L)
})
