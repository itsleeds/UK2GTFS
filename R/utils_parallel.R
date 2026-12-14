#' Run an expression with a temporary future::multisession worker pool
#'
#' Suppresses package-load data auto-updates in worker processes by setting
#' `UK2GTFS_NO_AUTO_UPDATE=1` before spawning `future::multisession` workers.
#' Restores the previous `future::plan()` before restoring the environment
#' variable.
#'
#' @param ncores integer number of worker processes.
#' @param expr expression to evaluate with the multisession plan active.
#' @noRd
uk2gtfs_with_multisession <- function(ncores, expr) {
  old_env <- Sys.getenv("UK2GTFS_NO_AUTO_UPDATE", unset = NA_character_)
  Sys.setenv(UK2GTFS_NO_AUTO_UPDATE = "1")
  on.exit({
    if (is.na(old_env)) {
      Sys.unsetenv("UK2GTFS_NO_AUTO_UPDATE")
    } else {
      Sys.setenv(UK2GTFS_NO_AUTO_UPDATE = old_env)
    }
  }, add = TRUE)

  old_plan <- future::plan(future::multisession, workers = ncores)
  on.exit(future::plan(old_plan), add = TRUE, after = FALSE)

  force(expr)
}


#' Map a function over a list, optionally using a multisession worker pool
#'
#' Runs sequentially with `purrr::map()` when `ncores <= 1` or `length(x) <= 1`.
#' When parallelizing, caps workers at `length(x)` and suppresses package-load
#' auto-updates in worker processes via [uk2gtfs_with_multisession()].
#'
#' @param x list or vector to iterate over.
#' @param fn function to apply to each element.
#' @param ... further arguments passed to `fn`.
#' @param ncores numeric number of cores requested.
#' @param .progress logical whether to show a progress bar.
#' @param .options `furrr::furrr_options()` passed to `furrr::future_map()`.
#' @noRd
uk2gtfs_map <- function(x, fn, ..., ncores = 1, .progress = FALSE,
                        .options = furrr::furrr_options()) {
  if (ncores > 1 && length(x) > 1L) {
    workers <- as.integer(min(ncores, length(x)))
    uk2gtfs_with_multisession(
      workers,
      furrr::future_map(x, fn, ..., .progress = .progress, .options = .options)
    )
  } else {
    purrr::map(x, fn, ..., .progress = .progress)
  }
}
