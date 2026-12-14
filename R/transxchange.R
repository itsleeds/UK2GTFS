#' TransXchange to GTFS
#'
#' @details Convert transxchange files to GTFS
#'
#' @param path_in Either a character vector of paths to TransXchange xml
#'   files, or a single path to a zip archive of TransXchange files. The zip
#'   may be a simple flat archive of xml files or a nested archive containing
#'   sub-folders and further zip files (such as the Bus Open Data Service
#'   change archive); nested zip files are extracted automatically.
#' @param silent Logical, should progress be shown
#' @param ncores Numeric, When parallel processing how many cores to use
#' @param cal Calendar object from get_bank_holidays()
#' @param naptan Naptan stop locations from get_naptan()
#' @param stop_locations character, where stop coordinates come from. A
#'   TransXchange file may define its stops in full, with a location
#'   (Transport for London's do), as well as naming them; NaPTAN is the
#'   national register. One of:
#'   * `"naptan_fill"` (default): NaPTAN, and the file's own location for any
#'     stop NaPTAN lacks.
#'   * `"naptan"`: NaPTAN only, as before 0.4.1. A stop missing from `naptan`
#'     has no coordinates, and [gtfs_clean()] removes it and its calls.
#'   * `"txc"`: the files' locations only.
#'   * `"txc_fill"`: the files' locations, and NaPTAN for stops they do not
#'     locate.
#'
#'   A stop several files locate takes the median of their positions. The
#'   result carries a `"stop_location_report"` attribute: one row per stop
#'   with both positions, how far apart they are, how many file definitions
#'   there were and how far they spread, which source was used, and the
#'   number of calls at the stop. See Details.
#' @param scotland character, should Scottish bank holidays be used? Can be
#'   "auto" (default), "yes", "no". If "auto" and path_in ends with "S.zip"
#'   Scottish bank holidays will be used, otherwise England and Wales bank
#'   holidays are used.
#' @param northern_ireland character, should Northern Ireland bank holidays be
#'   used? Can be `"auto"` (default), `"yes"`, `"no"`. When `"auto"`, Northern
#'   Ireland bank holidays are used if the feed's stops are Northern Ireland
#'   stops (`7000...` ATCO codes) and `scotland` is not enabled.
#' @param try_mode Logical, if TRUE import and conversion are wrapped in try
#'   calls thus a failure on a single file will not cause the whole process to
#'   fail. Warning this could result in a GTFS file with missing routes.
#' @param force_merge Logical, passed to gtfs_merge(force), default FALSE
#' @param filter_duplicate_files Logical, if TRUE superseded versions of the
#'   same service are removed before conversion using [txc_filter_files()]
#'   (default FALSE). See Details.
#' @param filter_date Date, the reference date used by
#'   `filter_duplicate_files` to decide which version of each service is
#'   operative (default `Sys.Date()`). Only used when
#'   `filter_duplicate_files = TRUE`.
#' @return A GTFS named list
#' @details
#'
#' Stop locations
#'
#' NaPTAN tables go out of date: a stop opened after `naptan` was downloaded is
#' not in it. With `stop_locations = "naptan"` such a stop gets no coordinates
#' and [gtfs_clean()] later deletes every call at it, although the file may
#' say exactly where the stop is. The default, `"naptan_fill"`, keeps NaPTAN's
#' positions and fills the gaps from the files. A message reports how many
#' stops each source located and how many stops, and calls, remain without a
#' location.
#'
#' This is a meta function which aids TransXchange to GTFS conversion. It simple
#' runs transxchange_import(), transxchange_export(), gtfs_merge(), gtfs_write()
#'
#' Progress Bars
#'
#' To minimise overall processing when using multiple cores the function works
#' from largest to smallest file.This can mean the progress bar sits a 0% for
#' quite some time, before starting to move rapidly.
#'
#' Duplicate / superseded files
#'
#' Archives of TransXchange data (for example the Bus Open Data Service change
#' archive) often contain several versions of the same registered service:
#' each time an operator revises a timetable a new file is uploaded, but the
#' superseded files remain in the archive and usually still declare an
#' open-ended operating period. Converting all of them causes the same
#' physical journey to appear once per file version, so counting trips on a
#' given date over-estimates service levels (in one test archive the same bus
#' route appeared five times). A normal single download of current data does
#' not have this problem, as each service appears only once.
#'
#' Set `filter_duplicate_files = TRUE` to keep only the operative version of
#' each service before converting (see [txc_filter_files()] for the exact
#' rules and limitations). For historical analysis also set `filter_date` to a
#' date within the period you are studying.
#'
#'
#' @export


transxchange2gtfs <- function(path_in,
                              silent = TRUE,
                              ncores = 1,
                              cal = get_bank_holidays(),
                              naptan = get_naptan(),
                              scotland = "auto",
                              northern_ireland = "auto",
                              try_mode = TRUE,
                              force_merge = FALSE,
                              filter_duplicate_files = FALSE,
                              filter_date = Sys.Date(),
                              stop_locations = c("naptan_fill", "naptan",
                                                 "txc", "txc_fill")) {
  # Check inputs
  checkmate::assert_numeric(ncores)
  checkmate::assert_logical(silent)
  checkmate::assert_character(scotland)
  checkmate::assert_character(northern_ireland)
  checkmate::assert_file_exists(path_in)
  checkmate::assert_logical(try_mode)
  checkmate::assert_logical(filter_duplicate_files)
  stop_locations <- match.arg(stop_locations)

  if (ncores == 1) {
    message(paste0(Sys.time(), " This will take some time, make sure you use 'ncores' to enable multi-core processing"))
  }

  # Check calendar and naptan
  if (is.null(cal) || !nrow(cal) > 0) {
    stop("Calendar is missing")
  }

  if (stop_locations == "naptan" && (is.null(naptan) || !nrow(naptan) > 0)) {
    stop("Naptan is missing")
  }

  if (!northern_ireland %in% c("auto", "yes", "no")) {
    stop("Unknown value for northern_ireland, can be 'yes' 'no' or 'auto'")
  }

  # Are we in Scotland?
  if (scotland == "yes") {
    scotland <- TRUE
  } else if (scotland == "no") {
    scotland <- FALSE
  } else if (scotland == "auto") {
    # Decide where we are
    if (length(path_in) == 1) {
      loc <- substr(path_in, nchar(path_in) - 5, nchar(path_in))
      if (loc %in% c("/S.zip", "\\S.zip")) {
        scotland <- TRUE
        message("Using Scottish Bank Holidays")
      } else {
        scotland <- FALSE
      }
    } else {
      scotland <- FALSE
    }
  } else {
    stop("Unknown value for scotland, can be 'yes' 'no' or 'auto'")
  }

  is_single_zip <- length(path_in) == 1 && grepl("\\.zip$", path_in, ignore.case = TRUE)
  if (!is_single_zip) {
    if(!silent){message("Parsing provided xml files")}
    files <- path_in[grepl("\\.xml$", path_in, ignore.case = TRUE)]
  } else {
    txc_dir <- file.path(tempdir(), "txc")
    unlink(txc_dir, recursive = TRUE) # clear any data left over from a previous run
    dir.create(txc_dir, showWarnings = FALSE)
    if(!silent){ message(paste0(Sys.time(), " Unzipping data to temp folder"))}
    # Extract the archive, including any nested folders / zip files. The Bus
    # Open Data Service change archive is a zip of per-operator folders that
    # themselves contain a mix of loose xml files and further zip files.
    unzip_recursive(path_in, exdir = txc_dir, silent = silent)
    if(!silent){ message(paste0(Sys.time(), " Unzipping complete"))}

    files <- list.files(txc_dir,
                        pattern = "\\.xml$",
                        full.names = TRUE,
                        recursive = TRUE,
                        ignore.case = TRUE)

  }

  if(length(files) == 0){
    stop("No XML files found")
  } else {
    if(!silent){ message(length(files), " xml files have been found")}

  }

  # The record of what this conversion decides; see conversion_report()
  report <- conversion_report_new(list(
    path_in = basename(path_in),
    uk2gtfs_version = as.character(utils::packageVersion("UK2GTFS")),
    run_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    xml_files = length(files),
    filter_duplicate_files = filter_duplicate_files,
    filter_date = if (filter_duplicate_files) as.character(filter_date) else "",
    stop_locations = stop_locations,
    scotland = scotland,
    northern_ireland = northern_ireland,
    bank_holidays = if (is.data.frame(cal) && nrow(cal)) {
      paste0(nrow(cal), " dates, ", min(cal$date, na.rm = TRUE), " to ",
             max(cal$date, na.rm = TRUE))
    } else "",
    naptan_stops = if (is.data.frame(naptan)) nrow(naptan) else NA,
    ncores = ncores, try_mode = try_mode, force_merge = force_merge))
  report$files <- data.frame(file = basename(files), decision = "kept",
                             rule = "", reason = "not filtered", by = "",
                             path = files, stringsAsFactors = FALSE)

  # Remove superseded versions of the same service (see Details)
  if (filter_duplicate_files) {
    if(!silent){ message(paste0(Sys.time(), " Filtering duplicate / superseded files"))}
    n_before <- length(files)
    files <- txc_filter_files(files, date = filter_date, ncores = ncores,
                              quiet = silent)
    if (!is.null(attr(files, "filter_report"))) {
      report$files <- attr(files, "filter_report")
    }
    files <- as.vector(files)
    message(paste0(Sys.time(), " Removed ", n_before - length(files),
                   " superseded / duplicate files, ", length(files), " remain"))
    if (length(files) == 0) {
      stop("No XML files remain after filtering duplicates")
    }
  }


  # Largest first, so the long jobs start early. On more than one core the
  # order work is actually dispatched in is decided by txc_balance_order().
  files <- files[order(file.size(files), decreasing = TRUE)]

  if (ncores == 1) {
    message(paste0(Sys.time(), " Importing TransXchange files, single core"))
    res_all <- purrr::map(files,
                           transxchange_import_try,
                           run_debug = TRUE,
                           full_import = FALSE,
                           try_mode = try_mode,
                           .progress = TRUE)
    res_all <- txc_flatten_multiservice(res_all)
    res_all_message <- res_all[sapply(res_all, class) == "character"]
    res_all <- res_all[sapply(res_all, class) == "list"]
    if(length(res_all_message) > 0){
      message(" ")
      message("Failed to import files: ")
      res_all_message <- unlist(res_all_message)
      message(paste(res_all_message, collapse = ",  "))
    }
    txc_locations <- txc_collect_stop_locations(res_all)
    ni <- txc_is_northern_ireland(northern_ireland, scotland, txc_locations, res_all)
    report$settings$value[report$settings$setting == "northern_ireland"] <- as.character(ni)
    message(paste0(Sys.time(), " Converting to GTFS, single core"))
    gtfs_all <- purrr::map(res_all,
                          transxchange_export_try,
                          run_debug = TRUE,
                          cal = cal,
                          scotland = scotland,
                          northern_ireland = ni,
                          try_mode = try_mode,
                          .progress = TRUE)
  } else {
    message(paste0(Sys.time(), " Importing TransXchange files, multicore"))

    # One worker pool for both passes. Starting it costs a second or two per
    # call, and this used to shut it down between the import and the export
    # and pay for it twice.
    old_plan <- future::plan(future::multisession, workers = ncores)
    on.exit(future::plan(old_plan), add = TRUE)

    import_order <- txc_balance_order(file.size(files), ncores)
    res_all <- furrr::future_map(.x = files[import_order],
                             .f = transxchange_import_try,
                             run_debug = TRUE,
                             full_import = FALSE,
                             try_mode = try_mode,
                             .progress = TRUE)
    res_all <- res_all[order(import_order)] # back into file order

    res_all <- txc_flatten_multiservice(res_all)

    # pb <- utils::txtProgressBar(max = length(files), style = 3)
    # progress <- function(n) utils::setTxtProgressBar(pb, n)
    # opts <- list(progress = progress, preschedule = FALSE)
    # cl <- parallel::makeCluster(ncores)
    # doSNOW::registerDoSNOW(cl)
    # boot <- foreach::foreach(i = seq_len(length(files)), .options.snow = opts)
    # res_all <- foreach::`%dopar%`(boot, {
    #     UK2GTFS:::transxchange_import_try(files[i],
    #                           try_mode = try_mode)
    # })
    # parallel::stopCluster(cl)
    # rm(cl, boot, opts, pb, progress)

    res_all_message <- res_all[sapply(res_all, class) == "character"]
    res_all <- res_all[sapply(res_all, class) == "list"]
    if(length(res_all_message) > 0){
      message(" ")
      message("Failed to import files: ")
      res_all_message <- unlist(res_all_message)
      message(paste(res_all_message, collapse = ",  "))
    } else {
      message(" ")
      message("All files imported")
    }
    txc_locations <- txc_collect_stop_locations(res_all)
    ni <- txc_is_northern_ireland(northern_ireland, scotland, txc_locations, res_all)
    report$settings$value[report$settings$setting == "northern_ireland"] <- as.character(ni)

    # NAPTAN is no longer needed in the workers at all: the export emits bare
    # stop_ids and the stop columns are joined on once, below, after merging.
    # That removes the trimming step this used to need.
    message(" ")
    message(paste0(Sys.time(), " Converting to GTFS, multicore"))

    export_order <- txc_balance_order(txc_export_weights(res_all), ncores)
    gtfs_all <- furrr::future_map(.x = res_all[export_order],
                                 .f = transxchange_export_try,
                                 run_debug = TRUE,
                                 cal = cal,
                                 scotland = scotland,
                                 northern_ireland = ni,
                                 try_mode = try_mode,
                                 .progress = TRUE)
    gtfs_all <- gtfs_all[order(export_order)] # back into file order


    # pb <- utils::txtProgressBar(min = 0, max = length(res_all), style = 3)
    # progress <- function(n) utils::setTxtProgressBar(pb, n)
    # opts <- list(progress = progress, preschedule = FALSE)
    # cl <- parallel::makeCluster(ncores)
    # doSNOW::registerDoSNOW(cl)
    # boot <- foreach::foreach(i = seq_len(length(res_all)), .options.snow = opts)
    # gtfs_all <- foreach::`%dopar%`(boot, {
    #     UK2GTFS:::transxchange_export_try(res_all[[i]],
    #                       cal = cal,
    #                       naptan = naptan_trim,
    #                       scotland = scotland,
    #                       try_mode = try_mode)
    #   # setTxtProgressBar(pb, i)
    # })
    #
    # parallel::stopCluster(cl)
    # rm(cl, boot, opts, pb, progress)
  }

  unlink(file.path(tempdir(), "txc"), recursive = TRUE)

  gtfs_all_message <- gtfs_all[sapply(gtfs_all, class) == "character"]
  gtfs_all <- gtfs_all[sapply(gtfs_all, class) == "list"]
  fail <- function(stage, msg) {
    msg <- unlist(msg)
    if (!length(msg)) return(NULL)
    data.frame(stage = stage, detail = as.character(msg),
               stringsAsFactors = FALSE)
  }
  report$failures <- rbind(
    data.frame(stage = character(0), detail = character(0)),
    fail("import", res_all_message), fail("convert", gtfs_all_message))
  if (nrow(report$failures)) {
    hit <- vapply(report$files$file, function(f) {
      any(grepl(f, report$failures$detail, fixed = TRUE))
    }, logical(1))
    report$files$decision[hit & report$files$decision != "dropped"] <- "failed"
  }
  if(length(gtfs_all_message) > 0){
    message(" ")
    message("Failed to convert files: ")
    gtfs_all_message <- unlist(gtfs_all_message)
    message(paste(gtfs_all_message, collapse = ",  "))
  } else {
    message(" ")
    message("All files converted")
  }

  if(!silent){ message(paste0(Sys.time(), " Merging GTFS objects"))}

  gtfs_merged <- try(gtfs_merge(gtfs_all, force = force_merge, quiet = !silent))

  if (inherits(gtfs_merged, "try-error")) {
    message("Merging failed, returing unmerged GFTS object for analysis")
    return(gtfs_all)
  }

  # Attach the NAPTAN stop columns. The per-file exports emitted bare stop_ids,
  # so this runs once over the merged feed's distinct stops rather than once
  # per file against the whole ~476,000 row table.
  #
  # This MUST stay ahead of apply_standard_modes(). Thirteen of the eighteen
  # mode rules recognise a system by the NAPTAN names of the stops it calls
  # at, so until this join has run every one of them matches nothing - and it
  # does so silently, because a rule that matches no route is indistinguishable
  # from a rule that had nothing to correct. Only the five operator-code rules
  # survived the inversion, which is why the conversion still reported a
  # handful of corrections while the Docklands Light Railway stayed heavy rail
  # and the Glasgow Subway stayed a tram. See test_txc_mode_after_naptan.R.
  if(!silent){ message(paste0(Sys.time(), " Adding stop locations"))}
  # NaPTAN is joined even for "txc", so the report can say how far apart the
  # two positions are; txc_apply_stop_locations() decides which is used.
  gtfs_merged$stops <- txc_join_naptan(gtfs_merged$stops, naptan)
  loc <- txc_apply_stop_locations(gtfs_merged$stops, txc_locations,
                                  stop_locations, gtfs_merged$stop_times)
  gtfs_merged$stops <- loc$stops
  lr <- loc$report
  message("Stop locations (", stop_locations, "): ",
          sum(lr$source == "naptan"), " from NaPTAN, ",
          sum(lr$source == "txc"), " from the TransXchange files, ",
          sum(lr$source == "none"), " with none",
          if (any(lr$source == "none")) {
            paste0(" (", sum(lr$calls[lr$source == "none"]),
                   " calls; gtfs_clean() will remove them)")
          } else "")

  # TransXChange declares a Mode per service and publishers do not agree about
  # the light railways: TNDS files the Docklands Light Railway as heavy rail,
  # the Glasgow Subway as a tram, the Gatwick shuttle as metro, and the
  # Bluebell Railway as a tram, as rail and as a bus in different snapshots.
  # Settle them the same way every source is settled; see
  # standard_mode_overrides().
  gtfs_merged <- apply_standard_modes(gtfs_merged, source = "txc",
                                      quiet = !silent)

  # Validate the feed we are actually returning, once, now that it is complete.
  gtfs_validate_internal(gtfs_merged)

  attr(gtfs_merged, "stop_location_report") <- lr
  report$stop_locations <- as.data.frame(lr)
  report$steps <- rbind(report$steps, data.frame(
    step = "transxchange2gtfs",
    detail = c("files converted", "stops without a position"),
    n = c(length(gtfs_all), sum(lr$source == "none")),
    stringsAsFactors = FALSE))
  attr(gtfs_merged, "conversion_report") <- report
  return(gtfs_merged)
}


# The order to hand work to the workers in, so that each of furrr's chunks
# carries a fair share of it.
#
# furrr splits its input into one CONTIGUOUS chunk per worker, so the order the
# items arrive in decides the split. TransXchange archives are very unevenly
# sized - one file in the package's own example is bigger than the other twelve
# together - and the work is sorted largest first, which is the worst case: it
# hands the whole heavy end of the archive to the first worker. On that example
# it put 11.4s of importing on one worker against a 3.7s even share.
#
# Sort by weight, then deal the sorted items round robin into `ncores` piles
# and concatenate the piles. Every chunk then holds the same number of items,
# which is what furrr's split expects, and each holds a mix of heavy and light:
# 7.3s on the busiest worker for the same example.
#
# Handing furrr one item per chunk would balance better still, but a future
# costs about 30ms to dispatch and resolve, which over an archive of tens of
# thousands of files is a quarter of an hour of pure overhead.
#
# Returns a permutation, so the caller can put the results back in their
# original order afterwards. That matters: gtfs_merge() numbers trips, routes
# and services by position, so converting the same archive on four cores has
# to hand it the same list, in the same order, that one core would.
txc_balance_order <- function(weights, ncores) {
  n <- length(weights)
  if (ncores <= 1 || n <= ncores) {
    return(seq_len(n))
  }
  by_weight <- order(weights, decreasing = TRUE)
  pile <- rep(seq_len(ncores), length.out = n)
  by_weight[order(pile)]
}


# How much work each imported object is likely to be to export. Stop times are
# the bulk of it and there is one per journey per stop of its pattern, so the
# two table sizes together track the cost closely enough to balance on.
txc_export_weights <- function(res_all) {
  vapply(res_all, function(x) {
    if (!is.list(x)) {
      return(0)
    }
    nrow(x$JourneyPatternSections) + nrow(x$VehicleJourneys)
  }, numeric(1))
}


# Flatten the results of importing a list of TransXchange files.
#
# transxchange_import() returns a `txc_multi` list of objects for a file that
# declares several services (see its Details). Everything downstream - the
# error-message filter, the naptan trim, transxchange_export() - expects one
# object per element, so splice those back in as ordinary elements. Files that
# imported normally, and the character strings left by failures under
# `try_mode`, pass through untouched.
txc_flatten_multiservice <- function(res_all) {
  if (!any(vapply(res_all, inherits, logical(1), what = "txc_multi"))) {
    return(res_all)
  }
  out <- list()
  for (r in res_all) {
    if (inherits(r, "txc_multi")) {
      out <- c(out, unclass(r))
    } else {
      out[[length(out) + 1L]] <- r
    }
  }
  out
}


# Recursively extract a zip archive into `exdir`.
#
# Extracts `path_in` into `exdir` and then repeatedly extracts any zip files
# found inside it (at any depth), removing each zip once it has been extracted.
# This handles nested structures such as the Bus Open Data Service change
# archive, which is a zip containing per-operator folders that themselves hold
# a mix of loose xml files and further zip files.
#
# Each nested zip is extracted into a short, numbered folder ("z1", "z2", ...)
# at the root of `exdir` rather than next to the zip. BODS archives combine
# long operator-folder names with long file names, so keeping the extraction
# path short is necessary to stay within the Windows 260-character path limit
# (MAX_PATH), which would otherwise cause extraction to fail silently.
#
# `max_zips` is a safety cap against pathological / self-referential nesting.
# Returns `exdir` invisibly.
unzip_recursive <- function(path_in, exdir, silent = TRUE, max_zips = 100000L) {
  utils::unzip(path_in, exdir = exdir)

  processed <- character(0) # zip paths already handled (guards against loops)
  counter <- 0L
  repeat {
    nested <- list.files(exdir,
                         pattern = "\\.zip$",
                         full.names = TRUE,
                         recursive = TRUE,
                         ignore.case = TRUE)
    nested <- setdiff(nested, processed)
    if (length(nested) == 0) {
      break
    }
    if (!silent) {
      message(paste0(Sys.time(), " Extracting ", length(nested),
                     " nested zip file(s)"))
    }
    for (z in nested) {
      counter <- counter + 1L
      sub_exdir <- file.path(exdir, paste0("z", counter))
      dir.create(sub_exdir, showWarnings = FALSE, recursive = TRUE)
      res <- try(utils::unzip(z, exdir = sub_exdir), silent = TRUE)
      if (inherits(res, "try-error") || length(res) == 0) {
        warning("Failed to extract nested zip file: ", basename(z))
      }
      processed <- c(processed, z)
      unlink(z, force = TRUE) # remove so it is not re-listed on the next pass
    }
    if (counter > max_zips) {
      warning("Reached maximum number of nested zip files (", max_zips,
              "); some files may not have been extracted")
      break
    }
  }

  invisible(exdir)
}


# Decide whether a converted TransXChange feed should use Northern Ireland bank
# holidays. Returns TRUE when explicitly requested, or in "auto" mode when
# Scotland is not selected and the stops carry Northern Ireland ATCO prefixes
# (7000... bus stops or 9000[A-Z]... rail stops alongside 7000... stops).
txc_is_northern_ireland <- function(northern_ireland, scotland,
                                    txc_locations, res_all) {
  if (northern_ireland == "yes") {
    return(TRUE)
  }
  if (northern_ireland == "no" || isTRUE(scotland)) {
    return(FALSE)
  }
  ids <- if (!is.null(txc_locations) && nrow(txc_locations) > 0) {
    txc_locations$stop_id
  } else {
    unlist(lapply(res_all, function(x) {
      if (is.list(x) && !is.null(x$StopPoints)) x$StopPoints$StopPointRef else NULL
    }), use.names = FALSE)
  }
  ids <- unique(as.character(ids))
  if (length(ids) == 0) {
    return(FALSE)
  }
  ni <- any(grepl("^7000", ids)) &&
    mean(grepl("^(7000|9000[A-Za-z])", ids)) > 0.5
  if (ni) {
    message("Using Northern Ireland Bank Holidays")
  }
  ni
}
