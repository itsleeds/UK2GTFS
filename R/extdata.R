#' Update the data inside the UK2GTFS package
#'
#' As UK2GTFS has large datasets that update separately to the R package they
#' are checked and downloaded at package load time. This function checks for and
#' downloaded any updated to the data.
#'
#' Raw data can be viewed and contributed to at
#' https://github.com/ITSLeeds/UK2GTFS-data
#'
#' @param timeout maximum duration (in seconds) to wait for a response from the server (github.com)
#' @return Invisibly returns NULL, called for the side effect of updating the
#'   package data
#'
#' @export
#'
update_data <- function( timeout=60 ){

  check <- check_data( timeout=timeout )

  if (!identical(check$status, "ok") || is.na(check$date) || is.na(check$tag_name)) {
    packageStartupMessage("Skipping UK2GTFS data update; keeping existing local data")
    return(invisible(NULL))
  }

  if (check$date_package < check$date) {

    if (interactive()) {

      response <- readline("UK2GTFS data is out of date. Do you want to update? (yes/no): ")
      response <- tolower(response)

      if (response %in% c("yes","y","YES","Y")) {
        packageStartupMessage("Updating internal package data")
        download_data(check$tag_name, check$package_location, check$date)
      } else if (response %in% c("no","n","NO","N")) {
        message("You can rerun this check with update_data()")
      } else {
        message("Invalid response.")
      }


    } else {
      packageStartupMessage("Updating internal package data")
      download_data(check$tag_name, check$package_location, check$date)
    }

  } else {
    packageStartupMessage("Your UK2GTFS data is up to date")
  }

  invisible(NULL)
}

#' Return the writable cache directory for UK2GTFS external data
#'
#' Uses `UK2GTFS_DATA_DIR` if set, otherwise `tools::R_user_dir("UK2GTFS", "cache")`
#' (CRAN-compliant user cache directory; falls back to `tempdir()` on R < 4.0).
#' @noRd
uk2gtfs_data_dir <- function() {
  env_dir <- Sys.getenv("UK2GTFS_DATA_DIR", unset = "")
  if (nzchar(env_dir)) {
    return(env_dir)
  }
  if (getRversion() >= "4.0.0") {
    return(tools::R_user_dir("UK2GTFS", "cache"))
  }
  file.path(tempdir(), "UK2GTFS_cache")
}

#' Update the data inside the UK2GTFS package
#'
#' As UK2GTFS has large datasets that update separately to the R package they
#' are downloaded on demand into the user cache directory (`tools::R_user_dir`).
#' @noRd
download_data <- function(tag_name, data_dir, date){

  tmp_dir <- file.path(tempdir(), paste0("UK2GTFS_load_", Sys.getpid()))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
  zip_path <- file.path(tmp_dir, "all.zip")
  zip_url <- paste0(
    "https://github.com/ITSLeeds/UK2GTFS-data/releases/download/",
    tag_name, "/all.zip"
  )
  req <- httr2::request(zip_url) |>
    httr2::req_timeout(300) |>
    httr2::req_error(is_error = function(resp) FALSE)
  res <- try(httr2::req_perform(req, path = zip_path), silent = TRUE)
  if (inherits(res, "try-error") || httr2::resp_status(res) != 200L || !file.exists(zip_path)) {
    packageStartupMessage("Unable to download UK2GTFS data from ", zip_url)
    return(invisible(FALSE))
  }
  utils::unzip(zip_path, exdir = data_dir)
  writeLines(as.character(date), file.path(data_dir, "date.txt"))
  invisible(TRUE)
}


#' Check if data in package is up to date
#'
#' As UK2GTFS has large datasets that update separately to the R package they
#' are checked and downloaded a package load time
#' @param default_tag What release to assume if unable to check.
#' @return TRUE if data is up-to-date or if unable to check
#' @noRd

check_data <- function( timeout = 60, default_tag = NULL){
  # Check date on data repo (authenticate with GITHUB_PAT/GITHUB_TOKEN if set
  # to avoid GitHub's 60 req/hr unauthenticated IP rate limit on CI runners)
  pat <- Sys.getenv("GITHUB_PAT", unset = Sys.getenv("GITHUB_TOKEN", unset = ""))
  req <- httr2::request("https://api.github.com/repos/ITSleeds/UK2GTFS-data/releases") |>
    httr2::req_timeout(timeout) |>
    httr2::req_error(is_error = function(resp) FALSE)
  if (nzchar(pat)) {
    req <- httr2::req_headers(req, Authorization = paste("Bearer", pat))
  }
  res <- try(httr2::req_perform(req), silent = TRUE)
  status <- "ok"
  if (inherits(res, "try-error") || httr2::resp_status(res) != 200L) {
    packageStartupMessage("Unable to check for latest data")
    status <- "error"
    date <- as.Date(NA)
    tag_name <- NA_character_
  } else {
    parsed <- try(RcppSimdJson::fparse(httr2::resp_body_raw(res)), silent = TRUE)
    if (inherits(parsed, "try-error") || is.null(parsed$published_at) || length(parsed$published_at) == 0L || is.na(parsed$published_at[1])) {
      packageStartupMessage("Unable to check for latest data")
      status <- "error"
      date <- as.Date(NA)
      tag_name <- NA_character_
    } else {
      date <- as.Date(parsed$published_at[1])
      tag_name <- parsed$tag_name[1]
    }
  }

  # Check if date.txt exists in user cache directory; a missing or unreadable
  # file simply means the data has never been downloaded.
  data_dir <- uk2gtfs_data_dir()
  date_file <- file.path(data_dir, "date.txt")
  if (file.exists(date_file)) {
    date_package <- try(as.Date(readLines(date_file)), silent = TRUE)
    if (inherits(date_package, "try-error") || length(date_package) == 0L || is.na(date_package[1])) {
      date_package <- lubridate::ymd("1970-01-01")
    } else {
      date_package <- date_package[1]
    }
  } else {
    date_package <- lubridate::ymd("1970-01-01")
  }

  return(list(status = status, date_package = date_package, date = date,
              tag_name = tag_name, package_location = data_dir))
}

#' Load a built-in UK2GTFS dataset
#'
#' As UK2GTFS has large datasets that update separately to the R package they
#' are checked and downloaded at package load time.
#'
#' This function loads a dataset. Examples are:
#'
#'
#' "atco_areas" ATCO Admin Areas
#'
#' Association of Transport Coordinating Officers
#'
#' Boundaries of the ATCO Admin Areas. Note there are 4 national areas
#' represented by a box around the UK.
#'
#' "atoc_agency" Agency.txt for ATOC data
#'
#' The ATOC data does not included sufficient information to build agency.txt
#' So this data is provided in the package.
#'
#' "tiplocs" Tiploc Locations
#'
#' The ATOC data has inaccurate locations for many tiplocs, this is an improved dataset
#'
#' "naptan_missing" Bus Stop Locations missing from NaPTAN
#'
#' A database of bus stops that are missing from the NaPTAN but are known to
#' have been used. For some reason the official NaPTAN file is missing a small
#' number of bus stops. This file contains a selection of bus stops that have
#' appeared in TransXChange files, but are missing in NaPTAN. They have been
#' assembled from a range of sources and may be of varying quality.
#'
#' In some cases the name of the Bus Stop has been identified but not the location.
#'
#' "naptan_replace" Bus Stop Locations wrong in the NaPTAN
#'
#' A database of bus stops that are wrong in the NAPTAN. These have been
#' corrected with a mix of manual and automatic techniques. Contributions are
#' welcome of improved locations.
#'
#' "rail_light" Light Rail Network
#'
#' A simplified version of the UK light rail network.
#'
#' "rail_heavy" Heavy Rail Network
#'
#' A simplified version of the UK heavy rail network.
#'
#' "historic_bank_holidays" Historic Bank Holidays
#'
#' Bank holidays from 2001 to 2018 in the UK. Note Wales has the same holidays
#' as England.
#'
#'
#' @param type name of data to be loaded e.g. "tiplocs"
#' @param envir environment into which the object is loaded. Defaults to the
#'   caller's environment, so calling this from the console loads the object
#'   into your workspace and calling it inside a function keeps the object
#'   local to that function.
#' @return Invisibly returns a character vector of the names of the objects
#'   loaded, called for the side effect of loading the named dataset
#' @export

load_data <- function(type, envir = parent.frame()){

  fname <- paste0(type, ".rda")
  cache_path <- file.path(uk2gtfs_data_dir(), fname)
  if (file.exists(cache_path)) {
    return(invisible(load(cache_path, envir = envir)))
  }

  pkg_path <- file.path(system.file(package = "UK2GTFS"), "extdata", fname)
  if (file.exists(pkg_path)) {
    return(invisible(load(pkg_path, envir = envir)))
  }

  update_data()
  if (!file.exists(cache_path)) {
    stop("UK2GTFS data file '", fname, "' not found. Run update_data() with an internet connection.")
  }
  invisible(load(cache_path, envir = envir))

}

