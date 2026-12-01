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
        cat("You can rerun this check with update_data()")
      } else {
        cat("Invalid response.\n")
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

#' Update the data inside the UK2GTFS package
#'
#' As UK2GTFS has large datasets that update separately to the R package they
#' are checked and downloaded a package load time
#'
#' @noRd
#'
download_data <- function(tag_name, package_location, date){

  dir.create(file.path(tempdir(),"UK2GTFS_load"))
  utils::download.file(paste0("https://github.com/ITSLeeds/UK2GTFS-data/releases/download/",
                       tag_name,"/all.zip"),
                destfile = file.path(tempdir(),"UK2GTFS_load/all.zip"),
                mode = "wb")
  utils::unzip(file.path(tempdir(),"UK2GTFS_load/all.zip"),
               exdir = file.path(package_location, "extdata"))
  unlink(file.path(tempdir(),"UK2GTFS_load"), recursive = TRUE)
  writeLines( as.character(date), file.path(package_location, "extdata/date.txt"))

}


#' Check if data in package is up to date
#'
#' As UK2GTFS has large datasets that update separately to the R package they
#' are checked and downloaded a package load time
#' @param default_tag What release to assume if unable to check.
#' @return TRUE if data is up-to-date or if unable to check
#' @noRd

check_data <- function( timeout = 60, default_tag = NULL){
  # Check date on data repo
  res <- try(httr::GET("https://api.github.com/repos/ITSleeds/UK2GTFS-data/releases",
                       httr::timeout(timeout)),
             silent = TRUE)
  status <- "ok"
  if (inherits(res, "try-error") || httr::status_code(res) != 200L) {
    packageStartupMessage("Unable to check for latest data")
    status <- "error"
    date <- as.Date(NA)
    tag_name <- NA_character_
  } else {
    parsed <- try(RcppSimdJson::fparse(res$content), silent = TRUE)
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

  #Check if date.txt in package; a missing or unreadable file simply means
  #the data has never been downloaded (don't write into the library folder)
  package_location <- system.file(package = "UK2GTFS")
  if(file.exists(file.path(package_location, "extdata/date.txt"))){
    date_package <- try(as.Date( readLines(file.path(package_location, "extdata/date.txt")) ),
                        silent = TRUE)
    if(inherits(date_package, "try-error") || length(date_package) == 0L || is.na(date_package[1])){
      date_package <- lubridate::ymd("1970-01-01")
    } else {
      date_package <- date_package[1]
    }
  } else {
    date_package <- lubridate::ymd("1970-01-01")
  }

  return(list(status = status, date_package = date_package, date = date,
              tag_name = tag_name, package_location = package_location))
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
#' "naptan_missing" Bus Stop Locations missing from NapTAN
#'
#' A database of bus stops that are missing from the NAPTAN but are known to
#' have been used. For some reason the official NAPTAN file is missing a small
#' number of bus stops. This file contains a selection of bus stops that have
#' appears in TransXchange files, but are missing in the NAPTAN. The have been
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

  package_location <- system.file(package = "UK2GTFS")
  invisible(load(file.path(package_location, "extdata", paste0(type,".rda")),
                 envir = envir))

}

