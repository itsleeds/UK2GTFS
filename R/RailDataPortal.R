nrdp_authenticate <- function(
  username = Sys.getenv("NRDP_username"),
  password = Sys.getenv("NRDP_password"),
  timeout = 60
) {
  req <- httr2::request("https://opendata.nationalrail.co.uk/authenticate") |>
    httr2::req_body_form(username = username, password = password) |>
    httr2::req_timeout(timeout) |>
    httr2::req_error(is_error = function(resp) FALSE)

  response <- try(httr2::req_perform(req), silent = TRUE)
  if (inherits(response, "try-error")) {
    warning("NRDP authentication request failed: ", conditionMessage(attr(response, "condition")), call. = FALSE)
    return(NULL)
  }
  status <- httr2::resp_status(response)
  if (status != 200L) {
    warning("NRDP authentication failed with status code: ", status, call. = FALSE)
    return(NULL)
  }

  httr2::resp_body_json(response)
}

nrdp_download_feed <- function(url, destfile, username, password, timeout = 300) {
  token <- nrdp_authenticate(username = username, password = password, timeout = min(timeout, 60))
  if (is.null(token) || is.null(token$token)) {
    warning("Unable to download ", url, ": authentication failed.", call. = FALSE)
    return(invisible(NULL))
  }

  req <- httr2::request(url) |>
    httr2::req_headers("X-Auth-Token" = token$token) |>
    httr2::req_timeout(timeout) |>
    httr2::req_error(is_error = function(resp) FALSE)

  response <- try(httr2::req_perform(req, path = destfile), silent = TRUE)
  if (inherits(response, "try-error")) {
    if (file.exists(destfile)) unlink(destfile)
    warning("Failed to download the file: ", conditionMessage(attr(response, "condition")), call. = FALSE)
    return(invisible(NULL))
  }

  status <- httr2::resp_status(response)
  if (status == 200L) {
    message("File downloaded successfully to ", destfile)
  } else {
    if (file.exists(destfile)) unlink(destfile)
    warning("Failed to download the file. Status code: ", status, call. = FALSE)
  }
  invisible(NULL)
}

#' Download Timetable from National Rail Data Portal
#'
#' Downloads ATOC CIF timetables from https://opendata.nationalrail.co.uk
#' @param destfile Destination path and name of the zip file
#' @param username your username
#' @param password your password
#' @param url URL of data source
#' @return Invisibly returns NULL, called for the side effect of downloading a file
#' @export
nrdp_timetable <- function(
  destfile = "timetable.zip",
  username = Sys.getenv("NRDP_username"),
  password = Sys.getenv("NRDP_password"),
  url = "https://opendata.nationalrail.co.uk/api/staticfeeds/3.0/timetable"
) {
  nrdp_download_feed(url = url, destfile = destfile, username = username, password = password)
}

#' Download Fares from National Rail Data Portal
#'
#' Downloads fares from https://opendata.nationalrail.co.uk
#' @param destfile Destination path and name of the zip file
#' @param username your username
#' @param password your password
#' @param url URL of data source
#' @return Invisibly returns NULL, called for the side effect of downloading a file
#' @export
nrdp_fares <- function(
  destfile = "fares.zip",
  username = Sys.getenv("NRDP_username"),
  password = Sys.getenv("NRDP_password"),
  url = "https://opendata.nationalrail.co.uk/api/staticfeeds/2.0/fares"
) {
  nrdp_download_feed(url = url, destfile = destfile, username = username, password = password)
}

#' Download routing from National Rail Data Portal
#'
#' Downloads routing from https://opendata.nationalrail.co.uk
#' @param destfile Destination path and name of the zip file
#' @param username your username
#' @param password your password
#' @param url URL of data source
#' @return Invisibly returns NULL, called for the side effect of downloading a file
#' @export
nrdp_routing <- function(
  destfile = "routeing.zip",
  username = Sys.getenv("NRDP_username"),
  password = Sys.getenv("NRDP_password"),
  url = "https://opendata.nationalrail.co.uk/api/staticfeeds/2.0/routeing"
) {
  nrdp_download_feed(url = url, destfile = destfile, username = username, password = password)
}
