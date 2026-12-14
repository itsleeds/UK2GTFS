#' Get Northern Ireland Bus Stop Locations
#'
#' Download or read the Northern Ireland Translink bus stop list in GeoJSON or
#' CSV format from OpenDataNI. Returns a data frame with the same columns and
#' types as [get_naptan()], so it can be passed directly as `naptan` to
#' [transxchange2gtfs()] or combined with GB NaPTAN stops via `rbind()`.
#'
#' @param url character, URL or local file path to the Northern Ireland stop
#'   list (GeoJSON or CSV). Defaults to the OpenDataNI Translink bus stop list
#'   GeoJSON resource.
#' @param naptan_extra optional data frame of extra stops with columns
#'   `stop_id`, `stop_code`, `stop_name`, `stop_lon`, `stop_lat` to append for
#'   any `stop_id` not already present.
#' @param timeout numeric, HTTP request timeout in seconds (default 120).
#' @return A data frame with columns `stop_id`, `stop_code`, `stop_name`,
#'   `stop_lon`, and `stop_lat`, or `NULL` if the download fails.
#' @details Northern Ireland public transport stops use ATCO codes beginning
#'   with `7000` (bus) and `9000` (rail), which are not included in Great
#'   Britain's NaPTAN download from DfT.
#'
#'   Both OpenDataNI GeoJSON (`AtcoCode`, `CommonName`, `Longitude`,
#'   `Latitude`) and CSV (`PTI_REF_GIS`, `Stop_Name`, `Longitude`, `Latitude`)
#'   formats are supported. Where WGS84 coordinates are absent and Irish Grid
#'   (`Easting`, `Northing`) coordinates are present, they are transformed from
#'   EPSG:29902 to WGS84.
#'
#' @export
#' @examples
#' \donttest{
#' ni_stops <- get_ni_stops()
#' }
get_ni_stops <- function(
    url = paste0(
      "https://admin.opendatani.gov.uk/dataset/495c6964-e8d2-4bf1-9942-",
      "8d950b3a0ceb/resource/2952c083-69da-4524-9621-5aac64a50626/",
      "download/export10042024.geojson"
    ),
    naptan_extra = NULL,
    timeout = 120) {

  checkmate::assert_character(url, len = 1, any.missing = FALSE)
  checkmate::assert_number(timeout, lower = 1)

  temp_folder <- tempfile("temp_ni_stops_")
  dir.create(temp_folder, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(temp_folder, recursive = TRUE), add = TRUE)

  local_path <- ni_resolve_input_path(url, temp_folder, timeout = timeout)
  if (is.null(local_path)) {
    return(NULL)
  }

  stops <- tryCatch(
    ni_parse_stops_file(local_path),
    error = function(e) {
      message("Unable to parse Northern Ireland stops: ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(stops)) {
    return(NULL)
  }

  if (!is.null(naptan_extra) && nrow(naptan_extra) > 0) {
    extra <- as.data.frame(naptan_extra, stringsAsFactors = FALSE)
    extra <- extra[!extra$stop_id %in% stops$stop_id,
                   c("stop_id", "stop_code", "stop_name", "stop_lon", "stop_lat"),
                   drop = FALSE]
    extra$stop_id <- as.character(extra$stop_id)
    extra$stop_code <- as.character(extra$stop_code)
    extra$stop_name <- as.character(extra$stop_name)
    extra$stop_lon <- round(as.numeric(extra$stop_lon), 6)
    extra$stop_lat <- round(as.numeric(extra$stop_lat), 6)
    stops <- rbind(stops, extra)
    rownames(stops) <- NULL
  }

  stops
}


#' Resolve a local path, file:// URL, or http(s):// URL to a readable file
#' @noRd
ni_resolve_input_path <- function(url, temp_folder, timeout = 120) {
  if (file.exists(url)) {
    return(url)
  }
  if (grepl("^file://", url, ignore.case = TRUE)) {
    p <- sub("^file://", "", url, ignore.case = TRUE)
    if (.Platform$OS.type == "windows" && grepl("^/[A-Za-z]:", p)) {
      p <- substr(p, 2L, nchar(p))
    }
    p <- utils::URLdecode(p)
    if (!file.exists(p)) {
      message("Unable to read Northern Ireland stops: file not found (", p, ")")
      return(NULL)
    }
    return(p)
  }

  ext <- if (grepl("\\.(geo)?json(\\?|$)", url, ignore.case = TRUE)) {
    ".geojson"
  } else {
    ".csv"
  }
  dest <- file.path(temp_folder, paste0("ni_stops", ext))
  req <- httr2::request(url) |>
    httr2::req_user_agent("UK2GTFS (https://github.com/itsleeds/UK2GTFS)") |>
    httr2::req_timeout(timeout) |>
    httr2::req_error(is_error = function(resp) FALSE)
  res <- try(httr2::req_perform(req, path = dest), silent = TRUE)
  if (inherits(res, "try-error")) {
    message("Unable to download Northern Ireland stops: ", as.character(res))
    return(NULL)
  }
  status <- httr2::resp_status(res)
  if (status != 200L || !file.exists(dest)) {
    message("Unable to download Northern Ireland stops: HTTP ", status)
    return(NULL)
  }
  dest
}


#' Parse an OpenDataNI GeoJSON or CSV stop list into the NaPTAN schema
#' @noRd
ni_parse_stops_file <- function(path) {
  first_line <- readLines(path, n = 1L, warn = FALSE, encoding = "UTF-8")
  is_json <- grepl("\\.(geo)?json$", path, ignore.case = TRUE) ||
    (length(first_line) > 0 && grepl("^\\s*\\{", first_line[1]))

  if (is_json) {
    raw <- ni_parse_geojson_stops(path)
  } else {
    raw <- ni_parse_csv_stops(path)
  }

  empty <- data.frame(
    stop_id = character(0), stop_code = character(0),
    stop_name = character(0), stop_lon = numeric(0), stop_lat = numeric(0),
    stringsAsFactors = FALSE
  )
  if (is.null(raw) || nrow(raw) == 0) {
    return(empty)
  }

  # Fill missing WGS84 coordinates from Irish Grid Easting/Northing if present
  need_proj <- (is.na(raw$stop_lon) | is.na(raw$stop_lat)) &
    !is.na(raw$easting) & !is.na(raw$northing) &
    raw$easting > 0 & raw$northing > 0
  if (any(need_proj)) {
    pts <- sf::st_as_sf(raw[need_proj, c("easting", "northing"), drop = FALSE],
                        coords = c("easting", "northing"), crs = 29902)
    xy <- sf::st_coordinates(sf::st_transform(pts, 4326))
    raw$stop_lon[need_proj] <- xy[, 1]
    raw$stop_lat[need_proj] <- xy[, 2]
  }

  # Drop rows with missing/invalid stop_id (including Excel-corrupted 7E+11)
  valid_id <- !is.na(raw$stop_id) & nzchar(trimws(raw$stop_id)) &
    !grepl("^[0-9]+(\\.[0-9]+)?[Ee]\\+[0-9]+$", trimws(raw$stop_id))
  valid_xy <- !is.na(raw$stop_lon) & !is.na(raw$stop_lat) &
    raw$stop_lon > -11 & raw$stop_lon < 3 &
    raw$stop_lat > 49 & raw$stop_lat < 61.5
  out <- raw[valid_id & valid_xy,
             c("stop_id", "stop_code", "stop_name", "stop_lon", "stop_lat"),
             drop = FALSE]
  out$stop_id <- trimws(as.character(out$stop_id))
  out$stop_code <- as.character(out$stop_code)
  out$stop_name <- as.character(out$stop_name)
  out$stop_lon <- round(as.numeric(out$stop_lon), 6)
  out$stop_lat <- round(as.numeric(out$stop_lat), 6)
  out <- out[!duplicated(out$stop_id), , drop = FALSE]
  rownames(out) <- NULL
  out
}


#' @noRd
ni_parse_geojson_stops <- function(path) {
  gj <- RcppSimdJson::fload(path)
  feats <- gj$features
  if (is.null(feats) || length(feats) == 0 ||
      (is.data.frame(feats) && nrow(feats) == 0)) {
    return(NULL)
  }

  props <- data.table::rbindlist(feats$properties, fill = TRUE)
  pick <- function(cands) {
    hit <- intersect(cands, names(props))
    if (length(hit) == 0) rep(NA_character_, nrow(props)) else as.character(props[[hit[1]]])
  }

  stop_id <- pick(c("AtcoCode", "ATCOCode", "PTI_REF_GIS"))
  stop_code <- pick(c("NaptanCode", "stop_code"))
  stop_name <- pick(c("CommonName", "Stop_Name", "stop_name"))
  lon <- suppressWarnings(as.numeric(pick(c("Longitude", "Lon", "Long"))))
  lat <- suppressWarnings(as.numeric(pick(c("Latitude", "Lat"))))
  easting <- suppressWarnings(as.numeric(pick(c("Easting", "EASTING"))))
  northing <- suppressWarnings(as.numeric(pick(c("Northing", "NORTHING"))))

  # Fall back to GeoJSON point geometry coordinates when property fields are absent
  if ((anyNA(lon) || anyNA(lat)) && !is.null(feats$geometry)) {
    coords <- lapply(feats$geometry, function(g) {
      if (is.list(g) && !is.null(g$coordinates) && length(g$coordinates) >= 2) {
        as.numeric(g$coordinates[1:2])
      } else {
        c(NA_real_, NA_real_)
      }
    })
    m <- do.call(rbind, coords)
    miss <- is.na(lon) | is.na(lat)
    lon[miss] <- m[miss, 1]
    lat[miss] <- m[miss, 2]
  }

  data.frame(
    stop_id = stop_id,
    stop_code = stop_code,
    stop_name = stop_name,
    stop_lon = lon,
    stop_lat = lat,
    easting = easting,
    northing = northing,
    stringsAsFactors = FALSE
  )
}


#' @noRd
ni_parse_csv_stops <- function(path) {
  df <- as.data.frame(data.table::fread(path, encoding = "Latin-1",
                                        colClasses = "character",
                                        data.table = FALSE),
                      stringsAsFactors = FALSE)
  if (nrow(df) == 0) {
    return(NULL)
  }
  pick <- function(cands) {
    hit <- intersect(cands, names(df))
    if (length(hit) == 0) rep(NA_character_, nrow(df)) else as.character(df[[hit[1]]])
  }

  stop_name <- pick(c("Stop_Name", "CommonName", "stop_name", "NAME"))
  # Translink CSVs carry Windows-1252 bytes (e.g. 0x92 apostrophe); normalise to UTF-8
  stop_name <- iconv(stop_name, from = "WINDOWS-1252", to = "UTF-8", sub = "")

  data.frame(
    stop_id = pick(c("PTI_REF_GIS", "AtcoCode", "ATCOCode", "stop_id")),
    stop_code = pick(c("NaptanCode", "stop_code")),
    stop_name = stop_name,
    stop_lon = suppressWarnings(as.numeric(pick(c("Longitude", "Lon", "Long", "stop_lon")))),
    stop_lat = suppressWarnings(as.numeric(pick(c("Latitude", "Lat", "stop_lat")))),
    easting = suppressWarnings(as.numeric(pick(c("Easting", "EASTING")))),
    northing = suppressWarnings(as.numeric(pick(c("Northing", "NORTHING")))),
    stringsAsFactors = FALSE
  )
}
