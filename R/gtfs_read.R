#' Read GTFS
#'
#' Read in a GTFS zip  file
#'
#' @param path character, path to GTFS zip folder
#' @return a gtfs object: a named list of data frames, one per GTFS table
#' @details Standard GTFS tables (`agency`, `stops`, `routes`, `trips`,
#'   `stop_times`, `calendar`, `calendar_dates`, `frequencies`, `shapes`,
#'   `transfers`, `pathways`, `levels`, `feed_info`, `translations`,
#'   `attributions`, and the GTFS v1 / Fares v2 fare tables) and their optional
#'   fields are read with explicit column types (ids, colours, URLs and text
#'   codes as character, coordinates and floats as numeric, counts and enums as
#'   integer). Any extra column not listed in the specification is left to
#'   `fread`'s detection, except that `*_id` columns are always character. Times
#'   of day (`stop_times` arrival/departure, `frequencies` start/end) are
#'   returned as lubridate Periods so values past 24:00:00 are preserved, and
#'   date columns (`calendar`, `calendar_dates`, `feed_info`) are returned as
#'   `data.table::IDate`. Tables without an explicit specification are read with
#'   automatic types except that `*_id` columns are always character.
#' @export
#'

gtfs_read <- function(path){
  checkmate::assert_file_exists(path)

  tmp_folder <- tempfile("gtfsread_")
  dir.create(tmp_folder, recursive = TRUE)
  on.exit(unlink(tmp_folder, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = tmp_folder)

  files <- list.files(tmp_folder, pattern = "\\.txt$")

  # Read one GTFS table, applying the given column types to the columns that
  # are actually present (passing absent names to fread raises warnings), and
  # forcing any extra *_id column to character so leading zeros are kept.
  read_table <- function(file, col_classes = character(0), data_table = TRUE){
    fpath <- file.path(tmp_folder, file)
    header <- names(data.table::fread(fpath, nrows = 0, header = TRUE))
    col_classes <- col_classes[names(col_classes) %in% header]
    extra_ids <- setdiff(grep("_id$", header, value = TRUE), names(col_classes))
    if (length(extra_ids) > 0) {
      col_classes <- c(col_classes,
                       stats::setNames(rep("character", length(extra_ids)), extra_ids))
    }
    data.table::fread(
      fpath,
      colClasses = col_classes,
      showProgress = FALSE,
      sep = ',',
      header = TRUE,
      data.table = data_table
    )
  }

  gtfs <- list()

  if(checkmate::test_file_exists(file.path(tmp_folder,"agency.txt"))){
    gtfs$agency <- read_table("agency.txt",
      c(agency_id = "character",
        agency_name = "character",
        agency_url = "character",
        agency_timezone = "character",
        agency_lang = "character",
        agency_phone = "character",
        agency_fare_url = "character",
        agency_email = "character",
        agency_noc = "character"))
  } else {
    warning("Unable to find required file: agency.txt")
  }

  if(checkmate::test_file_exists(file.path(tmp_folder,"stops.txt"))){
    gtfs$stops <- read_table("stops.txt",
      c(stop_id = "character",
        stop_code = "character",
        stop_name = "character",
        tts_stop_name = "character",
        stop_desc = "character",
        stop_lat = "numeric",
        stop_lon = "numeric",
        zone_id = "character",
        stop_url = "character",
        location_type = "integer",
        parent_station = "character",
        stop_timezone = "character",
        wheelchair_boarding = "integer",
        level_id = "character",
        platform_code = "character"))
  } else {
    warning("Unable to find required file: stops.txt")
  }

  if(checkmate::test_file_exists(file.path(tmp_folder,"routes.txt"))){
    gtfs$routes <- read_table("routes.txt",
      c(route_id = "character",
        agency_id = "character",
        route_short_name = "character",
        route_long_name = "character",
        route_desc = "character",
        route_type = "integer",
        route_url = "character",
        route_color = "character",
        route_text_color = "character",
        route_sort_order = "integer",
        continuous_pickup = "integer",
        continuous_drop_off = "integer",
        network_id = "character"))
  } else {
    warning("Unable to find required file: routes.txt")
  }

  if(checkmate::test_file_exists(file.path(tmp_folder,"trips.txt"))){
    gtfs$trips <- read_table("trips.txt",
      c(trip_id = "character",
        route_id = "character",
        service_id = "character",
        trip_headsign = "character",
        trip_short_name = "character",
        direction_id = "integer",
        block_id = "character",
        shape_id = "character",
        wheelchair_accessible = "integer",
        bikes_allowed = "integer",
        cars_allowed = "integer"))
  } else {
    warning("Unable to find required file: trips.txt")
  }

  if(checkmate::test_file_exists(file.path(tmp_folder,"stop_times.txt"))){
    gtfs$stop_times <- read_table("stop_times.txt",
      c(trip_id = "character",
        stop_id = "character",
        location_group_id = "character",
        location_id = "character",
        stop_sequence = "integer",
        departure_time = "character",
        arrival_time = "character",
        start_pickup_drop_off_window = "character",
        end_pickup_drop_off_window = "character",
        shape_dist_traveled = "numeric",
        timepoint = "integer",
        pickup_type = "integer",
        drop_off_type = "integer",
        continuous_pickup = "integer",
        continuous_drop_off = "integer",
        stop_headsign = "character",
        pickup_booking_rule_id = "character",
        drop_off_booking_rule_id = "character",
        stop_direction_name = "character"),
      data_table = FALSE # Data table causes problems with lubridate
    )

    if ("arrival_time" %in% names(gtfs$stop_times)) {
      gtfs$stop_times$arrival_time <- lubridate::hms(gtfs$stop_times$arrival_time, quiet = TRUE)
    }
    if ("departure_time" %in% names(gtfs$stop_times)) {
      gtfs$stop_times$departure_time <- lubridate::hms(gtfs$stop_times$departure_time, quiet = TRUE)
    }

  } else {
    warning("Unable to find required file: stop_times.txt")
  }

  if(checkmate::test_file_exists(file.path(tmp_folder,"calendar.txt"))){
    gtfs$calendar <- read_table("calendar.txt",
      c(service_id = "character",
        monday = "integer",
        tuesday = "integer",
        wednesday = "integer",
        thursday = "integer",
        friday = "integer",
        saturday = "integer",
        sunday = "integer",
        start_date = "character",
        end_date = "character"))

    if ("start_date" %in% names(gtfs$calendar)) {
      gtfs$calendar[, start_date := data.table::as.IDate(start_date, "%Y%m%d")]
    }
    if ("end_date" %in% names(gtfs$calendar)) {
      gtfs$calendar[, end_date := data.table::as.IDate(end_date, "%Y%m%d")]
    }

  } else {
    message("Unable to find conditionally required file: calendar.txt")
  }

  if(checkmate::test_file_exists(file.path(tmp_folder,"calendar_dates.txt"))){
    gtfs$calendar_dates <- read_table("calendar_dates.txt",
      c(service_id = "character",
        date = "character",
        exception_type = "integer"))
    if ("date" %in% names(gtfs$calendar_dates)) {
      gtfs$calendar_dates[, date := data.table::as.IDate(date, "%Y%m%d")]
    }

  } else {
    message("Unable to find conditionally required file: calendar_dates.txt")
  }

  if(checkmate::test_file_exists(file.path(tmp_folder,"frequencies.txt"))){
    gtfs$frequencies <- read_table("frequencies.txt",
      c(trip_id = "character",
        start_time = "character",
        end_time = "character",
        headway_secs = "integer",
        exact_times = "integer"),
      data_table = FALSE # consistent with stop_times: Period columns are S4
    )

    if ("start_time" %in% names(gtfs$frequencies)) {
      gtfs$frequencies$start_time <- lubridate::hms(gtfs$frequencies$start_time, quiet = TRUE)
    }
    if ("end_time" %in% names(gtfs$frequencies)) {
      gtfs$frequencies$end_time <- lubridate::hms(gtfs$frequencies$end_time, quiet = TRUE)
    }

  }

  if(checkmate::test_file_exists(file.path(tmp_folder,"shapes.txt"))){
    gtfs$shapes <- read_table("shapes.txt",
      c(shape_id = "character",
        shape_pt_lat = "numeric",
        shape_pt_lon = "numeric",
        shape_pt_sequence = "integer",
        shape_dist_traveled = "numeric"))
  }

  # Optional standard GTFS tables (including pathways, levels, feed_info,
  # translations, attributions, transfers, and GTFS v1 / Fares v2 fare tables)
  optional_specs <- list(
    transfers = c(
      from_stop_id = "character", to_stop_id = "character",
      from_route_id = "character", to_route_id = "character",
      from_trip_id = "character", to_trip_id = "character",
      transfer_type = "integer", min_transfer_time = "integer"
    ),
    pathways = c(
      pathway_id = "character", from_stop_id = "character",
      to_stop_id = "character", pathway_mode = "integer",
      is_bidirectional = "integer", length = "numeric",
      traversal_time = "integer", stair_count = "integer",
      max_slope = "numeric", min_width = "numeric",
      signposted_as = "character", reversed_signposted_as = "character"
    ),
    levels = c(
      level_id = "character", level_index = "numeric",
      level_name = "character"
    ),
    feed_info = c(
      feed_publisher_name = "character", feed_publisher_url = "character",
      feed_lang = "character", default_lang = "character",
      feed_start_date = "character", feed_end_date = "character",
      feed_version = "character", feed_contact_email = "character",
      feed_contact_url = "character"
    ),
    translations = c(
      table_name = "character", field_name = "character",
      language = "character", translation = "character",
      record_id = "character", record_sub_id = "character",
      field_value = "character"
    ),
    attributions = c(
      attribution_id = "character", agency_id = "character",
      route_id = "character", trip_id = "character",
      organization_name = "character", is_producer = "integer",
      is_operator = "integer", is_authority = "integer",
      attribution_url = "character", attribution_email = "character",
      attribution_phone = "character"
    ),
    fare_attributes = c(
      fare_id = "character", price = "numeric",
      currency_type = "character", payment_method = "integer",
      transfers = "integer", agency_id = "character",
      transfer_duration = "integer"
    ),
    fare_rules = c(
      fare_id = "character", route_id = "character",
      origin_id = "character", destination_id = "character",
      contains_id = "character"
    ),
    areas = c(area_id = "character", area_name = "character"),
    stop_areas = c(area_id = "character", stop_id = "character"),
    networks = c(network_id = "character", network_name = "character"),
    route_networks = c(network_id = "character", route_id = "character"),
    rider_categories = c(
      rider_category_id = "character", rider_category_name = "character",
      is_default_fare_category = "integer", eligibility_url = "character"
    ),
    fare_media = c(
      fare_media_id = "character", fare_media_name = "character",
      fare_media_type = "integer"
    ),
    fare_products = c(
      fare_product_id = "character", fare_product_name = "character",
      rider_category_id = "character", fare_media_id = "character",
      amount = "numeric", currency = "character"
    ),
    fare_leg_rules = c(
      leg_group_id = "character", network_id = "character",
      from_area_id = "character", to_area_id = "character",
      from_timeframe_group_id = "character", to_timeframe_group_id = "character",
      fare_product_id = "character", rule_priority = "integer"
    ),
    fare_transfer_rules = c(
      from_leg_group_id = "character", to_leg_group_id = "character",
      transfer_count = "integer", duration_limit = "integer",
      duration_limit_type = "integer", fare_transfer_type = "integer",
      fare_product_id = "character"
    ),
    timeframes = c(
      timeframe_group_id = "character", start_time = "character",
      end_time = "character", service_id = "character"
    )
  )

  for (tb in names(optional_specs)) {
    fname <- paste0(tb, ".txt")
    if (checkmate::test_file_exists(file.path(tmp_folder, fname))) {
      gtfs[[tb]] <- read_table(fname, optional_specs[[tb]])
    }
  }

  if (!is.null(gtfs$feed_info)) {
    for (col in intersect(c("feed_start_date", "feed_end_date"), names(gtfs$feed_info))) {
      data.table::set(gtfs$feed_info, j = col,
                      value = data.table::as.IDate(gtfs$feed_info[[col]], "%Y%m%d"))
    }
  }

  #load any other tables in the .zip file
  filenamesOnly <- tools::file_path_sans_ext(basename(files))
  notLoadedFiles <- setdiff(filenamesOnly, names(gtfs))

  for (fileName in notLoadedFiles) {
    gtfs[[fileName]] <- read_table(paste0(fileName, ".txt"))
  }

  return(gtfs)
}
