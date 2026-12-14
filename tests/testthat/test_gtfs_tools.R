# Tests for the GTFS toolkit functions: validation, compression, clipping
# and date-trimming keeping the full GTFS spec (fares, frequencies, shapes)
# consistent.

# A small but complete feed: two agencies, two trips, shapes, frequencies,
# transfers, GTFS v1 fares and GTFS Fares v2 tables
make_full_gtfs <- function() {
  list(
    agency = data.frame(
      agency_id = c("A1", "A2"), agency_name = c("One", "Two"),
      agency_url = "http://example.com", agency_timezone = "Europe/London",
      stringsAsFactors = FALSE),
    stops = data.frame(
      stop_id = c("S1", "S2", "S3", "S4"),
      stop_name = c("s1", "s2", "s3", "s4"),
      stop_lat = c(51, 51.01, 52, 53),
      stop_lon = c(-1, -1.01, -2, -3),
      zone_id = c("Z1", "Z1", "Z2", "Z3"),
      stringsAsFactors = FALSE),
    routes = data.frame(
      route_id = c("R1", "R2"), agency_id = c("A1", "A2"),
      route_short_name = c("1", "2"), route_long_name = c("one", "two"),
      route_type = 3L, stringsAsFactors = FALSE),
    trips = data.frame(
      route_id = c("R1", "R2"), service_id = c("SV1", "SV2"),
      trip_id = c("T1", "T2"), shape_id = c("SH1", "SH2"),
      stringsAsFactors = FALSE),
    stop_times = data.frame(
      trip_id = c("T1", "T1", "T2", "T2"),
      arrival_time = c("10:00:00", "10:10:00", "11:00:00", "11:10:00"),
      departure_time = c("10:01:00", "10:11:00", "11:01:00", "11:11:00"),
      stop_id = c("S1", "S2", "S3", "S4"),
      stop_sequence = c(1L, 2L, 1L, 2L),
      stringsAsFactors = FALSE),
    calendar = data.frame(
      service_id = c("SV1", "SV2"),
      monday = 1L, tuesday = 1L, wednesday = 1L, thursday = 1L,
      friday = 1L, saturday = 0L, sunday = 0L,
      start_date = as.Date(c("2024-01-01", "2024-01-01")),
      end_date = as.Date(c("2024-12-31", "2024-01-31")),
      stringsAsFactors = FALSE),
    calendar_dates = data.frame(
      service_id = character(), date = as.Date(character()),
      exception_type = integer(), stringsAsFactors = FALSE),
    shapes = data.frame(
      shape_id = c("SH1", "SH1", "SH2", "SH2"),
      shape_pt_lat = c(51, 51.01, 52, 53),
      shape_pt_lon = c(-1, -1.01, -2, -3),
      shape_pt_sequence = c(1L, 2L, 1L, 2L),
      stringsAsFactors = FALSE),
    frequencies = data.frame(
      trip_id = c("T1", "T2"),
      start_time = "07:00:00", end_time = "09:00:00",
      headway_secs = 600L, stringsAsFactors = FALSE),
    transfers = data.frame(
      from_stop_id = "S1", to_stop_id = "S2", transfer_type = 2L,
      stringsAsFactors = FALSE),
    fare_attributes = data.frame(
      fare_id = c("F1", "F2"), price = c(1.5, 2),
      currency_type = "GBP", payment_method = 1L,
      transfers = NA_integer_, stringsAsFactors = FALSE),
    fare_rules = data.frame(
      fare_id = c("F1", "F2"), route_id = NA_character_,
      origin_id = c("Z1", "Z2"), destination_id = c("Z2", "Z3"),
      stringsAsFactors = FALSE),
    areas = data.frame(
      area_id = c("AR1", "AR2", "AR3"),
      area_name = c("a1", "a2", "a3"), stringsAsFactors = FALSE),
    stop_areas = data.frame(
      area_id = c("AR1", "AR2", "AR3"),
      stop_id = c("S1", "S3", "S4"), stringsAsFactors = FALSE),
    networks = data.frame(
      network_id = "net", network_name = "Network",
      stringsAsFactors = FALSE),
    route_networks = data.frame(
      network_id = "net", route_id = c("R1", "R2"),
      stringsAsFactors = FALSE),
    rider_categories = data.frame(
      rider_category_id = c("adult", "child"),
      rider_category_name = c("Adult", "Child"),
      is_default_fare_category = c(1L, 0L), stringsAsFactors = FALSE),
    fare_media = data.frame(
      fare_media_id = "ticket", fare_media_type = 1L,
      stringsAsFactors = FALSE),
    fare_products = data.frame(
      fare_product_id = c("P1", "P2"),
      fare_product_name = c("p1", "p2"),
      rider_category_id = c("adult", "child"),
      fare_media_id = "ticket",
      amount = c(1.5, 0.75), currency = "GBP", stringsAsFactors = FALSE),
    fare_leg_rules = data.frame(
      leg_group_id = c("L1", "L2"), network_id = "net",
      from_area_id = c("AR1", "AR2"), to_area_id = c("AR2", "AR3"),
      fare_product_id = c("P1", "P2"), stringsAsFactors = FALSE)
  )
}

# helper: no table may reference a row that does not exist
expect_consistent <- function(gtfs) {
  expect_true(all(gtfs$stop_times$trip_id %in% gtfs$trips$trip_id))
  expect_true(all(gtfs$stop_times$stop_id %in% gtfs$stops$stop_id))
  expect_true(all(gtfs$trips$route_id %in% gtfs$routes$route_id))
  if (!is.null(gtfs$frequencies)) {
    expect_true(all(gtfs$frequencies$trip_id %in% gtfs$trips$trip_id))
  }
  if (!is.null(gtfs$shapes)) {
    expect_true(all(gtfs$shapes$shape_id %in% gtfs$trips$shape_id))
  }
  if (!is.null(gtfs$transfers)) {
    expect_true(all(gtfs$transfers$from_stop_id %in% gtfs$stops$stop_id))
    expect_true(all(gtfs$transfers$to_stop_id %in% gtfs$stops$stop_id))
  }
  if (!is.null(gtfs$fare_rules)) {
    expect_true(all(gtfs$fare_rules$fare_id %in% gtfs$fare_attributes$fare_id))
    fr_zones <- c(gtfs$fare_rules$origin_id, gtfs$fare_rules$destination_id)
    fr_zones <- fr_zones[!is.na(fr_zones)]
    expect_true(all(fr_zones %in% gtfs$stops$zone_id))
  }
  if (!is.null(gtfs$stop_areas)) {
    expect_true(all(gtfs$stop_areas$stop_id %in% gtfs$stops$stop_id))
    expect_true(all(gtfs$stop_areas$area_id %in% gtfs$areas$area_id))
  }
  if (!is.null(gtfs$route_networks)) {
    expect_true(all(gtfs$route_networks$route_id %in% gtfs$routes$route_id))
  }
  if (!is.null(gtfs$fare_leg_rules)) {
    flr_areas <- c(gtfs$fare_leg_rules$from_area_id,
                   gtfs$fare_leg_rules$to_area_id)
    flr_areas <- flr_areas[!is.na(flr_areas)]
    expect_true(all(flr_areas %in% gtfs$areas$area_id))
    expect_true(all(gtfs$fare_leg_rules$fare_product_id %in%
                      gtfs$fare_products$fare_product_id))
  }
  if (!is.null(gtfs$fare_products) && nrow(gtfs$fare_products) > 0) {
    expect_true(all(gtfs$fare_products$rider_category_id %in%
                      gtfs$rider_categories$rider_category_id))
    expect_true(all(gtfs$fare_products$fare_media_id %in%
                      gtfs$fare_media$fare_media_id))
  }
  invisible(NULL)
}


test_that("gtfs_validate_internal passes a clean full-spec feed", {
  gtfs <- make_full_gtfs()
  res <- suppressMessages(gtfs_validate_internal(gtfs))
  expect_s3_class(res, "data.frame")
  expect_equal(nrow(res), 0)
})


test_that("gtfs_validate_internal finds seeded problems", {
  gtfs <- make_full_gtfs()
  # unknown stop in stop_times
  gtfs$stop_times$stop_id[1] <- "NOPE"
  # duplicate trip_id
  gtfs$trips <- rbind(gtfs$trips, gtfs$trips[1, ])
  # invalid route_type
  gtfs$routes$route_type[1] <- 99L
  # departure before arrival
  gtfs$stop_times$departure_time[3] <- "10:00:00"
  # trip with a service that exists nowhere
  gtfs$trips$service_id[2] <- "MISSING"
  # negative fare
  gtfs$fare_attributes$price[1] <- -1
  # two default rider categories
  gtfs$rider_categories$is_default_fare_category <- 1L

  res <- suppressMessages(gtfs_validate_internal(gtfs))

  found <- function(tb, pattern) {
    any(res$table == tb & grepl(pattern, res$message))
  }
  expect_true(found("stop_times", "stop_id"))
  expect_true(found("trips", "duplicated"))
  expect_true(found("routes", "route_type"))
  expect_true(found("stop_times", "departure_time is before"))
  expect_true(found("trips", "service_id"))
  expect_true(found("fare_attributes", "price"))
  expect_true(found("rider_categories", "default"))
  expect_true(all(c("severity", "table", "message") %in% names(res)))
})


test_that("an unknown stop_id is blamed on the right lookup", {
  # The hint used to say TIPLOC unconditionally, which is wrong for every
  # TransXChange conversion: ATCO codes come from NaPTAN, and NaPTAN's gaps
  # (platform level London Underground codes) are the usual cause
  gtfs <- make_full_gtfs()
  gtfs$stop_times$stop_id[1] <- "9400ZZLUAGL2"
  res <- suppressMessages(gtfs_validate_internal(gtfs))
  msg <- res$message[res$table == "stop_times" & grepl("stop_id", res$message)]
  expect_match(msg, "NaPTAN")

  gtfs$stop_times$stop_id[1] <- "KNGX"
  res <- suppressMessages(gtfs_validate_internal(gtfs))
  msg <- res$message[res$table == "stop_times" & grepl("stop_id", res$message)]
  expect_match(msg, "TIPLOC")
})


test_that("gtfs_validate_internal handles Period times and IDate dates", {
  gtfs <- make_full_gtfs()
  gtfs$stop_times$arrival_time <- lubridate::hms(gtfs$stop_times$arrival_time)
  gtfs$stop_times$departure_time <- lubridate::hms(gtfs$stop_times$departure_time)
  gtfs$calendar$start_date <- data.table::as.IDate(gtfs$calendar$start_date)
  gtfs$calendar$end_date <- data.table::as.IDate(gtfs$calendar$end_date)

  res <- suppressMessages(gtfs_validate_internal(gtfs))
  expect_equal(nrow(res), 0)
})


test_that("gtfs_clip prunes shapes, frequencies and fare tables", {
  gtfs <- make_full_gtfs()
  # bounds around S1/S2 only; T2 (S3, S4) is dropped entirely
  bounds <- sf::st_sf(geometry = sf::st_sfc(
    sf::st_buffer(sf::st_point(c(-1.005, 51.005)), 0.1), crs = 4326))

  res <- suppressMessages(gtfs_clip(gtfs, bounds))

  expect_equal(res$trips$trip_id, "T1")
  expect_equal(res$frequencies$trip_id, "T1")
  expect_true(all(res$shapes$shape_id == "SH1"))
  # zones Z2/Z3 are gone so both v1 fares (Z1-Z2, Z2-Z3) must go
  expect_equal(nrow(res$fare_rules), 0)
  expect_equal(nrow(res$fare_attributes), 0)
  # areas AR2/AR3 lost their stops, so the leg rules and products go too
  expect_equal(res$areas$area_id, "AR1")
  expect_equal(nrow(res$fare_leg_rules), 0)
  expect_equal(nrow(res$fare_products), 0)
  expect_consistent(res)
})


test_that("gtfs_trim_dates prunes frequencies and shapes with the trips", {
  gtfs <- make_full_gtfs()
  # SV2 ends in January, so trimming to March removes T2
  res <- suppressMessages(gtfs_trim_dates(
    gtfs,
    startdate = as.Date("2024-03-01"),
    enddate = as.Date("2024-03-31")))

  expect_equal(res$trips$trip_id, "T1")
  expect_equal(res$frequencies$trip_id, "T1")
  expect_true(all(res$shapes$shape_id == "SH1"))
})


test_that("gtfs_compress remaps ids in every referencing table", {
  gtfs <- make_full_gtfs()
  res <- gtfs_compress(gtfs)

  # core remapping
  expect_true(all(res$stop_times$trip_id %in% res$trips$trip_id))
  expect_true(all(res$stop_times$stop_id %in% res$stops$stop_id))
  expect_true(all(res$trips$route_id %in% res$routes$route_id))
  # optional tables follow the new ids
  expect_true(all(res$frequencies$trip_id %in% res$trips$trip_id))
  expect_true(all(res$shapes$shape_id %in% res$trips$shape_id))
  expect_true(all(res$transfers$from_stop_id %in% res$stops$stop_id))
  expect_true(all(res$stop_areas$stop_id %in% res$stops$stop_id))
  expect_true(all(res$route_networks$route_id %in% res$routes$route_id))
  # NA route_id in fare_rules (fare applies to all routes) is preserved
  expect_equal(nrow(res$fare_rules), 2)
  expect_true(all(is.na(res$fare_rules$route_id)))
  # nothing lost
  expect_equal(nrow(res$frequencies), 2)
  expect_equal(nrow(res$shapes), 4)
  expect_equal(nrow(res$stop_areas), 3)
})


test_that("gtfs_clean and gtfs_force_valid keep fare tables consistent", {
  gtfs <- make_full_gtfs()
  # break S4: no coordinates, so gtfs_clean removes it and T2 (single stop)
  gtfs$stops$stop_lat[4] <- NA
  gtfs$stops$stop_lon[4] <- NA

  res <- suppressMessages(gtfs_clean(gtfs))
  expect_false("S4" %in% res$stops$stop_id)
  expect_consistent(res)

  res2 <- suppressMessages(gtfs_force_valid(gtfs))
  expect_false("S4" %in% res2$stops$stop_id)
  expect_true(all(res2$stop_areas$stop_id %in% res2$stops$stop_id))
})


test_that("gtfs_compress preserves full spec validity and round-trips through write/read", {
  gtfs <- make_full_gtfs()

  # Add station/platform hierarchy, levels, pathways, feed_info,
  # calendar_dates-only service, transfers with route/trip refs, timeframes,
  # attributions, and translations
  gtfs$levels <- data.frame(
    level_id = c("LVL0", "LVL1"), level_index = c(0, 1),
    level_name = c("Ground", "Platform"), stringsAsFactors = FALSE)
  gtfs$stops <- rbind(
    data.frame(
      stop_id = "STN1", stop_name = "Station 1",
      stop_lat = 51.005, stop_lon = -1.005, zone_id = "Z1",
      location_type = 1L, parent_station = NA_character_, level_id = NA_character_,
      stringsAsFactors = FALSE),
    transform(gtfs$stops,
      location_type = 0L,
      parent_station = c("STN1", "STN1", "", NA_character_),
      level_id = c("LVL1", "LVL1", "LVL0", "LVL0"))
  )
  gtfs$calendar_dates <- data.frame(
    service_id = c("SV1", "SV_ONLY"),
    date = as.Date(c("2024-05-01", "2024-05-02")),
    exception_type = c(2L, 1L),
    stringsAsFactors = FALSE)
  gtfs$trips <- rbind(
    gtfs$trips,
    data.frame(route_id = "R1", service_id = "SV_ONLY", trip_id = "T3",
               shape_id = NA_character_, stringsAsFactors = FALSE))
  gtfs$stop_times <- rbind(
    gtfs$stop_times,
    data.frame(
      trip_id = c("T3", "T3"),
      arrival_time = c("12:00:00", "12:10:00"),
      departure_time = c("12:01:00", "12:11:00"),
      stop_id = c("S1", "S2"),
      stop_sequence = c(1L, 2L),
      stringsAsFactors = FALSE))
  gtfs$transfers <- data.frame(
    from_stop_id = c("S1", "S2"),
    to_stop_id = c("S2", "S3"),
    transfer_type = c(2L, 4L),
    from_route_id = c(NA_character_, "R1"),
    to_route_id = c("", "R2"),
    from_trip_id = c(NA_character_, "T1"),
    to_trip_id = c("", "T2"),
    min_transfer_time = c(120L, NA_integer_),
    stringsAsFactors = FALSE)
  gtfs$pathways <- data.frame(
    pathway_id = "PW1", from_stop_id = "STN1", to_stop_id = "S1",
    pathway_mode = 2L, is_bidirectional = 1L, stringsAsFactors = FALSE)
  gtfs$feed_info <- data.frame(
    feed_publisher_name = "Test Publisher",
    feed_publisher_url = "https://example.com",
    feed_lang = "en",
    feed_version = "1.0",
    stringsAsFactors = FALSE)
  gtfs$timeframes <- data.frame(
    timeframe_group_id = "TF1", service_id = "SV1",
    start_time = "07:00:00", end_time = "19:00:00",
    stringsAsFactors = FALSE)
  gtfs$attributions <- data.frame(
    attribution_id = c("ATT1", "ATT2", "ATT3"),
    organization_name = c("Org1", "Org2", "Org3"),
    route_id = c("R1", NA_character_, ""),
    trip_id = c(NA_character_, "T3", ""),
    is_producer = c(1L, 0L, 1L),
    stringsAsFactors = FALSE)
  gtfs$translations <- data.frame(
    table_name = c("stops", "routes", "trips", "stop_times", "shapes", "calendar", "stops"),
    field_name = c("stop_name", "route_long_name", "trip_id", "stop_headsign", "shape_id", "service_id", "stop_name"),
    language = "cy",
    translation = c("Gorsaf 1", "Un", "Taith 1", "Pen", "Siap 1", "Gwasanaeth 1", "s2"),
    record_id = c("STN1", "R1", "T1", "T1", "SH1", "SV1", NA_character_),
    record_sub_id = c(NA_character_, NA_character_, NA_character_, "1", NA_character_, NA_character_, NA_character_),
    field_value = c(NA_character_, NA_character_, NA_character_, NA_character_, NA_character_, NA_character_, "s2"),
    stringsAsFactors = FALSE)

  res <- gtfs_compress(gtfs)
  expect_consistent(res)

  # Validation on the in-memory compressed object must find 0 errors and 0 warnings
  v1 <- suppressMessages(gtfs_validate_internal(res))
  expect_equal(sum(v1$severity %in% c("Error", "Warning")), 0)

  # parent_station points to STN1's new integer stop_id; blank/NA stay NA
  stn_new <- res$stops$stop_id[res$stops$stop_name == "Station 1"]
  s1_parent <- res$stops$parent_station[res$stops$stop_name == "s1"]
  s3_parent <- res$stops$parent_station[res$stops$stop_name == "s3"]
  expect_equal(s1_parent, stn_new)
  expect_true(is.na(s3_parent))

  # transfers optional route/trip ids remapped; blank stays NA
  expect_true(is.na(res$transfers$from_route_id[1]))
  expect_equal(res$transfers$from_route_id[2], res$routes$route_id[res$routes$route_short_name == "1"])
  expect_equal(res$transfers$to_trip_id[2], res$trips$trip_id[2])

  # calendar_dates-only service survives compression and stays linked to trip T3
  expect_equal(nrow(res$calendar_dates), 2)
  expect_true(all(res$trips$service_id %in% c(res$calendar$service_id, res$calendar_dates$service_id)))
  expect_true(all(res$timeframes$service_id %in% res$calendar$service_id))

  # optional non-ID tables preserved
  expect_equal(res$feed_info, gtfs$feed_info)
  expect_equal(res$levels, gtfs$levels)
  expect_equal(res$agency, gtfs$agency)

  # attributions and translations remapped cleanly
  expect_equal(nrow(res$attributions), 3)
  expect_equal(res$attributions$route_id[1], res$routes$route_id[1])
  expect_equal(res$attributions$trip_id[2], res$trips$trip_id[3])
  expect_equal(res$translations$record_id[1], as.character(stn_new))
  expect_equal(res$translations$record_id[2], as.character(res$routes$route_id[1]))
  expect_equal(res$translations$record_id[3], as.character(res$trips$trip_id[1]))
  expect_equal(res$translations$record_id[4], as.character(res$trips$trip_id[1]))
  expect_equal(res$translations$record_id[5], as.character(res$shapes$shape_id[1]))
  expect_equal(res$translations$record_id[6], as.character(res$calendar$service_id[1]))
  expect_true(is.na(res$translations$record_id[7]))

  # Idempotent: compressing again keeps everything consistent and valid
  res2 <- gtfs_compress(res)
  v2 <- suppressMessages(gtfs_validate_internal(res2))
  expect_equal(sum(v2$severity %in% c("Error", "Warning")), 0)

  # Round-trip through gtfs_write() and gtfs_read() produces valid GTFS
  tmp_dir <- tempfile("gtfs_compress_rt_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  gtfs_write(res, folder = tmp_dir, name = "compressed")
  rt <- suppressMessages(gtfs_read(file.path(tmp_dir, "compressed.zip")))
  v_rt <- suppressMessages(gtfs_validate_internal(rt))
  expect_equal(sum(v_rt$severity %in% c("Error", "Warning")), 0)
  expect_equal(rt$feed_info$feed_publisher_name, "Test Publisher")
  expect_equal(nrow(rt$transfers), 2)
  expect_equal(nrow(rt$pathways), 1)
  expect_equal(nrow(rt$calendar_dates), 2)
})


test_that("gtfs_compress drops orphan foreign keys and handles edge cases safely", {
  gtfs <- make_full_gtfs()
  # Make stop_times and frequencies data.tables with Period columns to verify
  # row filtering does not corrupt S4 Period slots
  gtfs$stop_times$arrival_time <- lubridate::hms(gtfs$stop_times$arrival_time)
  gtfs$stop_times$departure_time <- lubridate::hms(gtfs$stop_times$departure_time)
  gtfs$stop_times <- data.table::as.data.table(gtfs$stop_times)
  gtfs$frequencies$start_time <- lubridate::hms(gtfs$frequencies$start_time)
  gtfs$frequencies$end_time <- lubridate::hms(gtfs$frequencies$end_time)
  gtfs$frequencies <- data.table::as.data.table(gtfs$frequencies)

  # Add a trip with a missing route_id, a transfer with an invalid from_route_id,
  # a fare_rule with an invalid route_id, an invalid parent_station, and
  # invalid attributions / translations
  gtfs$trips <- rbind(
    gtfs$trips,
    data.frame(route_id = "NO_ROUTE", service_id = "SV1", trip_id = "T_BAD",
               shape_id = "NO_SHAPE", stringsAsFactors = FALSE))
  gtfs$stop_times <- rbind(
    gtfs$stop_times,
    data.table::data.table(
      trip_id = "T_BAD",
      arrival_time = lubridate::hms("13:00:00"),
      departure_time = lubridate::hms("13:01:00"),
      stop_id = "S1", stop_sequence = 1L))
  gtfs$frequencies <- rbind(
    gtfs$frequencies,
    data.table::data.table(
      trip_id = "T_BAD",
      start_time = lubridate::hms("08:00:00"),
      end_time = lubridate::hms("09:00:00"),
      headway_secs = 300L))
  gtfs$stops$parent_station <- c("NO_STN", NA_character_, "", NA_character_)
  gtfs$transfers <- data.frame(
    from_stop_id = c("S1", "S1", "S1"),
    to_stop_id = c("S2", "S2", "S2"),
    transfer_type = c(2L, 4L, 4L),
    from_route_id = c(NA_character_, "NO_ROUTE", "R1"),
    from_trip_id = c(NA_character_, "T1", "T_BAD"),
    stringsAsFactors = FALSE)
  gtfs$fare_rules <- rbind(
    gtfs$fare_rules,
    data.frame(fare_id = "F3", route_id = "NO_ROUTE",
               origin_id = "Z1", destination_id = "Z2", stringsAsFactors = FALSE))
  gtfs$fare_attributes <- rbind(
    gtfs$fare_attributes,
    data.frame(fare_id = "F3", price = 5, currency_type = "GBP",
               payment_method = 1L, transfers = NA_integer_, stringsAsFactors = FALSE))
  gtfs$attributions <- data.frame(
    organization_name = c("Good", "BadRoute", "BadTrip"),
    route_id = c("R1", "NO_ROUTE", NA_character_),
    trip_id = c(NA_character_, NA_character_, "T_BAD"),
    stringsAsFactors = FALSE)
  gtfs$translations <- data.frame(
    table_name = c("stops", "trips"),
    field_name = c("stop_name", "trip_id"),
    language = "cy",
    translation = c("Good", "Bad"),
    record_id = c("S1", "T_BAD"),
    stringsAsFactors = FALSE)

  orig_st_nrow <- nrow(gtfs$stop_times)
  res <- gtfs_compress(gtfs)

  # Caller's data.table was not mutated in place
  expect_equal(nrow(gtfs$stop_times), orig_st_nrow)
  expect_true(is.character(gtfs$stop_times$trip_id))

  # Bad trip & its stop_times/frequencies/transfers/attributions/translations dropped
  expect_equal(nrow(res$trips), 2)
  expect_equal(nrow(res$stop_times), 4)
  expect_equal(length(lubridate::hour(res$stop_times$arrival_time)), 4)
  expect_equal(nrow(res$frequencies), 2)
  expect_equal(length(lubridate::hour(res$frequencies$start_time)), 2)
  expect_equal(nrow(res$transfers), 1)
  expect_equal(nrow(res$fare_rules), 2)
  expect_false("F3" %in% res$fare_attributes$fare_id)
  expect_equal(res$attributions$organization_name, "Good")
  expect_equal(nrow(res$translations), 1)
  expect_true(all(is.na(res$stops$parent_station)))
  expect_consistent(res)
})


test_that("gtfs_compress handles calendar_dates-only feeds, NULL shapes, and blank IDs", {
  gtfs <- make_full_gtfs()
  gtfs$calendar <- NULL
  gtfs$calendar_dates <- data.frame(
    service_id = c("SV1", "SV2"),
    date = as.Date(c("2024-01-01", "2024-01-02")),
    exception_type = c(1L, 1L),
    stringsAsFactors = FALSE)
  gtfs$shapes <- NULL
  gtfs$trips$shape_id <- NULL
  gtfs$transfers <- gtfs$transfers[0, , drop = FALSE]

  res <- gtfs_compress(gtfs)
  expect_null(res[["calendar"]])
  expect_null(res[["shapes"]])
  expect_equal(nrow(res$transfers), 0)
  expect_true(is.integer(res$calendar_dates$service_id))
  expect_true(all(res$trips$service_id %in% res$calendar_dates$service_id))

  v <- suppressMessages(gtfs_validate_internal(res))
  expect_equal(sum(v$severity %in% c("Error", "Warning")), 0)
})
