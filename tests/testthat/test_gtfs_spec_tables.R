# Tests for GTFS spec tables (pathways, levels, feed_info, translations,
# attributions) and optional fields across gtfs_read, gtfs_write,
# gtfs_validate_internal, gtfs_merge, gtfs_clean, gtfs_clip, gtfs_compress,
# gtfs_split and gtfs_split_ids (issue #15).

make_spec_gtfs <- function() {
  list(
    agency = data.frame(
      agency_id = c("01", "02"),
      agency_name = c("First Bus", "Second Rail"),
      agency_url = c("https://example.com/1", "https://example.com/2"),
      agency_timezone = c("Europe/London", "Europe/London"),
      agency_lang = c("en", "en"),
      agency_phone = c("0800123456", "0345000000"),
      agency_fare_url = c("https://example.com/fares1", "https://example.com/fares2"),
      agency_email = c("info1@example.com", "info2@example.com"),
      stringsAsFactors = FALSE
    ),
    stops = data.frame(
      stop_id = c("0100", "0101", "0102", "0103", "0104", "0201", "0202"),
      stop_code = c("", "001", "002", "", "", "003", "004"),
      stop_name = c("Central", "Platform 1", "Platform 2", "Main Entrance", "", "North", "South"),
      tts_stop_name = c("Central Station", "Platform One", "Platform Two", "Entrance", "", "North", "South"),
      stop_desc = c("Hub", "P1", "P2", "Gate", "Corridor", "N", "S"),
      stop_lat = c(53.795, 53.7951, 53.7952, 53.7949, NA_real_, 53.850, 53.860),
      stop_lon = c(-1.548, -1.5481, -1.5482, -1.5479, NA_real_, -1.600, -1.610),
      zone_id = c("01", "01", "01", "01", "01", "02", "02"),
      stop_url = "https://example.com/stop",
      location_type = c(1L, 0L, 0L, 2L, 3L, 0L, 0L),
      parent_station = c("", "0100", "0100", "0100", "0100", "", ""),
      stop_timezone = "Europe/London",
      wheelchair_boarding = c(1L, 1L, 2L, 1L, 1L, 0L, 0L),
      level_id = c("01", "01", "02", "01", "01", "", ""),
      platform_code = c("", "1", "2", "", "", "", ""),
      stringsAsFactors = FALSE
    ),
    routes = data.frame(
      route_id = c("001", "002"),
      agency_id = c("01", "02"),
      route_short_name = c("1", "02"),
      route_long_name = c("City Loop", "North Line"),
      route_desc = c("Desc 1", "Desc 2"),
      route_type = c(3L, 2L),
      route_url = "https://example.com/route",
      route_color = c("000000", "123456"),
      route_text_color = c("FFFFFF", "000111"),
      route_sort_order = c(1L, 2L),
      continuous_pickup = c(1L, 1L),
      continuous_drop_off = c(1L, 1L),
      network_id = c("NET1", "NET1"),
      stringsAsFactors = FALSE
    ),
    trips = data.frame(
      route_id = c("001", "002"),
      service_id = c("01", "02"),
      trip_id = c("0001", "0002"),
      trip_headsign = c("Central", "South"),
      trip_short_name = c("007", "008"),
      direction_id = c(0L, 1L),
      block_id = c("0010", "0020"),
      shape_id = c("01", "02"),
      wheelchair_accessible = c(1L, 1L),
      bikes_allowed = c(1L, 2L),
      cars_allowed = c(0L, 1L),
      stringsAsFactors = FALSE
    ),
    stop_times = data.frame(
      trip_id = c("0001", "0001", "0002", "0002"),
      arrival_time = c("08:00:00", "08:10:00", "09:00:00", "25:15:00"),
      departure_time = c("08:01:00", "08:11:00", "09:01:00", "25:16:00"),
      stop_id = c("0101", "0102", "0201", "0202"),
      stop_sequence = c(1L, 2L, 1L, 2L),
      stop_headsign = c("P1", "P2", "N", "S"),
      pickup_type = c(0L, 1L, 0L, 0L),
      drop_off_type = c(0L, 0L, 0L, 0L),
      continuous_pickup = c(1L, 1L, 1L, 1L),
      continuous_drop_off = c(1L, 1L, 1L, 1L),
      shape_dist_traveled = c(0, 500, 0, 1200),
      timepoint = c(1L, 1L, 1L, 1L),
      stringsAsFactors = FALSE
    ),
    calendar = data.frame(
      service_id = c("01", "02"),
      monday = 1L, tuesday = 1L, wednesday = 1L, thursday = 1L,
      friday = 1L, saturday = 0L, sunday = 0L,
      start_date = as.Date("2024-01-01"),
      end_date = as.Date("2024-12-31"),
      stringsAsFactors = FALSE
    ),
    calendar_dates = data.frame(
      service_id = "01",
      date = as.Date("2024-12-25"),
      exception_type = 2L,
      stringsAsFactors = FALSE
    ),
    shapes = data.frame(
      shape_id = c("01", "01", "02", "02"),
      shape_pt_lat = c(53.7951, 53.7952, 53.850, 53.860),
      shape_pt_lon = c(-1.5481, -1.5482, -1.600, -1.610),
      shape_pt_sequence = c(1L, 2L, 1L, 2L),
      shape_dist_traveled = c(0, 500, 0, 1200),
      stringsAsFactors = FALSE
    ),
    transfers = data.frame(
      from_stop_id = "0101",
      to_stop_id = "0102",
      from_route_id = "001",
      to_route_id = "001",
      from_trip_id = "0001",
      to_trip_id = "0001",
      transfer_type = 2L,
      min_transfer_time = 180L,
      stringsAsFactors = FALSE
    ),
    levels = data.frame(
      level_id = c("01", "02"),
      level_index = c(0, 1.5),
      level_name = c("0", "Mezzanine"),
      stringsAsFactors = FALSE
    ),
    pathways = data.frame(
      pathway_id = c("01", "02"),
      from_stop_id = c("0103", "0104"),
      to_stop_id = c("0104", "0101"),
      pathway_mode = c(1L, 4L),
      is_bidirectional = c(1L, 0L),
      length = c(25.5, 12.0),
      traversal_time = c(30L, 20L),
      stair_count = c(NA_integer_, 15L),
      max_slope = c(0.02, 0.5),
      min_width = c(2.5, 1.2),
      signposted_as = c("1", "Platforms"),
      reversed_signposted_as = c("Exit", ""),
      stringsAsFactors = FALSE
    ),
    feed_info = data.frame(
      feed_publisher_name = "UK2GTFS",
      feed_publisher_url = "https://example.com",
      feed_lang = "en",
      default_lang = "en",
      feed_start_date = as.Date("2024-01-01"),
      feed_end_date = as.Date(NA),
      feed_version = "01.0",
      feed_contact_email = "feed@example.com",
      feed_contact_url = "https://example.com/contact",
      stringsAsFactors = FALSE
    ),
    translations = data.frame(
      table_name = c("stops", "routes", "feed_info", "stops"),
      field_name = c("stop_name", "route_short_name", "feed_publisher_name", "stop_code"),
      language = c("cy", "cy", "cy", "cy"),
      translation = c("Canolog", "1", "UK2GTFS Cymru", "001"),
      record_id = c("0100", "001", "", ""),
      record_sub_id = c("", "", "", ""),
      field_value = c("", "", "", "001"),
      stringsAsFactors = FALSE
    ),
    attributions = data.frame(
      attribution_id = c("01", "02"),
      agency_id = c("01", ""),
      route_id = c("", "002"),
      trip_id = c("", ""),
      organization_name = c("Org One", "Org Two"),
      is_producer = c(1L, 0L),
      is_operator = c(0L, 1L),
      is_authority = c(0L, 0L),
      attribution_url = c("https://example.com/a1", "https://example.com/a2"),
      attribution_email = c("a1@example.com", "a2@example.com"),
      attribution_phone = c("0800111222", "0800333444"),
      stringsAsFactors = FALSE
    )
  )
}


test_that("round-trip write and read preserves new GTFS tables and optional fields", {
  gtfs <- make_spec_gtfs()

  # Clean initial validation
  v0 <- suppressMessages(gtfs_validate_internal(gtfs))
  expect_equal(nrow(v0), 0, info = paste(v0$table, v0$message, collapse = "; "))

  tmp <- tempfile("spec_roundtrip_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  # Writing with an NA Date in feed_info must not warn or mutate caller
  expect_no_warning(gtfs_write(gtfs, folder = tmp, name = "feed"))
  expect_s3_class(gtfs$feed_info$feed_start_date, "Date")

  res <- expect_no_warning(gtfs_read(file.path(tmp, "feed.zip")))

  # All new tables survived with proper column types and leading zeros
  expect_true(all(c("pathways", "levels", "feed_info", "translations", "attributions", "transfers") %in% names(res)))

  expect_type(res$agency$agency_id, "character")
  expect_equal(res$agency$agency_id, c("01", "02"))
  expect_equal(res$agency$agency_phone, c("0800123456", "0345000000"))

  expect_type(res$stops$zone_id, "character")
  expect_equal(res$stops$zone_id[1], "01")
  expect_type(res$stops$level_id, "character")
  expect_equal(res$stops$level_id[1:3], c("01", "01", "02"))

  expect_type(res$routes$route_color, "character")
  expect_equal(res$routes$route_color, c("000000", "123456"))
  expect_type(res$routes$route_text_color, "character")
  expect_equal(res$routes$route_text_color, c("FFFFFF", "000111"))

  expect_type(res$trips$trip_short_name, "character")
  expect_equal(res$trips$trip_short_name, c("007", "008"))
  expect_equal(res$trips$cars_allowed, c(0L, 1L))

  expect_equal(res$levels$level_id, c("01", "02"))
  expect_equal(res$levels$level_index, c(0, 1.5))
  expect_type(res$levels$level_name, "character")
  expect_equal(res$levels$level_name, c("0", "Mezzanine"))

  expect_equal(res$pathways$pathway_id, c("01", "02"))
  expect_equal(res$pathways$from_stop_id, c("0103", "0104"))
  expect_type(res$pathways$signposted_as, "character")
  expect_equal(res$pathways$signposted_as[1], "1")
  expect_equal(res$pathways$length, c(25.5, 12.0))

  expect_s3_class(res$feed_info$feed_start_date, "IDate")
  expect_equal(as.Date(res$feed_info$feed_start_date), as.Date("2024-01-01"))
  expect_true(is.na(res$feed_info$feed_end_date))
  expect_type(res$feed_info$feed_version, "character")
  expect_equal(res$feed_info$feed_version, "01.0")

  expect_type(res$translations$record_id, "character")
  expect_equal(res$translations$record_id[1:2], c("0100", "001"))
  expect_type(res$translations$field_value, "character")
  expect_equal(res$translations$field_value[4], "001")
  expect_equal(res$translations$translation[1], "Canolog")

  expect_type(res$attributions$attribution_phone, "character")
  expect_equal(res$attributions$attribution_phone, c("0800111222", "0800333444"))
  expect_equal(res$attributions$route_id[2], "002")

  expect_equal(res$transfers$from_route_id, "001")
  expect_equal(res$transfers$from_trip_id, "0001")

  # Round-tripped feed validates with zero issues
  v1 <- suppressMessages(gtfs_validate_internal(res))
  expect_equal(nrow(v1), 0, info = paste(v1$table, v1$message, collapse = "; "))
})


test_that("gtfs_read handles untimed stop_times without warnings and keeps NULLs safe in gtfs_write", {
  gtfs <- make_spec_gtfs()
  # Insert an untimed intermediate stop on trip 0001
  gtfs$stop_times <- rbind(
    gtfs$stop_times[1, ],
    data.frame(
      trip_id = "0001", arrival_time = NA_character_, departure_time = NA_character_,
      stop_id = "0102", stop_sequence = 2L, stop_headsign = "",
      pickup_type = 0L, drop_off_type = 0L, continuous_pickup = 1L,
      continuous_drop_off = 1L, shape_dist_traveled = 250, timepoint = 0L,
      stringsAsFactors = FALSE
    ),
    transform(gtfs$stop_times[2, ], stop_sequence = 3L),
    gtfs$stop_times[3:4, ]
  )
  gtfs$unused_null <- NULL

  tmp <- tempfile("untimed_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  expect_no_warning(gtfs_write(gtfs, folder = tmp, name = "untimed"))
  res <- expect_no_warning(gtfs_read(file.path(tmp, "untimed.zip")))
  expect_true(is.na(res$stop_times$arrival_time[2]))
})


test_that("gtfs_validate_internal validates pathways, levels, feed_info, translations, attributions and single-agency feeds", {
  # Single-agency feed without agency_id is valid per GTFS spec
  g_single <- make_spec_gtfs()
  g_single$agency <- g_single$agency[1, setdiff(names(g_single$agency), "agency_id")]
  g_single$stops <- g_single$stops[1:5, ]
  g_single$routes <- g_single$routes[1, setdiff(names(g_single$routes), "agency_id")]
  g_single$trips <- g_single$trips[1, ]
  g_single$stop_times <- g_single$stop_times[1:2, ]
  g_single$calendar <- g_single$calendar[1, ]
  g_single$shapes <- g_single$shapes[1:2, ]
  g_single$attributions <- g_single$attributions[2, ]
  g_single$attributions$route_id <- "001"
  res_single <- suppressMessages(gtfs_validate_internal(g_single))
  expect_equal(nrow(res_single), 0, info = paste(res_single$table, res_single$message, collapse = "; "))

  # Seed errors in new spec tables and optional fields
  g <- make_spec_gtfs()
  g$pathways$pathway_mode <- c(9L, 7L)
  g$pathways$is_bidirectional <- c(2L, 1L)
  g$pathways$length[1] <- -1
  g$pathways$traversal_time[1] <- 0L
  g$pathways$min_width[1] <- 0
  g$pathways$stair_count[2] <- 0L
  g$pathways$from_stop_id[1] <- "0100" # station location_type = 1
  g$levels$level_index <- c("bad", "1")
  g$feed_info <- rbind(g$feed_info, g$feed_info)
  g$feed_info$feed_start_date <- c("bad-date", "20240101")
  g$attributions <- rbind(g$attributions, g$attributions[1, ])
  g$attributions$agency_id[1] <- "NO_AG"
  g$attributions$route_id[1] <- "001" # both agency_id and route_id set
  g$attributions$is_producer <- c(0L, 9L, 0L)
  g$attributions$is_operator <- 0L
  g$translations$table_name[1] <- "bad_table"
  g$translations$record_id[3] <- "X"   # feed_info must not have record_id
  g$translations$record_sub_id[2] <- "1" # routes must not have record_sub_id
  g$translations$record_id[4] <- "0100"  # field_value together with record_id
  g$trips$cars_allowed[1] <- 9L
  g$routes$route_sort_order[1] <- -1L
  g$transfers$from_route_id <- "NOROUTE"

  v <- suppressMessages(gtfs_validate_internal(g))
  has_msg <- function(tb, pat) any(v$table == tb & grepl(pat, v$message))

  expect_true(has_msg("pathways", "invalid pathway_mode"))
  expect_true(has_msg("pathways", "invalid is_bidirectional"))
  expect_true(has_msg("pathways", "exit gate"))
  expect_true(has_msg("pathways", "negative length"))
  expect_true(has_msg("pathways", "non-positive traversal_time"))
  expect_true(has_msg("pathways", "non-positive min_width"))
  expect_true(has_msg("pathways", "zero stair_count"))
  expect_true(has_msg("pathways", "location_type = 1"))
  expect_true(has_msg("levels", "non-numeric level_index"))
  expect_true(has_msg("feed_info", "invalid feed_start_date"))
  expect_true(has_msg("feed_info", "single row"))
  expect_true(has_msg("attributions", "duplicated attribution_id"))
  expect_true(has_msg("attributions", "agency_id value"))
  expect_true(has_msg("attributions", "more than one of"))
  expect_true(has_msg("attributions", "invalid is_operator|invalid is_producer"))
  expect_true(has_msg("attributions", "none of is_producer"))
  expect_true(has_msg("translations", "invalid table_name"))
  expect_true(has_msg("translations", "feed_info translation"))
  expect_true(has_msg("translations", "other than stop_times"))
  expect_true(has_msg("translations", "field_value together with record_id"))
  expect_true(has_msg("trips", "invalid cars_allowed"))
  expect_true(has_msg("routes", "negative route_sort_order"))
  expect_true(has_msg("transfers", "from_route_id value"))
})


test_that("gtfs_merge preserves new spec tables without leaking file_id and updates FKs", {
  g1 <- make_spec_gtfs()
  g2 <- make_spec_gtfs()

  # Give g2 distinct stops/agencies/shapes, same route_id/trip_id/service_id/pathway_id/level_id
  # so renumbering and disambiguation are exercised
  g2$agency$agency_id <- c("03", "04")
  g2$agency$agency_name <- c("Third Co", "Fourth Co")
  g2$stops$stop_id <- paste0("B", g2$stops$stop_id)
  g2$stops$parent_station <- ifelse(nzchar(g2$stops$parent_station), paste0("B", g2$stops$parent_station), "")
  g2$stop_times$stop_id <- paste0("B", g2$stop_times$stop_id)
  g2$routes$agency_id <- c("03", "04")
  g2$shapes$shape_id <- c("B01", "B01", "B02", "B02")
  g2$trips$shape_id <- c("B01", "B02")
  g2$transfers$from_stop_id <- paste0("B", g2$transfers$from_stop_id)
  g2$transfers$to_stop_id <- paste0("B", g2$transfers$to_stop_id)
  g2$pathways$from_stop_id <- paste0("B", g2$pathways$from_stop_id)
  g2$pathways$to_stop_id <- paste0("B", g2$pathways$to_stop_id)
  g2$levels$level_index <- c(0, 2.5) # level_id "02" conflicts with g1's 1.5
  g2$attributions$agency_id <- c("03", "")
  g2$translations$record_id <- c("B0100", "001", "", "")

  merged <- gtfs_merge(list(g1, g2), force = TRUE, quiet = TRUE)

  # No table may retain internal file_id
  for (nm in names(merged)) {
    expect_false("file_id" %in% names(merged[[nm]]), info = nm)
  }

  # feed_info was identical across both feeds so it collapsed cleanly to 1 row
  expect_equal(nrow(merged$feed_info), 1)

  # pathways, levels and attributions remain unique and valid
  expect_equal(anyDuplicated(merged$pathways$pathway_id), 0)
  expect_equal(anyDuplicated(merged$levels$level_id), 0)
  expect_equal(anyDuplicated(merged$attributions$attribution_id), 0)

  # Remapped route_ids and trip_ids in transfers, attributions, translations stay valid
  expect_true(all(merged$transfers$from_route_id %in% merged$routes$route_id))
  expect_true(all(merged$transfers$from_trip_id %in% merged$trips$trip_id))
  att_routes <- merged$attributions$route_id[nzchar(merged$attributions$route_id)]
  expect_true(all(att_routes %in% merged$routes$route_id))
  tr_routes <- merged$translations$record_id[merged$translations$table_name == "routes"]
  expect_true(all(tr_routes %in% merged$routes$route_id))

  v <- suppressMessages(gtfs_validate_internal(merged))
  # Expect 0 errors (and 0 warnings/notes)
  expect_equal(sum(v$severity == "Error"), 0, info = paste(v$table, v$message, collapse = "; "))
})


test_that("gtfs_merge(force = TRUE) preserves optional agency columns and works without agency_lang", {
  g1 <- make_spec_gtfs()
  g2 <- make_spec_gtfs()
  g2$agency$agency_name[1] <- "First Bus Revised"
  g1$agency$agency_lang <- NULL
  g2$agency$agency_lang <- NULL
  g2$stops$stop_id <- paste0("B", g2$stops$stop_id)
  g2$stops$parent_station <- ifelse(nzchar(g2$stops$parent_station), paste0("B", g2$stops$parent_station), "")
  g2$stop_times$stop_id <- paste0("B", g2$stop_times$stop_id)
  g2$shapes$shape_id <- c("B01", "B01", "B02", "B02")
  g2$trips$shape_id <- c("B01", "B02")
  g2$transfers <- NULL
  g2$pathways <- NULL
  g2$translations <- NULL

  merged <- suppressWarnings(gtfs_merge(list(g1, g2), force = TRUE, quiet = TRUE))
  expect_true("agency_phone" %in% names(merged$agency))
  expect_equal(merged$agency$agency_phone, c("0800123456", "0345000000"))
})


test_that("gtfs_clean, gtfs_clip, gtfs_compress, gtfs_split and gtfs_split_ids preserve spec tables cleanly", {
  gtfs <- make_spec_gtfs()

  # gtfs_clean keeps station/pathway nodes and validates clean
  cleaned <- suppressMessages(gtfs_clean(gtfs))
  expect_true(all(c("0100", "0103", "0104") %in% cleaned$stops$stop_id))
  expect_equal(nrow(cleaned$pathways), 2)
  v_clean <- suppressMessages(gtfs_validate_internal(cleaned))
  expect_equal(sum(v_clean$severity == "Error"), 0, info = paste(v_clean$table, v_clean$message, collapse = "; "))

  # gtfs_compress remaps parent_station, transfers, attributions, translations
  comp <- gtfs_compress(cleaned)
  expect_true(all(comp$stops$parent_station[!is.na(comp$stops$parent_station)] %in% comp$stops$stop_id))
  expect_true(all(comp$pathways$from_stop_id %in% comp$stops$stop_id))
  v_comp <- suppressMessages(gtfs_validate_internal(comp))
  expect_equal(sum(v_comp$severity == "Error"), 0, info = paste(v_comp$table, v_comp$message, collapse = "; "))

  # gtfs_clip around Central (53.795, -1.548) drops North/South and prunes FKs
  bounds <- sf::st_sf(geometry = sf::st_sfc(
    sf::st_buffer(sf::st_point(c(-1.548, 53.795)), 0.01), crs = 4326))
  clipped <- suppressMessages(gtfs_clip(cleaned, bounds))
  expect_equal(clipped$trips$trip_id, "0001")
  expect_true("0100" %in% clipped$stops$stop_id)
  v_clip <- suppressMessages(gtfs_validate_internal(clipped))
  expect_equal(sum(v_clip$severity == "Error"), 0, info = paste(v_clip$table, v_clip$message, collapse = "; "))

  # gtfs_split and gtfs_split_ids preserve and prune optional spec tables
  sp <- gtfs_split(cleaned, n_split = 2)
  expect_length(sp, 2)
  expect_true("feed_info" %in% names(sp[[1]]))
  expect_equal(sum(suppressMessages(gtfs_validate_internal(sp[[1]]))$severity == "Error"), 0)
  expect_equal(sum(suppressMessages(gtfs_validate_internal(sp[[2]]))$severity == "Error"), 0)

  sp_id <- gtfs_split_ids(cleaned, "0001")
  expect_true("feed_info" %in% names(sp_id$true))
  expect_equal(nrow(sp_id$true$transfers), 1)
  expect_equal(nrow(sp_id$false$transfers), 0)
  expect_equal(sum(suppressMessages(gtfs_validate_internal(sp_id$true))$severity == "Error"), 0)
  expect_equal(sum(suppressMessages(gtfs_validate_internal(sp_id$false))$severity == "Error"), 0)
})
