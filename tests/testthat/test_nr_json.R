# Tests for Network Rail JSON (JsonTimetableV1 / JsonScheduleV1) parsing
# and nr2gtfs() / importMCA() edge cases (Issue #84).

write_ndjson_file <- function(lines, gz = TRUE) {
  ext <- if (gz) ".json.gz" else ".json"
  path <- tempfile(fileext = ext)
  if (gz) {
    con <- gzfile(path, open = "wt")
    on.exit(close(con), add = TRUE)
    writeLines(lines, con)
  } else {
    writeLines(lines, path)
  }
  path
}

nr_json_fixture_lines <- function() {
  c(
    '{"JsonTimetableV1":{"classification":"public","timestamp":1772238661,"owner":"Network Rail","Sender":{"organisation":"Rockshore","application":"NTROD","component":"SCHEDULE"},"Metadata":{"type":"full","sequence":5031}}}',
    '{"TiplocV1":{"transaction_type":"Create","tiploc_code":"PADTON","nalco":"300000","stanox":"73000","crs_code":"PAD","description":"LONDON PADDINGTON","tps_description":"PADDINGTON"}}',
    '{"TiplocV1":{"transaction_type":"Create","tiploc_code":"RDNGSTN","nalco":"314900","stanox":"74223","crs_code":"RDG","description":"READING","tps_description":"READING"}}',
    '{"TiplocV1":{"transaction_type":"Create","tiploc_code":"DIDCOTP","nalco":"316100","stanox":"74401","crs_code":"DID","description":"DID","tps_description":"DIDCOT PARKWAY"}}',
    '{"TiplocV1":{"transaction_type":"Amend","tiploc_code":"OLDTIP","nalco":"000001","stanox":"00001","crs_code":null,"description":null,"tps_description":"OLD","new_tiploc":"NEWTIP"}}',
    '{"TiplocV1":{"transaction_type":"Delete","tiploc_code":"DELTIP","nalco":"000002","stanox":"00002","crs_code":null,"description":null,"tps_description":"DEL"}}',
    '{"JsonAssociationV1":{"transaction_type":"Create","main_train_uid":"C00006","assoc_train_uid":"C00008","assoc_start_date":"2026-01-05T00:00:00Z","assoc_end_date":"2026-01-30T00:00:00Z","assoc_days":"1111100","category":"NP","date_indicator":"S","location":"RDNGSTN","base_location_suffix":null,"assoc_location_suffix":null,"diagram_type":"T","CIF_stp_indicator":"P"}}',
    # Passenger schedule with LO, passing LI, set-down-only LI (D), pick-up-only LI (U), midnight public_departure "0000", and LT
    '{"JsonScheduleV1":{"CIF_bank_holiday_running":null,"CIF_stp_indicator":"P","CIF_train_uid":"C00006","applicable_timetable":"Y","atoc_code":"GW","new_schedule_segment":{"traction_class":"387","uic_code":""},"schedule_days_runs":"1111100","schedule_end_date":"2026-01-30","schedule_segment":{"signalling_id":"1C41","CIF_train_category":"XX","CIF_headcode":"6761","CIF_course_indicator":1,"CIF_train_service_code":"25370002","CIF_business_sector":"??","CIF_power_type":"EMU","CIF_timing_load":"387","CIF_speed":"110","CIF_operating_characteristics":null,"CIF_train_class":"S","CIF_sleepers":null,"CIF_reservations":"R","CIF_connection_indicator":null,"CIF_catering_code":null,"CIF_service_branding":"","schedule_location":[{"location_type":"LO","record_identity":"LO","tiploc_code":"PADTON","tiploc_instance":null,"departure":"2345","public_departure":"2345","platform":"11","line":"3","engineering_allowance":null,"pathing_allowance":null,"performance_allowance":null},{"location_type":"LI","record_identity":"LI","tiploc_code":"ACTONW","tiploc_instance":null,"departure":null,"public_departure":null,"platform":null,"line":"ML","engineering_allowance":null,"pathing_allowance":null,"performance_allowance":null,"arrival":null,"public_arrival":null,"pass":"2350H","path":"ML"},{"location_type":"LI","record_identity":"LI","tiploc_code":"SLOUGH","tiploc_instance":null,"departure":"2356H","public_departure":null,"platform":"2","line":null,"engineering_allowance":null,"pathing_allowance":null,"performance_allowance":null,"arrival":"2355H","public_arrival":"2356","pass":null,"path":null},{"location_type":"LI","record_identity":"LI","tiploc_code":"RDNGSTN","tiploc_instance":null,"departure":"0000","public_departure":"0000","platform":"9","line":"ML","engineering_allowance":null,"pathing_allowance":null,"performance_allowance":null,"arrival":"2358","public_arrival":null,"pass":null,"path":null},{"location_type":"LT","record_identity":"LT","tiploc_code":"DIDCOTP","tiploc_instance":null,"platform":"1","arrival":"0015","public_arrival":"0015","path":null}]},"schedule_start_date":"2026-01-05","train_status":"P","transaction_type":"Create"}}',
    # Single-day cancellation for C00006
    '{"JsonScheduleV1":{"CIF_bank_holiday_running":null,"CIF_stp_indicator":"C","CIF_train_uid":"C00006","schedule_days_runs":"0010000","schedule_end_date":"2026-01-14","schedule_segment":{"signalling_id":"    ","CIF_train_category":"","CIF_headcode":"","CIF_course_indicator":1,"CIF_train_service_code":"        ","CIF_business_sector":"??","CIF_power_type":null,"CIF_timing_load":null,"CIF_speed":null,"CIF_operating_characteristics":null,"CIF_train_class":null,"CIF_sleepers":null,"CIF_reservations":null,"CIF_connection_indicator":null,"CIF_catering_code":null,"CIF_service_branding":""},"schedule_start_date":"2026-01-14","train_status":" ","transaction_type":"Create"}}',
    # Freight schedule (must be excluded when public_only = TRUE)
    '{"JsonScheduleV1":{"CIF_bank_holiday_running":null,"CIF_stp_indicator":"P","CIF_train_uid":"H37502","applicable_timetable":"N","atoc_code":"ZZ","new_schedule_segment":{"traction_class":"","uic_code":""},"schedule_days_runs":"1111100","schedule_end_date":"2026-01-30","schedule_segment":{"signalling_id":"0C51","CIF_train_category":"ZZ","CIF_headcode":"","CIF_course_indicator":1,"CIF_train_service_code":"54606066","CIF_business_sector":"??","CIF_power_type":"D","CIF_timing_load":null,"CIF_speed":"075","CIF_operating_characteristics":null,"CIF_train_class":null,"CIF_sleepers":null,"CIF_reservations":null,"CIF_connection_indicator":null,"CIF_catering_code":null,"CIF_service_branding":"","schedule_location":[{"location_type":"LO","record_identity":"LO","tiploc_code":"WENTLOG","departure":"0732","public_departure":null},{"location_type":"LT","record_identity":"LT","tiploc_code":"STKGFHH","arrival":"0842","public_arrival":null}]},"schedule_start_date":"2026-01-05","train_status":"F","transaction_type":"Create"}}',
    # Empty Coaching Stock (train_status = "P", CIF_train_category = "EE", no public calls)
    '{"JsonScheduleV1":{"CIF_bank_holiday_running":null,"CIF_stp_indicator":"P","CIF_train_uid":"E00001","applicable_timetable":"N","atoc_code":"GW","new_schedule_segment":{"traction_class":"","uic_code":""},"schedule_days_runs":"1111100","schedule_end_date":"2026-01-30","schedule_segment":{"signalling_id":"5C41","CIF_train_category":"EE","CIF_headcode":"","CIF_course_indicator":1,"CIF_train_service_code":"25370002","CIF_business_sector":"??","CIF_power_type":"EMU","CIF_timing_load":"387","CIF_speed":"100","CIF_operating_characteristics":null,"CIF_train_class":null,"CIF_sleepers":null,"CIF_reservations":null,"CIF_connection_indicator":null,"CIF_catering_code":null,"CIF_service_branding":"","schedule_location":[{"location_type":"LO","record_identity":"LO","tiploc_code":"PADTON","departure":"0600","public_departure":null},{"location_type":"LT","record_identity":"LT","tiploc_code":"RDNGSTN","arrival":"0630","public_arrival":null}]},"schedule_start_date":"2026-01-05","train_status":"P","transaction_type":"Create"}}',
    '{"EOF":true}'
  )
}

nr_json_stops_df <- function() {
  data.frame(
    stop_id = c("PADTON", "ACTONW", "SLOUGH", "RDNGSTN", "DIDCOTP", "WENTLOG", "STKGFHH"),
    stop_code = c("PAD", "AML", "SLO", "RDG", "DID", NA, NA),
    stop_name = c("London Paddington", "Acton West", "Slough", "Reading",
                  "Didcot Parkway", "Wentloog", "Stoke Gifford"),
    stop_lat = c(51.5154, 51.5169, 51.5117, 51.4586, 51.6119, 51.5110, 51.5150),
    stop_lon = c(-0.1755, -0.2676, -0.5916, -0.9718, -1.2435, -3.0950, -2.5430),
    stringsAsFactors = FALSE
  )
}

nr_json_agency_df <- function() {
  data.frame(
    agency_id = c("GW", "ZZ"),
    agency_name = c("Great Western Railway", "Freight"),
    agency_url = c("https://www.gwr.com", "https://example.com"),
    agency_timezone = c("Europe/London", "Europe/London"),
    agency_lang = c("en", "en"),
    stringsAsFactors = FALSE
  )
}

test_that("importMCA parses Network Rail JSON (toc-full.gz format) cleanly (#84)", {
  json_gz <- write_ndjson_file(nr_json_fixture_lines(), gz = TRUE)
  on.exit(unlink(json_gz), add = TRUE)

  mca <- importMCA(json_gz, silent = TRUE, full_import = TRUE, public_only = TRUE)

  expect_named(mca, c("stop_times", "schedule", "TI", "TA", "TD", "AA", "CR"))
  expect_equal(as.character(mca$schedule$`Train UID`), c("C00006", "C00006"))
  expect_setequal(as.character(mca$schedule$`STP indicator`), c("P", "C"))
  expect_false("H37502" %in% mca$schedule$`Train UID`)
  expect_false("E00001" %in% mca$schedule$`Train UID`)

  expect_equal(mca$stop_times$Location, c("PADTON", "SLOUGH", "RDNGSTN", "DIDCOTP"))
  expect_equal(mca$stop_times$Activity, c("TB", "D", "U", "TF"))
  expect_equal(mca$stop_times$stop_sequence, 1:4)
  # Public times used; "0000" preserved as "000000" (valid midnight departure)
  expect_equal(mca$stop_times$`Arrival Time`, c(NA_character_, "235600", "235800", "001500"))
  expect_equal(mca$stop_times$`Departure Time`, c("234500", "235630", "000000", NA_character_))

  expect_equal(nrow(mca$TI), 3L)
  expect_equal(mca$TI$`CRS Code`, c("PAD", "RDG", "DID"))
  expect_equal(nrow(mca$TA), 1L)
  expect_equal(mca$TA$`New TIPLOC`, "NEWTIP")
  expect_equal(nrow(mca$TD), 1L)
  expect_equal(mca$TD$`TIPLOC code`, "DELTIP")
  expect_equal(nrow(mca$AA), 1L)
  expect_equal(mca$AA$`Assoc Start date`, as.Date("2026-01-05"))
})

test_that("importMCA respects working_timetable and public_only = FALSE on JSON (#84)", {
  json_path <- write_ndjson_file(nr_json_fixture_lines(), gz = FALSE)
  on.exit(unlink(json_path), add = TRUE)

  mca_wtt <- importMCA(
    json_path,
    silent = TRUE,
    working_timetable = TRUE,
    public_only = FALSE
  )

  expect_true(all(c("C00006", "H37502", "E00001") %in% mca_wtt$schedule$`Train UID`))
  c6 <- mca_wtt$stop_times[mca_wtt$stop_times$schedule == mca_wtt$schedule$rowID[mca_wtt$schedule$`Train UID` == "C00006" & mca_wtt$schedule$`STP indicator` == "P"], ]
  expect_equal(c6$Location, c("PADTON", "ACTONW", "SLOUGH", "RDNGSTN", "DIDCOTP"))
  # Passing point ACTONW gets half-minute pass time 235030
  expect_equal(c6$`Arrival Time`[2], "235030")
  expect_equal(c6$`Departure Time`[2], "235030")
  # WTT arrival at SLOUGH is 2355H -> 235530 instead of public 235600
  expect_equal(c6$`Arrival Time`[3], "235530")
})

test_that("nr2gtfs converts Network Rail JSON .gz end-to-end (#84)", {
  json_gz <- write_ndjson_file(nr_json_fixture_lines(), gz = TRUE)
  on.exit(unlink(json_gz), add = TRUE)

  gtfs <- suppressWarnings(
    nr2gtfs(
      path_in = json_gz,
      silent = TRUE,
      ncores = 1,
      locations = nr_json_stops_df(),
      agency = nr_json_agency_df(),
      shapes = FALSE
    )
  )

  expect_type(gtfs, "list")
  expect_equal(nrow(gtfs$trips), 1L)
  expect_equal(nrow(gtfs$calendar), 1L)
  expect_equal(nrow(gtfs$calendar_dates), 1L)
  expect_equal(gtfs$calendar_dates$date, 20260114L)
  expect_equal(gtfs$calendar_dates$exception_type, 2)

  expect_equal(gtfs$stop_times$stop_id, c("PADTON", "SLOUGH", "RDNGSTN", "DIDCOTP"))
  expect_equal(gtfs$stop_times$pickup_type, c(0L, 1L, 0L, 1L))
  expect_equal(gtfs$stop_times$drop_off_type, c(1L, 0L, 1L, 0L))
  # Midnight rollover past 23:45:00 origin departure
  expect_equal(gtfs$stop_times$departure_time, c("23:45:00", "23:56:30", "24:00:00", "24:15:00"))
  expect_equal(gtfs$stop_times$arrival_time, c("23:45:00", "23:56:00", "23:58:00", "24:15:00"))
})

test_that("nr2gtfs handles mixed public and non-public overlays for the same UID (#84)", {
  lines <- c(
    '{"JsonTimetableV1":{"classification":"public","timestamp":1772238661,"owner":"Network Rail"}}',
    # UID M10001: base P has NO public stops; overlay O has public stops
    '{"JsonScheduleV1":{"CIF_stp_indicator":"P","CIF_train_uid":"M10001","atoc_code":"GW","schedule_days_runs":"0000001","schedule_start_date":"2026-01-04","schedule_end_date":"2026-01-25","train_status":"P","transaction_type":"Create","schedule_segment":{"signalling_id":"1Z01","CIF_train_category":"XU","CIF_power_type":"EMU","schedule_location":[{"location_type":"LO","tiploc_code":"PADTON","departure":"0900","public_departure":null},{"location_type":"LT","tiploc_code":"RDNGSTN","arrival":"0930","public_arrival":null}]}}}',
    '{"JsonScheduleV1":{"CIF_stp_indicator":"O","CIF_train_uid":"M10001","atoc_code":"GW","schedule_days_runs":"0000001","schedule_start_date":"2026-01-11","schedule_end_date":"2026-01-11","train_status":"P","transaction_type":"Create","schedule_segment":{"signalling_id":"1Z01","CIF_train_category":"XZ","CIF_power_type":"EMU","schedule_location":[{"location_type":"LO","tiploc_code":"PADTON","departure":"0900","public_departure":"0900"},{"location_type":"LT","tiploc_code":"RDNGSTN","arrival":"0930","public_arrival":"0930"}]}}}',
    # UID M10002: base P has public stops; overlay O on 2026-01-11 runs as ECS (0 public stops)
    '{"JsonScheduleV1":{"CIF_stp_indicator":"P","CIF_train_uid":"M10002","atoc_code":"GW","schedule_days_runs":"0000001","schedule_start_date":"2026-01-04","schedule_end_date":"2026-01-25","train_status":"P","transaction_type":"Create","schedule_segment":{"signalling_id":"1Z02","CIF_train_category":"OO","CIF_power_type":"EMU","schedule_location":[{"location_type":"LO","tiploc_code":"PADTON","departure":"1000","public_departure":"1000"},{"location_type":"LT","tiploc_code":"RDNGSTN","arrival":"1030","public_arrival":"1030"}]}}}',
    '{"JsonScheduleV1":{"CIF_stp_indicator":"O","CIF_train_uid":"M10002","atoc_code":"GW","schedule_days_runs":"0000001","schedule_start_date":"2026-01-11","schedule_end_date":"2026-01-11","train_status":"P","transaction_type":"Create","schedule_segment":{"signalling_id":"5Z02","CIF_train_category":"EE","CIF_power_type":"EMU","schedule_location":[{"location_type":"LO","tiploc_code":"PADTON","departure":"1000","public_departure":null},{"location_type":"LT","tiploc_code":"RDNGSTN","arrival":"1030","public_arrival":null}]}}}',
    '{"EOF":true}'
  )
  json_gz <- write_ndjson_file(lines, gz = TRUE)
  on.exit(unlink(json_gz), add = TRUE)

  gtfs <- suppressWarnings(
    nr2gtfs(
      path_in = json_gz,
      silent = TRUE,
      ncores = 1,
      locations = nr_json_stops_df(),
      agency = nr_json_agency_df(),
      shapes = FALSE
    )
  )

  # Every trip must have stop_times and valid route_long_name (no "Train NA")
  expect_false(anyNA(gtfs$routes$route_long_name))
  expect_false(any(grepl("NA", gtfs$routes$route_long_name)))
  expect_true(all(gtfs$trips$trip_id %in% gtfs$stop_times$trip_id))

  # M10001 only runs on 2026-01-11 (the public O overlay)
  m1_cal <- gtfs$calendar[grepl("^M10001", gtfs$calendar$service_id), ]
  expect_equal(nrow(m1_cal), 1L)
  expect_equal(m1_cal$start_date, 20260111L)
  expect_equal(m1_cal$end_date, 20260111L)

  # M10002 runs before and after 2026-01-11, not on 2026-01-11
  m2_cal <- gtfs$calendar[grepl("^M10002", gtfs$calendar$service_id), ]
  expect_equal(nrow(m2_cal), 2L)
  expect_false(any(m2_cal$start_date <= 20260111L &
                     m2_cal$end_date >= 20260111L))
})

test_that("importMCA supports explicit activity fields in JSON and shuttles without LI in CIF", {
  # JSON with explicit 12-char CIF activity string
  json_lines <- c(
    '{"JsonScheduleV1":{"CIF_stp_indicator":"P","CIF_train_uid":"A10001","atoc_code":"GW","schedule_days_runs":"1111100","schedule_start_date":"2026-01-05","schedule_end_date":"2026-01-30","train_status":"P","transaction_type":"Create","schedule_segment":{"signalling_id":"1A01","CIF_train_category":"OO","schedule_location":[{"location_type":"LO","tiploc_code":"PADTON","departure":"0800","public_departure":"0800","activity":"TB          "},{"location_type":"LI","tiploc_code":"SLOUGH","arrival":"0815","departure":"0816","public_arrival":"0815","public_departure":"0816","activity":"R           "},{"location_type":"LT","tiploc_code":"RDNGSTN","arrival":"0830","public_arrival":"0830","activity":"TF          "}]}}}'
  )
  json_path <- write_ndjson_file(json_lines, gz = FALSE)
  on.exit(unlink(json_path), add = TRUE)

  mca_json <- importMCA(json_path, silent = TRUE, public_only = TRUE)
  expect_equal(mca_json$stop_times$Activity, c("TB", "R", "TF"))

  # Fixed-width CIF shuttle with LO and LT only (no LI records)
  pad80 <- function(x) sprintf("%-80s", x)
  cif_path <- tempfile(fileext = ".mca")
  on.exit(unlink(cif_path), add = TRUE)
  writeLines(pad80(c(
    "HDTPS.UDFROC1.PD2605222205261200DFROC1       FA260523261212",
    "BSNP555552605232612121111100 POO1A01    123456789 DMU    100                   P",
    "BX         GWY",
    "LOPADTON  0700 07001  ML     TB",
    "LTRDNGSTN 0730 07303     TF",
    "ZZ"
  )), cif_path)

  mca_cif <- importMCA(cif_path, silent = TRUE, public_only = TRUE)
  expect_equal(mca_cif$stop_times$Location, c("PADTON", "RDNGSTN"))
  expect_equal(mca_cif$stop_times$Activity, c("TB", "TF"))
})

test_that("importMCA and nr2gtfs fail informatively on empty, zip, or non-schedule JSON inputs", {
  empty_file <- tempfile(fileext = ".gz")
  con <- gzfile(empty_file, open = "wt")
  writeLines(character(0), con)
  close(con)
  on.exit(unlink(empty_file), add = TRUE)
  expect_error(importMCA(empty_file), "No records found")

  bad_json <- write_ndjson_file('{"TiplocV1":{"tiploc_code":"PADTON"}}', gz = TRUE)
  on.exit(unlink(bad_json), add = TRUE)
  expect_error(importMCA(bad_json), "no JsonScheduleV1 records found")

  fake_zip <- tempfile(fileext = ".zip")
  writeLines("dummy", fake_zip)
  on.exit(unlink(fake_zip), add = TRUE)
  expect_error(
    nr2gtfs(fake_zip, locations = nr_json_stops_df(), agency = nr_json_agency_df()),
    "atoc2gtfs"
  )
})
