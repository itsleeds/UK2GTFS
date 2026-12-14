# Offline unit tests for Northern Ireland support (UK2GTFS#10)

ni_file_url <- function(path) {
  p <- normalizePath(path, winslash = "/", mustWork = TRUE)
  if (substr(p, 1, 1) == "/") paste0("file://", p) else paste0("file:///", p)
}

ni_geojson_fixture <- function() {
  path <- tempfile(fileext = ".geojson")
  writeLines(c(
    '{',
    '  "type": "FeatureCollection",',
    '  "features": [',
    '    {',
    '      "type": "Feature",',
    '      "properties": {',
    '        "AtcoCode": "700000000001",',
    '        "CommonName": "Queens Square",',
    '        "Longitude": "-5.92275262",',
    '        "Latitude": "54.60106657"',
    '      },',
    '      "geometry": {"type": "Point", "coordinates": [-5.92275262, 54.60106657]}',
    '    },',
    '    {',
    '      "type": "Feature",',
    '      "properties": {',
    '        "AtcoCode": "700000000002",',
    '        "CommonName": "Geometry Only Stop"',
    '      },',
    '      "geometry": {"type": "Point", "coordinates": [-5.9301234, 54.5971234]}',
    '    },',
    '    {',
    '      "type": "Feature",',
    '      "properties": {',
    '        "AtcoCode": "700000000003",',
    '        "CommonName": "Irish Grid Stop",',
    '        "Easting": "333444",',
    '        "Northing": "373777"',
    '      },',
    '      "geometry": null',
    '    }',
    '  ]',
    '}'
  ), path)
  path
}

ni_csv_fixture <- function() {
  path <- tempfile(fileext = ".csv")
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  lines <- c(
    "LocationID,PTI_REF_GIS,Latitude,Longitude,Easting,Northing,Stop_Name",
    "1,700000000001,54.60106657,-5.92275262,334233,374508,Queens Square",
    "2,7E+11,54.55282813,-6.04523053,326529,368926,Corrupted Scientific ID",
    "3,700000000004,,,333444,373777,Belfast Europa"
  )
  writeBin(charToRaw(paste0(paste(lines, collapse = "\n"), "\n")), con)
  # Also append a Windows-1252 smart quote (0x92) stop name
  row4 <- c(
    charToRaw("4,700000000005,54.5884,-5.9330,333670,373093,Queen"),
    as.raw(0x92),
    charToRaw("s University\n")
  )
  writeBin(row4, con)
  path
}

ni_ics_write <- function(events) {
  path <- tempfile(fileext = ".ics")
  body <- vapply(seq_along(events), function(i) {
    ev <- events[[i]]
    paste(
      "BEGIN:VEVENT",
      paste0("DTEND;VALUE=DATE:", ev$end),
      paste0("DTSTART;VALUE=DATE:", ev$start),
      paste0("SUMMARY:", ev$summary),
      paste0("UID:ni-test-", i),
      "SEQUENCE:0",
      "DTSTAMP:20260101T000000Z",
      "END:VEVENT",
      sep = "\n"
    )
  }, character(1))
  writeLines(c("BEGIN:VCALENDAR", "VERSION:2.0", body, "END:VCALENDAR"), path)
  path
}

ni_txc_fixture <- function() {
  path <- tempfile(fileext = ".xml")
  xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<TransXChange xmlns="http://www.transxchange.org.uk/" ',
    'CreationDateTime="2026-01-01T00:00:00" ',
    'ModificationDateTime="2026-01-01T00:00:00" SchemaVersion="2.4">',
    '<StopPoints>',
    '<StopPoint CreationDateTime="2026-01-01T00:00:00">',
    '<AtcoCode>700000000001</AtcoCode>',
    '<Descriptor><CommonName>Queens Square</CommonName></Descriptor>',
    '<Place><Location><Longitude>-5.922753</Longitude><Latitude>54.601067</Latitude></Location></Place>',
    '<StopClassification><StopType>BCT</StopType></StopClassification>',
    '</StopPoint>',
    '<StopPoint CreationDateTime="2026-01-01T00:00:00">',
    '<AtcoCode>700000000099</AtcoCode>',
    '<Descriptor><CommonName>Grand Central Stand 1</CommonName></Descriptor>',
    '<Place><Location><GridType>IrishOS</GridType><Easting>333444</Easting><Northing>373777</Northing></Location></Place>',
    '<StopClassification><StopType>BCT</StopType></StopClassification>',
    '</StopPoint>',
    '</StopPoints>',
    '<JourneyPatternSections>',
    '<JourneyPatternSection id="JPS1">',
    '<JourneyPatternTimingLink id="JPTL1">',
    '<From><StopPointRef>700000000001</StopPointRef><TimingStatus>PTP</TimingStatus></From>',
    '<To><StopPointRef>700000000099</StopPointRef><TimingStatus>PTP</TimingStatus></To>',
    '<RouteLinkRef>RL1</RouteLinkRef><RunTime>PT10M</RunTime>',
    '</JourneyPatternTimingLink>',
    '</JourneyPatternSection>',
    '</JourneyPatternSections>',
    '<Operators>',
    '<Operator id="OId_ULB">',
    '<OperatorCode>ULB</OperatorCode>',
    '<OperatorShortName>Ulsterbus</OperatorShortName>',
    '<TradingName>Ulsterbus</TradingName>',
    '</Operator>',
    '</Operators>',
    '<Services>',
    '<Service>',
    '<ServiceCode>NI_1A</ServiceCode>',
    '<Lines><Line id="L1"><LineName>1A</LineName></Line></Lines>',
    '<OperatingPeriod><StartDate>2026-01-05</StartDate><EndDate>2026-12-20</EndDate></OperatingPeriod>',
    '<OperatingProfile><RegularDayType><DaysOfWeek><MondayToFriday/></DaysOfWeek></RegularDayType>',
    '<BankHolidayOperation><DaysOfNonOperation><AllBankHolidays/></DaysOfNonOperation></BankHolidayOperation>',
    '</OperatingProfile>',
    '<RegisteredOperatorRef>OId_ULB</RegisteredOperatorRef>',
    '<StopRequirements><NoNewStopsRequired/></StopRequirements>',
    '<Mode>bus</Mode><PublicUse>true</PublicUse>',
    '<StandardService><Origin>Queens Square</Origin><Destination>Grand Central</Destination>',
    '<JourneyPattern id="JP1"><Direction>outbound</Direction>',
    '<JourneyPatternSectionRefs>JPS1</JourneyPatternSectionRefs></JourneyPattern>',
    '</StandardService>',
    '</Service>',
    '<Service>',
    '<ServiceCode>NI_2B</ServiceCode>',
    '<Lines><Line id="L2"><LineName>2B</LineName></Line></Lines>',
    '<OperatingPeriod><StartDate>2026-01-05</StartDate><EndDate>2026-12-20</EndDate></OperatingPeriod>',
    '<OperatingProfile><RegularDayType><DaysOfWeek><Saturday/></DaysOfWeek></RegularDayType></OperatingProfile>',
    '<RegisteredOperatorRef>OId_ULB</RegisteredOperatorRef>',
    '<StopRequirements><NoNewStopsRequired/></StopRequirements>',
    '<Mode>bus</Mode><PublicUse>true</PublicUse>',
    '<StandardService><Origin>Queens Square</Origin><Destination>Grand Central</Destination>',
    '<JourneyPattern id="JP2"><Direction>outbound</Direction>',
    '<JourneyPatternSectionRefs>JPS1</JourneyPatternSectionRefs></JourneyPattern>',
    '</StandardService>',
    '</Service>',
    '</Services>',
    '<VehicleJourneys>',
    '<VehicleJourney><VehicleJourneyCode>VJ1</VehicleJourneyCode>',
    '<ServiceRef>NI_1A</ServiceRef><LineRef>L1</LineRef>',
    '<JourneyPatternRef>JP1</JourneyPatternRef><DepartureTime>08:00:00</DepartureTime></VehicleJourney>',
    '<VehicleJourney><VehicleJourneyCode>VJ2</VehicleJourneyCode>',
    '<ServiceRef>NI_2B</ServiceRef><LineRef>L2</LineRef>',
    '<JourneyPatternRef>JP2</JourneyPatternRef><DepartureTime>09:00:00</DepartureTime></VehicleJourney>',
    '</VehicleJourneys>',
    '</TransXChange>'
  )
  writeLines(xml, path)
  path
}


test_that("get_ni_stops parses GeoJSON, geometry fallback, Irish Grid, and extras", {
  gj <- ni_geojson_fixture()
  on.exit(unlink(gj), add = TRUE)

  extra <- data.frame(
    stop_id = c("700000000001", "700000000010"),
    stop_code = c("", "ex10"),
    stop_name = c("Duplicate", "Extra NI Stop"),
    stop_lon = c("-5.9", "-6.1"),
    stop_lat = c("54.6", "54.5"),
    stringsAsFactors = FALSE
  )

  stops <- get_ni_stops(url = ni_file_url(gj), naptan_extra = extra)
  expect_named(stops, c("stop_id", "stop_code", "stop_name", "stop_lon", "stop_lat"))
  expect_equal(nrow(stops), 4L)
  expect_setequal(stops$stop_id,
                  c("700000000001", "700000000002", "700000000003", "700000000010"))
  expect_type(stops$stop_lon, "double")
  expect_type(stops$stop_lat, "double")

  s2 <- stops[stops$stop_id == "700000000002", ]
  expect_equal(s2$stop_lon, -5.930123)
  expect_equal(s2$stop_lat, 54.597123)

  # Irish Grid (333444, 373777) -> Belfast Europa (~ -5.936, 54.595)
  s3 <- stops[stops$stop_id == "700000000003", ]
  expect_equal(s3$stop_lon, -5.936183, tolerance = 1e-4)
  expect_equal(s3$stop_lat, 54.594614, tolerance = 1e-4)

  # Duplicate stop_id from naptan_extra was not overwritten
  expect_equal(stops$stop_name[stops$stop_id == "700000000001"], "Queens Square")
})


test_that("get_ni_stops parses CSV, handles Windows-1252, drops 7E+11, and projects Irish Grid", {
  csv_p <- ni_csv_fixture()
  on.exit(unlink(csv_p), add = TRUE)

  stops <- get_ni_stops(url = csv_p)
  expect_equal(nrow(stops), 3L)
  expect_setequal(stops$stop_id, c("700000000001", "700000000004", "700000000005"))

  s4 <- stops[stops$stop_id == "700000000004", ]
  expect_equal(s4$stop_lon, -5.936183, tolerance = 1e-4)
  expect_equal(s4$stop_lat, 54.594614, tolerance = 1e-4)

  s5 <- stops[stops$stop_id == "700000000005", ]
  expect_true(validUTF8(s5$stop_name))
  expect_match(s5$stop_name, "Queen\u2019s University")
})


test_that("get_ni_stops handles HTTP errors gracefully via httr2", {
  testthat::local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) {
      httr2::response(status_code = 404L, url = req$url)
    },
    .package = "httr2"
  )

  expect_message(
    res <- get_ni_stops(url = "https://example.invalid/stops.geojson", timeout = 5),
    "Unable to download Northern Ireland stops"
  )
  expect_null(res)
})


test_that("get_bank_holidays supports Northern Ireland holidays", {
  ew <- ni_ics_write(list(
    list(start = "20260101", end = "20260102", summary = "New Year\u2019s Day"),
    list(start = "20260831", end = "20260901", summary = "Summer bank holiday")
  ))
  sc <- ni_ics_write(list(
    list(start = "20260101", end = "20260102", summary = "New Year\u2019s Day"),
    list(start = "20260803", end = "20260804", summary = "Summer bank holiday")
  ))
  ni <- ni_ics_write(list(
    list(start = "20260101", end = "20260102", summary = "New Year\u2019s Day"),
    list(start = "20260317", end = "20260318", summary = "St Patrick\u2019s Day"),
    list(start = "20260713", end = "20260714", summary = "Battle of the Boyne (Orangemen\u2019s Day) (substitute day)"),
    list(start = "20260831", end = "20260901", summary = "Summer bank holiday")
  ))
  on.exit(unlink(c(ew, sc, ni)), add = TRUE)

  cal <- get_bank_holidays(url_ew = ni_file_url(ew),
                           url_scot = ni_file_url(sc),
                           url_ni = ni_file_url(ni))
  expect_true("NorthernIreland" %in% names(cal))
  expect_equal(cal$name[cal$date == as.Date("2026-03-17")], "StPatricksDay")
  expect_equal(cal$name[cal$date == as.Date("2026-07-13")], "BattleOfTheBoyneHoliday")
  expect_false(cal$EnglandWales[cal$date == as.Date("2026-03-17")])
  expect_true(cal$NorthernIreland[cal$date == as.Date("2026-03-17")])
})


test_that("transxchange2gtfs converts NI multi-service TXC with NI stops, IrishOS, and NI bank holidays", {
  xml_p <- ni_txc_fixture()
  gj_p <- ni_geojson_fixture()
  on.exit(unlink(c(xml_p, gj_p)), add = TRUE)

  ni_stops <- get_ni_stops(gj_p)
  cal <- data.frame(
    name = c("NewYearsDay", "StPatricksDay", "BattleOfTheBoyneHoliday",
             "LateSummerBankHolidayNotScotland"),
    date = as.Date(c("2026-01-01", "2026-03-17", "2026-07-13", "2026-08-31")),
    EnglandWales = c(TRUE, FALSE, FALSE, TRUE),
    Scotland = c(TRUE, FALSE, FALSE, FALSE),
    NorthernIreland = c(TRUE, TRUE, TRUE, TRUE),
    stringsAsFactors = FALSE
  )

  expect_message(
    gtfs <- transxchange2gtfs(xml_p, cal = cal, naptan = ni_stops,
                              force_merge = TRUE, try_mode = FALSE),
    "Using Northern Ireland Bank Holidays"
  )

  expect_equal(nrow(gtfs$routes), 2L)
  expect_equal(sort(as.character(gtfs$routes$route_short_name)), c("1A", "2B"))
  expect_equal(as.character(gtfs$agency$agency_id), "ULB")
  expect_equal(as.character(gtfs$agency$agency_name), "Ulsterbus")

  # Stop 700000000001 came from ni_stops; 700000000099 fell back to IrishOS in TXC
  lr <- attr(gtfs, "stop_location_report")
  expect_equal(lr$source[lr$stop_id == "700000000001"], "naptan")
  expect_equal(lr$source[lr$stop_id == "700000000099"], "txc")
  s99 <- gtfs$stops[gtfs$stops$stop_id == "700000000099", ]
  expect_equal(s99$stop_lon, -5.936183, tolerance = 1e-4)
  expect_equal(s99$stop_lat, 54.594614, tolerance = 1e-4)

  # NI bank holidays (Mar 17 & Jul 13) excluded for service NI_1A
  cd <- gtfs$calendar_dates
  expect_true("20260317" %in% cd$date)
  expect_true("20260713" %in% cd$date)
  expect_true(all(cd$exception_type == 2))

  val <- suppressMessages(gtfs_validate_internal(gtfs))
  expect_equal(sum(val$severity %in% c("Error", "Warning")), 0L)

  # Works with naptan = NULL under default stop_locations = "naptan_fill"
  gtfs_no_nap <- suppressMessages(
    transxchange2gtfs(xml_p, cal = cal, naptan = NULL,
                      force_merge = TRUE, try_mode = FALSE)
  )
  expect_equal(nrow(gtfs_no_nap$stops), 2L)
  expect_false(anyNA(gtfs_no_nap$stops$stop_lon))

  # Disabling northern_ireland falls back to EnglandWales (no Mar 17 / Jul 13)
  gtfs_ew <- suppressMessages(
    transxchange2gtfs(xml_p, cal = cal, naptan = ni_stops,
                      northern_ireland = "no",
                      force_merge = TRUE, try_mode = FALSE)
  )
  expect_false("20260317" %in% gtfs_ew$calendar_dates$date)
  expect_false("20260713" %in% gtfs_ew$calendar_dates$date)
})
