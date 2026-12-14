# TNDS contains vehicle journeys whose <BankHolidayOperation> names the same
# holiday in both <DaysOfOperation> and <DaysOfNonOperation> - TfL's night
# buses do it for the late summer bank holiday. Left alone that produces two
# calendar_dates rows for one service_id + date, one adding the date and one
# cancelling it, which breaks the GTFS primary key. TransXChange gives
# non-operation precedence, so the cancellation must be the row that survives.
#
# The document is built here rather than downloaded because the assertion is
# about a specific contradiction in a specific journey.

txc_bank_holiday_file <- function(operate = "LateSummerBankHolidayNotScotland",
                                  no_operate = "LateSummerBankHolidayNotScotland") {
  bh <- paste0(
    '<BankHolidayOperation>',
    if (!is.null(operate)) {
      paste0('<DaysOfOperation><', operate, '/></DaysOfOperation>')
    } else "",
    if (!is.null(no_operate)) {
      paste0('<DaysOfNonOperation><', no_operate, '/></DaysOfNonOperation>')
    } else "",
    '</BankHolidayOperation>')

  stops <- c("0100BRP90310", "0100BRP90311")
  paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<TransXChange xmlns="http://www.transxchange.org.uk/" ',
    'CreationDateTime="2026-01-01T00:00:00" ',
    'ModificationDateTime="2026-01-01T00:00:00" SchemaVersion="2.4">',
    '<StopPoints>',
    paste0('<AnnotatedStopPointRef><StopPointRef>', stops,
           '</StopPointRef><CommonName>Stop ', seq_along(stops),
           '</CommonName></AnnotatedStopPointRef>', collapse = ''),
    '</StopPoints>',
    '<JourneyPatternSections>',
    '<JourneyPatternSection id="JPS1">',
    '<JourneyPatternTimingLink id="JPTL1">',
    '<From><StopPointRef>', stops[1], '</StopPointRef>',
    '<TimingStatus>PTP</TimingStatus></From>',
    '<To><StopPointRef>', stops[2], '</StopPointRef>',
    '<TimingStatus>PTP</TimingStatus></To>',
    '<RouteLinkRef>RL1</RouteLinkRef><RunTime>PT10M</RunTime>',
    '</JourneyPatternTimingLink></JourneyPatternSection>',
    '</JourneyPatternSections>',
    '<Operators><Operator id="O1">',
    '<NationalOperatorCode>TSTO</NationalOperatorCode>',
    '<OperatorCode>TSTO</OperatorCode>',
    '<OperatorShortName>Test Buses</OperatorShortName>',
    '</Operator></Operators>',
    '<Services><Service>',
    '<ServiceCode>AAA</ServiceCode>',
    '<Lines><Line id="SL_AAA"><LineName>AAA</LineName></Line></Lines>',
    # spans the 2026 late summer bank holiday
    '<OperatingPeriod><StartDate>2026-01-05</StartDate>',
    '<EndDate>2026-12-20</EndDate></OperatingPeriod>',
    '<OperatingProfile><RegularDayType><DaysOfWeek><Monday/>',
    '</DaysOfWeek></RegularDayType></OperatingProfile>',
    '<RegisteredOperatorRef>O1</RegisteredOperatorRef>',
    '<StopRequirements><NoNewStopsRequired/></StopRequirements>',
    '<Mode>bus</Mode><PublicUse>true</PublicUse>',
    '<StandardService><Origin>Stop 1</Origin><Destination>Stop 2</Destination>',
    '<JourneyPattern id="JP1">',
    '<DestinationDisplay>Stop 2</DestinationDisplay>',
    '<Direction>outbound</Direction>',
    '<JourneyPatternSectionRefs>JPS1</JourneyPatternSectionRefs>',
    '</JourneyPattern></StandardService>',
    '</Service></Services>',
    '<VehicleJourneys><VehicleJourney>',
    '<PrivateCode>VJ1</PrivateCode>',
    '<VehicleJourneyCode>VJ1</VehicleJourneyCode>',
    '<ServiceRef>AAA</ServiceRef><LineRef>SL_AAA</LineRef>',
    '<JourneyPatternRef>JP1</JourneyPatternRef>',
    '<OperatingProfile><RegularDayType><DaysOfWeek><Monday/>',
    '</DaysOfWeek></RegularDayType>', bh, '</OperatingProfile>',
    '<DepartureTime>07:00:00</DepartureTime>',
    '</VehicleJourney></VehicleJourneys>',
    '</TransXChange>')
}

# Enough of each lookup for transxchange_export(); using the real ones would
# make the test depend on a download and on the gov.uk feed still carrying 2026
bh_test_cal <- function() {
  data.frame(name = "LateSummerBankHolidayNotScotland",
             date = as.Date("2026-08-31"),
             EnglandWales = TRUE, Scotland = FALSE,
             stringsAsFactors = FALSE)
}

bh_test_naptan <- function() {
  data.frame(stop_id = c("0100BRP90310", "0100BRP90311"),
             stop_code = c("bstpgdm", "bstpgdp"),
             stop_name = c("Stop 1", "Stop 2"),
             stop_lon = c(-2.5, -2.51), stop_lat = c(51.4, 51.41),
             stringsAsFactors = FALSE)
}

bh_export <- function(xml) {
  f <- tempfile(fileext = ".xml")
  writeLines(xml, f)
  obj <- transxchange_import(f)
  UK2GTFS:::transxchange_export(obj, cal = bh_test_cal(),
                                naptan = bh_test_naptan())
}


test_that("a holiday named as both operating and non-operating cancels", {
  gtfs <- bh_export(txc_bank_holiday_file())
  cd <- as.data.frame(gtfs$calendar_dates)

  # one row per service_id + date, as the GTFS primary key requires
  expect_equal(anyDuplicated(paste(cd$service_id, cd$date)), 0L)

  bh <- cd[cd$date == "20260831", ]
  expect_equal(nrow(bh), 1L)
  expect_equal(as.integer(bh$exception_type), 2L)
})


test_that("an uncontradicted bank holiday keeps its own exception type", {
  # the same fixture without the contradiction, so the dedupe cannot be
  # passing the test above by discarding additions generally
  add <- as.data.frame(bh_export(txc_bank_holiday_file(no_operate = NULL))
                       $calendar_dates)
  expect_equal(as.integer(add$exception_type[add$date == "20260831"]), 1L)

  drop <- as.data.frame(bh_export(txc_bank_holiday_file(operate = NULL))
                        $calendar_dates)
  expect_equal(as.integer(drop$exception_type[drop$date == "20260831"]), 2L)
})


# --- Scottish bank holidays & displacement holidays -------------------------

write_ics_fixture <- function(events) {
  lines <- c(
    "BEGIN:VCALENDAR",
    "VERSION:2.0",
    "PRODID:-//UK2GTFS Test//EN"
  )
  for (i in seq_len(nrow(events))) {
    dt <- gsub("-", "", events$date[i])
    dt_end <- gsub("-", "", as.character(as.Date(events$date[i]) + 1L))
    lines <- c(
      lines,
      "BEGIN:VEVENT",
      paste0("DTEND;VALUE=DATE:", dt_end),
      paste0("DTSTART;VALUE=DATE:", dt),
      paste0("SUMMARY:", events$summary[i]),
      paste0("UID:test-", i, "@uk2gtfs"),
      "SEQUENCE:0",
      "DTSTAMP:20260101T000000Z",
      "END:VEVENT"
    )
  }
  lines <- c(lines, "END:VCALENDAR")
  f <- tempfile(fileext = ".ics")
  writeLines(lines, f, useBytes = TRUE)
  f
}

bh_scot_txc_xml <- function(stops = c("6200001", "6200002"),
                            service_code = "SC1",
                            line_name = "S1",
                            start_date = "2026-01-01",
                            end_date = "2027-12-31",
                            days_of_week = "<Monday/><Tuesday/><Wednesday/><Thursday/><Friday/>",
                            holidays_only = FALSE,
                            operate = NULL,
                            no_operate = NULL) {
  reg_day <- if (holidays_only) {
    "<RegularDayType><HolidaysOnly/></RegularDayType>"
  } else {
    paste0("<RegularDayType><DaysOfWeek>", days_of_week, "</DaysOfWeek></RegularDayType>")
  }
  bh <- paste0(
    "<BankHolidayOperation>",
    if (!is.null(operate)) paste0("<DaysOfOperation>", paste0("<", operate, "/>", collapse = ""), "</DaysOfOperation>") else "",
    if (!is.null(no_operate)) paste0("<DaysOfNonOperation>", paste0("<", no_operate, "/>", collapse = ""), "</DaysOfNonOperation>") else "",
    "</BankHolidayOperation>"
  )
  paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<TransXChange xmlns="http://www.transxchange.org.uk/" ',
    'CreationDateTime="2026-01-01T00:00:00" ',
    'ModificationDateTime="2026-01-01T00:00:00" SchemaVersion="2.4">',
    '<StopPoints>',
    paste0('<AnnotatedStopPointRef><StopPointRef>', stops,
           '</StopPointRef><CommonName>Stop ', seq_along(stops),
           '</CommonName></AnnotatedStopPointRef>', collapse = ''),
    '</StopPoints>',
    '<JourneyPatternSections>',
    '<JourneyPatternSection id="JPS1">',
    '<JourneyPatternTimingLink id="JPTL1">',
    '<From><StopPointRef>', stops[1], '</StopPointRef><TimingStatus>PTP</TimingStatus></From>',
    '<To><StopPointRef>', stops[2], '</StopPointRef><TimingStatus>PTP</TimingStatus></To>',
    '<RouteLinkRef>RL1</RouteLinkRef><RunTime>PT10M</RunTime>',
    '</JourneyPatternTimingLink></JourneyPatternSection>',
    '</JourneyPatternSections>',
    '<Operators><Operator id="O1">',
    '<NationalOperatorCode>SCOT</NationalOperatorCode>',
    '<OperatorCode>SCOT</OperatorCode>',
    '<OperatorShortName>Scottish Test Buses</OperatorShortName>',
    '</Operator></Operators>',
    '<Services><Service>',
    '<ServiceCode>', service_code, '</ServiceCode>',
    '<Lines><Line id="L1"><LineName>', line_name, '</LineName></Line></Lines>',
    '<OperatingPeriod><StartDate>', start_date, '</StartDate><EndDate>', end_date, '</EndDate></OperatingPeriod>',
    reg_day,
    '<RegisteredOperatorRef>O1</RegisteredOperatorRef>',
    '<StopRequirements><NoNewStopsRequired/></StopRequirements>',
    '<Mode>bus</Mode><PublicUse>true</PublicUse>',
    '<StandardService><Origin>Stop 1</Origin><Destination>Stop 2</Destination>',
    '<JourneyPattern id="JP1"><DestinationDisplay>Stop 2</DestinationDisplay>',
    '<Direction>outbound</Direction><JourneyPatternSectionRefs>JPS1</JourneyPatternSectionRefs>',
    '</JourneyPattern></StandardService>',
    '</Service></Services>',
    '<VehicleJourneys><VehicleJourney>',
    '<PrivateCode>VJ1</PrivateCode><VehicleJourneyCode>VJ1</VehicleJourneyCode>',
    '<ServiceRef>', service_code, '</ServiceRef><LineRef>L1</LineRef>',
    '<JourneyPatternRef>JP1</JourneyPatternRef>',
    '<OperatingProfile>', reg_day, bh, '</OperatingProfile>',
    '<DepartureTime>08:00:00</DepartureTime>',
    '</VehicleJourney></VehicleJourneys>',
    '</TransXChange>'
  )
}

bh_full_cal_2026_2027 <- function() {
  data.frame(
    name = c(
      "NewYearsDay", "Jan2ndScotland", "GoodFriday", "EasterMonday",
      "MayDay", "SpringBank", "AugustBankHolidayScotland",
      "LateSummerBankHolidayNotScotland", "StAndrewsDay",
      "ChristmasDay", "BoxingDayHoliday",
      "NewYearsDay", "Jan2ndScotlandHoliday", "GoodFriday", "EasterMonday",
      "MayDay", "SpringBank", "AugustBankHolidayScotland",
      "LateSummerBankHolidayNotScotland", "StAndrewsDay",
      "ChristmasDayHoliday", "BoxingDayHoliday"
    ),
    date = as.Date(c(
      "2026-01-01", "2026-01-02", "2026-04-03", "2026-04-06",
      "2026-05-04", "2026-05-25", "2026-08-03",
      "2026-08-31", "2026-11-30",
      "2026-12-25", "2026-12-28",
      "2027-01-01", "2027-01-04", "2027-03-26", "2027-03-29",
      "2027-05-03", "2027-05-31", "2027-08-02",
      "2027-08-30", "2027-11-30",
      "2027-12-27", "2027-12-28"
    )),
    EnglandWales = c(
      TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, TRUE, TRUE,
      TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, TRUE, TRUE
    ),
    Scotland = c(
      TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE,
      TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE
    ),
    stringsAsFactors = FALSE
  )
}

test_that("get_bank_holidays parses Scottish holidays and substitute days offline", {
  ew_ics <- write_ics_fixture(data.frame(
    date = c("2025-12-25", "2026-01-01", "2026-04-03", "2026-04-06",
             "2026-08-31", "2026-12-28"),
    summary = c("Christmas Day", "New Year\u2019s Day", "Good Friday",
                "Easter Monday", "Summer bank holiday", "Boxing Day"),
    stringsAsFactors = FALSE
  ))
  scot_ics <- write_ics_fixture(data.frame(
    date = c("2025-12-01", "2025-12-25", "2026-01-01", "2026-01-02",
             "2026-04-03", "2026-06-15", "2026-08-03", "2026-11-30",
             "2026-12-28", "2027-01-04"),
    summary = c("St Andrew\u2019s Day", "Christmas Day", "New Year\u2019s Day",
                "2nd January", "Good Friday", "World Cup bank holiday",
                "Summer bank holiday", "St Andrew's Day",
                "Boxing Day (substitute day)", "2nd January"),
    stringsAsFactors = FALSE
  ))
  on.exit(unlink(c(ew_ics, scot_ics)), add = TRUE)

  cal <- get_bank_holidays(url_ew = ew_ics, url_scot = scot_ics)
  expect_s3_class(cal, "data.frame")
  expect_equal(names(cal), c("name", "date", "EnglandWales", "Scotland"))

  row_on <- function(d) cal[cal$date == as.Date(d), ]
  expect_equal(row_on("2025-12-01")$name, "StAndrewsDayHoliday")
  expect_false(row_on("2025-12-01")$EnglandWales)
  expect_true(row_on("2025-12-01")$Scotland)

  expect_equal(row_on("2026-01-02")$name, "Jan2ndScotland")
  expect_false(row_on("2026-01-02")$EnglandWales)
  expect_true(row_on("2026-01-02")$Scotland)

  expect_equal(row_on("2026-04-06")$name, "EasterMonday")
  expect_true(row_on("2026-04-06")$EnglandWales)
  expect_false(row_on("2026-04-06")$Scotland)

  expect_equal(row_on("2026-06-15")$name, "World Cup bank holiday")
  expect_false(row_on("2026-06-15")$EnglandWales)
  expect_true(row_on("2026-06-15")$Scotland)

  expect_equal(row_on("2026-08-03")$name, "AugustBankHolidayScotland")
  expect_false(row_on("2026-08-03")$EnglandWales)
  expect_true(row_on("2026-08-03")$Scotland)

  expect_equal(row_on("2026-08-31")$name, "LateSummerBankHolidayNotScotland")
  expect_true(row_on("2026-08-31")$EnglandWales)
  expect_false(row_on("2026-08-31")$Scotland)

  expect_equal(row_on("2026-11-30")$name, "StAndrewsDay")
  expect_false(row_on("2026-11-30")$EnglandWales)
  expect_true(row_on("2026-11-30")$Scotland)

  expect_equal(row_on("2026-12-28")$name, "BoxingDayHoliday")
  expect_true(row_on("2026-12-28")$EnglandWales)
  expect_true(row_on("2026-12-28")$Scotland)

  expect_equal(row_on("2027-01-04")$name, "Jan2ndScotlandHoliday")
  expect_false(row_on("2027-01-04")$EnglandWales)
  expect_true(row_on("2027-01-04")$Scotland)

  # HTTP download path using mocked httr2::req_perform (no live network)
  testthat::local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) {
      src <- if (grepl("scotland", req$url)) scot_ics else ew_ics
      file.copy(src, path, overwrite = TRUE)
      httr2::response(status_code = 200L, url = req$url)
    },
    .package = "httr2"
  )
  cal_http <- get_bank_holidays()
  expect_equal(cal_http, cal)

  # Graceful NULL on HTTP error
  testthat::local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) {
      httr2::response(status_code = 503L, url = req$url)
    },
    .package = "httr2"
  )
  expect_message(res_err <- get_bank_holidays(), "Unable to download bank holiday calendars")
  expect_null(res_err)
})

test_that("transxchange_export applies Scottish vs England & Wales bank holidays", {
  all_tags <- c(
    "NewYearsDay", "Jan2ndScotland", "Jan2ndScotlandHoliday",
    "GoodFriday", "EasterMonday", "MayDay", "SpringBank",
    "AugustBankHolidayScotland", "LateSummerBankHolidayNotScotland",
    "StAndrewsDay", "ChristmasDay", "ChristmasDayHoliday", "BoxingDayHoliday"
  )
  xml <- bh_scot_txc_xml(no_operate = all_tags)
  f <- tempfile(fileext = ".xml")
  writeLines(xml, f)
  on.exit(unlink(f), add = TRUE)
  obj <- transxchange_import(f)
  naptan <- data.frame(
    stop_id = c("6200001", "6200002"),
    stop_code = c("s1", "s2"),
    stop_name = c("Edinburgh 1", "Edinburgh 2"),
    stop_lon = c(-3.19, -3.18),
    stop_lat = c(55.95, 55.96),
    stringsAsFactors = FALSE
  )
  cal <- bh_full_cal_2026_2027()

  gtfs_scot <- UK2GTFS:::transxchange_export(obj, cal = cal, naptan = naptan, scotland = TRUE)
  cd_scot <- gtfs_scot$calendar_dates
  expect_true(all(cd_scot$exception_type == 2))
  # Scotland excludes Jan 2 (2026-01-02), Jan 2 sub (2027-01-04), Early Aug, St Andrew's Day
  expect_true(all(c("20260102", "20270104", "20260803", "20270802",
                    "20261130", "20271130", "20261228", "20271227", "20271228") %in% cd_scot$date))
  # Scotland does NOT exclude Easter Monday or E&W Late Summer Bank Holiday
  expect_false(any(c("20260406", "20270329", "20260831", "20270830") %in% cd_scot$date))

  gtfs_ew <- UK2GTFS:::transxchange_export(obj, cal = cal, naptan = naptan, scotland = FALSE)
  cd_ew <- gtfs_ew$calendar_dates
  expect_true(all(c("20260406", "20270329", "20260831", "20270830") %in% cd_ew$date))
  expect_false(any(c("20260102", "20270104", "20260803", "20270802",
                     "20261130", "20271130") %in% cd_ew$date))
})

test_that("HolidayMondays, AllBankHolidays, AllHolidaysExceptChristmas, and empty cal work cleanly", {
  naptan <- data.frame(
    stop_id = c("6200001", "6200002"),
    stop_code = c("s1", "s2"),
    stop_name = c("Edinburgh 1", "Edinburgh 2"),
    stop_lon = c(-3.19, -3.18),
    stop_lat = c(55.95, 55.96),
    stringsAsFactors = FALSE
  )
  cal <- bh_full_cal_2026_2027()

  # HolidayMondays on multi-year span must only match Mondays (NOT Tue 2027-12-28 or Tue 2027-11-30)
  f_hm <- tempfile(fileext = ".xml")
  writeLines(bh_scot_txc_xml(holidays_only = TRUE, operate = c("HolidayMondays", "GoodFriday")), f_hm)
  on.exit(unlink(f_hm), add = TRUE)
  gtfs_hm <- UK2GTFS:::transxchange_export(transxchange_import(f_hm), cal = cal, naptan = naptan, scotland = TRUE)
  expect_equal(as.integer(gtfs_hm$calendar[, c("monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday")]),
               rep(0L, 7L))
  expect_false("20271228" %in% gtfs_hm$calendar_dates$date)
  expect_false("20271130" %in% gtfs_hm$calendar_dates$date)
  expect_true(all(c("20260803", "20261130", "20261228", "20270104", "20271227", "20260403") %in% gtfs_hm$calendar_dates$date))

  # AllHolidaysExceptChristmas excludes Scottish holidays except Christmas/Boxing Day
  f_ax <- tempfile(fileext = ".xml")
  writeLines(bh_scot_txc_xml(no_operate = "AllHolidaysExceptChristmas"), f_ax)
  on.exit(unlink(f_ax), add = TRUE)
  gtfs_ax <- UK2GTFS:::transxchange_export(transxchange_import(f_ax), cal = cal, naptan = naptan, scotland = TRUE)
  expect_true(all(c("20260102", "20260803", "20261130") %in% gtfs_ax$calendar_dates$date))
  expect_false(any(c("20261225", "20261228", "20271227", "20271228") %in% gtfs_ax$calendar_dates$date))

  # Empty cal after nation filtering must not crash
  cal_ew_only <- data.frame(
    name = "LateSummerBankHolidayNotScotland",
    date = as.Date("2026-08-31"),
    EnglandWales = TRUE,
    Scotland = FALSE,
    stringsAsFactors = FALSE
  )
  gtfs_empty_cal <- UK2GTFS:::transxchange_export(transxchange_import(f_ax), cal = cal_ew_only, naptan = naptan, scotland = TRUE)
  expect_equal(nrow(gtfs_empty_cal$calendar_dates), 0L)
})

test_that("transxchange2gtfs scotland = 'auto' detects S.zip and Scottish ATCO stop codes", {
  cal <- bh_full_cal_2026_2027()
  naptan <- data.frame(
    stop_id = c("6200001", "6200002", "0100BRP90310", "0100BRP90311"),
    stop_code = c("s1", "s2", "e1", "e2"),
    stop_name = c("Edin 1", "Edin 2", "Bris 1", "Bris 2"),
    stop_lon = c(-3.19, -3.18, -2.59, -2.58),
    stop_lat = c(55.95, 55.96, 51.45, 51.46),
    stringsAsFactors = FALSE
  )

  # 1. Bare "S.zip" path (relative, no directory separator)
  tmp_dir <- tempfile("scot_zip_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  # Use non-Scottish stop IDs to prove S.zip filename alone triggers Scottish holidays
  xml_in_szip <- file.path(tmp_dir, "svc.xml")
  writeLines(bh_scot_txc_xml(
    stops = c("0100BRP90310", "0100BRP90311"),
    no_operate = c("AugustBankHolidayScotland", "LateSummerBankHolidayNotScotland", "EasterMonday")
  ), xml_in_szip)
  old_wd <- setwd(tmp_dir)
  on.exit(setwd(old_wd), add = TRUE, after = FALSE)
  zip::zip("S.zip", files = "svc.xml")

  gtfs_szip <- suppressMessages(transxchange2gtfs(
    path_in = "S.zip", cal = cal, naptan = naptan, scotland = "auto", try_mode = FALSE
  ))
  setwd(old_wd)
  expect_true("20260803" %in% gtfs_szip$calendar_dates$date)
  expect_false("20260831" %in% gtfs_szip$calendar_dates$date)
  expect_false("20260406" %in% gtfs_szip$calendar_dates$date)

  # 2. Mixed Scottish (620...) and English (010...) XML files with scotland = "auto"
  f_scot <- file.path(tmp_dir, "scot.xml")
  f_eng <- file.path(tmp_dir, "eng.xml")
  writeLines(bh_scot_txc_xml(
    stops = c("6200001", "6200002"),
    service_code = "SCOT1", line_name = "S1",
    no_operate = c("AugustBankHolidayScotland", "LateSummerBankHolidayNotScotland", "Jan2ndScotland", "EasterMonday")
  ), f_scot)
  writeLines(bh_scot_txc_xml(
    stops = c("0100BRP90310", "0100BRP90311"),
    service_code = "ENG1", line_name = "E1",
    no_operate = c("AugustBankHolidayScotland", "LateSummerBankHolidayNotScotland", "Jan2ndScotland", "EasterMonday")
  ), f_eng)

  gtfs_mixed <- suppressMessages(transxchange2gtfs(
    path_in = c(f_scot, f_eng), cal = cal, naptan = naptan,
    scotland = "auto", force_merge = TRUE, try_mode = FALSE
  ))
  svc_scot <- gtfs_mixed$trips$service_id[
    gtfs_mixed$trips$route_id == gtfs_mixed$routes$route_id[gtfs_mixed$routes$route_short_name == "S1"]
  ][1]
  svc_eng <- gtfs_mixed$trips$service_id[
    gtfs_mixed$trips$route_id == gtfs_mixed$routes$route_id[gtfs_mixed$routes$route_short_name == "E1"]
  ][1]
  dates_scot <- gtfs_mixed$calendar_dates$date[gtfs_mixed$calendar_dates$service_id == svc_scot]
  dates_eng <- gtfs_mixed$calendar_dates$date[gtfs_mixed$calendar_dates$service_id == svc_eng]

  expect_true(all(c("20260102", "20260803") %in% dates_scot))
  expect_false(any(c("20260406", "20260831") %in% dates_scot))

  expect_true(all(c("20260406", "20260831") %in% dates_eng))
  expect_false(any(c("20260102", "20260803") %in% dates_eng))

  # 3. scotland = "no" overrides Scottish ATCO stop codes; "yes" overrides English ones
  gtfs_no <- suppressMessages(transxchange2gtfs(
    path_in = f_scot, cal = cal, naptan = naptan,
    scotland = "no", try_mode = FALSE
  ))
  expect_true(all(c("20260406", "20260831") %in% gtfs_no$calendar_dates$date))
  expect_false(any(c("20260102", "20260803") %in% gtfs_no$calendar_dates$date))

  gtfs_yes <- suppressMessages(transxchange2gtfs(
    path_in = f_eng, cal = cal, naptan = naptan,
    scotland = "yes", try_mode = FALSE
  ))
  expect_true(all(c("20260102", "20260803") %in% gtfs_yes$calendar_dates$date))
  expect_false(any(c("20260406", "20260831") %in% gtfs_yes$calendar_dates$date))

  # 4. Multicore path with mixed Scottish/English files
  if (.Platform$OS.type == "unix") {
    gtfs_mc <- suppressMessages(transxchange2gtfs(
      path_in = c(f_scot, f_eng), cal = cal, naptan = naptan,
      ncores = 2, scotland = "auto", force_merge = TRUE, try_mode = FALSE
    ))
    expect_equal(nrow(gtfs_mc$trips), 2L)
    expect_equal(sort(gtfs_mc$calendar_dates$date),
                 sort(gtfs_mixed$calendar_dates$date))
  }
})
