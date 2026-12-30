# Regression tests for UK2GTFS#59: empty/malformed/zero-operator TxC XMLs,
# seq(1, 0) guards across TxC import/export, and empty-input gtfs_merge().

make_issue59_cal <- function() {
  data.frame(
    name = "NewYearsDay",
    date = as.Date("2026-01-01"),
    Scotland = FALSE,
    EnglandWales = TRUE,
    stringsAsFactors = FALSE
  )
}

make_issue59_naptan <- function() {
  data.frame(
    stop_id = c("S1", "S2"),
    stop_code = c("1", "2"),
    stop_name = c("Stop 1", "Stop 2"),
    stop_lon = c(-1.50, -1.51),
    stop_lat = c(53.80, 53.81),
    stringsAsFactors = FALSE
  )
}

make_issue59_xml <- function(operators_xml = '<Operators><Operator id="OP1"><NationalOperatorCode>NOC1</NationalOperatorCode><OperatorCode>OP1</OperatorCode><OperatorShortName>Op One</OperatorShortName></Operator></Operators>',
                             reg_op_xml = "<RegisteredOperatorRef>OP1</RegisteredOperatorRef>",
                             jps_xml = '<JourneyPatternSections><JourneyPatternSection id="JPS1"><JourneyPatternTimingLink id="L1"><From><StopPointRef>S1</StopPointRef><TimingStatus>PTP</TimingStatus></From><To><StopPointRef>S2</StopPointRef><TimingStatus>timeInfoPoint</TimingStatus></To><RunTime>PT5M</RunTime></JourneyPatternTimingLink></JourneyPatternSection></JourneyPatternSections>',
                             services_xml = NULL,
                             vj_xml = '<VehicleJourneys><VehicleJourney><VehicleJourneyCode>VJ1</VehicleJourneyCode><ServiceRef>SVC1</ServiceRef><LineRef>L1</LineRef><JourneyPatternRef>JP1</JourneyPatternRef><DepartureTime>09:00:00</DepartureTime></VehicleJourney></VehicleJourneys>') {
  if (is.null(services_xml)) {
    services_xml <- paste0(
      "<Services><Service>",
      "<ServiceCode>SVC1</ServiceCode><Mode>bus</Mode>",
      "<Description>A - B</Description>",
      reg_op_xml,
      "<OperatingPeriod><StartDate>2026-01-05</StartDate><EndDate>2026-03-01</EndDate></OperatingPeriod>",
      "<OperatingProfile><RegularDayType><DaysOfWeek><MondayToFriday/></DaysOfWeek></RegularDayType></OperatingProfile>",
      '<Lines><Line id="L1"><LineName>1</LineName></Line></Lines>',
      "<StandardService><Origin>A</Origin><Destination>B</Destination>",
      '<JourneyPattern id="JP1"><Direction>outbound</Direction><JourneyPatternSectionRefs>JPS1</JourneyPatternSectionRefs></JourneyPattern>',
      "</StandardService></Service></Services>"
    )
  }
  paste0(
    '<?xml version="1.0"?>',
    '<TransXChange xmlns="http://www.transxchange.org.uk/" ',
    'CreationDateTime="2026-01-01T00:00:00" ',
    'ModificationDateTime="2026-01-01T00:00:00">',
    "<StopPoints>",
    '<AnnotatedStopPointRef><StopPointRef>S1</StopPointRef><CommonName>Stop 1</CommonName></AnnotatedStopPointRef>',
    '<AnnotatedStopPointRef><StopPointRef>S2</StopPointRef><CommonName>Stop 2</CommonName></AnnotatedStopPointRef>',
    "</StopPoints>",
    jps_xml,
    operators_xml,
    services_xml,
    vj_xml,
    "</TransXChange>"
  )
}

write_temp_txc <- function(text) {
  f <- tempfile(fileext = ".xml")
  writeLines(text, f)
  f
}


test_that("gtfs_merge errors cleanly on empty input instead of seq(1, 0) names failure", {
  expect_error(gtfs_merge(list()), "No non-empty GTFS objects to merge")
  expect_error(gtfs_merge(list(list(), NULL)), "No non-empty GTFS objects to merge")
})


test_that("gtfs_merge handles zero-row agency, NA agency_name, and agency_id == agency_name duplicates", {
  mk <- function(ag_id, ag_name, include_cd = TRUE) {
    out <- list(
      agency = data.frame(
        agency_id = ag_id,
        agency_name = ag_name,
        agency_url = if (length(ag_id)) "http://example.com" else character(0),
        agency_timezone = if (length(ag_id)) "Europe/London" else character(0),
        agency_lang = if (length(ag_id)) "en" else character(0),
        stringsAsFactors = FALSE
      ),
      stops = data.frame(
        stop_id = "S1", stop_name = "Stop 1",
        stop_lat = 53.8, stop_lon = -1.5, stringsAsFactors = FALSE
      ),
      routes = data.frame(
        route_id = "R1", agency_id = if (length(ag_id)) ag_id[1] else "OP1",
        route_short_name = "1", route_long_name = "A - B",
        route_type = 3L, stringsAsFactors = FALSE
      ),
      trips = data.frame(
        trip_id = "T1", route_id = "R1", service_id = "SVC1",
        stringsAsFactors = FALSE
      ),
      stop_times = data.frame(
        trip_id = c("T1", "T1"),
        arrival_time = c("09:00:00", "09:05:00"),
        departure_time = c("09:00:00", "09:05:00"),
        stop_id = c("S1", "S1"),
        stop_sequence = 1:2,
        stringsAsFactors = FALSE
      ),
      calendar = data.frame(
        service_id = "SVC1",
        monday = 1L, tuesday = 1L, wednesday = 1L, thursday = 1L,
        friday = 1L, saturday = 0L, sunday = 0L,
        start_date = as.Date("2026-01-05"),
        end_date = as.Date("2026-03-01"),
        stringsAsFactors = FALSE
      )
    )
    if (include_cd) {
      out$calendar_dates <- data.frame(
        service_id = character(0),
        date = as.Date(character(0)),
        exception_type = integer(0),
        stringsAsFactors = FALSE
      )
    }
    out
  }

  # Zero-row agency table must not trigger seq(1, 0)
  empty_ag <- mk(character(0), character(0))
  merged_empty <- gtfs_merge(list(empty_ag), quiet = TRUE)
  expect_equal(nrow(merged_empty$agency), 0)

  # Duplicated agency_id where all rows have agency_name == agency_id (nrow(agency_sub) == 0)
  same_a <- mk("OP1", "OP1", include_cd = FALSE)
  same_b <- mk("OP1", "OP1", include_cd = FALSE)
  merged_same <- gtfs_merge(list(same_a, same_b), force = TRUE, quiet = TRUE)
  expect_equal(nrow(merged_same$agency), 1)
  expect_equal(merged_same$agency$agency_name, "OP1")

  # NA agency_name must not abort any(agency$agency_name == agency$agency_id)
  na_ag <- mk("OP1", NA_character_)
  merged_na <- gtfs_merge(list(na_ag), quiet = TRUE)
  expect_equal(nrow(merged_na$agency), 1)
})


test_that("transxchange2gtfs handles malformed, empty-Services, empty-VehicleJourneys, and empty-JPS XMLs gracefully", {
  cal <- make_issue59_cal()
  naptan <- make_issue59_naptan()

  # 1. Malformed XML with try_mode = TRUE returns empty list + conversion_report
  bad <- write_temp_txc("<not-valid-xml")
  on.exit(unlink(bad), add = TRUE)
  expect_warning(
    res_bad <- suppressMessages(
      transxchange2gtfs(bad, cal = cal, naptan = naptan, try_mode = TRUE)
    ),
    "No GTFS data converted"
  )
  expect_equal(length(res_bad), 0)
  rep_bad <- conversion_report(res_bad)
  expect_equal(nrow(rep_bad$failures), 1)
  expect_equal(rep_bad$failures$stage, "import")

  # 2. Empty <Services/>
  no_svc <- write_temp_txc(make_issue59_xml(services_xml = "<Services/>"))
  on.exit(unlink(no_svc), add = TRUE)
  w_nosvc <- testthat::capture_warnings(
    res_nosvc <- suppressMessages(
      transxchange2gtfs(no_svc, cal = cal, naptan = naptan, try_mode = FALSE)
    )
  )
  expect_true(any(grepl("No Services", w_nosvc)))
  expect_true(any(grepl("No GTFS data converted", w_nosvc)))
  expect_equal(length(res_nosvc), 0)

  # 3. Empty <VehicleJourneys/>
  no_vj <- write_temp_txc(make_issue59_xml(vj_xml = "<VehicleJourneys/>"))
  on.exit(unlink(no_vj), add = TRUE)
  w_novj <- testthat::capture_warnings(
    res_novj <- suppressMessages(
      transxchange2gtfs(no_vj, cal = cal, naptan = naptan, try_mode = FALSE)
    )
  )
  expect_true(any(grepl("No VehicleJourneys", w_novj)))
  expect_true(any(grepl("No GTFS data converted", w_novj)))
  expect_equal(length(res_novj), 0)

  # 4. Empty <JourneyPatternSections/>
  no_jps <- write_temp_txc(make_issue59_xml(jps_xml = "<JourneyPatternSections/>"))
  on.exit(unlink(no_jps), add = TRUE)
  expect_warning(
    res_nojps <- suppressMessages(
      transxchange2gtfs(no_jps, cal = cal, naptan = naptan, try_mode = FALSE)
    ),
    "No GTFS data converted"
  )
  expect_equal(length(res_nojps), 0)
})


test_that("transxchange2gtfs handles zero-operator TxC XMLs and timeInfoPoint cleanly", {
  cal <- make_issue59_cal()
  naptan <- make_issue59_naptan()

  # Zero operators (<Operators/>) with RegisteredOperatorRef present
  f_ref <- write_temp_txc(make_issue59_xml(operators_xml = "<Operators/>"))
  on.exit(unlink(f_ref), add = TRUE)
  gtfs_ref <- suppressMessages(
    transxchange2gtfs(f_ref, cal = cal, naptan = naptan, try_mode = FALSE)
  )
  expect_equal(gtfs_ref$agency$agency_id, "OP1")
  expect_equal(gtfs_ref$agency$agency_name, "Unknown Operator")
  expect_equal(gtfs_ref$stop_times$timepoint, c(1L, 0L))

  # Missing <Operators> and missing <RegisteredOperatorRef>
  f_none <- write_temp_txc(make_issue59_xml(operators_xml = "", reg_op_xml = ""))
  on.exit(unlink(f_none), add = TRUE)
  gtfs_none <- suppressMessages(
    transxchange2gtfs(f_none, cal = cal, naptan = naptan, try_mode = FALSE)
  )
  expect_equal(gtfs_none$agency$agency_id, "Unknown")
  expect_equal(gtfs_none$agency$agency_name, "Unknown Operator")
  expect_equal(gtfs_none$routes$agency_id, "Unknown")

  # Empty <Operator/> element with all child fields omitted
  f_blank_op <- write_temp_txc(
    make_issue59_xml(operators_xml = "<Operators><Operator/></Operators>", reg_op_xml = "")
  )
  on.exit(unlink(f_blank_op), add = TRUE)
  gtfs_blank <- suppressMessages(
    transxchange2gtfs(f_blank_op, cal = cal, naptan = naptan, try_mode = FALSE)
  )
  expect_equal(gtfs_blank$agency$agency_id, "Unknown")
  expect_equal(gtfs_blank$agency$agency_name, "Unknown Operator")

  # Mixed valid + malformed XML converts the valid one and logs the failure
  f_bad <- write_temp_txc("<broken")
  on.exit(unlink(f_bad), add = TRUE)
  gtfs_mix <- suppressMessages(
    transxchange2gtfs(c(f_bad, f_ref), cal = cal, naptan = naptan, try_mode = TRUE)
  )
  expect_equal(nrow(gtfs_mix$trips), 1)
  expect_equal(nrow(conversion_report(gtfs_mix)$failures), 1)
})


test_that("TxC import/export helpers handle zero-length inputs without seq(1, 0) errors", {
  empty_doc <- xml2::read_xml(
    '<?xml version="1.0"?><TransXChange xmlns="http://www.transxchange.org.uk/"><ServicedOrganisations/></TransXChange>'
  )
  so <- xml2::xml_child(empty_doc, "d1:ServicedOrganisations")
  expect_equal(nrow(UK2GTFS:::import_ServicedOrganisations(so)), 0)
  expect_null(UK2GTFS:::import_vialoop(so, "d1:OrganisationCode"))
  expect_identical(UK2GTFS:::import_simple_xml(xml2::xml_find_all(empty_doc, "d1:Missing"), "d1:X"), character(0))

  # Service with no JourneyPatterns imports cleanly (no xml_nodeset coercion error)
  no_jp_doc <- xml2::read_xml(
    '<?xml version="1.0"?><TransXChange xmlns="http://www.transxchange.org.uk/"><Services><Service><ServiceCode>S1</ServiceCode></Service></Services></TransXChange>'
  )
  svc <- UK2GTFS:::import_services(xml2::xml_child(no_jp_doc, "d1:Services"), full_import = FALSE)
  expect_equal(nrow(svc$StandardService), 0)

  # transxchange_export returns NULL on empty objects or unmatched JourneyPatternID
  expect_null(UK2GTFS:::transxchange_export(NULL))
  expect_null(UK2GTFS:::transxchange_export(list()))

  f_unmatched <- write_temp_txc(make_issue59_xml(
    vj_xml = '<VehicleJourneys><VehicleJourney><VehicleJourneyCode>VJ1</VehicleJourneyCode><ServiceRef>SVC1</ServiceRef><LineRef>L1</LineRef><JourneyPatternRef>NO_MATCH</JourneyPatternRef><DepartureTime>09:00:00</DepartureTime></VehicleJourney></VehicleJourneys>'
  ))
  on.exit(unlink(f_unmatched), add = TRUE)
  obj_unmatched <- transxchange_import(f_unmatched, full_import = FALSE)
  expect_null(UK2GTFS:::transxchange_export(obj_unmatched, cal = make_issue59_cal()))
})
