# Regression tests for ServicedOrganisations parsing and calendar export (#45)

so_wrap <- function(body) {
  doc <- xml2::read_xml(paste0(
    '<TransXChange xmlns="http://www.transxchange.org.uk/">',
    "<ServicedOrganisations>", body, "</ServicedOrganisations>",
    "</TransXChange>"
  ))
  xml2::xml_child(doc, "d1:ServicedOrganisations")
}

mk_so_txc_file <- function(so_xml, vj_xml, start = "2024-01-01", end = "2024-12-31") {
  f <- tempfile(fileext = ".xml")
  writeLines(paste0(
    '<?xml version="1.0"?>',
    '<TransXChange xmlns="http://www.transxchange.org.uk/" ',
    'CreationDateTime="2024-01-01T00:00:00" ',
    'ModificationDateTime="2024-01-01T00:00:00" RevisionNumber="1">',
    so_xml,
    "<StopPoints>",
    "<AnnotatedStopPointRef><StopPointRef>0100A</StopPointRef>",
    "<CommonName>Stop A</CommonName></AnnotatedStopPointRef>",
    "<AnnotatedStopPointRef><StopPointRef>0100B</StopPointRef>",
    "<CommonName>Stop B</CommonName></AnnotatedStopPointRef>",
    "</StopPoints>",
    '<JourneyPatternSections><JourneyPatternSection id="JPS1">',
    '<JourneyPatternTimingLink id="TL1">',
    "<From><StopPointRef>0100A</StopPointRef><TimingStatus>PTP</TimingStatus></From>",
    "<To><StopPointRef>0100B</StopPointRef><TimingStatus>PTP</TimingStatus></To>",
    "<RunTime>PT5M</RunTime>",
    "</JourneyPatternTimingLink>",
    "</JourneyPatternSection></JourneyPatternSections>",
    '<Operators><Operator id="O1"><NationalOperatorCode>OP1</NationalOperatorCode>',
    "<OperatorShortName>Op 1</OperatorShortName></Operator></Operators>",
    "<Services><Service><ServiceCode>SVC1</ServiceCode>",
    '<Lines><Line id="L1"><LineName>1</LineName></Line></Lines>',
    "<OperatingPeriod><StartDate>", start, "</StartDate>",
    "<EndDate>", end, "</EndDate></OperatingPeriod>",
    "<RegisteredOperatorRef>O1</RegisteredOperatorRef><Mode>bus</Mode>",
    "<Description>A - B</Description>",
    "<StandardService><Origin>A</Origin><Destination>B</Destination>",
    '<JourneyPattern id="JP1"><Direction>outbound</Direction>',
    "<JourneyPatternSectionRefs>JPS1</JourneyPatternSectionRefs></JourneyPattern>",
    "</StandardService></Service></Services>",
    "<VehicleJourneys>", vj_xml, "</VehicleJourneys>",
    "</TransXChange>"
  ), f)
  f
}

test_that("import_ServicedOrganisations handles single-day and partial DateRanges", {
  # Missing EndDate across multiple WorkingDays blocks and Holidays blocks
  so <- so_wrap(paste0(
    "<ServicedOrganisation><OrganisationCode>SCH1</OrganisationCode>",
    "<WorkingDays><DateRange><StartDate>2022-09-05</StartDate>",
    "<EndDate>2022-10-21</EndDate></DateRange></WorkingDays>",
    "<WorkingDays><DateRange><StartDate>2022-10-31</StartDate></DateRange></WorkingDays>",
    "<Holidays>",
    "<DateRange><StartDate>2022-10-24</StartDate><EndDate>2022-10-28</EndDate>",
    "<Description>Half Term</Description></DateRange>",
    "<DateRange><StartDate>2022-12-23</StartDate><EndDate>2023-01-03</EndDate></DateRange>",
    "<DateRange><StartDate>2023-02-13</StartDate><Description>Inset</Description></DateRange>",
    "</Holidays></ServicedOrganisation>"
  ))

  res <- import_ServicedOrganisations(so)
  expect_s3_class(res, "data.frame")
  expect_equal(nrow(res), 3)
  expect_equal(res$OrganisationCode, rep("SCH1", 3))
  expect_equal(res$WorkingDays.StartDate,
               as.Date(c("2022-09-05", "2022-10-31", NA)))
  expect_equal(res$WorkingDays.EndDate,
               as.Date(c("2022-10-21", "2022-10-31", NA)))
  expect_equal(res$Holidays.StartDate,
               as.Date(c("2022-10-24", "2022-12-23", "2023-02-13")))
  expect_equal(res$Holidays.EndDate,
               as.Date(c("2022-10-28", "2023-01-03", "2023-02-13")))
  expect_equal(res$Holidays.Description, c("Half Term", NA_character_, "Inset"))
})

test_that("import_ServicedOrganisations handles EndDate-only, empty elements, and full_import", {
  # EndDate only in Holidays
  so_end <- so_wrap(paste0(
    "<ServicedOrganisation><OrganisationCode>SCH1</OrganisationCode>",
    "<Holidays><DateRange><EndDate>2022-10-21</EndDate></DateRange></Holidays>",
    "</ServicedOrganisation>"
  ))
  r_end <- import_ServicedOrganisations(so_end)
  expect_equal(r_end$Holidays.StartDate, as.Date("2022-10-21"))
  expect_equal(r_end$Holidays.EndDate, as.Date("2022-10-21"))

  # Empty WorkingDays / Holidays / DateRange / ServicedOrganisations
  for (body in c(
    "",
    "<ServicedOrganisation><OrganisationCode>SCH1</OrganisationCode></ServicedOrganisation>",
    "<ServicedOrganisation><OrganisationCode>SCH1</OrganisationCode><WorkingDays/><Holidays/></ServicedOrganisation>",
    "<ServicedOrganisation><OrganisationCode>SCH1</OrganisationCode><WorkingDays><DateRange/></WorkingDays></ServicedOrganisation>"
  )) {
    r_empty <- import_ServicedOrganisations(so_wrap(body))
    expect_s3_class(r_empty, "data.frame")
    expect_equal(nrow(r_empty), 0)
    expect_true("OrganisationCode" %in% names(r_empty))
  }

  # full_import = TRUE across multiple ServicedOrganisations
  so_multi <- so_wrap(paste0(
    "<ServicedOrganisation><OrganisationCode>SCH1</OrganisationCode><Name>School 1</Name>",
    "<WorkingDays><DateRange><StartDate>2022-09-05</StartDate><EndDate>2022-10-21</EndDate></DateRange></WorkingDays>",
    "</ServicedOrganisation>",
    "<ServicedOrganisation><OrganisationCode>SCH2</OrganisationCode><Name>School 2</Name>",
    "<WorkingDays><DateRange><StartDate>2022-09-06</StartDate><EndDate>2022-10-22</EndDate></DateRange></WorkingDays>",
    "</ServicedOrganisation>"
  ))
  r_multi <- import_ServicedOrganisations(so_multi, full_import = TRUE)
  expect_equal(r_multi$OrganisationCode, c("SCH1", "SCH2"))
  expect_equal(r_multi$Name, c("School 1", "School 2"))
})

test_that("import_OperatingProfile preserves profiles with empty or mixed ServicedOrganisationDayType", {
  f <- mk_so_txc_file(
    paste0(
      "<ServicedOrganisations>",
      "<ServicedOrganisation><OrganisationCode>SCH1</OrganisationCode>",
      "<WorkingDays><DateRange><StartDate>2024-01-08</StartDate><EndDate>2024-01-12</EndDate></DateRange></WorkingDays>",
      "</ServicedOrganisation>",
      "<ServicedOrganisation><OrganisationCode>SCH2</OrganisationCode>",
      "<Holidays><DateRange><StartDate>2024-02-12</StartDate><EndDate>2024-02-16</EndDate></DateRange></Holidays>",
      "</ServicedOrganisation></ServicedOrganisations>"
    ),
    paste0(
      "<VehicleJourney><OperatingProfile>",
      "<RegularDayType><DaysOfWeek><MondayToFriday/></DaysOfWeek></RegularDayType>",
      "<ServicedOrganisationDayType><DaysOfOperation/></ServicedOrganisationDayType>",
      "</OperatingProfile><VehicleJourneyCode>VJ_EMPTY</VehicleJourneyCode>",
      "<ServiceRef>SVC1</ServiceRef><LineRef>L1</LineRef><JourneyPatternRef>JP1</JourneyPatternRef>",
      "<DepartureTime>08:00:00</DepartureTime></VehicleJourney>",
      "<VehicleJourney><OperatingProfile>",
      "<RegularDayType><DaysOfWeek><MondayToFriday/></DaysOfWeek></RegularDayType>",
      "<ServicedOrganisationDayType><DaysOfOperation>",
      "<WorkingDays><ServicedOrganisationRef>SCH1</ServicedOrganisationRef></WorkingDays>",
      "<Holidays><ServicedOrganisationRef>SCH2</ServicedOrganisationRef></Holidays>",
      "</DaysOfOperation></ServicedOrganisationDayType>",
      "</OperatingProfile><VehicleJourneyCode>VJ_MIX</VehicleJourneyCode>",
      "<ServiceRef>SVC1</ServiceRef><LineRef>L1</LineRef><JourneyPatternRef>JP1</JourneyPatternRef>",
      "<DepartureTime>09:00:00</DepartureTime></VehicleJourney>"
    )
  )
  on.exit(unlink(f), add = TRUE)

  obj <- transxchange_import(f)
  vj <- obj$VehicleJourneys
  vj_empty <- vj[vj$VehicleJourneyCode == "VJ_EMPTY", ]
  expect_equal(nrow(vj_empty), 1)
  expect_equal(vj_empty$DaysOfWeek, "MondayToFriday")
  expect_true(is.na(vj_empty$ServicedDaysOfOperation))

  vj_mix <- vj[vj$VehicleJourneyCode == "VJ_MIX", ]
  expect_equal(nrow(vj_mix), 2)
  expect_equal(vj_mix$ServicedDaysOfOperation, c("SCH1", "SCH2"))
  expect_equal(vj_mix$ServicedDaysOfOperationType, c("WorkingDays", "Holidays"))
})

test_that("transxchange2gtfs handles ServicedOrganisations edge cases cleanly offline", {
  cal <- data.frame(
    name = "Christmas Day",
    date = as.Date("2024-12-25"),
    Scotland = TRUE,
    EnglandWales = TRUE,
    stringsAsFactors = FALSE
  )
  naptan <- data.frame(
    stop_id = c("0100A", "0100B"),
    stop_code = c("A", "B"),
    stop_name = c("Stop A", "Stop B"),
    stop_lon = c(-1.5, -1.6),
    stop_lat = c(53.8, 53.9),
    stringsAsFactors = FALSE
  )

  # Multiple journeys sharing a ServicedOrganisation with multiple holiday ranges
  f1 <- mk_so_txc_file(
    paste0(
      "<ServicedOrganisations><ServicedOrganisation><OrganisationCode>SCH1</OrganisationCode>",
      "<Holidays>",
      "<DateRange><StartDate>2024-02-12</StartDate><EndDate>2024-02-16</EndDate></DateRange>",
      "<DateRange><StartDate>2024-04-01</StartDate><EndDate>2024-04-05</EndDate></DateRange>",
      "</Holidays></ServicedOrganisation></ServicedOrganisations>"
    ),
    paste0(
      "<VehicleJourney><OperatingProfile>",
      "<RegularDayType><DaysOfWeek><MondayToFriday/></DaysOfWeek></RegularDayType>",
      "<ServicedOrganisationDayType><DaysOfNonOperation><Holidays>",
      "<ServicedOrganisationRef>SCH1</ServicedOrganisationRef>",
      "</Holidays></DaysOfNonOperation></ServicedOrganisationDayType>",
      "</OperatingProfile><VehicleJourneyCode>VJ1</VehicleJourneyCode>",
      "<ServiceRef>SVC1</ServiceRef><LineRef>L1</LineRef><JourneyPatternRef>JP1</JourneyPatternRef>",
      "<DepartureTime>08:00:00</DepartureTime></VehicleJourney>",
      "<VehicleJourney><OperatingProfile>",
      "<RegularDayType><DaysOfWeek><MondayToFriday/></DaysOfWeek></RegularDayType>",
      "<ServicedOrganisationDayType><DaysOfNonOperation><Holidays>",
      "<ServicedOrganisationRef>SCH1</ServicedOrganisationRef>",
      "</Holidays></DaysOfNonOperation></ServicedOrganisationDayType>",
      "</OperatingProfile><VehicleJourneyCode>VJ2</VehicleJourneyCode>",
      "<ServiceRef>SVC1</ServiceRef><LineRef>L1</LineRef><JourneyPatternRef>JP1</JourneyPatternRef>",
      "<DepartureTime>09:00:00</DepartureTime></VehicleJourney>"
    )
  )
  on.exit(unlink(f1), add = TRUE)

  expect_no_warning(
    gtfs1 <- suppressMessages(transxchange2gtfs(
      path_in = f1, cal = cal, naptan = naptan,
      ncores = 1, try_mode = FALSE, silent = TRUE
    ))
  )
  expect_equal(nrow(gtfs1$trips), 2)
  expect_equal(gtfs1$calendar$monday, 1)
  expect_equal(gtfs1$calendar$saturday, 0)
  expect_true(all(c("20240212", "20240401") %in% gtfs1$calendar_dates$date))

  # Empty ServicedOrganisation dates still referenced by a journey
  f2 <- mk_so_txc_file(
    "<ServicedOrganisations><ServicedOrganisation><OrganisationCode>SCH1</OrganisationCode><WorkingDays/></ServicedOrganisation></ServicedOrganisations>",
    paste0(
      "<VehicleJourney><OperatingProfile>",
      "<RegularDayType><DaysOfWeek><MondayToFriday/></DaysOfWeek></RegularDayType>",
      "<ServicedOrganisationDayType><DaysOfOperation><WorkingDays>",
      "<ServicedOrganisationRef>SCH1</ServicedOrganisationRef>",
      "</WorkingDays></DaysOfOperation></ServicedOrganisationDayType>",
      "</OperatingProfile><VehicleJourneyCode>VJ1</VehicleJourneyCode>",
      "<ServiceRef>SVC1</ServiceRef><LineRef>L1</LineRef><JourneyPatternRef>JP1</JourneyPatternRef>",
      "<DepartureTime>08:00:00</DepartureTime></VehicleJourney>"
    )
  )
  on.exit(unlink(f2), add = TRUE)

  gtfs2 <- suppressMessages(transxchange2gtfs(
    path_in = f2, cal = cal, naptan = naptan,
    ncores = 1, try_mode = FALSE, silent = TRUE
  ))
  expect_equal(nrow(gtfs2$trips), 1)
})

test_that("exclude_trips drops trips whose start and end exclusions overlap", {
  trip <- data.frame(
    trip_id = "VJ1",
    StartDate = as.Date("2024-01-01"),
    EndDate = as.Date("2024-12-31"),
    DaysOfWeek = "MondayToFriday",
    stringsAsFactors = FALSE
  )
  exc <- list(VJ1 = data.frame(
    VehicleJourneyCode = "VJ1",
    StartDate = as.Date(c("2024-01-01", "2024-07-01")),
    EndDate = as.Date(c("2024-07-15", "2024-12-31")),
    stringsAsFactors = FALSE
  ))
  expect_equal(nrow(exclude_trips(trip, exc)), 0)

  # Middle exclusion wholly before a start exclusion is clipped away
  exc2 <- list(VJ1 = data.frame(
    VehicleJourneyCode = "VJ1",
    StartDate = as.Date(c("2024-01-01", "2024-01-10", "2024-03-01")),
    EndDate = as.Date(c("2024-02-01", "2024-01-15", "2024-03-05")),
    stringsAsFactors = FALSE
  ))
  res2 <- exclude_trips(trip, exc2)
  expect_equal(res2$StartDate, as.Date("2024-02-02"))
  expect_true(all(res2$exclude_days[[1]] >= res2$StartDate &
                  res2$exclude_days[[1]] <= res2$EndDate))
})
