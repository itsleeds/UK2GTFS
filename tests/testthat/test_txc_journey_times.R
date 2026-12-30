# Files on the Bus Open Data Service often give a zero RunTime on every link of
# a journey pattern, and the real times on each vehicle journey, in
# VehicleJourneyTimingLinks. Those used not to be read, so every stop of such a
# trip had the time it set off (First, Transdev and others, October 2026).

jt_link <- function(ref, run = NULL, from = "", to = "") {
  paste0('<VehicleJourneyTimingLink id="V', ref, '"><JourneyPatternTimingLinkRef>', ref,
         '</JourneyPatternTimingLinkRef>',
         if (!is.null(run)) paste0("<RunTime>", run, "</RunTime>"),
         if (nzchar(from)) paste0("<From>", from, "</From>"),
         if (nzchar(to)) paste0("<To>", to, "</To>"), '</VehicleJourneyTimingLink>')
}

jt_journey <- function(code, depart, links = "", pattern = "JP1", ref = NULL) {
  paste0('<VehicleJourney><PrivateCode>', code, '</PrivateCode>',
         '<VehicleJourneyCode>', code, '</VehicleJourneyCode>',
         '<ServiceRef>AAA</ServiceRef><LineRef>L1</LineRef>',
         if (!is.null(pattern)) paste0('<JourneyPatternRef>', pattern, '</JourneyPatternRef>'),
         if (!is.null(ref)) paste0('<VehicleJourneyRef>', ref, '</VehicleJourneyRef>'),
         '<DepartureTime>', depart, '</DepartureTime>', links, '</VehicleJourney>')
}

# Four stops, A to D, in two sections
jt_file <- function(journeys, run = c("PT0S", "PT0S", "PT0S"), wait = "") {
  link <- function(i) {
    paste0('<JourneyPatternTimingLink id="JPTL', i, '"><From><StopPointRef>', LETTERS[i],
           '</StopPointRef><TimingStatus>PTP</TimingStatus></From><To>', if (i == 2) wait,
           '<StopPointRef>', LETTERS[i + 1], '</StopPointRef><TimingStatus>PTP</TimingStatus></To>',
           '<RouteLinkRef>RL', i, '</RouteLinkRef><RunTime>', run[i], '</RunTime></JourneyPatternTimingLink>')
  }
  paste0(
    '<?xml version="1.0" encoding="UTF-8"?><TransXChange xmlns="http://www.transxchange.org.uk/" ',
    'CreationDateTime="2026-01-01T00:00:00" ModificationDateTime="2026-01-01T00:00:00" SchemaVersion="2.4">',
    '<StopPoints>', paste0('<AnnotatedStopPointRef><StopPointRef>', LETTERS[1:4],
      '</StopPointRef><CommonName>Stop</CommonName></AnnotatedStopPointRef>', collapse = ""), '</StopPoints>',
    '<JourneyPatternSections><JourneyPatternSection id="JPS1">', link(1), link(2), '</JourneyPatternSection>',
    '<JourneyPatternSection id="JPS2">', link(3), '</JourneyPatternSection></JourneyPatternSections>',
    '<Operators><Operator id="O1"><NationalOperatorCode>TSTO</NationalOperatorCode><OperatorCode>TSTO</OperatorCode>',
    '<OperatorShortName>Test Buses</OperatorShortName></Operator></Operators>',
    '<Services><Service><ServiceCode>AAA</ServiceCode><Lines><Line id="L1"><LineName>1</LineName></Line></Lines>',
    '<OperatingPeriod><StartDate>2026-01-05</StartDate><EndDate>2026-12-20</EndDate></OperatingPeriod>',
    '<OperatingProfile><RegularDayType><DaysOfWeek><Monday/></DaysOfWeek></RegularDayType></OperatingProfile>',
    '<RegisteredOperatorRef>O1</RegisteredOperatorRef><Mode>bus</Mode>',
    '<StandardService><Origin>A</Origin><Destination>D</Destination><JourneyPattern id="JP1">',
    '<Direction>outbound</Direction><JourneyPatternSectionRefs>JPS1</JourneyPatternSectionRefs>',
    '<JourneyPatternSectionRefs>JPS2</JourneyPatternSectionRefs></JourneyPattern></StandardService></Service></Services>',
    '<VehicleJourneys>', paste(journeys, collapse = ""), '</VehicleJourneys></TransXChange>')
}

jt_import <- function(xml) {
  f <- tempfile(fileext = ".xml")
  on.exit(unlink(f))
  writeLines(xml, f)
  transxchange_import(f)
}

jt_cal <- data.frame(name = "LateSummerBankHolidayNotScotland", date = as.Date("2026-08-31"),
                     EnglandWales = TRUE, Scotland = FALSE, stringsAsFactors = FALSE)

# Arrival (or departure) times by trip, as "HH:MM:SS" vectors in stop order
jt_times <- function(xml, column = "arrival_time") {
  st <- UK2GTFS:::transxchange_export(jt_import(xml), cal = jt_cal)$stop_times
  st <- st[order(st$trip_id, as.integer(st$stop_sequence)), ]
  split(st[[column]], st$trip_id)
}

real <- c(jt_link("JPTL1", "PT2M"), jt_link("JPTL2", "PT3M30S"), jt_link("JPTL3", "PT5M"))

test_that("a journey's own running times replace its pattern's", {
  x <- jt_times(jt_file(jt_journey("V1", "07:00:00", paste(real, collapse = ""))))
  expect_equal(x$V1, c("07:00:00", "07:02:00", "07:05:30", "07:10:30"))
})

test_that("two journeys on one pattern can have different times", {
  x <- jt_times(jt_file(c(
    jt_journey("V1", "07:00:00", paste(real, collapse = "")),
    jt_journey("V2", "08:00:00", paste0(jt_link("JPTL1", "PT4M"), jt_link("JPTL2", "PT4M"), jt_link("JPTL3", "PT4M"))),
    jt_journey("V3", "09:00:00")), run = c("PT1M", "PT1M", "PT1M")))
  expect_equal(x$V1, c("07:00:00", "07:02:00", "07:05:30", "07:10:30"))
  expect_equal(x$V2, c("08:00:00", "08:04:00", "08:08:00", "08:12:00"))
  expect_equal(x$V3, c("09:00:00", "09:01:00", "09:02:00", "09:03:00"))
})

test_that("journeys with the same times share one copy of the pattern", {
  obj <- jt_import(jt_file(c(jt_journey("V1", "07:00:00", paste(real, collapse = "")),
                             jt_journey("V2", "08:00:00", paste(real, collapse = "")))))
  y <- UK2GTFS:::apply_vehiclejourney_links(obj$VehicleJourneysTimingLinks, obj$VehicleJourneys,
                                            obj$JourneyPatternSections, obj$StandardService)
  expect_equal(length(unique(y$VehicleJourneys$JourneyPatternRef)), 1L)
  expect_equal(nrow(y$JourneyPatternSections), 6L)
})

test_that("links a journey leaves out, and values a link leaves out, stay as the pattern has them", {
  x <- jt_file(jt_journey("V1", "07:00:00", paste0(
    jt_link("JPTL1", to = "<WaitTime>PT1M</WaitTime>"), jt_link("JPTL3", "PT9M"))),
    run = c("PT1M", "PT2M", "PT3M"), wait = "<WaitTime>PT30S</WaitTime>")
  expect_equal(jt_times(x)$V1, c("07:00:00", "07:01:00", "07:04:00", "07:13:30"))
  expect_equal(jt_times(x, "departure_time")$V1, c("07:00:00", "07:02:00", "07:04:30", "07:13:30"))
})

test_that("a zero a journey gives is used, not taken as missing", {
  x <- jt_file(jt_journey("V1", "07:00:00", paste0(
    jt_link("JPTL1", "PT0S"), jt_link("JPTL2", to = "<WaitTime>PT0S</WaitTime>"))),
    run = c("PT5M", "PT2M", "PT3M"), wait = "<WaitTime>PT4M</WaitTime>")
  expect_equal(jt_times(x)$V1, c("07:00:00", "07:00:00", "07:02:00", "07:05:00"))
})

test_that("a journey can pass a stop its pattern calls at", {
  x <- jt_file(jt_journey("V1", "07:00:00", paste0(
    jt_link("JPTL1", "PT2M", to = "<Activity>pass</Activity>"), jt_link("JPTL2", "PT3M"), jt_link("JPTL3", "PT4M"))))
  expect_equal(jt_times(x)$V1, c("07:00:00", "07:05:00", "07:09:00"))
})

test_that("a journey referring to another takes its times, unless it has its own", {
  x <- jt_times(jt_file(c(
    jt_journey("V1", "07:00:00", paste(real, collapse = "")),
    jt_journey("V2", "08:00:00", ref = "V1"),
    jt_journey("V3", "09:00:00", pattern = NULL, ref = "V2"),
    jt_journey("V4", "10:00:00", paste0(jt_link("JPTL1", "PT1M"), jt_link("JPTL2", "PT1M"), jt_link("JPTL3", "PT1M")), ref = "V1"))))
  expect_equal(x$V2, c("08:00:00", "08:02:00", "08:05:30", "08:10:30"))
  expect_equal(x$V3, c("09:00:00", "09:02:00", "09:05:30", "09:10:30"))
  expect_equal(x$V4, c("10:00:00", "10:01:00", "10:02:00", "10:03:00"))
})

test_that("a file with no journey times is left exactly as it was", {
  obj <- jt_import(jt_file(c(jt_journey("V1", "07:00:00"), jt_journey("V2", "08:00:00")), run = c("PT1M", "PT2M", "PT3M")))
  expect_null(obj$VehicleJourneysTimingLinks)
  y <- UK2GTFS:::apply_vehiclejourney_links(NULL, obj$VehicleJourneys, obj$JourneyPatternSections, obj$StandardService)
  expect_identical(y$VehicleJourneys, obj$VehicleJourneys)
  expect_identical(y$JourneyPatternSections, obj$JourneyPatternSections)
  expect_identical(y$StandardService, obj$StandardService)
})

test_that("links that name nothing in the pattern are counted in a warning", {
  x <- jt_file(jt_journey("V1", "07:00:00", paste0(paste(real, collapse = ""), jt_link("JPTL9", "PT1M"))))
  expect_warning(y <- jt_times(x), "1 VehicleJourneyTimingLinks name no link")
  expect_equal(y$V1, c("07:00:00", "07:02:00", "07:05:30", "07:10:30"))
})

test_that("trips with no running time at all are counted in a warning", {
  st <- data.frame(trip_id = c("a", "a", "b", "b", "c"),
                   arrival_time = c("07:00:00", "07:00:00", "08:00:00", "08:05:00", "09:00:00"),
                   departure_time = c("07:00:00", "07:00:00", "08:00:00", "08:05:00", "09:00:00"))
  expect_warning(n <- UK2GTFS:::warn_instant_trips(st), "1 of 3 trips")
  expect_equal(n, 1L)
  expect_silent(UK2GTFS:::warn_instant_trips(st[st$trip_id != "a", ]))
})

test_that("the count of trips with no running time works on a converted timetable", {
  # Whole-minute times, as Periods: only the minutes differ, not the seconds
  st <- data.frame(trip_id = c("a", "a", "b", "b"))
  st$arrival_time <- lubridate::hms(c("07:00:00", "07:00:00", "08:00:00", "08:05:00"))
  st$departure_time <- st$arrival_time
  expect_warning(n <- UK2GTFS:::warn_instant_trips(st), "1 of 2 trips")
  expect_equal(n, 1L)
  expect_silent(UK2GTFS:::warn_instant_trips(st[st$trip_id == "b", ]))
})
