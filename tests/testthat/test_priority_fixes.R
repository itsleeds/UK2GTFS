test_that("txc_join_naptan handles NULL naptan when stop_locations = 'txc'", {
  stops <- data.frame(stop_id = c("450010001", "450010002"), stringsAsFactors = FALSE)
  res <- txc_join_naptan(stops, NULL)
  expect_equal(res$stop_id, c("450010001", "450010002"))
  expect_true(all(c("stop_code", "stop_name", "stop_lon", "stop_lat") %in% names(res)))
  expect_true(all(is.na(res$stop_lon)))
  expect_true(all(is.na(res$stop_lat)))
})

test_that("transxchange2gtfs accepts a single .xml file and naptan = NULL with stop_locations = 'txc'", {
  td <- tempfile("txc_single_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  xml_path <- file.path(td, "single_service.xml")
  writeLines(paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<TransXChange xmlns="http://www.transxchange.org.uk/" ',
    'CreationDateTime="2026-01-01T00:00:00" ',
    'ModificationDateTime="2026-01-01T00:00:00" SchemaVersion="2.4">',
    '<StopPoints>',
    '<StopPoint CreationDateTime="2026-01-01T00:00:00"><AtcoCode>450010001</AtcoCode>',
    '<Descriptor><CommonName>Stop A</CommonName></Descriptor>',
    '<Place><NptgLocalityRef>E0034469</NptgLocalityRef>',
    '<Location><Translation><Longitude>-1.55</Longitude><Latitude>53.80</Latitude></Translation></Location></Place>',
    '<StopClassification><StopType>BCT</StopType></StopClassification></StopPoint>',
    '<StopPoint CreationDateTime="2026-01-01T00:00:00"><AtcoCode>450010002</AtcoCode>',
    '<Descriptor><CommonName>Stop B</CommonName></Descriptor>',
    '<Place><NptgLocalityRef>E0034469</NptgLocalityRef>',
    '<Location><Translation><Longitude>-1.54</Longitude><Latitude>53.81</Latitude></Translation></Location></Place>',
    '<StopClassification><StopType>BCT</StopType></StopClassification></StopPoint>',
    '</StopPoints>',
    '<JourneyPatternSections><JourneyPatternSection id="JPS1">',
    '<JourneyPatternTimingLink id="JPTL1">',
    '<From><StopPointRef>450010001</StopPointRef><TimingStatus>PTP</TimingStatus></From>',
    '<To><StopPointRef>450010002</StopPointRef><TimingStatus>PTP</TimingStatus></To>',
    '<RouteLinkRef>RL1</RouteLinkRef><RunTime>PT5M</RunTime>',
    '</JourneyPatternTimingLink></JourneyPatternSection></JourneyPatternSections>',
    '<Operators><Operator id="O1"><NationalOperatorCode>TSTO</NationalOperatorCode>',
    '<OperatorCode>TSTO</OperatorCode><OperatorShortName>Test Buses</OperatorShortName></Operator></Operators>',
    '<Services><Service><ServiceCode>S1</ServiceCode>',
    '<Lines><Line id="L1"><LineName>1</LineName></Line></Lines>',
    '<OperatingPeriod><StartDate>2026-01-05</StartDate><EndDate>2026-12-20</EndDate></OperatingPeriod>',
    '<OperatingProfile><RegularDayType><DaysOfWeek><Monday/></DaysOfWeek></RegularDayType></OperatingProfile>',
    '<RegisteredOperatorRef>O1</RegisteredOperatorRef>',
    '<StopRequirements><NoNewStopsRequired/></StopRequirements>',
    '<Mode>bus</Mode><PublicUse>true</PublicUse>',
    '<StandardService><Origin>A</Origin><Destination>B</Destination>',
    '<JourneyPattern id="JP1"><DestinationDisplay>B</DestinationDisplay>',
    '<Direction>outbound</Direction><JourneyPatternSectionRefs>JPS1</JourneyPatternSectionRefs></JourneyPattern>',
    '</StandardService></Service></Services>',
    '<VehicleJourneys><VehicleJourney><PrivateCode>VJ1</PrivateCode><VehicleJourneyCode>VJ1</VehicleJourneyCode>',
    '<ServiceRef>S1</ServiceRef><LineRef>L1</LineRef><JourneyPatternRef>JP1</JourneyPatternRef>',
    '<DepartureTime>07:00:00</DepartureTime></VehicleJourney></VehicleJourneys>',
    '</TransXChange>'
  ), xml_path)

  cal <- data.frame(
    name = "New Year's Day",
    date = as.Date("2026-01-01"),
    stringsAsFactors = FALSE
  )

  gtfs <- transxchange2gtfs(
    path_in = xml_path,
    silent = TRUE,
    ncores = 1,
    cal = cal,
    naptan = NULL,
    stop_locations = "txc"
  )

  expect_type(gtfs, "list")
  expect_equal(nrow(gtfs$stops), 2L)
  expect_false(any(is.na(gtfs$stops$stop_lon)))
  expect_false(any(is.na(gtfs$stops$stop_lat)))
})

test_that("update_data does not download or downgrade when check_data fails or local data is newer", {
  downloaded <- FALSE

  testthat::with_mocked_bindings(
    check_data = function(timeout = 60, default_tag = NULL) {
      list(
        status = "error",
        date_package = as.Date("2025-01-01"),
        date = as.Date(NA),
        tag_name = NA_character_,
        package_location = tempdir()
      )
    },
    download_data = function(...) {
      downloaded <<- TRUE
    },
    {
      expect_message(update_data(timeout = 1), "Skipping UK2GTFS data update")
      expect_false(downloaded)
    }
  )

  testthat::with_mocked_bindings(
    check_data = function(timeout = 60, default_tag = NULL) {
      list(
        status = "ok",
        date_package = as.Date("2026-06-01"),
        date = as.Date("2025-01-01"),
        tag_name = "v0.1.6",
        package_location = tempdir()
      )
    },
    download_data = function(...) {
      downloaded <<- TRUE
    },
    {
      expect_message(update_data(timeout = 1), "up to date")
      expect_false(downloaded)
    }
  )
})

test_that("CRAN-safe defaults: no auto-download on load and writable user cache dir", {
  old_opt <- getOption("UK2GTFS_opt_updateCachedDataOnLibaryLoad")
  on.exit(options(UK2GTFS_opt_updateCachedDataOnLibaryLoad = old_opt), add = TRUE)
  options(UK2GTFS_opt_updateCachedDataOnLibaryLoad = NULL)
  expect_false(UK2GTFS_option_updateCachedDataOnLibaryLoad())

  old_env <- Sys.getenv("UK2GTFS_DATA_DIR", unset = NA_character_)
  on.exit({
    if (is.na(old_env)) Sys.unsetenv("UK2GTFS_DATA_DIR") else Sys.setenv(UK2GTFS_DATA_DIR = old_env)
  }, add = TRUE)

  custom_dir <- file.path(tempdir(), "uk2gtfs_custom_cache")
  Sys.setenv(UK2GTFS_DATA_DIR = custom_dir)
  expect_equal(uk2gtfs_data_dir(), custom_dir)

  Sys.unsetenv("UK2GTFS_DATA_DIR")
  expect_false(identical(uk2gtfs_data_dir(), system.file("extdata", package = "UK2GTFS")))
})
