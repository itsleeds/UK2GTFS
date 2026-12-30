# Regression tests for UK2GTFS#42:
# - NA coordinates/names and duplicate stop_ids in ATOC/TIPLOC stops
# - Bus-link / non-rail TIPLOCs (e.g. BSPSBUS with optional NA stop_code)
# - Unknown/unlocated stop_ids in stop_times (e.g. SOHA491, WMBYEFR)
# - Dangling transfers referencing filtered-out stops (e.g. ASHFKI)
# - gtfs_clean() / gtfs_force_valid() edge cases with 0-stop trips & dupes

msn_a_record <- function(name, tiploc, crs, east, north, mct = "05") {
  paste0(
    "A",
    "    ",
    sprintf("%-30s", name),
    "0",
    sprintf("%-7s", tiploc),
    sprintf("%-3s", crs),
    "   ",
    sprintf("%-3s", crs),
    sprintf("%-5s", east),
    " ",
    sprintf("%-5s", north),
    sprintf("%-2s", mct),
    strrep(" ", 16)
  )
}

ti_record <- function(tiploc, tps_desc = "", crs = "", desc = "") {
  paste0(
    "TI",
    sprintf("%-7s", tiploc),
    "00",
    "123456",
    "A",
    sprintf("%-26s", tps_desc),
    "12345",
    "    ",
    sprintf("%-3s", crs),
    sprintf("%-16s", desc),
    strrep(" ", 8)
  )
}

cif_line80 <- function(x) sprintf("%-80s", x)

make_issue42_atoc_dir <- function() {
  dir_path <- tempfile("atoc_issue42_")
  dir.create(dir_path, recursive = TRUE)

  # MSN file:
  # - Header A record (skipped by importMSN)
  # - CRDFCEN (CDF): valid OSGB coords (Cardiff)
  # - NWPT (NWP): valid OSGB coords (Newport)
  # - BRSTLTM (BRI): valid OSGB coords (Bristol)
  # - BSPSBUS (no CRS): valid OSGB coords, bus-link stop with NA stop_code
  # - RESCUED (RSC): valid OSGB coords, used to rescue an NA-coord custom stop
  # - ASHFKI (ASI): valid OSGB coords, unused by stop_times but referenced in FLF
  # - SOHA491 (no CRS): 00000/69999 missing coords -> must NOT emit NA stop
  # - DUMMY00 (no CRS): 10000/60000 sentinel (0,0 OSGB) -> must NOT emit ocean stop
  # - NONAME1 (NN1): valid coords, blank Station Name
  msn_lines <- c(
    msn_a_record("FILE-SPEC=05.00", "", "", "00000", "00000"),
    msn_a_record("CARDIFF CENTRAL", "CRDFCEN", "CDF", "13182", "61760"),
    msn_a_record("NEWPORT (SOUTH WALES)", "NWPT", "NWP", "13310", "61882"),
    msn_a_record("BRISTOL TEMPLE MEADS", "BRSTLTM", "BRI", "13596", "61724"),
    msn_a_record("Bishops Lydeard Lydeard Arms", "BSPSBUS", "", "13170", "61294"),
    msn_a_record("RESCUED STATION", "RESCUED", "RSC", "13400", "61750"),
    msn_a_record("ASHFORD INTERNATIONAL", "ASHFKI", "ASI", "16010", "61423"),
    msn_a_record("SOHAM SIGNAL 491", "SOHA491", "", "00000", "69999"),
    msn_a_record("ZERO ORIGIN SENTINEL", "DUMMY00", "", "10000", "60000"),
    msn_a_record("", "NONAME1", "NN1", "13250", "61800")
  )
  writeLines(msn_lines, file.path(dir_path, "test.msn"))

  # FLF file: includes transfer involving ASHFKI (which has no surviving stop_times)
  # and a valid transfer between CRDFCEN (CDF) and NWPT (NWP)
  flf_lines <- c(
    "ADDITIONAL LINK WALK BETWEEN CDF AND NWP IN 5 MINUTES",
    "ADDITIONAL LINK WALK BETWEEN CDF AND ASI IN 8 MINUTES",
    "END"
  )
  writeLines(flf_lines, file.path(dir_path, "test.flf"))

  # MCA file:
  # - Trip 1 (P10001): CRDFCEN -> NWPT -> SOHA491 (unlocated) -> BSPSBUS -> BRSTLTM
  #   Should survive with SOHA491 removed and BSPSBUS kept (stop_code = NA)
  # - Trip 2 (P10002): CRDFCEN -> SOHA491 (only 1 valid stop left after drop)
  #   Should be dropped completely along with its route/calendar
  # - Trip 3 (P10003): RESCUED -> NONAME1 (tests rescued coords + name fallback)
  mca_lines <- cif_line80(c(
    "HDTPS.UDFROC1.PD2605222205261200DFROC1       FA260523261212",
    ti_record("CRDFCEN", "CARDIFF CENTRAL", "CDF"),
    ti_record("NWPT", "NEWPORT", "NWP"),
    ti_record("BRSTLTM", "BRISTOL TEMPLE MEADS", "BRI"),
    ti_record("BSPSBUS", "Bishops Lydeard Lydeard Arms", ""),
    ti_record("RESCUED", "RESCUED STATION", "RSC"),
    ti_record("SOHA491", "SOHAM SIGNAL 491", ""),
    ti_record("NONAME1", "", "NN1", ""),
    # Trip 1
    "BSNP100012605232612121111100 POO1A01    123456789 DMU    100                   P",
    "BX         GWY                                                                  ",
    "LOCRDFCEN 0700 07001  ML     TB                                                 ",
    "LINWPT    0715 0716      071507162        T                                     ",
    "LISOHA491 0722 0723      072207232        T                                     ",
    "LIBSPSBUS 0730 0731      073007312        T                                     ",
    "LTBRSTLTM 0745 07453     TF                                                     ",
    # Trip 2 (only CRDFCEN + SOHA491 -> <2 valid stops)
    "BSNP100022605232612121111100 POO1A02    123456789 DMU    100                   P",
    "BX         GWY                                                                  ",
    "LOCRDFCEN 0800 08001  ML     TB                                                 ",
    "LTSOHA491 0815 08153     TF                                                     ",
    # Trip 3 (RESCUED + NONAME1 + ESJLEDS)
    "BSNP100032605232612121111100 POO1A03    123456789 DMU    100                   P",
    "BX         GWY                                                                  ",
    "LORESCUED 0900 09001  ML     TB                                                 ",
    "LINONAME1 0910 0911      091009112        T                                     ",
    "LTESJLEDS 0930 09303     TF                                                     ",
    "ZZ"
  ))
  writeLines(mca_lines, file.path(dir_path, "test.mca"))

  dir_path
}


test_that("station2stops excludes missing/sentinel coords, fills names, and deduplicates", {
  dir_path <- make_issue42_atoc_dir()
  on.exit(unlink(dir_path, recursive = TRUE), add = TRUE)

  msn <- importMSN(file.path(dir_path, "test.msn"), silent = TRUE)
  mca <- importMCA(file.path(dir_path, "test.mca"), full_import = TRUE, silent = TRUE)

  # Seed a duplicate TI record for CRDFCEN and an empty-name TIPLOC
  ti <- rbind(mca$TI, mca$TI[mca$TI$`TIPLOC code` == "CRDFCEN", ])
  res <- station2stops(station = msn$station, TI = ti)
  stops <- res$stops

  expect_false(anyNA(stops$stop_id))
  expect_false(anyNA(stops$stop_name))
  expect_false(anyNA(stops$stop_lat))
  expect_false(anyNA(stops$stop_lon))
  expect_false(any(duplicated(stops$stop_id)))

  # Unlocated and sentinel (10000, 60000) stops must not appear with NA or (0,0) coords
  expect_false("SOHA491" %in% stops$stop_id)
  expect_false("DUMMY00" %in% stops$stop_id)

  # Blank-name stop falls back to its TIPLOC code
  expect_equal(stops$stop_name[stops$stop_id == "NONAME1"], "NONAME1")
  # Bus-link stop keeps NA stop_code without NA coordinates or name
  expect_true("BSPSBUS" %in% stops$stop_id)
  expect_true(is.na(stops$stop_code[stops$stop_id == "BSPSBUS"]))
})


test_that("atoc2gtfs handles NA locations, duplicates, unknown stop_ids, and transfers (#42)", {
  dir_path <- make_issue42_atoc_dir()
  zip_path <- tempfile(fileext = ".zip")
  on.exit({
    unlink(dir_path, recursive = TRUE)
    unlink(zip_path)
  }, add = TRUE)
  zip::zipr(zip_path, list.files(dir_path, full.names = TRUE))

  # Custom locations mimicking tiplocs.rda edge cases:
  # - ESJLEDS duplicated (one with stop_code = "XES", one with NA)
  # - RESCUED with NA coordinates (should be rescued from MSN via missing_tiplocs = TRUE)
  # - CRDFCEN, NWPT, BRSTLTM present; BSPSBUS & NONAME1 added from MSN/TI
  locations_df <- data.frame(
    stop_id = c("CRDFCEN", "NWPT", "BRSTLTM", "ESJLEDS", "ESJLEDS", "RESCUED"),
    stop_code = c("CDF", "NWP", "BRI", NA_character_, "XES", "RSC"),
    stop_name = c("Cardiff Central", "Newport", "Bristol Temple Meads",
                  "ENGINE SHED JN.", "Engine Shed Junction", "Rescued"),
    stop_lat = c(51.4759, 51.5886, 51.4492, 53.78737, 53.78790, NA_real_),
    stop_lon = c(-3.1786, -3.0010, -2.5811, -1.55490, -1.55561, NA_real_),
    stringsAsFactors = FALSE
  )
  agency_df <- data.frame(
    agency_id = "GW",
    agency_name = "Great Western Railway",
    agency_url = "https://www.gwr.com",
    agency_timezone = "Europe/London",
    agency_lang = "en",
    stringsAsFactors = FALSE
  )

  expect_warning(
    gtfs <- suppressMessages(
      atoc2gtfs(
        path_in = zip_path,
        silent = TRUE,
        ncores = 1,
        locations = locations_df,
        agency = agency_df,
        transfers = TRUE,
        missing_tiplocs = TRUE
      )
    ),
    "SOHA491"
  )

  # Stops: no NA required columns, no duplicate stop_id, ESJLEDS kept with XES,
  # RESCUED recovered from MSN, BSPSBUS kept with NA stop_code, ASHFKI pruned
  expect_false(anyNA(gtfs$stops$stop_id))
  expect_false(anyNA(gtfs$stops$stop_name))
  expect_false(anyNA(gtfs$stops$stop_lat))
  expect_false(anyNA(gtfs$stops$stop_lon))
  expect_false(any(duplicated(gtfs$stops$stop_id)))
  expect_equal(gtfs$stops$stop_code[gtfs$stops$stop_id == "ESJLEDS"], "XES")
  expect_true("RESCUED" %in% gtfs$stops$stop_id)
  expect_true("BSPSBUS" %in% gtfs$stops$stop_id)
  expect_true(is.na(gtfs$stops$stop_code[gtfs$stops$stop_id == "BSPSBUS"]))
  expect_false("ASHFKI" %in% gtfs$stops$stop_id)
  expect_false("SOHA491" %in% gtfs$stops$stop_id)

  # Stop times & trips: SOHA491 gone, Trip 2 (<2 stops) gone, Trip 1 & Trip 3 survive
  expect_true(all(gtfs$stop_times$stop_id %in% gtfs$stops$stop_id))
  expect_equal(nrow(gtfs$trips), 2L)
  expect_equal(nrow(gtfs$routes), 2L)

  # Transfers: ASHFKI transfers pruned; only surviving stops appear
  expect_true(all(gtfs$transfers$from_stop_id %in% gtfs$stops$stop_id))
  expect_true(all(gtfs$transfers$to_stop_id %in% gtfs$stops$stop_id))
  expect_false(any(gtfs$transfers$to_stop_id == "ASHFKI"))

  # Internal validator reports zero Errors and zero Warnings
  val <- suppressMessages(gtfs_validate_internal(gtfs))
  expect_equal(sum(val$severity %in% c("Error", "Warning")), 0L)

  # Round-trip gtfs_write -> gtfs_read succeeds
  out_dir <- tempfile("gtfs_out42_")
  dir.create(out_dir, recursive = TRUE)
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)
  gtfs_write(gtfs, folder = out_dir, name = "feed")
  gtfs_back <- gtfs_read(file.path(out_dir, "feed.zip"))
  val_back <- suppressMessages(gtfs_validate_internal(gtfs_back))
  expect_equal(sum(val_back$severity %in% c("Error", "Warning")), 0L)
})


test_that("nr2gtfs deduplicates stops and strips unknown stop_times cleanly (#42)", {
  cif_gz <- tempfile(fileext = ".cif.gz")
  on.exit(unlink(cif_gz), add = TRUE)

  lines <- cif_line80(c(
    "HDTPS.UDFROC1.PD2605222205261200DFROC1       FA260523261212",
    "BSNP200012605232612121111100 POO1B01    123456789 DMU    100                   P",
    "BX         GWY                                                                  ",
    "LOCRDFCEN 0700 07001  ML     TB                                                 ",
    "LIWMBYEFR 0710 0711      071007112        T                                     ",
    "LTESJLEDS 0745 07453     TF                                                     ",
    "ZZ"
  ))
  con <- gzfile(cif_gz, open = "wt")
  writeLines(lines, con)
  close(con)

  locations_df <- data.frame(
    stop_id = c("CRDFCEN", "ESJLEDS", "ESJLEDS", "BADLOC"),
    stop_code = c("CDF", NA_character_, "XES", "BAD"),
    stop_name = c("Cardiff Central", NA_character_, "Engine Shed Junction", "Broken"),
    stop_lat = c(51.4759, 53.78737, 53.78790, NA_real_),
    stop_lon = c(-3.1786, -1.55490, -1.55561, NA_real_),
    stringsAsFactors = FALSE
  )
  agency_df <- data.frame(
    agency_id = "GW",
    agency_name = "Great Western Railway",
    agency_url = "https://www.gwr.com",
    agency_timezone = "Europe/London",
    agency_lang = "en",
    stringsAsFactors = FALSE
  )

  expect_warning(
    gtfs <- suppressMessages(
      nr2gtfs(cif_gz, silent = TRUE, locations = locations_df, agency = agency_df)
    ),
    "WMBYEFR"
  )

  expect_false(any(duplicated(gtfs$stops$stop_id)))
  expect_equal(gtfs$stops$stop_code[gtfs$stops$stop_id == "ESJLEDS"], "XES")
  expect_false("WMBYEFR" %in% gtfs$stop_times$stop_id)
  expect_true(all(gtfs$stop_times$stop_id %in% gtfs$stops$stop_id))

  val <- suppressMessages(gtfs_validate_internal(gtfs))
  expect_equal(sum(val$severity %in% c("Error", "Warning")), 0L)
})


test_that("longnames handles non-1 starting stop_sequence without error", {
  stops_df <- data.frame(
    stop_id = c("S2", "S3"),
    stop_name = c("Second Stop", "Third Stop"),
    stringsAsFactors = FALSE
  )
  stop_times <- data.table::data.table(
    trip_id = c(1L, 1L),
    stop_id = c("S2", "S3"),
    stop_sequence = c(2L, 3L),
    schedule = c(10L, 10L)
  )
  routes <- data.table::data.table(
    service_id = "UID1",
    trip_id = 1L,
    rowID = 10L,
    `ATOC Code` = "GW",
    `Train Status` = "P",
    `Train Category` = "OO",
    `Power Type` = "DMU",
    `Train Identity` = "1A01"
  )

  res <- longnames(routes = routes, stop_times = stop_times, stops = stops_df)
  expect_equal(res$route_long_name, "Train from Second Stop to Third Stop")
  expect_equal(res$route_short_name, "Third Stop")
})


test_that("gtfs_clean and gtfs_force_valid remove 0-stop trips and duplicate stop_ids", {
  gtfs <- list(
    agency = data.frame(
      agency_id = "A1", agency_name = "Agency",
      agency_url = "https://example.com", agency_timezone = "Europe/London",
      stringsAsFactors = FALSE
    ),
    stops = data.frame(
      stop_id = c("S1", "S1", "S2", "S3"),
      stop_code = c(NA_character_, "C1", "C2", "C3"),
      stop_name = c("Stop 1", "Stop 1", NA_character_, "Unlocated"),
      stop_lat = c(51.5, 51.5, 51.6, NA_real_),
      stop_lon = c(-0.1, -0.1, -0.2, NA_real_),
      stringsAsFactors = FALSE
    ),
    routes = data.frame(
      route_id = c("R1", "R2"), agency_id = "A1",
      route_short_name = c("1", "2"), route_long_name = c("One", "Two"),
      route_type = 2L, stringsAsFactors = FALSE
    ),
    trips = data.frame(
      route_id = c("R1", "R2"), service_id = "SV1",
      trip_id = c("T1", "T_ZERO"), stringsAsFactors = FALSE
    ),
    stop_times = data.frame(
      trip_id = c("T1", "T1", "T_ZERO", "T_ZERO"),
      arrival_time = c("10:00:00", "10:10:00", "11:00:00", "11:10:00"),
      departure_time = c("10:00:00", "10:10:00", "11:00:00", "11:10:00"),
      stop_id = c("S1", "S2", "S3", "SOHA491"),
      stop_sequence = c(1L, 2L, 1L, 2L),
      stringsAsFactors = FALSE
    ),
    calendar = data.frame(
      service_id = "SV1", monday = 1L, tuesday = 1L, wednesday = 1L,
      thursday = 1L, friday = 1L, saturday = 0L, sunday = 0L,
      start_date = "20240101", end_date = "20241231", stringsAsFactors = FALSE
    ),
    calendar_dates = data.frame(
      service_id = character(), date = character(),
      exception_type = integer(), stringsAsFactors = FALSE
    )
  )

  cl <- suppressMessages(gtfs_clean(gtfs))
  expect_false(any(duplicated(cl$stops$stop_id)))
  expect_equal(cl$stops$stop_code[cl$stops$stop_id == "S1"], "C1")
  expect_equal(cl$trips$trip_id, "T1")

  fv <- suppressMessages(gtfs_force_valid(gtfs))
  expect_false(any(duplicated(fv$stops$stop_id)))
  expect_equal(fv$stops$stop_code[fv$stops$stop_id == "S1"], "C1")
  expect_equal(fv$stops$stop_name[fv$stops$stop_id == "S2"], "S2")
  expect_equal(fv$trips$trip_id, "T1")
  val <- suppressMessages(gtfs_validate_internal(fv))
  expect_equal(sum(val$severity %in% c("Error", "Warning")), 0L)
})


test_that("atoc2gtfs with locations = 'file' produces valid stops and handles 0 surviving trips", {
  dir_path <- make_issue42_atoc_dir()
  zip_path <- tempfile(fileext = ".zip")
  on.exit({
    unlink(dir_path, recursive = TRUE)
    unlink(zip_path)
  }, add = TRUE)
  zip::zipr(zip_path, list.files(dir_path, full.names = TRUE))

  agency_df <- data.frame(
    agency_id = "GW",
    agency_name = "Great Western Railway",
    agency_url = "https://www.gwr.com",
    agency_timezone = "Europe/London",
    agency_lang = "en",
    stringsAsFactors = FALSE
  )

  # Using locations = "file" directly: ESJLEDS is in Trip 3's stop_times but
  # absent from MSN/TI here, so it triggers a warning along with SOHA491 and
  # Trip 3 still survives with RESCUED -> NONAME1.
  expect_warning(
    gtfs <- suppressMessages(
      atoc2gtfs(
        path_in = zip_path,
        silent = TRUE,
        ncores = 1,
        locations = "file",
        agency = agency_df,
        transfers = FALSE
      )
    ),
    "SOHA491"
  )
  val <- suppressMessages(gtfs_validate_internal(gtfs))
  expect_equal(sum(val$severity %in% c("Error", "Warning")), 0L)
  expect_false(anyNA(gtfs$stops$stop_name))
  expect_false(anyNA(gtfs$stops$stop_lat))
  expect_false(anyNA(gtfs$stops$stop_lon))

  # Edge case: when all trips drop below 2 valid stops, schedule2routes returns
  # clean empty tables instead of crashing on 1:0 or longnames().
  only_short_cif <- tempfile(fileext = ".cif.gz")
  on.exit(unlink(only_short_cif), add = TRUE)
  lines <- cif_line80(c(
    "HDTPS.UDFROC1.PD2605222205261200DFROC1       FA260523261212",
    "BSNP300012605232612121111100 POO1C01    123456789 DMU    100                   P",
    "BX         GWY                                                                  ",
    "LOCRDFCEN 0700 07001  ML     TB                                                 ",
    "LTSOHA491 0745 07453     TF                                                     ",
    "ZZ"
  ))
  con <- gzfile(only_short_cif, open = "wt")
  writeLines(lines, con)
  close(con)

  locs <- data.frame(
    stop_id = "CRDFCEN", stop_code = "CDF", stop_name = "Cardiff Central",
    stop_lat = 51.4759, stop_lon = -3.1786, stringsAsFactors = FALSE
  )
  expect_warning(
    gtfs_empty <- suppressMessages(
      nr2gtfs(only_short_cif, silent = TRUE, locations = locs, agency = agency_df)
    ),
    "SOHA491"
  )
  expect_equal(nrow(gtfs_empty$trips), 0L)
  expect_equal(nrow(gtfs_empty$stop_times), 0L)
  expect_equal(nrow(gtfs_empty$stops), 0L)
})

