# Tests for rail public_only filtering (#92), origin activity code parsing (#56),
# and activity code combinations such as 'D,U' (#67).

# Helper: pad or trim a CIF record line to the standard 80-character width.
cif_pad80 <- function(lines) {
  sprintf("%-80s", lines)
}

# Exact Wentloog (Cardiff) -> Stoke Gifford freight schedule from Issue #92
# (Train Status = 'F', Train Category = 'ZZ', origin TB, terminus TF).
issue92_freight_cif <- function() {
  cif_pad80(c(
    "BSNH375022605232612120000010 FZZ0C51    154606066 D      075                   P",
    "BX         ZZY                                                                  ",
    "LOWENTLOG 0732 0000   RL     TB                                                 ",
    "LIMSHFILD           0736 00000000                                               ",
    "LIEBBWJ             0740H00000000                                               ",
    "LIGAERJ             0742H00000000   UR                                          ",
    "LINWPTRTG           0744 00000000URLRL                                          ",
    "LIMAINDWJ           0745H00000000                                               ",
    "LIMAINDEJ           0746 00000000   RL                                          ",
    "LILWERWJN           0748H00000000                                               ",
    "LILLWESWE           0753 00000000                                               ",
    "LISEVTNLJ           0759H000000004                                              ",
    "LISEVTNLW           0800H00000000                                               ",
    "LISEVTNLE           0805H00000000                                               ",
    "LIPILNING           0807H000000001                    1  H                      ",
    "LIPATCHWY           0812 000000001                      1                       ",
    "LIBRSTPWY 0815 0831      00000000UPL      OPRMA                                 ",
    "LISTKG589 0833 0839      00000000         OPRM                                  ",
    "LTSTKGFHH 0842 0000      TF                                                     "
  ))
}

# Minimal passenger schedule (Train Status = 'P', Train Category = 'OO')
sample_passenger_cif <- function(uid = "P12345", status = "P", category = "OO",
                                 lo_activity = "TB          ",
                                 li_activity = "T           ",
                                 lt_activity = "TF          ") {
  bs <- paste0(
    "BSN", sprintf("%-6s", uid),
    "2605232612121111100 ", status, sprintf("%-2s", category),
    "1A01    123456789 DMU    100                   P"
  )
  bx <- "BX         GWY                                                                  "
  lo <- paste0("LOCRDFCEN 0700 07001  ML     ", sprintf("%-12s", lo_activity))
  li <- paste0("LINWPT    0715 0716      071507162        ", sprintf("%-12s", li_activity))
  lt <- paste0("LTBRSTLTM 0745 07453     ", sprintf("%-12s", lt_activity))
  cif_pad80(c(bs, bx, lo, li, lt))
}

# Minimal STP cancellation record (blank Train Status, STP indicator = 'C' at col 80)
sample_cancel_cif <- function(uid) {
  paste0(
    "BSN", sprintf("%-6s", uid),
    "2606012606011000000", strrep(" ", 51), "C"
  )
}

write_cif <- function(lines, gz = FALSE) {
  header <- cif_pad80("HDTPS.UDFROC1.PD2605222205261200DFROC1       FA260523261212")
  trailer <- cif_pad80("ZZ")
  all_lines <- c(header, lines, trailer)
  if (gz) {
    path <- tempfile(fileext = ".cif.gz")
    con <- gzfile(path, open = "wt")
    on.exit(close(con), add = TRUE)
    writeLines(all_lines, con)
  } else {
    path <- tempfile(fileext = ".mca")
    writeLines(all_lines, path)
  }
  path
}


test_that("importMCA(public_only = TRUE) excludes freight schedules from Issue #92", {
  cif_path <- write_cif(c(
    sample_passenger_cif("P12345"),
    sample_cancel_cif("P12345"),
    issue92_freight_cif(),
    sample_cancel_cif("H37502")
  ))
  on.exit(unlink(cif_path), add = TRUE)

  mca_pub <- importMCA(cif_path, silent = TRUE, public_only = TRUE)

  # Freight schedule and its stops (WENTLOG, STKGFHH) must be excluded
  expect_false("H37502" %in% mca_pub$schedule$`Train UID`)
  expect_false(any(c("WENTLOG", "STKGFHH") %in% mca_pub$stop_times$Location))

  # Passenger schedule and its STP cancellation must be retained
  expect_true("P12345" %in% mca_pub$schedule$`Train UID`)
  expect_equal(nrow(mca_pub$schedule), 2L)
  expect_setequal(as.character(mca_pub$schedule$`STP indicator`), c("P", "C"))
  expect_equal(mca_pub$stop_times$Location, c("CRDFCEN", "NWPT", "BRSTLTM"))

  # With public_only = FALSE, both freight and passenger schedules are preserved
  mca_all <- importMCA(cif_path, silent = TRUE, public_only = FALSE)
  expect_true(all(c("P12345", "H37502") %in% mca_all$schedule$`Train UID`))
  expect_true(all(c("WENTLOG", "STKGFHH", "CRDFCEN", "BRSTLTM") %in% mca_all$stop_times$Location))
})


test_that("filter_public_schedules handles all CIF Train Status codes", {
  statuses <- c("B", "P", "S", "1", "4", "5", "F", "T", "2", "3")
  uids <- sprintf("U%05d", seq_along(statuses))
  lines <- unlist(Map(
    function(u, s) sample_passenger_cif(uid = u, status = s),
    uids, statuses
  ))
  cif_path <- write_cif(lines)
  on.exit(unlink(cif_path), add = TRUE)

  mca_pub <- importMCA(cif_path, silent = TRUE, public_only = TRUE)
  expect_setequal(
    as.character(mca_pub$schedule$`Train Status`),
    c("B", "P", "S", "1", "4", "5")
  )
  expect_false(any(as.character(mca_pub$schedule$`Train Status`) %in% c("F", "T", "2", "3")))

  mca_all <- importMCA(cif_path, silent = TRUE, public_only = FALSE)
  expect_setequal(as.character(mca_all$schedule$`Train Status`), statuses)
})


test_that("nr2gtfs(public_only = TRUE) excludes freight trains end-to-end (#92)", {
  cif_gz <- write_cif(c(
    sample_passenger_cif("P12345"),
    issue92_freight_cif()
  ), gz = TRUE)
  on.exit(unlink(cif_gz), add = TRUE)

  stops_df <- data.frame(
    stop_id = c("CRDFCEN", "NWPT", "BRSTLTM", "WENTLOG", "STKGFHH",
                "BRSTPWY", "STKG589"),
    stop_code = c("CDF", "NWP", "BRI", NA, NA, "BPW", NA),
    stop_name = c("Cardiff Central", "Newport", "Bristol Temple Meads",
                  "Wentloog Freight Terminal", "Stoke Gifford",
                  "Bristol Parkway", "Stoke Gifford 589"),
    stop_lat = c(51.4759, 51.5886, 51.4492, 51.5110, 51.5150, 51.5137, 51.5145),
    stop_lon = c(-3.1786, -3.0010, -2.5811, -3.0950, -2.5430, -2.5422, -2.5425),
    stringsAsFactors = FALSE
  )
  agency_df <- data.frame(
    agency_id = c("GW", "ZZ"),
    agency_name = c("Great Western Railway", "Freight"),
    agency_url = c("https://www.gwr.com", "https://example.com"),
    agency_timezone = c("Europe/London", "Europe/London"),
    agency_lang = c("en", "en"),
    stringsAsFactors = FALSE
  )

  gtfs_pub <- suppressWarnings(suppressMessages(
    nr2gtfs(cif_gz, silent = TRUE, locations = stops_df,
            agency = agency_df, public_only = TRUE)
  ))

  expect_equal(nrow(gtfs_pub$trips), 1L)
  expect_false(anyNA(gtfs_pub$routes$route_type))
  expect_false(any(c("WENTLOG", "STKGFHH") %in% gtfs_pub$stop_times$stop_id))
  expect_false(any(c("WENTLOG", "STKGFHH") %in% gtfs_pub$stops$stop_id))
  expect_equal(gtfs_pub$stop_times$stop_id, c("CRDFCEN", "NWPT", "BRSTLTM"))

  gtfs_all <- suppressWarnings(suppressMessages(
    nr2gtfs(cif_gz, silent = TRUE, locations = stops_df,
            agency = agency_df, public_only = FALSE)
  ))
  expect_equal(nrow(gtfs_all$trips), 2L)
  expect_true(all(c("WENTLOG", "STKGFHH") %in% gtfs_all$stop_times$stop_id))
})


test_that("schedule2routes(public_only = TRUE) filters freight even on unfiltered importMCA", {
  cif_path <- write_cif(c(
    sample_passenger_cif("P12345"),
    issue92_freight_cif()
  ))
  on.exit(unlink(cif_path), add = TRUE)

  mca_all <- importMCA(cif_path, silent = TRUE, public_only = FALSE)
  st <- mca_all$stop_times[, c("Arrival Time", "Departure Time", "Location",
                               "stop_sequence", "Activity", "rowID", "schedule")]
  names(st) <- c("arrival_time", "departure_time", "stop_id",
                 "stop_sequence", "Activity", "rowID", "schedule")

  stops_df <- data.frame(
    stop_id = c("CRDFCEN", "NWPT", "BRSTLTM", "WENTLOG", "STKGFHH"),
    stop_name = c("Cardiff Central", "Newport", "Bristol Temple Meads",
                  "Wentloog", "Stoke Gifford"),
    stringsAsFactors = FALSE
  )

  res <- suppressWarnings(suppressMessages(
    schedule2routes(stop_times = st, stops = stops_df,
                    schedule = mca_all$schedule, silent = TRUE,
                    public_only = TRUE)
  ))
  expect_equal(nrow(res$trips), 1L)
  expect_false(any(c("WENTLOG", "STKGFHH") %in% res$stop_times$stop_id))
})


test_that("Origin station (LO) Activity code is parsed and filtered (#56)", {
  # Passenger train whose origin LO has operational-only activity 'OP' (non-public)
  cif_path <- write_cif(
    sample_passenger_cif("P99999", lo_activity = "OP          ")
  )
  on.exit(unlink(cif_path), add = TRUE)

  mca_pub <- importMCA(cif_path, silent = TRUE, public_only = TRUE)
  expect_false("CRDFCEN" %in% mca_pub$stop_times$Location)
  expect_equal(mca_pub$stop_times$Location, c("NWPT", "BRSTLTM"))

  mca_all <- importMCA(cif_path, silent = TRUE, public_only = FALSE)
  expect_true("CRDFCEN" %in% mca_all$stop_times$Location)
  expect_equal(mca_all$stop_times$Activity[1], "OP")
})


test_that("clean_activities2 handles 'D,U' and related activity combinations without warning (#67)", {
  codes <- c("D,U", "U,D", "T,R", "R,T", "R,U", "R,D", "T,U", "U,T", "T,D", "D,T")
  expect_silent(res <- clean_activities2(codes, public_only = TRUE))

  expect_equal(res$pickup_type, c(0L, 0L, 3L, 3L, 0L, 3L, 0L, 0L, 0L, 0L))
  expect_equal(res$drop_off_type, c(0L, 0L, 3L, 3L, 3L, 0L, 0L, 0L, 0L, 0L))
})
