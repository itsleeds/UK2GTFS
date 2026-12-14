# Offline regression tests for Network Rail CIF daily updates (#63)

cif_pad80_63 <- function(lines) {
  sprintf("%-80s", lines)
}

write_cif_63 <- function(lines, gz = FALSE) {
  if (gz) {
    path <- tempfile(fileext = ".cif.gz")
    con <- gzfile(path, open = "wt")
    on.exit(close(con), add = TRUE)
    writeLines(lines, con)
  } else {
    path <- tempfile(fileext = ".mca")
    writeLines(lines, path)
  }
  path
}

nr63_stops <- function() {
  data.frame(
    stop_id = c("CRDFCEN", "NWPT", "BRSTLTM"),
    stop_code = c("CDF", "NWP", "BRI"),
    stop_name = c("Cardiff Central", "Newport", "Bristol Temple Meads"),
    stop_lat = c(51.4759, 51.5886, 51.4492),
    stop_lon = c(-3.1786, -3.0010, -2.5811),
    stringsAsFactors = FALSE
  )
}

nr63_agency <- function() {
  data.frame(
    agency_id = "GW",
    agency_name = "Great Western Railway",
    agency_url = "https://www.gwr.com",
    agency_timezone = "Europe/London",
    agency_lang = "en",
    stringsAsFactors = FALSE
  )
}

cif_schedule_block <- function(tx = "N", uid = "P12345",
                               from = "240424", to = "240501",
                               days = "1111100", stp = "P",
                               dep = "0700", arr = "0745",
                               status = "P") {
  bs <- paste0(
    "BS", tx, sprintf("%-6s", uid), from, to, days, " ", status,
    "OO1A01    123456789 DMU    100                   ", stp
  )
  bx <- "BX         GWY                                                                  "
  lo <- paste0("LOCRDFCEN ", dep, " ", dep, "1  ML     TB                                                 ")
  lt <- paste0("LTBRSTLTM ", arr, " ", arr, "3     TF                                                     ")
  cif_pad80_63(c(bs, bx, lo, lt))
}

cif_delete_block <- function(uid, from, stp = "O") {
  cif_pad80_63(paste0(
    "BSD", sprintf("%-6s", uid), from, strrep(" ", 64), stp
  ))
}

cif_cancel_block <- function(tx = "N", uid, from, to, days) {
  cif_pad80_63(paste0(
    "BS", tx, sprintf("%-6s", uid), from, to, days, strrep(" ", 51), "C"
  ))
}


test_that("nr2gtfs handles standalone CIF daily update with D, R, N, and C records (#63)", {
  update_lines <- c(
    cif_pad80_63("HDTPS.UDFROC1.UD2404232205241200DFROC1       UA240424241214"),
    cif_schedule_block(tx = "N", uid = "P12345", from = "240424", to = "240501", days = "1111100", stp = "P"),
    cif_schedule_block(tx = "R", uid = "Q54321", from = "240424", to = "240501", days = "1111100", stp = "P", dep = "0800", arr = "0845"),
    # Unmatched Delete records (blank Date Runs To and Days Run) for O and C STPs
    cif_delete_block("H03943", "240424", stp = "O"),
    cif_cancel_block("N", "H03943", "240424", "240425", "0011000"),
    cif_delete_block("P12345", "240426", stp = "C"),
    cif_pad80_63("ZZ")
  )
  upd_gz <- write_cif_63(update_lines, gz = TRUE)
  on.exit(unlink(upd_gz), add = TRUE)

  gtfs_pub <- suppressWarnings(suppressMessages(
    nr2gtfs(upd_gz, silent = TRUE, locations = nr63_stops(),
            agency = nr63_agency(), public_only = TRUE)
  ))
  expect_equal(nrow(gtfs_pub$trips), 2L)
  expect_setequal(gtfs_pub$trips$service_id, c("P12345", "Q54321"))
  expect_equal(nrow(gtfs_pub$calendar_dates), 0L)

  gtfs_all <- suppressWarnings(suppressMessages(
    nr2gtfs(upd_gz, silent = TRUE, locations = nr63_stops(),
            agency = nr63_agency(), public_only = FALSE)
  ))
  expect_equal(nrow(gtfs_all$trips), 2L)
  expect_setequal(gtfs_all$trips$service_id, c("P12345", "Q54321"))
})


test_that("nr2gtfs reconciles concatenated and multi-file CIF updates (R, D, N, multiple HD/ZZ)", {
  full_lines <- c(
    cif_pad80_63("HDTPS.UDFROC1.PD2404202205241200DFROC1       FA240420240501"),
    cif_schedule_block(tx = "N", uid = "H03943", from = "240422", to = "240426", days = "1111100", stp = "P", dep = "0900", arr = "0945"),
    cif_schedule_block(tx = "N", uid = "H03943", from = "240424", to = "240424", days = "0010000", stp = "O", dep = "0910", arr = "0955"),
    cif_schedule_block(tx = "N", uid = "P12345", from = "240424", to = "240501", days = "1111100", stp = "P", dep = "0700", arr = "0745"),
    cif_cancel_block("N", "P12345", "240426", "240426", "0000100"),
    cif_schedule_block(tx = "N", uid = "D99999", from = "240424", to = "240501", days = "1111100", stp = "P", dep = "1000", arr = "1045"),
    cif_pad80_63("ZZ")
  )

  update1_lines <- c(
    cif_pad80_63("HDTPS.UDFROC1.UD2404232205241200DFROC1       UA240424241214"),
    # Revise P12345 times from 07:00-07:45 to 07:05-07:50
    cif_schedule_block(tx = "R", uid = "P12345", from = "240424", to = "240501", days = "1111100", stp = "P", dep = "0705", arr = "0750"),
    # Delete H03943 STP=O overlay and add 2-day cancellation
    cif_delete_block("H03943", "240424", stp = "O"),
    cif_cancel_block("N", "H03943", "240424", "240425", "0011000"),
    # Delete P12345 cancellation
    cif_delete_block("P12345", "240426", stp = "C"),
    # Delete D99999 entirely
    cif_delete_block("D99999", "240424", stp = "P"),
    cif_pad80_63("ZZ")
  )

  update2_lines <- c(
    cif_pad80_63("HDTPS.UDFROC1.UD2404242205241200DFROC1       UB240424241214"),
    # Re-insert D99999 with new times
    cif_schedule_block(tx = "N", uid = "D99999", from = "240424", to = "240501", days = "1111100", stp = "P", dep = "1100", arr = "1145"),
    cif_pad80_63("ZZ")
  )

  concat_gz <- write_cif_63(c(full_lines, update1_lines, update2_lines), gz = TRUE)
  full_gz <- write_cif_63(full_lines, gz = TRUE)
  upd1_gz <- write_cif_63(update1_lines, gz = TRUE)
  upd2_gz <- write_cif_63(update2_lines, gz = TRUE)
  on.exit(unlink(c(concat_gz, full_gz, upd1_gz, upd2_gz)), add = TRUE)

  gtfs_concat <- suppressWarnings(suppressMessages(
    nr2gtfs(concat_gz, silent = TRUE, locations = nr63_stops(), agency = nr63_agency())
  ))
  gtfs_seq <- suppressWarnings(suppressMessages(
    nr2gtfs(c(full_gz, upd1_gz, upd2_gz), silent = TRUE, locations = nr63_stops(), agency = nr63_agency())
  ))

  expect_identical(gtfs_concat$calendar, gtfs_seq$calendar)
  expect_identical(gtfs_concat$calendar_dates, gtfs_seq$calendar_dates)
  expect_identical(gtfs_concat$stop_times, gtfs_seq$stop_times)
  expect_identical(gtfs_concat$trips, gtfs_seq$trips)

  expect_setequal(gtfs_concat$trips$service_id, c("H03943", "P12345", "D99999"))
  expect_equal(nrow(gtfs_concat$calendar_dates), 2L)
  expect_equal(gtfs_concat$calendar_dates$date, c(20240424L, 20240425L))
  expect_true(all(gtfs_concat$calendar_dates$service_id == "H03943"))

  p_trip <- gtfs_concat$trips$trip_id[gtfs_concat$trips$service_id == "P12345"]
  expect_equal(
    gtfs_concat$stop_times$departure_time[gtfs_concat$stop_times$trip_id == p_trip],
    c("07:05:00", "07:50:00")
  )
  d_trip <- gtfs_concat$trips$trip_id[gtfs_concat$trips$service_id == "D99999"]
  expect_equal(
    gtfs_concat$stop_times$departure_time[gtfs_concat$stop_times$trip_id == d_trip],
    c("11:00:00", "11:45:00")
  )
})


test_that("importMCA and nr2gtfs handle delete-only CIF updates gracefully", {
  del_only_lines <- c(
    cif_pad80_63("HDTPS.UDFROC1.UD2404232205241200DFROC1       UA240424241214"),
    cif_delete_block("H03943", "240424", stp = "O"),
    cif_delete_block("H03943", "240425", stp = "O"),
    cif_pad80_63("ZZ")
  )
  del_gz <- write_cif_63(del_only_lines, gz = TRUE)
  on.exit(unlink(del_gz), add = TRUE)

  mca <- importMCA(del_gz, silent = TRUE, public_only = FALSE)
  expect_equal(nrow(mca$schedule), 0L)
  expect_equal(nrow(mca$stop_times), 0L)

  expect_error(
    suppressMessages(nr2gtfs(del_gz, silent = TRUE, locations = nr63_stops(), agency = nr63_agency())),
    "No active schedules"
  )
})


test_that("makeCalendar, makeAllOneDay, and schedule2routes guard against NA delete rows and C-only schedules", {
  # Direct call matching the Issue #63 mem48 calendar_split[[14]] shape
  sched_mem48 <- data.table::data.table(
    `Transaction Type` = factor(c("N", "D", "N", "D")),
    `Train UID` = c("H03943", "H03943", "H03943", "H03943"),
    `Date Runs From` = as.Date(c("2024-04-22", "2024-04-24", "2024-04-24", "2024-04-25")),
    `Date Runs To` = as.Date(c("2024-04-26", NA, "2024-04-25", NA)),
    `Days Run` = c("1111100", NA, "0011000", NA),
    `STP indicator` = factor(c("P", "O", "C", "O")),
    rowID = c(1L, 5717L, 5718L, 5719L)
  )
  expect_warning(
    res <- suppressMessages(makeCalendar(sched_mem48)),
    "incomplete/delete"
  )
  expect_equal(nrow(res[[1]]), 1L)
  expect_equal(nrow(res[[2]]), 2L)

  # makeAllOneDay with NA dates/Days does not fail with missing value where TRUE/FALSE needed
  na_cal <- data.table::data.table(
    UID = "H03943",
    start_date = as.Date("2024-04-24"),
    end_date = as.Date(NA),
    Days = NA_character_,
    STP = "C",
    rowID = 5717L
  )
  expect_equal(nrow(makeAllOneDay(na_cal)), 0L)

  # schedule2routes with only STP == "C" produces empty GTFS tables cleanly
  sched_c <- data.table::data.table(
    `Train UID` = "H03943",
    `Date Runs From` = as.Date("2024-04-24"),
    `Date Runs To` = as.Date("240425", format = "%y%m%d"),
    `Days Run` = "0011000",
    `STP indicator` = factor("C"),
    `Train Status` = factor(NA),
    `Train Category` = factor(NA),
    Headcode = NA_character_,
    rowID = 1L,
    `ATOC Code` = NA_character_,
    `Retail Train ID` = NA_character_,
    `Power Type` = factor(NA),
    `Train Identity` = NA_character_
  )
  empty_st <- data.table::data.table(
    arrival_time = character(), departure_time = character(),
    stop_id = character(), stop_sequence = integer(),
    Activity = character(), rowID = integer(), schedule = integer()
  )
  s2r <- suppressMessages(schedule2routes(
    stop_times = empty_st,
    stops = nr63_stops(),
    schedule = sched_c,
    silent = TRUE,
    public_only = FALSE
  ))
  expect_equal(nrow(s2r$calendar), 0L)
  expect_equal(nrow(s2r$trips), 0L)
})
