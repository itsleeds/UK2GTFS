context("Transport for London Tube and DLR fares")

# Platforms as TNDS codes them. Two lines meet at King's Cross; Bow Road (Tube)
# and Bow Church (DLR) are 300m apart. Route 5 is a bus.
rail_test_gtfs <- function() {
  stops <- data.table::data.table(
    stop_id = c("9400ZZLUKSX1", "9400ZZLUKSX2", "9400ZZLUHR51", "9400ZZLUHNX1",
                "9400ZZLUFPK1", "9400ZZLUVIC1", "9400ZZLUBWR1", "9400ZZDLBOW1",
                "9400ZZDLLEW1", "9400ZZBPSUST", "490000001A", "490000002B"),
    stop_name = letters[1:12],
    stop_lat = c(51.5303, 51.5304, 51.4709, 51.4666, 51.5645, 51.4965, 51.5269,
                 51.5278, 51.4647, 51.4799, 51.53, 51.54),
    stop_lon = c(-0.1238, -0.1239, -0.4880, -0.4231, -0.1059, -0.1441, -0.0248,
                 -0.0209, -0.0135, -0.1425, -0.12, -0.11))
  calls <- list("1" = c(3, 4, 1), "2" = c(5, 2, 6), "3" = c(6, 7),
                "4" = 8:9, "5" = 11:12, "6" = c(1, 10))
  list(
    agency = data.table::data.table(
      agency_id = c("LUL", "DLR", "LU"), agency_name = c("a", "b", "c"),
      agency_url = "https://example.com",
      agency_timezone = "Europe/London", agency_lang = "en"),
    stops = stops,
    routes = data.table::data.table(
      route_id = as.character(1:6),
      agency_id = c("LUL", "LUL", "LUL", "DLR", "LU", "LUL"),
      route_short_name = c("Piccadilly", "Victoria", "District", "DLR", "88",
                           "Northern"),
      route_long_name = "", route_type = c(1L, 1L, 1L, 2L, 3L, 1L)),
    trips = data.table::data.table(route_id = as.character(1:6),
                                   service_id = 1L,
                                   trip_id = paste0("t", 1:6)),
    stop_times = data.table::rbindlist(lapply(names(calls), function(r) {
      n <- length(calls[[r]])
      data.table::data.table(
        trip_id = paste0("t", r),
        arrival_time = sprintf("08:%02d:00", seq_len(n)),
        departure_time = sprintf("08:%02d:00", seq_len(n)),
        stop_id = stops$stop_id[calls[[r]]], stop_sequence = seq_len(n))
    })),
    calendar = data.table::data.table(
      service_id = 1L, monday = 1L, tuesday = 1L, wednesday = 1L,
      thursday = 1L, friday = 1L, saturday = 1L, sunday = 1L,
      start_date = "20261214", end_date = "20270110"))
}

# 28 December 2026 is a substitute day; 26 December is a Saturday
rail_holidays <- as.Date(c("2026-12-25", "2026-12-26", "2026-12-28",
                           "2027-01-01", "2027-03-26"))

add_rail <- function(gtfs = rail_test_gtfs(), ..., version = 2) {
  gtfs_add_tfl_rail_fares(gtfs, fares_version = version, silent = TRUE,
                          bank_holidays = rail_holidays, ...)
}

rail_validate <- function(gtfs) {
  suppressMessages(suppressWarnings(gtfs_validate_internal(gtfs)))
}

# What a journey planner would charge: a small reader of the Fares v2 tables
rail_fare <- function(gtfs, from, to, date, time, rider = "adult") {
  date <- as.Date(date)
  day <- tolower(c("Sunday", "Monday", "Tuesday", "Wednesday", "Thursday",
                   "Friday", "Saturday"))[as.POSIXlt(date)$wday + 1]
  on <- gtfs$calendar$service_id[gtfs$calendar[[day]] == 1]
  ymd <- format(date, "%Y%m%d")
  cd <- gtfs$calendar_dates[gtfs$calendar_dates$date == ymd, ]
  on <- union(setdiff(on, cd$service_id[cd$exception_type == 2]),
              cd$service_id[cd$exception_type == 1])
  tf <- gtfs$timeframes
  tf <- tf[tf$service_id %in% on & tf$start_time <= time & tf$end_time > time, ]
  area <- function(s) gtfs$stop_areas$area_id[gtfs$stop_areas$stop_id == s]
  r <- gtfs$fare_leg_rules
  r <- r[r$from_area_id == area(from) & r$to_area_id == area(to) &
           r$from_timeframe_group_id %in% tf$timeframe_group_id, ]
  p <- gtfs$fare_products
  p$amount[p$fare_product_id %in% r$fare_product_id &
             p$rider_category_id == rider & p$fare_media_id == "oyster"]
}

test_that("the packaged tables are complete and consistent", {
  st <- tfl_station_zones
  p <- tfl_station_pairs
  expect_false(anyDuplicated(st$station_id) > 0)
  expect_equal(nrow(p), choose(nrow(st), 2))
  expect_true(all(p$station_a < p$station_b))
  expect_setequal(c(p$station_a, p$station_b), st$station_id)
  expect_true(all(p$inner_zone <= p$outer_zone))
  zf <- tfl_zone_fares()
  expect_true(all(paste(p$inner_zone, p$outer_zone) %in%
                    paste(zf$inner_zone, zf$outer_zone)))
  expect_true(all(zf$adult_offpeak <= zf$adult_peak))
})

test_that("fares match TfL's single fare finder", {
  # peak, off-peak, read on 25 December 2026
  finder <- list(
    c("LUOXC", "LUVIC", 3.10, 3.00), c("LUWLO", "LUSTM", 5.30, 3.80),
    c("LUEAC", "LUBXN", 2.30, 2.20), c("LUHR5", "LUHSD", 3.80, 2.60),
    c("DLLEW", "DLBNK", 3.60, 3.10), c("DLLEW", "DLSTD", 2.30, 2.20),
    c("LUAMS", "LUHOH", 3.70, 2.40), c("LUBST", "LUWAF", 7.10, 5.20),
    c("LURMD", "LUSTD", 3.20, 2.40), c("LUBTX", "LUCSM", 8.80, 5.30),
    c("LUHR5", "LUHNX", 0, 0))
  zf <- tfl_zone_fares()
  for (f in finder) {
    id <- sort(paste0("940GZZ", f[1:2]))
    p <- tfl_station_pairs[tfl_station_pairs$station_a == id[1] &
                             tfl_station_pairs$station_b == id[2], ]
    z <- zf[zf$inner_zone == p$inner_zone & zf$outer_zone == p$outer_zone, ]
    expect_equal(c(z$adult_peak, z$adult_offpeak), as.numeric(f[3:4]),
                 info = paste(f[1:2], collapse = "-"))
  }
})

test_that("platforms are matched to stations", {
  ids <- tfl_station_zones$station_id
  expect_equal(
    tfl_match_station(c("9400ZZLUKSX1", "9400ZZLUHR51", "9400ZZLUHR4",
                        "9400ZZBPSUST", "940GZZDLBOW", "9400ZZLUKSX12",
                        "9400ZZMASTP1", "490000001A"), ids),
    c("940GZZLUKSX", "940GZZLUHR5", "940GZZLUHR4", "940GZZBPSUST",
      "940GZZDLBOW", "940GZZLUKSX", NA, NA))
})

test_that("v2 charges by time, day and direction", {
  g <- add_rail()
  ksx <- "9400ZZLUKSX1"
  fpk <- "9400ZZLUFPK1"
  charge <- function(...) as.numeric(rail_fare(g, ...))
  # Finsbury Park (Zone 2) to King's Cross on a Tuesday
  expect_equal(charge(fpk, ksx, "2026-12-15", "06:29:59"), 3.10)
  expect_equal(charge(fpk, ksx, "2026-12-15", "06:30:00"), 3.60)
  expect_equal(charge(fpk, ksx, "2026-12-15", "09:29:59"), 3.60)
  expect_equal(charge(fpk, ksx, "2026-12-15", "09:30:00"), 3.10)
  # into Zone 1 in the evening is off-peak, out of it is peak
  expect_equal(charge(fpk, ksx, "2026-12-15", "17:00:00"), 3.10)
  expect_equal(charge(ksx, fpk, "2026-12-15", "17:00:00"), 3.60)
  expect_equal(charge(ksx, fpk, "2026-12-15", "19:00:00"), 3.10)
  # weekend, and bank holidays on a Friday and a Monday
  expect_equal(charge(ksx, fpk, "2026-12-19", "08:00:00"), 3.10)
  expect_equal(charge(ksx, fpk, "2026-12-25", "08:00:00"), 3.10)
  expect_equal(charge(ksx, fpk, "2026-12-28", "08:00:00"), 3.10)
  expect_equal(charge(ksx, fpk, "2026-12-29", "08:00:00"), 3.60)
  # Heathrow through Zone 1 is peak even on a Sunday, and free locally
  expect_equal(charge("9400ZZLUHR51", ksx, "2026-12-20", "12:00:00"), 5.90)
  expect_equal(charge("9400ZZLUHR51", "9400ZZLUHNX1", "2026-12-15",
                      "08:00:00"), 0)
  # passenger types
  expect_equal(charge(ksx, fpk, "2026-12-15", "08:00:00", "tfl_child"), 1.05)
  expect_equal(charge(ksx, fpk, "2026-12-15", "12:00:00", "tfl_child"), 0.95)
  expect_equal(charge(ksx, fpk, "2026-12-15", "08:00:00", "tfl_half_fare"),
               1.80)
  expect_equal(charge(ksx, fpk, "2026-12-15", "08:00:00", "tfl_free"), 0)
})

test_that("v2 tables are valid, and changing trains is one fare", {
  before <- rail_validate(rail_test_gtfs())
  g <- add_rail()
  expect_equal(rail_validate(g), before)
  expect_equal(g$route_networks$route_id, c("1", "2", "3", "4", "6"))
  j <- g$fare_leg_join_rules
  joined <- function(a, b) any(j$from_stop_id == a & j$to_stop_id == b)
  expect_true(joined("9400ZZLUKSX1", "9400ZZLUKSX2"))
  expect_true(joined("9400ZZLUVIC1", "9400ZZLUVIC1"))
  expect_true(joined("9400ZZLUBWR1", "9400ZZDLBOW1"))
  expect_false(joined("9400ZZLUVIC1", "9400ZZLUKSX1"))
  j <- add_rail(fares = tfl_rail_fare_settings(interchange_metres = 100)
                )$fare_leg_join_rules
  expect_false(joined("9400ZZLUBWR1", "9400ZZDLBOW1"))
})

test_that("a broken reference in the new tables is reported", {
  g <- add_rail()
  g$fare_leg_join_rules$to_stop_id[1] <- "nowhere"
  g$fare_leg_rules$from_timeframe_group_id[1] <- "never"
  v <- rail_validate(g)
  expect_true("fare_leg_join_rules" %in% unlist(v))
  expect_true("fare_leg_rules" %in% unlist(v))
})

test_that("settings change the result", {
  ksx <- "9400ZZLUKSX1"
  fpk <- "9400ZZLUFPK1"
  g <- add_rail(fares = tfl_rail_fare_settings(
    peak_morning = c("06:30:00", "10:00:00"), evening_to_zone1_offpeak = FALSE,
    heathrow_always_peak = FALSE, half_fare = NULL, child = FALSE,
    railcard = NULL))
  expect_equal(rail_fare(g, fpk, ksx, "2026-12-15", "09:45:00"), "3.60")
  expect_equal(rail_fare(g, fpk, ksx, "2026-12-15", "17:00:00"), "3.60")
  expect_equal(rail_fare(g, "9400ZZLUHR51", ksx, "2026-12-20", "12:00:00"),
               "4.00")
  expect_setequal(g$rider_categories$rider_category_id, c("adult", "tfl_free"))

  zf <- tfl_zone_fares()
  zf$adult_peak <- zf$adult_peak + 1
  g <- add_rail(fares = tfl_rail_fare_settings(zone_fares = zf))
  expect_equal(rail_fare(g, ksx, fpk, "2026-12-15", "08:00:00"), "4.60")

  expect_error(tfl_rail_fare_settings(peak_morning = c("09:30:00", "06:30:00")),
               "must end after")
  expect_error(tfl_rail_fare_settings(peak_morning = c("6:30", "9:30")))
  expect_error(tfl_rail_fare_settings(zone_fares = rbind(zf, zf[2, ])),
               "more than one row")
  expect_error(add_rail(fares = tfl_rail_fare_settings(
    zone_fares = zf[zf$inner_zone != 1, ])), "No price in zone_fares")
})

test_that("a pair can be corrected", {
  p <- tfl_station_pairs
  p$inner_zone[p$station_a == "940GZZLUFPK" &
                 p$station_b == "940GZZLUKSX"] <- 2L
  g <- add_rail(pairs = p)
  expect_equal(rail_fare(g, "9400ZZLUKSX1", "9400ZZLUFPK1", "2026-12-15",
                         "08:00:00"), "2.30")
  expect_warning(add_rail(pairs = p[-which(p$station_a == "940GZZLUFPK" &
                                             p$station_b == "940GZZLUKSX"), ]),
                 "2 journeys")
})

test_that("railcards discount off-peak fares, and a disabled one peak too", {
  g <- add_rail()
  charge <- function(...) {
    as.numeric(rail_fare(g, "9400ZZLUKSX1", "9400ZZLUFPK1", "2026-12-15", ...))
  }
  expect_equal(charge("12:00:00", "tfl_railcard"), 2.07)
  expect_equal(charge("08:00:00", "tfl_railcard"), 3.60)
  expect_equal(charge("08:00:00", "tfl_disabled_railcard"), 2.40)
})

test_that("a ticket or a date and time gives one fare for each journey", {
  before <- rail_validate(rail_test_gtfs())
  ksx <- "940GZZLUKSX"
  fpk <- "940GZZLUFPK"
  one <- function(from, to, ..., col = "adult") {
    g <- add_rail(...)
    expect_equal(rail_validate(g), before)
    expect_null(g$timeframes)
    expect_equal(nrow(g$calendar), 1)
    r <- g$fare_leg_rules
    r <- r[r$from_area_id == from & r$to_area_id == to, ]
    expect_equal(nrow(r), 1)
    p <- g$fare_products[g$fare_products$fare_product_id == r$fare_product_id &
                           g$fare_products$rider_category_id == col, ]
    # the same choice in v1
    v1 <- add_rail(..., version = 1)
    id <- v1$fare_rules$fare_id[v1$fare_rules$origin_id == from &
                                  v1$fare_rules$destination_id == to]
    if (col == "adult") {
      expect_equal(v1$fare_attributes$price[v1$fare_attributes$fare_id == id],
                   as.numeric(p$amount[1]))
    }
    p$amount[1]
  }
  at <- function(from, to, date, time) {
    one(from, to, travel_date = date, travel_time = time)
  }
  expect_equal(at(ksx, fpk, "2026-12-15", "09:29"), "3.60")
  expect_equal(at(ksx, fpk, "2026-12-15", "09:30"), "3.10")
  expect_equal(at(ksx, fpk, "2026-12-15", "17:00"), "3.60")
  expect_equal(at(fpk, ksx, "2026-12-15", "17:00"), "3.10")
  expect_equal(at(ksx, fpk, "2026-12-28", "08:00"), "3.10")
  expect_equal(at("940GZZLUHR5", ksx, "2026-12-20", "12:00"), "5.90")
  expect_equal(one(ksx, fpk, payment = "ticket"), "7.00")
  expect_equal(one(ksx, fpk, payment = "ticket", col = "tfl_child"), "3.50")

  g <- add_rail(payment = "ticket")
  expect_equal(g$fare_media$fare_media_type, 1L)
  expect_setequal(g$rider_categories$rider_category_id,
                  c("adult", "tfl_child", "tfl_free"))
  expect_error(add_rail(version = 1, payment = "ticket", rider = "railcard"),
               "no price")
  expect_error(add_rail(travel_date = "2026-12-15"), "both")
  expect_error(add_rail(travel_date = "2030-12-15", travel_time = "08:00"),
               "outside the timetable")
})

test_that("v1 has a zone for each station and one price", {
  before <- rail_validate(rail_test_gtfs())
  price <- function(g, from, to) {
    z <- g$stops$zone_id[match(c(from, to), g$stops$stop_id)]
    id <- g$fare_rules$fare_id[g$fare_rules$origin_id == z[1] &
                                 g$fare_rules$destination_id == z[2]]
    g$fare_attributes$price[g$fare_attributes$fare_id == id]
  }
  g <- add_rail(version = 1)
  expect_equal(rail_validate(g), before)
  expect_equal(price(g, "9400ZZLUKSX2", "9400ZZLUFPK1"), 3.10)
  expect_equal(price(g, "9400ZZLUKSX2", "9400ZZLUHR51"), 5.90)
  expect_true(all(is.na(g$fare_attributes$transfers)))
  expect_true(is.na(g$stops$zone_id[11]))
  expect_equal(price(add_rail(version = 1, time = "peak"),
                     "9400ZZLUKSX2", "9400ZZLUFPK1"), 3.60)
  expect_equal(price(add_rail(version = 1, rider = "half_fare"),
                     "9400ZZLUKSX2", "9400ZZLUFPK1"), 1.55)
  g <- rail_test_gtfs()
  g$stops$zone_id <- "A"
  expect_error(add_rail(g, version = 1), "zone_id")
})

test_that("bus and rail fares work together in either order, and repeat", {
  both <- function(g, rail_first) {
    bus <- function(g) gtfs_add_tfl_fares(g, c(1, 2), silent = TRUE)
    if (rail_first) bus(add_rail(g, version = c(1, 2))) else
      add_rail(bus(g), version = c(1, 2))
  }
  for (rail_first in c(TRUE, FALSE)) {
    g <- both(rail_test_gtfs(), rail_first)
    expect_equal(rail_validate(g), rail_validate(rail_test_gtfs()))
    expect_setequal(g$route_networks$route_id, as.character(1:6))
    expect_equal(nrow(g$rider_categories), 6)
    # nothing is lost or doubled the second time
    again <- both(g, rail_first)
    expect_equal(vapply(again[names(g)], nrow, 1L), vapply(g, nrow, 1L))
  }
  # leaving a passenger type out of one keeps it for the other
  g <- gtfs_add_tfl_fares(add_rail(), 2, silent = TRUE,
                          fares = tfl_fare_settings(half_fare = NULL))
  expect_true("tfl_half_fare" %in% g$rider_categories$rider_category_id)
})

test_that("routes that are not all Tube or DLR stations are left alone", {
  g <- rail_test_gtfs()
  g$stop_times$stop_id[g$stop_times$trip_id == "t3"][2] <- "490000001A"
  expect_equal(add_rail(g)$route_networks$route_id, c("1", "2", "4", "6"))
  # a new station
  g <- rail_test_gtfs()
  g$stops$stop_id[7] <- "9400ZZLUXXX1"
  g$stop_times$stop_id[g$stop_times$stop_id == "9400ZZLUBWR1"] <- "9400ZZLUXXX1"
  expect_warning(out <- add_rail(g), "9400ZZLUXXX1")
  expect_equal(out$route_networks$route_id, c("1", "2", "4", "6"))
  # no Tube at all
  g <- rail_test_gtfs()
  g$stops$stop_id <- paste0("490", seq_len(12))
  g$stop_times$stop_id <- "4901"
  expect_warning(out <- add_rail(g), "No Tube")
  expect_identical(out, g)
})

# The Tube feed with National Rail: Overground route 7 (Highbury, Stratford and
# Watford Junction), Elizabeth line route 8 (Heathrow and Paddington) and
# route 9, another operator's train from Stratford to Highbury
add_national_rail <- function(g) {
  crs <- c("HHY", "SRA", "WFJ", "HXX", "PAD")
  parent <- paste0("910G", c("HGHI", "STFD", "WATFDJ", "HTRWAPT", "PADTON"))
  # platforms do not all have the code of their station
  ids <- paste0("9100", c("HIGHBYE1", "STFD1", "WATFJDC1", "HTRWAPT1",
                          "PADTLLA"))
  g$stops$parent_station <- ""
  g$stops <- rbind(g$stops, data.table::data.table(
    stop_id = c(ids, parent), stop_name = rep(crs, 2),
    stop_lat = c(51.546, 51.542, 51.664, 51.471, 51.516),
    stop_lon = c(-0.104, -0.003, -0.396, -0.455, -0.177),
    parent_station = c(parent, rep("", 5)), stop_code = c(crs, rep("", 5)),
    location_type = rep(0:1, each = 5)), fill = TRUE)
  g$agency <- rbind(g$agency, data.table::data.table(
    agency_id = c("LO", "XR", "LE"), agency_name = c("d", "e", "f"),
    agency_url = "https://example.com", agency_timezone = "Europe/London",
    agency_lang = "en"))
  g$routes <- rbind(g$routes, data.table::data.table(
    route_id = c("7", "8", "9"), agency_id = c("LO", "XR", "LE"),
    route_short_name = "", route_long_name = "", route_type = 2L))
  g$trips <- rbind(g$trips, data.table::data.table(
    route_id = c("7", "8", "9"), service_id = 1L, trip_id = c("t7", "t8", "t9")
  ))
  g$stop_times <- rbind(g$stop_times, data.table::data.table(
    trip_id = c("t7", "t7", "t7", "t8", "t8", "t9", "t9"),
    arrival_time = "08:00:00", departure_time = "08:00:00",
    stop_id = ids[c(1, 2, 3, 4, 5, 2, 1)],
    stop_sequence = c(1:3, 1:2, 1:2)))
  g
}

test_that("the Overground and Elizabeth line share one fare with the Tube", {
  g <- add_national_rail(rail_test_gtfs())
  before <- rail_validate(g)
  out <- add_rail(g, version = c(1, 2))
  expect_equal(rail_validate(out), before)
  # not the other operator's route, and not Watford Junction
  expect_equal(out$route_networks$route_id, c("1", "2", "3", "4", "6", "7",
                                              "8"))
  expect_equal(unique(out$route_networks$network_id), "tfl_rail")
  expect_false("9100WATFJDC1" %in% out$stop_areas$stop_id)

  charge <- function(...) {
    as.numeric(rail_fare(out, ..., "2026-12-15", "08:00:00"))
  }
  expect_equal(charge("9400ZZLUVIC1", "9100STFD1"), 3.60)
  expect_equal(charge("9100HIGHBYE1", "9100STFD1"), 2.30)
  # Heathrow by Elizabeth line or by Tube
  expect_equal(charge("9100HTRWAPT1", "9100PADTLLA"), 14.60)
  expect_equal(charge("9400ZZLUVIC1", "9100HTRWAPT1"), 15.50)
  expect_equal(charge("9400ZZLUHR51", "9100PADTLLA"), 5.90)
  # v1 has the same prices
  id <- out$fare_rules$fare_id[out$fare_rules$origin_id == "940GZZLUVIC" &
                                 out$fare_rules$destination_id ==
                                 "910GHTRWAPT"]
  expect_equal(out$fare_attributes$price[out$fare_attributes$fare_id == id],
               15.5)

  # without them it is as before
  tube <- add_rail(g, rail_agencies = NULL)
  expect_equal(tube$fare_leg_rules, add_rail()$fare_leg_rules)

  hf <- tfl_heathrow_fares()
  hf$adult_peak[1] <- 20
  out <- add_rail(g, fares = tfl_rail_fare_settings(heathrow_fares = hf))
  expect_equal(charge("9100HTRWAPT1", "9100PADTLLA"), 20)
  expect_error(tfl_rail_fare_settings(heathrow_fares = hf[-1, ]))
})

test_that("National Rail fares outside the zones are kept", {
  g <- add_national_rail(rail_test_gtfs())
  crs <- c("HHY", "SRA", "WFJ", "HXX", "PAD")
  at <- match(crs, g$stops$stop_code)
  # as gtfs_add_railfares() leaves it
  g$stops$zone_id <- NA_character_
  g$stops$zone_id[at] <- crs
  g$fare_attributes <- data.table::data.table(
    fare_id = c("HHY_SRA", "HHY_WFJ"), price = c(7, 12), currency_type = "GBP",
    payment_method = 1L, transfers = NA_integer_)
  g$fare_rules <- data.table::data.table(
    fare_id = c("HHY_SRA", "HHY_WFJ"), route_id = NA_character_,
    origin_id = "HHY", destination_id = c("SRA", "WFJ"))
  area <- paste0("rail_", crs)
  g$areas <- data.table::data.table(area_id = area, area_name = crs)
  g$stop_areas <- data.table::data.table(area_id = area,
                                         stop_id = g$stops$stop_id[at])
  g$networks <- data.table::data.table(network_id = "rail",
                                       network_name = "National Rail")
  g$route_networks <- data.table::data.table(network_id = "rail",
                                             route_id = c("7", "8", "9"))
  g$rider_categories <- data.table::data.table(
    rider_category_id = "adult", rider_category_name = "Adult",
    is_default_fare_category = 1L)
  g$fare_products <- data.table::data.table(
    fare_product_id = c("sds_700", "sds_1200"), fare_product_name = "Anytime",
    rider_category_id = "adult", amount = c(7, 12), currency = "GBP")
  g$fare_leg_rules <- data.table::data.table(
    leg_group_id = "rail_sds", network_id = "rail", from_area_id = "rail_HHY",
    to_area_id = c("rail_SRA", "rail_WFJ"),
    fare_product_id = c("sds_700", "sds_1200"))

  out <- add_rail(g, version = c(1, 2))
  rn <- out$route_networks
  expect_equal(rn$route_id[rn$network_id == "rail"], "9")
  expect_equal(anyDuplicated(rn$route_id), 0)
  r <- out$fare_leg_rules
  # the other operator's trains keep both fares, the Overground only Watford's
  expect_equal(sum(r$network_id == "rail"), 2)
  kept <- r[r$network_id == "tfl_rail" & startsWith(r$from_area_id, "rail_"), ]
  expect_equal(kept$to_area_id, "rail_WFJ")
  # v1 keeps the National Rail zones and links them to the Tube's
  expect_equal(out$stops$zone_id[at], crs)
  fr <- out$fare_rules
  expect_equal(fr$fare_id[fr$origin_id == "940GZZLUVIC" &
                            fr$destination_id == "SRA"], "tfl_rail_1_2_offpeak")
  expect_true("HHY_WFJ" %in% fr$fare_id)
  # and again
  again <- add_rail(out, version = c(1, 2))
  expect_equal(vapply(again[names(out)], nrow, 1L), vapply(out, nrow, 1L))
})

test_that("fares survive writing, reading, cleaning and clipping", {
  g <- add_rail(version = c(1, 2))
  dir <- tempfile("tfl_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  gtfs_write(g, dir, "london")
  back <- gtfs_read(file.path(dir, "london.zip"))
  expect_equal(nrow(back$fare_leg_rules), nrow(g$fare_leg_rules))
  expect_equal(as.character(back$timeframes$start_time[1]), "06:30:00")
  # dates are Dates after reading, and adding the fares again still works
  expect_equal(nrow(add_rail(back)$calendar), 3)

  forced <- suppressMessages(gtfs_force_valid(g))
  expect_true(all(forced$timeframes$service_id %in%
                    forced$calendar$service_id))
  box <- sf::st_as_sfc(sf::st_bbox(c(xmin = -0.2, ymin = 51.47, xmax = 0,
                                     ymax = 51.6), crs = 4326))
  clipped <- gtfs_clip(g, sf::st_sf(geometry = box))
  expect_true("tfl_weekday" %in% clipped$calendar$service_id)
  expect_true(all(clipped$fare_leg_join_rules$from_stop_id %in%
                    clipped$stops$stop_id))
  expect_false("940GZZLUHR5" %in% clipped$areas$area_id)
})

test_that("missing bank holidays give a warning", {
  expect_warning(gtfs_add_tfl_rail_fares(rail_test_gtfs(), fares_version = 2,
                                         bank_holidays = NULL, silent = TRUE),
                 "bank holidays")
})
