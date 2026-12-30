context("London river bus, cable car and Woolwich Ferry fares")

# Route 1 is a river bus from Putney to Barking, 2 a Cross River ferry, 3 the
# cable car, 4 the Woolwich Ferry, 5 a bus and 6 a boat to an unknown pier
river_test_gtfs <- function() {
  stop_id <- c("9300PUT1", "9300WMR1", "9300CAW1", "9300CAW3", "9300GNW2",
               "9300BRVS1", "9300NEL1", "9400ZZALGWP1", "9400ZZALRDK1",
               "9300WWC1", "9300WWS1", "490000001A", "490000002B", "9300XYZ1")
  calls <- list("1" = c(1, 2, 3, 5, 6), "2" = c(4, 7), "3" = 8:9,
                "4" = 10:11, "5" = 12:13, "6" = c(2, 14))
  n <- lengths(calls)
  seqs <- unlist(lapply(n, seq_len))
  list(
    agency = data.table::data.table(
      agency_id = c("CV", "CAB"), agency_name = c("a", "b"),
      agency_url = "https://example.com",
      agency_timezone = "Europe/London", agency_lang = "en"),
    stops = data.table::data.table(
      stop_id = stop_id, stop_name = paste("Stop", seq_along(stop_id)),
      stop_lat = 51.5, stop_lon = seq_along(stop_id) / 100),
    routes = data.table::data.table(
      route_id = names(calls),
      agency_id = c("CV", "CV", "CAB", "CV", "CV", "CV"),
      route_short_name = c("RB1", "RB4", "Cable", "Ferry", "88", "Z"),
      route_long_name = "", route_type = c(4L, 4L, 6L, 4L, 3L, 4L)),
    trips = data.table::data.table(route_id = names(calls), service_id = 1L,
                                   trip_id = paste0("t", names(calls))),
    stop_times = data.table::data.table(
      trip_id = rep(paste0("t", names(calls)), n),
      arrival_time = sprintf("08:%02d:00", seqs),
      departure_time = sprintf("08:%02d:00", seqs),
      stop_id = stop_id[unlist(calls)], stop_sequence = seqs),
    calendar = data.table::data.table(
      service_id = 1L, monday = 1L, tuesday = 1L, wednesday = 1L,
      thursday = 1L, friday = 1L, saturday = 1L, sunday = 1L,
      start_date = "20261214", end_date = "20270110"))
}

add_river <- function(gtfs = river_test_gtfs(), ..., version = 2) {
  gtfs_add_tfl_river_fares(gtfs, fares_version = version, silent = TRUE,
                           bank_holidays = as.Date("2026-12-25"), ...)
}

river_validate <- function(gtfs) {
  suppressMessages(suppressWarnings(gtfs_validate_internal(gtfs)))
}

test_that("every pair of piers has the right zones", {
  p <- tfl_piers()
  expect_false(anyDuplicated(p$pier_id) > 0)
  od <- tfl_river_od(p$pier_id, p, tfl_river_fare_settings())
  z <- function(a, b) {
    od$zones[od$from == paste0("9300", a) & od$to == paste0("9300", b)]
  }
  expect_equal(z("PUT", "CHP"), "West")
  expect_equal(z("PUT", "WMR"), "Central & West")
  expect_equal(z("PUT", "CAW"), "Central & West")
  expect_equal(z("PUT", "GNW"), "All")
  expect_equal(z("WMR", "TMP"), "Central")
  expect_equal(z("WMR", "CAW"), "Central")
  expect_equal(z("EMB", "MIL"), "Central & East")
  expect_equal(z("CAW", "GNW"), "East")
  expect_equal(z("CAW", "NEL"), "Cross River")
  expect_equal(z("NEL", "CAW"), "Cross River")
  expect_equal(z("WAS", "BRV"), "Cross River")
  expect_equal(z("WAS", "MIL"), "East")
  expect_setequal(od$zones, tfl_river_zone_fares()$zones)
})

test_that("v1 prices the chosen fare type", {
  before <- river_validate(river_test_gtfs())
  g <- add_river(version = 1)
  expect_equal(river_validate(g), before)
  price <- function(g, id) {
    g$fare_attributes$price[g$fare_attributes$fare_id == id]
  }
  expect_equal(price(g, "tfl_river_all_offpeak"), 19.30)
  expect_equal(price(g, "tfl_cable_car"), 7)
  expect_equal(price(g, "tfl_woolwich_ferry"), 0)
  expect_equal(g$fare_rules$route_id[!is.na(g$fare_rules$route_id)],
               c("3", "4"))
  expect_equal(g$stops$zone_id[c(3, 4, 12)], c("9300CAW", "9300CAW", NA))
  g <- add_river(version = 1, time = "peak", rider = "child")
  expect_equal(price(g, "tfl_river_all_peak"), 11.45)
  expect_equal(price(g, "tfl_river_cross_river_peak"), 4.10)
  expect_equal(price(g, "tfl_cable_car"), 3.5)
  expect_equal(price(add_river(version = 1, payment = "online"),
                     "tfl_river_all_online"), 20.50)
  # the morning rush is the cheap time, but not on a bank holiday
  at <- function(date, time) {
    g <- add_river(version = 1, travel_date = date, travel_time = time)
    g$fare_attributes$price[startsWith(g$fare_attributes$fare_id,
                                       "tfl_river_all")]
  }
  expect_equal(at("2026-12-15", "08:00"), 19.30)
  expect_equal(at("2026-12-15", "09:27"), 22.90)
  expect_equal(at("2026-12-25", "08:00"), 22.90)
})

test_that("v2 has valid tables with every time and passenger", {
  before <- river_validate(river_test_gtfs())
  g <- add_river()
  expect_equal(river_validate(g), before)
  expect_equal(g$route_networks$route_id, as.character(1:4))
  tf <- g$timeframes
  expect_equal(tf$service_id[tf$timeframe_group_id == "tfl_river_offpeak"],
               "tfl_weekday")
  expect_equal(sum(tf$timeframe_group_id == "tfl_river_peak"), 3)
  fp <- g$fare_products
  amount <- function(id, rider) {
    unique(fp$amount[fp$fare_product_id == id & fp$rider_category_id == rider])
  }
  expect_equal(amount("tfl_river_all_peak", "adult"), "22.90")
  expect_equal(amount("tfl_river_all_peak", "tfl_free"), "11.45")
  expect_equal(amount("tfl_river_all_peak", "tfl_railcard"), "22.90")
  expect_equal(amount("tfl_cable_car", "tfl_child"), "3.50")
  # changing boats at a pier
  j <- g$fare_leg_join_rules
  expect_true(any(j$from_stop_id == "9300CAW1" & j$to_stop_id == "9300CAW3"))
  expect_false(any(j$from_stop_id == "9300CAW1" & j$to_stop_id == "9300GNW2"))

  g <- add_river(payment = "online")
  expect_equal(river_validate(g), before)
  expect_null(g$timeframes)
  expect_equal(g$fare_media$fare_media_type, 4L)
})

test_that("calling it again changes nothing, and other fares are kept", {
  g <- river_test_gtfs()
  g <- gtfs_add_tfl_fares(g, c(1, 2), silent = TRUE, include = "5")
  g <- add_river(g, version = c(1, 2))
  expect_equal(river_validate(g), river_validate(river_test_gtfs()))
  again <- add_river(g, version = c(1, 2))
  expect_equal(vapply(again[names(g)], nrow, 1L), vapply(g, nrow, 1L))
  expect_true("tfl_bus_tram" %in% again$fare_attributes$fare_id)
})

test_that("a feed without boats is unchanged, and the cable car can be alone", {
  g <- river_test_gtfs()
  g$stop_times <- g$stop_times[g$stop_times$trip_id == "t5", ]
  expect_warning(out <- add_river(g), "unchanged")
  expect_identical(out, g)
  g <- river_test_gtfs()
  g$stop_times <- g$stop_times[g$stop_times$trip_id == "t3", ]
  out <- add_river(g, version = c(1, 2))
  expect_equal(out$route_networks$network_id, "tfl_cable_car")
  expect_equal(out$fare_attributes$fare_id, "tfl_cable_car")
})

test_that("the list of fare types matches the functions", {
  x <- tfl_fare_types()
  for (i in which(x$argument != "travel_date")) {
    choices <- eval(formals(get(x$function_name[i]))[[x$argument[i]]])
    expect_true(x$value[i] %in% choices,
                info = paste(x[i, 1:3], collapse = " "))
  }
})
