context("Bus fares by distance")

# a route has 4 stops, `gap` km apart to the north, from `lat`
dist_test_gtfs <- function() {
  r <- data.table::data.table(
    route_id = 1:7,
    agency_id = c("MCGL", "FCYM", "FCYM", "LOTH", "EMBR", "AAAA", "BBBB"),
    route_short_name = c("1", "4", "302", "100", "E1", "7", "9"),
    route_long_name = "", route_type = c(3, 3, 3, 3, 200, 3, 3),
    prefix = c("614", "581", "521", "620", "609", "100", "570"),
    lat = c(55.8, 51.6, 51.8, 55.9, 55.8, 52.9, 51.5),
    gap = c(3, 3, 3, 3, 3, 3, 25))
  stops <- data.table::rbindlist(lapply(1:7, function(i) {
    data.table::data.table(
      stop_id = paste0(r$prefix[i], "0", i, letters[1:4]), stop_name = "S",
      stop_lat = r$lat[i] + 0:3 * r$gap[i] / 111.195, stop_lon = -3.5)
  }))
  list(
    agency = data.table::data.table(
      agency_id = unique(r$agency_id), agency_name = "A",
      agency_url = "https://example.com", agency_timezone = "Europe/London",
      agency_lang = "en"),
    stops = stops,
    routes = r[, 1:5],
    trips = data.table::data.table(route_id = 1:7, service_id = 1L,
                                   trip_id = 1:7),
    stop_times = data.table::data.table(
      trip_id = rep(1:7, each = 4), arrival_time = "08:00:00",
      departure_time = "08:00:00", stop_id = stops$stop_id,
      stop_sequence = rep(1:4, 7)),
    calendar = data.table::data.table(
      service_id = 1L, monday = 1L, tuesday = 1L, wednesday = 1L,
      thursday = 1L, friday = 1L, saturday = 0L, sunday = 0L,
      start_date = "20261001", end_date = "20271231"))
}
dist_errors <- function(gtfs) {
  v <- suppressMessages(suppressWarnings(gtfs_validate_internal(gtfs)))
  if (is.data.frame(v)) sum(v[[1]] == "Error") else v
}
# price between two stops of a route, NA if there is none
dist_price <- function(g, route, from, to, version) {
  if (version == 1) {
    z <- g$stops$zone_id[match(c(from, to), g$stops$stop_id)]
    r <- g$fare_rules
    id <- r$fare_id[r$route_id == route & r$origin_id == z[1] &
                      r$destination_id == z[2]]
    p <- g$fare_attributes$price[match(id, g$fare_attributes$fare_id)]
  } else {
    area <- function(s) g$stop_areas$area_id[g$stop_areas$stop_id == s]
    net <- g$route_networks$network_id[g$route_networks$route_id == route]
    r <- g$fare_leg_rules
    id <- r$fare_product_id[r$network_id %in% net & r$from_area_id %in%
                              area(from) & r$to_area_id %in% area(to)]
    p <- as.numeric(g$fare_products$amount[
      match(id, g$fare_products$fare_product_id)])
  }
  if (length(p) == 0) NA_real_ else p
}

test_that("prices follow the distance", {
  f <- bus_distance_fare("T", c(0, 10), c(1, 2))
  expect_equal(distance_fare_price(f, c(0, 5, 5.4, 10, 11)),
               c(1, 1.5, 1.5, 2, NA))
  s <- bus_distance_fare("T", c(1, 2, Inf), c(1, 2, 3), step = TRUE)
  expect_equal(distance_fare_price(s, c(0, 1, 1.1, 2, 500)), c(1, 1, 2, 2, 3))
  s <- bus_distance_fare("T", c(1, 2), c(1, 2), step = TRUE)
  expect_true(is.na(distance_fare_price(s, 3)))
  expect_equal(fares_km(51, 0, 52, 0), 111.195, tolerance = 1e-4)
  expect_error(bus_distance_fare("T", c(2, 1), c(1, 2)))
  expect_error(bus_distance_fare("T", 1:2, 1))
})

test_that("the right routes are priced, in both versions", {
  base <- dist_errors(dist_test_gtfs())
  for (v in 1:2) {
    g <- gtfs_estimate_fares(dist_test_gtfs(), v, silent = TRUE)
    r <- attr(g, "distance_fare_routes")
    # not Lothian's airport bus, a coach or a route in England
    expect_equal(r$route_id, c("1", "2", "3", "7"))
    expect_equal(r$name, c("Scotland", "First Cymru",
                           "First Cymru Pembrokeshire", "Wales"))
    expect_equal(r$estimate, c(TRUE, FALSE, FALSE, TRUE))
    # 3 km and 9 km
    expect_equal(dist_price(g, 1, "61401a", "61401b", v), 2.9)
    expect_equal(dist_price(g, 1, "61401d", "61401a", v), 5)
    expect_equal(dist_price(g, 2, "58102a", "58102b", v), 2)
    expect_equal(dist_price(g, 3, "52103a", "52103b", v), 1.6)
    # 75 km is further than the estimates go
    expect_true(is.na(dist_price(g, 7, "57007a", "57007d", v)))
    expect_equal(dist_errors(g), base)
  }
})

test_that("estimates can be told from published prices", {
  g <- gtfs_estimate_fares(dist_test_gtfs(), c(1, 2), silent = TRUE)
  first <- g$fare_attributes$agency_id == "FCYM"
  expect_true(all(startsWith(g$fare_attributes$fare_id[first], "distance_")))
  expect_true(all(startsWith(g$fare_attributes$fare_id[!first], "estimate_")))
  p <- g$fare_products
  expect_equal(grepl("(estimate)", p$fare_product_name, fixed = TRUE),
               startsWith(p$fare_product_id, "estimate_"))
})

test_that("actual fares are never replaced", {
  flat <- data.frame(name = "McGill's", operator = "MCGL", price = 9,
                     area = NA_character_, exclude = NA_character_,
                     from_date = as.Date(NA), to_date = as.Date(NA))
  for (v in 1:2) {
    g <- gtfs_add_flat_fares(dist_test_gtfs(), v, flat, silent = TRUE)
    table <- c("fare_rules", "fare_leg_rules")[v]
    id <- c("fare_id", "fare_product_id")[v]
    before <- g[[table]][[id]]
    g <- gtfs_estimate_fares(g, v, silent = TRUE)
    expect_false("1" %in% attr(g, "distance_fare_routes")$route_id)
    expect_equal(sum(g[[table]][[id]] == before), 1)
    # and a second run finds nothing left to do
    expect_warning(gtfs_estimate_fares(g, v, silent = TRUE), "No routes")
  }
})

test_that("v1 keeps the zones that stops already have", {
  g <- dist_test_gtfs()
  g$stops$zone_id <- NA_character_
  g$stops$zone_id[1:2] <- "old"
  g <- gtfs_estimate_fares(g, 1, silent = TRUE)
  expect_equal(g$stops$zone_id[1:2], c("old", "old"))
  expect_false(anyNA(g$stops$zone_id[3:4]))
  # from the middle of the old zone, 1.5 km, to the third stop, 6 km
  expect_equal(dist_price(g, 1, "61401a", "61401c", 1),
               distance_fare_price(bus_distance_fares()$Scotland, 4.5))
})

test_that("estimates can be capped", {
  for (v in 1:2) {
    g <- gtfs_estimate_fares(dist_test_gtfs(), v, silent = TRUE)
    g <- gtfs_cap_fares(g, travel_date = "2026-10-07", silent = TRUE)
    expect_equal(dist_price(g, 1, "61401d", "61401a", v), 2)
    expect_equal(dist_errors(g), dist_errors(dist_test_gtfs()))
  }
})

test_that("no estimate where v1 lost the published fares", {
  g <- dist_test_gtfs()
  attr(g, "fares_v1_lost_routes") <- "1"
  expect_message(out <- gtfs_estimate_fares(g, 1), "1 routes have published")
  expect_false("1" %in% out$fare_rules$route_id)
  # v2 can hold them, so it does not have the attribute's limit
  out <- gtfs_estimate_fares(g, 2, silent = TRUE)
  expect_true("1" %in% attr(out, "distance_fare_routes")$route_id)
})
