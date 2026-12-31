context("Flat bus fares and fare caps")

# Stops: two in Glasgow (609), one in Highland (670), one in Edinburgh (620),
# then Helensburgh and Oban, which are both in ATCO area 607
cap_test_gtfs <- function() {
  stops <- data.table::data.table(
    stop_id = c("6090A", "6090B", "6700A", "6200A", "6070H", "6070O"),
    stop_name = c("G1", "G2", "Inverness", "Edinburgh", "Helensburgh", "Oban"),
    stop_lat = c(55.86, 55.87, 57.48, 55.95, 56.004, 56.412),
    stop_lon = c(-4.25, -4.26, -4.22, -3.19, -4.733, -5.472))
  routes <- data.table::data.table(
    route_id = 1:8,
    agency_id = c("WCMO", "WCMO", "XXXX", "WCMO", "LOTH", "LOTH", "FGLA",
                  "SPTU"),
    route_short_name = c("1", "2", "3", "N4", "10", "100", "6", "SUB"),
    route_long_name = "",
    route_type = c(3, 3, 3, 3, 3, 3, 3, 1))
  calls <- list(1:2, c(1, 4), 1:2, 1:2, 4, 4, 1:2, 1:2)
  calls[5:6] <- list(c(4, 4), c(4, 4))
  list(
    agency = data.table::data.table(
      agency_id = unique(routes$agency_id), agency_name = "A",
      agency_url = "https://example.com", agency_timezone = "Europe/London",
      agency_lang = "en"),
    stops = stops,
    routes = routes,
    trips = data.table::data.table(route_id = 1:8, service_id = 1L,
                                   trip_id = 1:8),
    stop_times = data.table::rbindlist(lapply(1:8, function(r) {
      data.table::data.table(
        trip_id = r, arrival_time = c("08:00:00", "08:10:00"),
        departure_time = c("08:00:00", "08:10:00"),
        stop_id = stops$stop_id[calls[[r]]], stop_sequence = 1:2)
    })),
    calendar = data.table::data.table(
      service_id = 1L, monday = 1L, tuesday = 1L, wednesday = 1L,
      thursday = 1L, friday = 1L, saturday = 0L, sunday = 0L,
      start_date = "20261001", end_date = "20271231"))
}

errors <- function(gtfs) {
  v <- suppressMessages(suppressWarnings(gtfs_validate_internal(gtfs)))
  if (is.data.frame(v)) sum(v[[1]] == "Error") else v
}
day <- "2026-10-07"

# one flat single of the same price on each route
with_flat <- function(price, version = 1, routes = 1:4) {
  g <- cap_test_gtfs()
  f <- data.frame(name = paste("op", 1:2), operator = c("WCMO", "XXXX"),
                  price = price, area = NA_character_, exclude = NA_character_,
                  from_date = as.Date(NA), to_date = as.Date(NA))
  gtfs_add_flat_fares(g, version, f, day, silent = TRUE)
}
v1_price <- function(g, route) {
  id <- g$fare_rules$fare_id[g$fare_rules$route_id == route]
  g$fare_attributes$price[match(id, g$fare_attributes$fare_id)]
}
v2_price <- function(g, route) {
  net <- g$route_networks$network_id[g$route_networks$route_id == route]
  id <- g$fare_leg_rules$fare_product_id[g$fare_leg_rules$network_id == net]
  as.numeric(g$fare_products$amount[match(id, g$fare_products$fare_product_id)])
}

test_that("flat fares go to the right routes", {
  for (v in 1:2) {
    g <- gtfs_add_flat_fares(cap_test_gtfs(), v, travel_date = day,
                             silent = TRUE)
    price <- if (v == 1) v1_price else v2_price
    expect_equal(price(g, 5), 2.40)
    expect_equal(price(g, 7), 2)
    expect_equal(price(g, 8), 1.80)
    r <- attr(g, "flat_fare_routes")
    # the Airlink and NightBus have prices of their own
    expect_equal(r$name[r$route_id == "6"], "Lothian Airlink")
    expect_equal(price(g, 6), 6)
    night <- cap_test_gtfs()
    night$routes$route_short_name[5:6] <- c("N10", "200")
    night <- gtfs_add_flat_fares(night, v, travel_date = day, silent = TRUE)
    expect_equal(price(night, 5), 3.50)
    r <- attr(night, "flat_fare_routes")
    expect_equal(r$reason[r$route_id == "6"], "excluded route number")
    expect_equal(errors(g), errors(cap_test_gtfs()))
  }
})

test_that("flat fares depend on the date, area and existing fares", {
  expect_warning(
    gtfs_add_flat_fares(cap_test_gtfs(), travel_date = "2020-01-01",
                        fares = bus_flat_fares()[1, ], silent = TRUE),
    "in force")
  # before the cap First Glasgow has no flat fare
  g <- gtfs_add_flat_fares(cap_test_gtfs(), travel_date = "2026-06-01",
                           silent = TRUE)
  expect_false("7" %in% g$fare_rules$route_id)

  f <- bus_flat_fares()[1, ]
  f$operator <- "WCMO"
  f$area <- "609"
  g <- gtfs_add_flat_fares(cap_test_gtfs(), 1, f, day, silent = TRUE)
  r <- attr(g, "flat_fare_routes")
  expect_equal(r$reason[match(c("1", "2"), r$route_id)],
               c("flat fare", "leaves the area of the fare"))
  f$price <- 9
  again <- suppressWarnings(gtfs_add_flat_fares(g, 1, f, day, silent = TRUE))
  expect_equal(v1_price(again, 1), 2.40)
})

test_that("a network left without fares does not stop a flat fare", {
  g <- cap_test_gtfs()
  g$networks <- data.table::data.table(network_id = "net_5", network_name = "")
  g$route_networks <- data.table::data.table(network_id = "net_5",
                                             route_id = "5")
  g <- gtfs_add_flat_fares(g, 2, travel_date = day, silent = TRUE)
  expect_equal(v2_price(g, 5), 2.40)
  expect_equal(sum(g$route_networks$route_id == "5"), 1)
  expect_false("net_5" %in% g$networks$network_id)
})

test_that("the cap applies only inside its area and to its operators", {
  for (v in 1:2) {
    price <- if (v == 1) v1_price else v2_price
    g <- gtfs_cap_fares(with_flat(3.5, v), travel_date = day, silent = TRUE)
    # inside; to Edinburgh; another operator; night bus
    # v2 flat fares share a network, and one route of it is not all inside
    if (v == 1) expect_equal(price(g, 1), 2)
    expect_equal(price(g, 2), 3.5)
    expect_equal(price(g, 3), 3.5)
    expect_equal(price(g, 4), 3.5)
    expect_equal(errors(g), errors(cap_test_gtfs()))
  }
})

test_that("lower fares, other dates and other tickets are left alone", {
  g <- gtfs_cap_fares(with_flat(1.5), travel_date = day, silent = TRUE)
  expect_equal(v1_price(g, 1), 1.5)
  expect_warning(gtfs_cap_fares(with_flat(3), travel_date = "2026-01-01"),
                 "No fare cap is in force")
  expect_warning(gtfs_cap_fares(cap_test_gtfs(), travel_date = day), "no fares")
  g <- with_flat(3.5)
  g$fare_attributes$fare_id <- sub("single", "return", g$fare_attributes$fare_id)
  g$fare_rules$fare_id <- sub("single", "return", g$fare_rules$fare_id)
  g <- gtfs_cap_fares(g, travel_date = day, silent = TRUE)
  expect_equal(v1_price(g, 1), 3.5)
})

test_that("zone fares are capped by where both ends are", {
  # route 1 runs from Glasgow by Helensburgh and Oban to Edinburgh
  g <- cap_test_gtfs()
  g$stop_times <- rbind(
    g$stop_times[g$stop_times$trip_id != 1, ],
    data.table::data.table(trip_id = 1L, arrival_time = "08:00:00",
                           departure_time = "08:00:00",
                           stop_id = c("6090A", "6070H", "6070O", "6200A"),
                           stop_sequence = 1:4))
  zones <- c("6090A" = "G", "6070H" = "H", "6070O" = "O", "6200A" = "E")
  pairs <- data.table::data.table(from = c("G", "G", "H", "O", "O"),
                                  to = c("H", "O", "O", "O", "E"))
  v1 <- g
  v1$stops$zone_id <- unname(zones[v1$stops$stop_id])
  v1$fare_attributes <- data.table::data.table(
    fare_id = "adult_single_9", price = 9, currency_type = "GBP",
    payment_method = 0L, transfers = 0L, agency_id = "WCMO")
  v1$fare_rules <- data.table::data.table(
    fare_id = "adult_single_9", route_id = 1L, origin_id = pairs$from,
    destination_id = pairs$to)
  v1 <- gtfs_cap_fares(v1, travel_date = day, silent = TRUE)
  # both Strathclyde; one in each area; one in each; both Highlands; leaves
  expect_equal(v1_price(v1, 1), c(2, 4, 4, 2, 9))
  expect_equal(errors(v1), errors(cap_test_gtfs()))

  v2 <- g
  v2$areas <- data.table::data.table(area_id = unname(zones), area_name = "")
  v2$stop_areas <- data.table::data.table(area_id = unname(zones),
                                          stop_id = names(zones))
  v2$networks <- data.table::data.table(network_id = "net_1", network_name = "")
  v2$route_networks <- data.table::data.table(network_id = "net_1",
                                              route_id = "1")
  v2$rider_categories <- data.table::data.table(
    rider_category_id = c("adult", "child"), rider_category_name = c("A", "C"),
    is_default_fare_category = c(1L, 0L))
  v2$fare_products <- data.table::data.table(
    fare_product_id = "p", fare_product_name = "Single",
    rider_category_id = c("adult", "child"), amount = c("9.00", "1.50"),
    currency = "GBP")
  v2$fare_leg_rules <- data.table::data.table(
    leg_group_id = "net_1", network_id = "net_1", from_area_id = pairs$from,
    to_area_id = pairs$to, fare_product_id = "p")
  v2 <- gtfs_cap_fares(v2, travel_date = day, silent = TRUE)
  expect_equal(v2_price(v2, 1), c(2, 4, 4, 2, 9))
  child <- v2$fare_products[v2$fare_products$rider_category_id == "child", ]
  expect_true(all(child$amount == "1.50"))
  expect_equal(errors(v2), errors(cap_test_gtfs()))
  # capping twice changes nothing
  twice <- gtfs_cap_fares(v2, travel_date = day, silent = TRUE)
  expect_equal(twice$fare_products, v2$fare_products)
})

test_that("a zone on both sides of the boundary is not capped", {
  g <- cap_test_gtfs()
  g$stops$zone_id <- "Z"
  g$fare_attributes <- data.table::data.table(
    fare_id = "adult_single_9", price = 9, currency_type = "GBP",
    payment_method = 0L, transfers = 0L, agency_id = "WCMO")
  g$fare_rules <- data.table::data.table(
    fare_id = "adult_single_9", route_id = 1:2, origin_id = "Z",
    destination_id = "Z")
  g <- gtfs_cap_fares(g, travel_date = day, silent = TRUE)
  # route 1 only calls at the zone's stops in Glasgow
  expect_equal(v1_price(g, 1), 2)
  expect_equal(v1_price(g, 2), 9)
  expect_true("partly outside the area, not capped" %in%
                attr(g, "fare_cap")$result)
})

test_that("other caps can be described", {
  cap <- bus_fare_cap("Test", 1, area = "609", from_date = "2027-01-01",
                      to_date = "2027-12-31")
  g <- gtfs_cap_fares(with_flat(3.5), cap, travel_date = "2027-06-01",
                      silent = TRUE)
  expect_equal(v1_price(g, 1), 1)
  expect_equal(v1_price(g, 3), 1)
  expect_equal(v1_price(g, 2), 3.5)
  expect_error(bus_fare_cap("Test", -1))
  expect_error(bus_fare_cap("Test", 2, area = 609))
})
