context("Bus fares worked out from a discounted fare")

derived_gtfs <- function() {
  on <- list(r1 = c("A", "B", "C", "D"), r2 = c("A", "B", "C"),
             r3 = c("A", "D"))
  stop_id <- c("A", "B", "C", "D")
  list(
    agency = data.table::data.table(
      agency_id = "OP", agency_name = "One", agency_noc = "AAAA"),
    stops = data.table::data.table(stop_id = stop_id, stop_name = stop_id,
                                   stop_lat = 56 + 0:3 / 50, stop_lon = -3),
    routes = data.table::data.table(
      route_id = names(on), agency_id = "OP",
      route_short_name = c("1", "2", "3"), route_type = 3L),
    trips = data.table::data.table(route_id = names(on), trip_id = names(on)),
    stop_times = data.table::data.table(
      trip_id = rep(names(on), lengths(on)),
      stop_id = unlist(on, use.names = FALSE),
      stop_sequence = sequence(lengths(on))))
}

# fares: a list of c(from, to, amount)
derived_nx <- function(line, zones, fares, user = "adult") {
  f <- data.table::rbindlist(lapply(fares, function(x) {
    data.table::data.table(from_zone = x[1], to_zone = x[2], price_group = "b",
                           amount = as.numeric(x[3]), dme_id = "d")
  }))
  list(
    meta = data.table::data.table(
      file = paste(line, user), operator_noc = "AAAA", operator_name = "One",
      line_id = NA_character_, line_public_code = line,
      line_private_code = NA_character_, line_name = line,
      direction = "inbound", product_id = user, product_name = user,
      product_type = NA_character_, trip_type = "single", user_type = user,
      user_name = user, currency = "GBP", valid_from = "2026-01-01",
      valid_to = NA_character_, fare_kind = "zonal"),
    lines = data.table::data.table(operator_noc = "AAAA",
                                   line_public_code = line),
    stops = data.table::data.table(stop_id = unlist(zones)),
    zones = data.table::data.table(
      zone_id = rep(names(zones), lengths(zones)), zone_name = "Z",
      stop_id = unlist(zones, use.names = FALSE)),
    prices = data.table::data.table(price_group = "b", amount = 1),
    fares = f)
}

# the prices of a route from one stop to another
derived_price <- function(g, route, from, to, version) {
  if (version == 1) {
    z <- g$stops$zone_id[match(c(from, to), g$stops$stop_id)]
    r <- g$fare_rules[g$fare_rules$route_id == route, ]
    id <- r$fare_id[r$origin_id %in% z[1] & r$destination_id %in% z[2]]
    return(as.numeric(g$fare_attributes$price[
      match(id, g$fare_attributes$fare_id)]))
  }
  area <- function(s) g$stop_areas$area_id[g$stop_areas$stop_id == s]
  net <- g$route_networks$network_id[g$route_networks$route_id == route]
  r <- g$fare_leg_rules
  id <- r$fare_product_id[r$network_id %in% net & r$from_area_id %in% area(from) &
                            r$to_area_id %in% area(to)]
  as.numeric(g$fare_products$amount[match(id, g$fare_products$fare_product_id)])
}

test_that("a discounted fare fills only the pairs without a fare", {
  adult <- list(derived_nx("1", list(z1 = "A", z2 = "B"), list(c("z1", "z2", 3))))
  # A and B in one zone, unlike in the adult file, and line 2 has no adult file
  half <- list(
    derived_nx("1", list(z1 = c("A", "B"), z2 = c("B", "C", "D")),
               list(c("z1", "z2", 1.25)), "jobseeker"),
    derived_nx("2", list(z1 = "A", z2 = "B", z3 = "C"),
               list(c("z1", "z2", 1), c("z2", "z3", 1.1)), "jobseeker"))
  for (v in 1:2) {
    pub <- suppressWarnings(gtfs_add_fares(derived_gtfs(), adult, v))
    g <- gtfs_add_derived_fares(pub, half, 2, v, silent = TRUE)
    p <- function(...) derived_price(g, ..., version = v)
    expect_equal(p("r1", "A", "B"), 3)
    expect_equal(p("r1", "A", "C"), 2.5)
    expect_equal(p("r1", "B", "D"), 2.5)
    expect_length(p("r1", "C", "D"), 0)
    expect_equal(p("r2", "A", "B"), 2)
    expect_equal(p("r2", "B", "C"), 2.2)
    expect_length(p("r3", "A", "D"), 0)
    expect_setequal(attr(g, "derived_fare_routes")$route_id, c("r1", "r2"))

    # they can be told apart, and are free of others' ids
    id <- if (v == 1) g$fare_attributes$fare_id else g$fare_products$fare_product_id
    expect_equal(sum(grepl("adult_single_derived_", id)), 3)
    expect_false(any(grepl("estimate", id)))
    if (v == 1) expect_true(all(g$fare_attributes$transfers == 0L))
    if (v == 2) expect_equal(sum(grepl("worked out", g$fare_products$fare_product_name)), 3)

    # nothing is left to do
    expect_warning(gtfs_add_derived_fares(g, half, 2, v, silent = TRUE),
                   "No stop pairs")
    # and a second call can add the same price elsewhere
    more <- list(derived_nx("3", list(z1 = "A", z2 = "D"),
                            list(c("z1", "z2", 1)), "jobseeker"))
    two <- gtfs_add_derived_fares(g, more, 2, v, silent = TRUE)
    expect_equal(attr(two, "derived_fare_routes")$route_id, "r3")
    expect_equal(derived_price(two, "r3", "A", "D", v), 2)
    expect_equal(derived_price(two, "r2", "A", "B", v), 2)
    # and the fares are used by the later steps
    est <- gtfs_estimate_fares(
      g, v, bus_distance_fare("T", c(0, 60), c(9, 9)), silent = TRUE)
    expect_equal(derived_price(est, "r1", "A", "C", v), 2.5)
    expect_equal(derived_price(est, "r1", "C", "D", v), 9)
  }
})

test_that("a route with a flat fare, or a flat discounted fare, is left alone", {
  half <- list(derived_nx("3", list(z1 = "A", z2 = "D"),
                          list(c("z1", "z2", 1)), "jobseeker"))
  flat <- data.frame(name = "F", operator = "AAAA", price = 5,
                     area = NA_character_, exclude = NA_character_,
                     from_date = as.Date(NA), to_date = as.Date(NA))
  for (v in 1:2) {
    g <- gtfs_add_flat_fares(derived_gtfs(), v, flat, silent = TRUE)
    expect_warning(gtfs_add_derived_fares(g, half, 2, v, silent = TRUE),
                   "No stop pairs")
  }
  # another operator's route with the same line and stops
  g <- derived_gtfs()
  g$agency <- rbind(g$agency, data.table::data.table(
    agency_id = "XX", agency_name = "Two", agency_noc = "BBBB"))
  g$routes$agency_id[3] <- "XX"
  expect_warning(gtfs_add_derived_fares(g, half, 2, 1:2, silent = TRUE),
                 "No stop pairs")
  # fares that have not started are used, but not silently
  expect_message(gtfs_add_derived_fares(derived_gtfs(), half, 2, 1,
                                        travel_date = "2025-10-01"),
                 "start after 2025-10-01")
  half[[1]]$meta$trip_type <- "return"
  expect_error(gtfs_add_derived_fares(g, half), "only single")
})
