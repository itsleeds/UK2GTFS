context("Transport for London bus and tram fares")

# One route per case the route rules have to tell apart. Stops with ATCO area
# 490 are in Greater London, the 210 stops are in Hertfordshire.
tfl_test_gtfs <- function() {
  routes <- data.table::data.table(
    route_id = as.character(1:9),
    agency_id = c("GAHL", "MTLN", "TRAM", "METR", "METR", "UNIB",
                  "LULD", "NATX", "FTVA"),
    route_short_name = c("88", "N20", "Tram", "358", "411", "614",
                         "Victoria", "025", "7"),
    route_long_name = "",
    route_type = c(3L, 3L, 0L, 3L, 3L, 3L, 1L, 200L, 3L))
  stops <- data.table::data.table(
    stop_id = c("490000001A", "490000002B", "490000003C", "210000001",
                "9400ZZCRTRM", "210000002"),
    stop_name = paste("Stop", 1:6),
    stop_lat = 51.5 + 1:6 / 100, stop_lon = -0.1 + 1:6 / 100)
  # route 5 (METR 411) has one stop of three in London
  calls <- list("1" = 1:2, "2" = 1:2, "3" = c(5, 1), "4" = 1:3,
                "5" = c(1, 4, 6), "6" = 1:2, "7" = 1:2, "8" = c(1, 4),
                "9" = 1:2)
  stop_times <- data.table::rbindlist(lapply(names(calls), function(r) {
    n <- length(calls[[r]])
    data.table::data.table(
      trip_id = paste0("t", r),
      arrival_time = sprintf("08:%02d:00", seq_len(n)),
      departure_time = sprintf("08:%02d:00", seq_len(n)),
      stop_id = stops$stop_id[calls[[r]]],
      stop_sequence = seq_len(n))
  }))
  list(
    agency = data.table::data.table(
      agency_id = unique(routes$agency_id),
      agency_name = unique(routes$agency_id),
      agency_url = "https://example.com",
      agency_timezone = "Europe/London", agency_lang = "en"),
    stops = stops,
    routes = routes,
    trips = data.table::data.table(route_id = routes$route_id,
                                   service_id = "s1",
                                   trip_id = paste0("t", routes$route_id)),
    stop_times = stop_times,
    calendar = data.table::data.table(
      service_id = "s1", monday = 1L, tuesday = 1L, wednesday = 1L,
      thursday = 1L, friday = 1L, saturday = 0L, sunday = 0L,
      start_date = "20261101", end_date = "20261231"))
}

tfl_validate <- function(gtfs) {
  suppressMessages(suppressWarnings(gtfs_validate_internal(gtfs)))
}

test_that("settings hold the published presets and can be changed", {
  s <- tfl_fare_settings()
  expect_equal(s$adult, 1.85)
  expect_equal(s$half_fare, 0.90)
  expect_equal(s$hopper_minutes, 60)
  expect_equal(s$hopper_transfers, Inf)
  expect_equal(tfl_fare_settings(adult = 2)$adult, 2)
  expect_null(tfl_fare_settings(hopper_minutes = NULL)$hopper_minutes)
  expect_error(tfl_fare_settings(adult = -1))
  expect_error(tfl_fare_settings(hopper_minutes = 0))
  expect_error(tfl_fare_settings(hopper_transfers = 1.5))
})

test_that("only TfL buses and trams are chosen", {
  r <- tfl_fare_routes(tfl_test_gtfs())
  expect_equal(r$route_id[r$tfl_fare], c("1", "2", "3", "4"))
  expect_equal(r$reason[5:9],
               c("too few stops in London", "not a TfL route number",
                 "not a bus or tram", "not a bus or tram",
                 "not a TfL operator"))
  expect_equal(r$london_share[5], 1 / 3)
})

test_that("the choice of routes can be changed", {
  g <- tfl_test_gtfs()
  picked <- function(...) {
    r <- tfl_fare_routes(g, ...)
    r$route_id[r$tfl_fare]
  }
  expect_equal(picked(min_london_share = 0.3), as.character(1:5))
  expect_equal(picked(route_list = "614"), c("1", "2", "3", "6"))
  expect_equal(picked(include = "9", exclude = "1"), c("2", "3", "4", "9"))
  ops <- rbind(tfl_operators(),
               data.frame(code = "FTVA", operator = "First", routes = "all"))
  expect_equal(picked(operators = ops), c("1", "2", "3", "4", "9"))
  expect_error(picked(include = "999"), "not in this GTFS")
  expect_error(picked(include = "1", exclude = "1"), "both include")
})

test_that("agency_noc is used where the feed has it", {
  g <- tfl_test_gtfs()
  g$agency$agency_noc <- g$agency$agency_id
  g$agency$agency_id <- paste0("OP", seq_len(nrow(g$agency)))
  g$routes$agency_id <- g$agency$agency_id[
    match(g$routes$agency_id, g$agency$agency_noc)]
  r <- tfl_fare_routes(g)
  expect_equal(r$route_id[r$tfl_fare], c("1", "2", "3", "4"))
})

test_that("v1 is one fare with timed, unlimited transfers", {
  before <- tfl_validate(tfl_test_gtfs())
  g <- gtfs_add_tfl_fares(tfl_test_gtfs(), silent = TRUE)
  fa <- g$fare_attributes
  expect_equal(nrow(fa), 1)
  expect_equal(fa$price, 1.85)
  expect_true(is.na(fa$transfers))
  expect_equal(fa$transfer_duration, 3600L)
  expect_equal(fa$agency_id, "TFL")
  expect_true("TFL" %in% g$agency$agency_id)
  expect_equal(g$fare_rules$route_id, c("1", "2", "3", "4"))
  expect_null(g$fare_products)
  # the fares add no validation findings of their own
  expect_equal(tfl_validate(g), before)
})

test_that("v1 options", {
  add <- function(...) gtfs_add_tfl_fares(tfl_test_gtfs(), silent = TRUE, ...)
  expect_equal(add(rider = "half_fare")$fare_attributes$price, 0.9)

  g <- add(fare_agency = NA)
  expect_true(is.na(g$fare_attributes$agency_id))
  expect_false("TFL" %in% g$agency$agency_id)

  g <- add(fares = tfl_fare_settings(hopper_minutes = NULL))
  expect_equal(g$fare_attributes$transfers, 0L)
  expect_true(is.na(g$fare_attributes$transfer_duration))

  g <- add(fares = tfl_fare_settings(hopper_transfers = 1))
  expect_equal(g$fare_attributes$transfers, 1L)
  expect_warning(g <- add(fares = tfl_fare_settings(hopper_transfers = 5)),
                 "cannot limit")
  expect_true(is.na(g$fare_attributes$transfers))
  expect_error(add(rider = "free", fares = tfl_fare_settings(free = NULL)),
               "no price")
})

test_that("v2 has every rider, both media and a free timed transfer", {
  before <- tfl_validate(tfl_test_gtfs())
  g <- gtfs_add_tfl_fares(tfl_test_gtfs(), fares_version = 2, silent = TRUE)
  expect_null(g$fare_attributes)
  fp <- g$fare_products
  expect_equal(fp$rider_category_id,
               c("adult", "tfl_child", "tfl_half_fare", "tfl_free",
                 "tfl_railcard", "tfl_disabled_railcard", "adult"))
  # railcards give nothing off on a bus
  expect_equal(fp$amount,
               c("1.85", "0.00", "0.90", "0.00", "1.85", "1.85", "1.85"))
  expect_equal(fp$fare_media_id, c(rep("oyster", 6), "contactless"))
  expect_equal(sum(g$rider_categories$is_default_fare_category), 1)
  expect_equal(g$route_networks$route_id, c("1", "2", "3", "4"))
  expect_equal(nrow(g$fare_leg_rules), 1)
  tr <- g$fare_transfer_rules
  expect_equal(tr$transfer_count, -1L)
  expect_equal(tr$duration_limit, 3600L)
  expect_equal(tr$duration_limit_type, 1L)
  expect_equal(tr$fare_transfer_type, 0L)
  expect_true(is.na(tr$fare_product_id))
  expect_equal(tfl_validate(g), before)
})

test_that("v2 options", {
  add <- function(...) {
    gtfs_add_tfl_fares(tfl_test_gtfs(), fares_version = 2, silent = TRUE,
                       fares = tfl_fare_settings(...))
  }
  expect_null(add(hopper_minutes = NULL)$fare_transfer_rules)
  expect_equal(add(hopper_minutes = 45)$fare_transfer_rules$duration_limit,
               2700L)
  expect_equal(add(hopper_transfers = 3)$fare_transfer_rules$transfer_count,
               3L)
  expect_equal(
    add(hopper_measure = "arrival")$fare_transfer_rules$duration_limit_type,
    0L)
  g <- add(half_fare = NULL, free = NULL)
  expect_equal(g$rider_categories$rider_category_id,
               c("adult", "tfl_railcard", "tfl_disabled_railcard"))
  expect_equal(unique(g$fare_products$amount), "1.85")
})

test_that("both versions, and a second call replaces the first", {
  g <- gtfs_add_tfl_fares(tfl_test_gtfs(), fares_version = c(1, 2),
                          silent = TRUE)
  again <- gtfs_add_tfl_fares(g, fares_version = c(1, 2), silent = TRUE,
                              fares = tfl_fare_settings(adult = 2),
                              exclude = "1")
  expect_equal(again$fare_attributes$price, 2)
  expect_equal(again$fare_rules$route_id, c("2", "3", "4"))
  expect_equal(again$fare_products$amount,
               c("2.00", "0.00", "0.90", "0.00", rep("2.00", 3)))
  expect_equal(again$route_networks$route_id, c("2", "3", "4"))
  expect_equal(nrow(again$fare_transfer_rules), 1)
  expect_equal(nrow(again$networks), 1)
  expect_equal(nrow(again$fare_media), 2)
  expect_equal(sum(again$agency$agency_id == "TFL"), 1)
})

test_that("fares from another source are kept, not mixed with", {
  g <- tfl_test_gtfs()
  g$fare_attributes <- data.table::data.table(
    fare_id = "other", price = 3, currency_type = "GBP", payment_method = 0L,
    transfers = 0L, agency_id = "FTVA")
  g$fare_rules <- data.table::data.table(fare_id = "other", route_id = "9")
  out <- gtfs_add_tfl_fares(g, silent = TRUE)
  expect_setequal(out$fare_attributes$fare_id, c("other", "tfl_bus_tram"))
  expect_true("9" %in% out$fare_rules$route_id)
  g$fare_rules$route_id <- "1"
  expect_error(gtfs_add_tfl_fares(g, silent = TRUE), "another source")

  # another source's default rider stays the only default
  g <- tfl_test_gtfs()
  g$rider_categories <- data.table::data.table(
    rider_category_id = "any", rider_category_name = "Any",
    is_default_fare_category = 1L)
  out <- gtfs_add_tfl_fares(g, fares_version = 2, silent = TRUE)
  expect_equal(sum(out$rider_categories$is_default_fare_category), 1)

  g <- tfl_test_gtfs()
  g$routes$network_id <- "x"
  expect_error(gtfs_add_tfl_fares(g, fares_version = 2, silent = TRUE),
               "network_id")
})

test_that("a feed with no TfL routes is returned unchanged", {
  g <- tfl_test_gtfs()
  g$routes$agency_id <- "FTVA"
  expect_warning(out <- gtfs_add_tfl_fares(g), "No TfL")
  expect_identical(out, g)
})

test_that("the message counts priced and unpriced routes", {
  expect_message(gtfs_add_tfl_fares(tfl_test_gtfs()), "to 4 of 9 routes")
})

test_that("fares survive writing and reading", {
  g <- gtfs_add_tfl_fares(tfl_test_gtfs(), fares_version = c(1, 2),
                          silent = TRUE)
  dir <- tempfile("tfl_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  gtfs_write(g, dir, "london")
  utils::unzip(file.path(dir, "london.zip"), exdir = dir)
  # empty transfers means unlimited, so it must be written empty
  fa <- readLines(file.path(dir, "fare_attributes.txt"))
  expect_match(fa[2], "\"GBP\",0,,\"TFL\",3600", fixed = TRUE)
  fp <- readLines(file.path(dir, "fare_products.txt"))
  expect_true(any(grepl("0.90", fp, fixed = TRUE)))
  back <- gtfs_read(file.path(dir, "london.zip"))
  expect_equal(nrow(back$fare_transfer_rules), 1)
  expect_equal(as.integer(back$fare_transfer_rules$transfer_count), -1L)
})

test_that("TfL's own operator codes work, but only in London", {
  # transxchange2gtfs() keeps the two-letter codes TfL's files use
  g <- tfl_test_gtfs()
  g$agency$agency_id[g$agency$agency_id == "GAHL"] <- "LU"
  g$routes$agency_id[g$routes$agency_id == "GAHL"] <- "LU"
  expect_true(tfl_fare_routes(g)$tfl_fare[1])
  # the same code used by an operator somewhere else in the country
  g$stop_times$stop_id[g$stop_times$trip_id == "t1"] <- c("210000001",
                                                          "210000002")
  r <- tfl_fare_routes(g)
  expect_false(r$tfl_fare[1])
  expect_equal(r$reason[1], "too few stops in London")
})

test_that("operator codes are unique and cover TfL's own files", {
  ops <- tfl_operators()
  expect_false(anyDuplicated(ops$code) > 0)
  # bus and tram operators in the TNDS London file of October 2026
  expect_true(all(c("ML", "IF", "LC", "MN", "LU", "LG", "CX", "SK", "SL",
                    "TE", "MT", "BE", "ME", "SV", "LO", "LI", "UN", "DC",
                    "TCL", "FB") %in% ops$code))
  # rail replacement, hotel and airport buses do not charge the fare
  expect_false(any(c("RRS", "HH", "BM", "DBSE", "SS") %in% ops$code))
})

test_that("rail replacement filed under a bus operator is not priced", {
  g <- tfl_test_gtfs()
  g$routes$route_short_name[2] <- "DL-3"
  r <- tfl_fare_routes(g)
  expect_false(r$tfl_fare[2])
  expect_equal(r$reason[2], "rail replacement")
})
