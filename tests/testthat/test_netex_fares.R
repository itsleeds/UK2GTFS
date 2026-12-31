context("NeTEx fares (BODS fxc profile) to GTFS")

# Build two tiny synthetic NeTEx fare files in the DfT fxc profile shape:
# a zonal Adult Single (two zones, two price bands) and a flat-fare Child
# Single, both for operator "TEST" line "42", plus a matching minimal GTFS.

netex_fixture_dir <- file.path(tempdir(), "netex_fixture")

netex_zonal_xml <- function() {
  c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<PublicationDelivery xmlns="http://www.netex.org.uk/netex" version="1.1">',
    '<dataObjects><CompositeFrame id="cf1">',
    '<FrameDefaults><DefaultCurrency>GBP</DefaultCurrency></FrameDefaults>',
    '<frames>',
    '<ResourceFrame id="rf1"><organisations>',
    '<Operator id="noc:TEST"><Name>Test Buses</Name></Operator>',
    '</organisations></ResourceFrame>',
    '<ServiceFrame id="sf1">',
    '<lines><Line id="TEST:PF0000001:1:42">',
    '<Name>Line 42 Outbound</Name>',
    '<PublicCode>42</PublicCode><PrivateCode>PF0000001:1</PrivateCode>',
    '</Line></lines>',
    '<scheduledStopPoints>',
    '<ScheduledStopPoint id="atco:S1"><Name>Stop 1</Name></ScheduledStopPoint>',
    '<ScheduledStopPoint id="atco:S2"><Name>Stop 2</Name></ScheduledStopPoint>',
    '<ScheduledStopPoint id="atco:S3"><Name>Stop 3</Name></ScheduledStopPoint>',
    '</scheduledStopPoints>',
    '</ServiceFrame>',
    '<FareFrame id="ff1">',
    '<fareZones>',
    '<FareZone id="fs@001"><Name>Zone A</Name><members>',
    '<ScheduledStopPointRef ref="atco:S1"/></members></FareZone>',
    '<FareZone id="fs@002"><Name>Zone B</Name><members>',
    '<ScheduledStopPointRef ref="atco:S2"/>',
    '<ScheduledStopPointRef ref="atco:S3"/></members></FareZone>',
    '</fareZones>',
    '<tariffs><Tariff id="t1">',
    '<validityConditions><ValidBetween>',
    '<FromDate>2026-01-01T00:00:00</FromDate>',
    '<ToDate>2026-12-31T00:00:00</ToDate>',
    '</ValidBetween></validityConditions>',
    '<fareStructureElements>',
    '<FareStructureElement id="fse1">',
    '<TypeOfFareStructureElementRef ref="fxc:access"/>',
    '<distanceMatrixElements>',
    '<DistanceMatrixElement id="d1">',
    '<priceGroups><PriceGroupRef ref="price_band_1"/></priceGroups>',
    '<StartTariffZoneRef ref="fs@001"/><EndTariffZoneRef ref="fs@002"/>',
    '</DistanceMatrixElement>',
    '<DistanceMatrixElement id="d2">',
    '<priceGroups><PriceGroupRef ref="price_band_2"/></priceGroups>',
    '<StartTariffZoneRef ref="fs@002"/><EndTariffZoneRef ref="fs@002"/>',
    '</DistanceMatrixElement>',
    '</distanceMatrixElements>',
    '</FareStructureElement>',
    '<FareStructureElement id="fse2">',
    '<TypeOfFareStructureElementRef ref="fxc:eligibility"/>',
    '<GenericParameterAssignment id="g1"><limitations>',
    '<UserProfile id="u1"><Name>Adult</Name><UserType>adult</UserType></UserProfile>',
    '</limitations></GenericParameterAssignment>',
    '</FareStructureElement>',
    '<FareStructureElement id="fse3">',
    '<TypeOfFareStructureElementRef ref="fxc:travel_conditions"/>',
    '<GenericParameterAssignment id="g2"><limitations>',
    '<RoundTrip id="rt1"><TripType>single</TripType></RoundTrip>',
    '</limitations></GenericParameterAssignment>',
    '</FareStructureElement>',
    '</fareStructureElements>',
    '</Tariff></tariffs>',
    '<fareProducts><PreassignedFareProduct id="p1">',
    '<Name>Adult Single</Name><ProductType>singleTrip</ProductType>',
    '</PreassignedFareProduct></fareProducts>',
    '<priceGroups>',
    '<PriceGroup id="price_band_1"><members>',
    '<GeographicalIntervalPrice id="gp1"><Amount>2.50</Amount></GeographicalIntervalPrice>',
    '</members></PriceGroup>',
    '<PriceGroup id="price_band_2"><members>',
    '<GeographicalIntervalPrice id="gp2"><Amount>1.80</Amount></GeographicalIntervalPrice>',
    '</members></PriceGroup>',
    '</priceGroups>',
    '</FareFrame>',
    '</frames></CompositeFrame></dataObjects></PublicationDelivery>'
  )
}

netex_flat_xml <- function() {
  c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<PublicationDelivery xmlns="http://www.netex.org.uk/netex" version="1.1">',
    '<dataObjects><CompositeFrame id="cf1">',
    '<FrameDefaults><DefaultCurrency>GBP</DefaultCurrency></FrameDefaults>',
    '<frames>',
    '<ResourceFrame id="rf1"><organisations>',
    '<Operator id="noc:TEST"><Name>Test Buses</Name></Operator>',
    '</organisations></ResourceFrame>',
    '<ServiceFrame id="sf1">',
    '<lines><Line id="TEST:PF0000001:1:42">',
    '<Name>Line 42 Inbound</Name>',
    '<PublicCode>42</PublicCode><PrivateCode>PF0000001:1</PrivateCode>',
    '</Line></lines>',
    '</ServiceFrame>',
    '<FareFrame id="ff1">',
    '<tariffs><Tariff id="t1">',
    '<fareStructureElements>',
    '<FareStructureElement id="fse2">',
    '<TypeOfFareStructureElementRef ref="fxc:eligibility"/>',
    '<GenericParameterAssignment id="g1"><limitations>',
    '<UserProfile id="u1"><Name>Child</Name><UserType>child</UserType></UserProfile>',
    '</limitations></GenericParameterAssignment>',
    '</FareStructureElement>',
    '<FareStructureElement id="fse3">',
    '<TypeOfFareStructureElementRef ref="fxc:travel_conditions"/>',
    '<GenericParameterAssignment id="g2"><limitations>',
    '<RoundTrip id="rt1"><TripType>single</TripType></RoundTrip>',
    '</limitations></GenericParameterAssignment>',
    '</FareStructureElement>',
    '</fareStructureElements>',
    '</Tariff></tariffs>',
    '<fareProducts><PreassignedFareProduct id="p1">',
    '<Name>Child Single</Name><ProductType>singleTrip</ProductType>',
    '</PreassignedFareProduct></fareProducts>',
    '<fareTables><FareTable id="ft1"><cells><Cell id="c1">',
    '<TimeIntervalPrice id="tp1"><Amount>1.20</Amount></TimeIntervalPrice>',
    '</Cell></cells></FareTable></fareTables>',
    '</FareFrame>',
    '</frames></CompositeFrame></dataObjects></PublicationDelivery>'
  )
}

netex_fixture <- function() {
  unlink(netex_fixture_dir, recursive = TRUE)
  dir.create(netex_fixture_dir, showWarnings = FALSE)
  writeLines(netex_zonal_xml(), file.path(netex_fixture_dir, "adult_single.xml"))
  writeLines(netex_flat_xml(), file.path(netex_fixture_dir, "child_single.xml"))
  file.path(netex_fixture_dir, c("adult_single.xml", "child_single.xml"))
}

gtfs_fixture <- function() {
  list(
    agency = data.table::data.table(
      agency_id = "TEST", agency_name = "Test Buses",
      agency_url = "https://example.com", agency_timezone = "Europe/London"),
    stops = data.table::data.table(
      stop_id = c("S1", "S2", "S3", "S9"),
      stop_name = paste("Stop", c(1, 2, 3, 9))),
    routes = data.table::data.table(
      route_id = "PF0000001", agency_id = "TEST",
      route_short_name = "42", route_long_name = "A - B", route_type = 3L)
  )
}

test_that("netex_read_fares parses a zonal fxc file", {
  paths <- netex_fixture()
  nx <- netex_read_fares(paths[1])

  expect_equal(nx$meta$operator_noc, "TEST")
  expect_equal(nx$meta$line_public_code, "42")
  expect_equal(nx$meta$direction, "outbound")
  expect_equal(nx$meta$trip_type, "single")
  expect_equal(nx$meta$user_type, "adult")
  expect_equal(nx$meta$product_name, "Adult Single")
  expect_equal(nx$meta$currency, "GBP")
  expect_equal(nx$meta$fare_kind, "zonal")

  # atco: prefix stripped from stop ids
  expect_setequal(nx$stops$stop_id, c("S1", "S2", "S3"))
  # two zones, three member stops
  expect_equal(nrow(nx$zones), 3)
  expect_setequal(unique(nx$zones$zone_id), c("fs@001", "fs@002"))
  # fare triangle joined to price bands
  expect_equal(nrow(nx$fares), 2)
  expect_setequal(nx$fares$amount, c(2.5, 1.8))
})

test_that("netex_read_fares detects flat fares", {
  paths <- netex_fixture()
  nx <- netex_read_fares(paths[2])

  expect_equal(nx$meta$fare_kind, "flat")
  expect_equal(nx$meta$user_type, "child")
  expect_equal(nrow(nx$fares), 1)
  expect_equal(nx$fares$amount, 1.2)
  expect_true(is.na(nx$fares$from_zone))
  # no zones declared, but the table still has the expected columns
  expect_true(all(c("zone_id", "zone_name", "stop_id") %in% names(nx$zones)))
  expect_equal(nrow(nx$zones), 0)
})

test_that("netex_read_fares_multiple separates parse failures", {
  paths <- netex_fixture()
  bad <- file.path(netex_fixture_dir, "broken.xml")
  writeLines("this is not xml <", bad)

  expect_message(
    nx <- netex_read_fares_multiple(c(paths, bad)),
    "failed to parse")
  expect_equal(length(nx), 2)
  fails <- netex_read_failures(nx)
  expect_equal(nrow(fails), 1)
  expect_equal(fails$file, "broken.xml")
})

test_that("netex_fare_types and netex_filter_fares select products", {
  paths <- netex_fixture()
  nx <- netex_read_fares_multiple(paths, quiet = TRUE)

  types <- netex_fare_types(nx)
  expect_equal(nrow(types), 2)
  expect_setequal(types$user_type, c("adult", "child"))

  expect_equal(length(netex_filter_fares(nx, user_type = "adult")), 1)
  expect_equal(length(netex_filter_fares(nx, trip_type = "single")), 2)
  expect_equal(length(netex_filter_fares(nx, user_type = "senior")), 0)
  expect_equal(length(netex_filter_fares(nx, product_name = "child")), 1)
})

test_that("netex_match_routes joins on operator + line with fallback", {
  paths <- netex_fixture()
  nx <- netex_read_fares_multiple(paths, quiet = TRUE)
  gtfs <- gtfs_fixture()

  m <- netex_match_routes(nx, gtfs)
  expect_true(all(m$matched))
  expect_true(all(m$route_id == "PF0000001"))

  # fallback: unknown agency_id still matches by line number alone
  gtfs2 <- gtfs_fixture()
  gtfs2$routes$agency_id <- "OTHER"
  m2 <- netex_match_routes(nx, gtfs2)
  expect_true(all(m2$matched))

  # a line number that does not exist does not match
  gtfs3 <- gtfs_fixture()
  gtfs3$routes$route_short_name <- "99"
  m3 <- netex_match_routes(nx, gtfs3)
  expect_false(any(m3$matched))
})

test_that("gtfs_add_fares v1 builds zones, fare_attributes and fare_rules", {
  paths <- netex_fixture()
  nx <- netex_read_fares_multiple(paths, quiet = TRUE)
  gtfs <- gtfs_fixture()

  out <- gtfs_add_fares(gtfs, nx, fares_version = 1,
                        user_type = "adult", trip_type = "single")

  # stops in a fare zone got a zone_id; the unused stop did not
  expect_true(all(!is.na(out$stops$zone_id[out$stops$stop_id %in% c("S1", "S2", "S3")])))
  expect_true(is.na(out$stops$zone_id[out$stops$stop_id == "S9"]))

  # one fare per price band, each with a single price
  expect_equal(nrow(out$fare_attributes), 2)
  expect_setequal(out$fare_attributes$price, c(2.5, 1.8))
  expect_true(all(out$fare_attributes$currency_type == "GBP"))
  expect_false(any(duplicated(out$fare_attributes$fare_id)))

  # fare rules reference the route and existing fares
  expect_equal(nrow(out$fare_rules), 2)
  expect_true(all(out$fare_rules$route_id == "PF0000001"))
  expect_true(all(out$fare_rules$fare_id %in% out$fare_attributes$fare_id))
})

test_that("gtfs_add_fares v2 builds spec-compliant Fares v2 tables", {
  paths <- netex_fixture()
  nx <- netex_read_fares_multiple(paths, quiet = TRUE)
  gtfs <- gtfs_fixture()

  out <- gtfs_add_fares(gtfs, nx, fares_version = 2)

  # areas + stop_areas from the zonal file
  expect_equal(nrow(out$areas), 2)
  expect_equal(nrow(out$stop_areas), 3)
  expect_true(all(out$stop_areas$area_id %in% out$areas$area_id))

  # products: 2 zonal adult bands + 1 flat child fare
  expect_equal(nrow(out$fare_products), 3)
  expect_false(any(duplicated(out$fare_products$fare_product_id)))
  expect_setequal(round(out$fare_products$amount, 2), c(2.5, 1.8, 1.2))

  # leg rules: 2 zonal + 1 network-wide flat rule
  expect_equal(nrow(out$fare_leg_rules), 3)
  flat_rule <- out$fare_leg_rules[is.na(out$fare_leg_rules$from_area_id), ]
  expect_equal(nrow(flat_rule), 1)
  expect_true(all(out$fare_leg_rules$fare_product_id %in%
                    out$fare_products$fare_product_id))

  # rider_categories: unique ids, required default flag on exactly one row
  expect_false(any(duplicated(out$rider_categories$rider_category_id)))
  expect_true("is_default_fare_category" %in% names(out$rider_categories))
  expect_equal(sum(out$rider_categories$is_default_fare_category == 1L), 1)
  expect_equal(
    out$rider_categories$rider_category_id[
      out$rider_categories$is_default_fare_category == 1L], "adult")

  # network per route, and route_networks references real routes
  expect_true(all(out$route_networks$route_id %in% gtfs$routes$route_id))
  expect_true(all(out$route_networks$network_id %in% out$networks$network_id))
})

test_that("netex_fares_report summarises files and match rates", {
  paths <- netex_fixture()
  nx <- netex_read_fares_multiple(paths, quiet = TRUE)
  gtfs <- gtfs_fixture()

  expect_message(rep <- netex_fares_report(nx, gtfs), "NeTEx fares report")
  expect_equal(unname(rep$overview["files"]), 2)
  expect_equal(unname(rep$overview["failed_to_parse"]), 0)
  expect_equal(unname(rep$overview["operators"]), 1)
  expect_equal(unname(rep$overview["zonal_fares"]), 1)
  expect_equal(unname(rep$overview["flat_fares"]), 1)
  expect_equal(unname(rep$overview["lines_matched"]), 1)
  expect_equal(nrow(rep$unmatched), 0)
  expect_true(all(rep$match$matched))
})


test_that("gtfs_add_fares warns and returns GTFS unchanged when nothing matches", {
  paths <- netex_fixture()
  nx <- netex_read_fares_multiple(paths, quiet = TRUE)
  gtfs <- gtfs_fixture()

  expect_warning(out <- gtfs_add_fares(gtfs, nx, user_type = "senior"),
                 "No NeTEx fare files matched")
  expect_identical(out, gtfs)
})

# --- linking fares to timetables --------------------------------------------

# A parsed NeTEx object, as netex_read_fares() returns it
make_fares <- function(noc, line, stops, amount = 2, user = "adult",
                       trip = "single", direction = "inbound",
                       from = "2026-01-01", file = paste0(noc, line, direction)) {
  list(
    meta = data.table::data.table(
      file = file, operator_noc = noc, operator_name = noc,
      line_id = NA_character_, line_public_code = line[1],
      line_private_code = NA_character_, line_name = paste(noc, line[1]),
      direction = direction, product_id = "p", product_name = paste(user, trip),
      product_type = NA_character_, trip_type = trip, user_type = user,
      user_name = user, currency = "GBP", valid_from = from,
      valid_to = NA_character_, fare_kind = "zonal"),
    lines = data.table::data.table(operator_noc = noc, line_public_code = line),
    stops = data.table::data.table(stop_id = stops),
    zones = data.table::data.table(zone_id = paste0("fs@", seq_along(stops)),
                                   zone_name = stops, stop_id = stops),
    prices = data.table::data.table(price_group = "b", amount = amount),
    fares = data.table::data.table(from_zone = "fs@1", to_zone = "fs@2",
                                   price_group = "b", amount = amount, dme_id = "d")
  )
}

# A GTFS made as the Bus Open Data Service does it: its own agency_id, and the
# operator code in agency_noc
make_link_gtfs <- function() {
  routes <- data.table::data.table(
    route_id = c("r1", "r2", "r3", "r4", "r5"),
    agency_id = c("OP1", "OP1", "OP2", "OP2", "OP3"),
    route_short_name = c("5", "5", "61", "X98", "5"),
    route_type = 3L)
  on <- list(r1 = c("A1", "A2", "A3"), r2 = c("B1", "B2", "B3"),
             r3 = c("C1", "C2"), r4 = c("D1", "D2", "D3", "D4"),
             r5 = c("Z1", "Z2"))
  list(
    agency = data.table::data.table(
      agency_id = c("OP1", "OP2", "OP3"), agency_name = c("One", "Two", "Three"),
      agency_noc = c("AAAA", "BBBB", "CCCC")),
    stops = data.table::data.table(stop_id = unlist(on, use.names = FALSE)),
    routes = routes,
    trips = data.table::data.table(route_id = c(names(on), "r1"),
                                   trip_id = c(paste0("t", 1:5), "t6")),
    stop_times = data.table::data.table(
      trip_id = c(rep(paste0("t", 1:5), lengths(on)), rep("t6", 3)),
      stop_id = c(unlist(on, use.names = FALSE), on$r1))
  )
}

test_that("fares are matched by operator code and stops, not line number alone", {
  gtfs <- make_link_gtfs()
  # Operator AAAA has two lines numbered 5, and CCCC has another
  m <- netex_match_routes(list(make_fares("AAAA", "5", c("A1", "A2"))), gtfs)
  expect_equal(m$route_id, "r1")
  expect_equal(m$match_type, "operator and line")

  # one file can price several routes
  m <- netex_match_routes(list(make_fares("AAAA", "5", c("A1", "B1"))), gtfs)
  expect_setequal(m$route_id, c("r1", "r2"))

  # an operator that isn't in the timetable doesn't take another's line
  m <- netex_match_routes(list(make_fares("QQQQ", "5", c("Q1", "Q2"))), gtfs)
  expect_false(m$matched)
  expect_equal(m$reason, "line is outside the area of the timetable")
  m <- netex_match_routes(list(make_fares("QQQQ", "5", c("C1", "C2"))), gtfs)
  expect_false(m$matched)
  expect_equal(m$reason, "operator not in the timetable")

  # the right operator and number, but in another town
  m <- netex_match_routes(list(make_fares("AAAA", "5", c("D1", "D2"))), gtfs)
  expect_false(m$matched)
  expect_equal(m$reason, "stops differ from the timetable")
})

test_that("line numbers match however they are written", {
  expect_equal(netex_line_key(c("061", "x01", "X 1", "100", "1A", NA)),
               c("61", "X1", "X1", "100", "1A", NA))
  m <- netex_match_routes(list(make_fares("BBBB", "061", c("C1", "C2"))),
                          make_link_gtfs())
  expect_equal(m$route_id, "r3")
  expect_equal(m$match_type, "operator and similar line")
})

test_that("fares under a sister company's code match on line and stops", {
  gtfs <- make_link_gtfs()
  # each direction covers half the stops, so neither would pass alone
  both <- list(make_fares("GGGG", "X98", c("D1", "D2")),
               make_fares("GGGG", "X98", c("D3", "D4"), direction = "outbound"))
  m <- netex_match_routes(both, gtfs)
  expect_equal(m$route_id, c("r4", "r4"))
  expect_equal(m$match_type, rep("line and stops", 2))

  expect_false(any(netex_match_routes(both[1], gtfs)$matched))

  # never where the route has fares from its own operator
  own <- make_fares("BBBB", "X98", c("D1", "D2"))
  m <- netex_match_routes(c(both, list(own)), gtfs)
  expect_equal(m$matched, c(FALSE, FALSE, TRUE))
  expect_equal(m$reason[1], "another operator runs this line")
  expect_equal(m$other_operator, c("BBBB", "BBBB", NA))
})

test_that("singles for a whole operator go to lines without their own", {
  gtfs <- make_link_gtfs()
  whole <- make_fares("BBBB", NA_character_, c("C1", "C2", "D1", "D2", "D3", "D4"))
  own <- make_fares("BBBB", "X98", c("D1", "D2"))
  m <- netex_match_routes(list(whole), gtfs, operator_wide = TRUE)
  expect_setequal(m$route_id, c("r3", "r4"))
  expect_equal(unique(m$match_type), "operator-wide fare")

  m <- netex_match_routes(list(whole, own), gtfs, operator_wide = TRUE)
  expect_equal(m$route_id[m$idx == 1], "r3")

  expect_false(any(netex_match_routes(list(whole), gtfs)$matched))

  # a fare for part of the network, or a pass, isn't given to a whole route
  part <- make_fares("BBBB", NA_character_, c("C1", "D1"))
  expect_false(any(netex_match_routes(list(part), gtfs, operator_wide = TRUE)$matched))
  pass <- make_fares("BBBB", NA_character_, c("C1", "C2"), trip = "multiple")
  expect_false(any(netex_match_routes(list(pass), gtfs, operator_wide = TRUE)$matched))
})

test_that("files with the same name keep their own matches", {
  nx <- list(a.xml = make_fares("AAAA", "5", c("A1", "A2")),
             a.xml = make_fares("BBBB", "61", c("C1", "C2")))
  m <- netex_match_routes(nx, make_link_gtfs())
  expect_equal(m$idx, 1:2)
  expect_equal(m$route_id, c("r1", "r3"))
})

test_that("the report counts fares and timetables that have no partner", {
  nx <- list(make_fares("AAAA", "5", c("A1", "A2")),
             make_fares("AAAA", "99", c("A1", "A2")),
             make_fares("QQQQ", "7", c("Z1", "Z2")),
             make_fares("QQQQ", "8", c("Q1", "Q2", "Z1")),
             make_fares("BBBB", "61", c("C1", "C2"), user = "child"))
  expect_message(r <- netex_fares_report(nx, make_link_gtfs(), user_type = "adult"),
                 "timetables without fares: 4 / 5")
  o <- r$overview
  expect_equal(unname(o[c("lines_matched", "lines_unmatched")]), c(1, 3))
  expect_equal(unname(o[c("routes", "routes_with_fares", "routes_without_fares")]), c(5, 1, 4))
  expect_equal(unname(o["trips_with_fares_percent"]), 33.3)

  f <- r$fares_without_timetable
  expect_equal(f$reason[f$line_public_code == "99"], "line not in the operator's timetable")
  expect_equal(f$reason[f$line_public_code == "7"], "operator not in the timetable")
  expect_equal(f$reason[f$line_public_code == "8"], "line is outside the area of the timetable")

  w <- r$timetables_without_fares
  why <- stats::setNames(w$reason, w$route_id)
  expect_equal(why[["r3"]], "only other kinds of fare")
  expect_equal(why[["r4"]], "line not in the operator's fares files")
  expect_equal(why[["r5"]], "operator has no fares files")
})

test_that("the report names tickets that might cover a route with no fares", {
  whole <- make_fares("BBBB", NA_character_, c("C1", "C2", "D1"))
  whole$fares <- rbind(whole$fares, whole$fares)
  whole$fares$amount <- c(1.5, 2)
  no_price <- make_fares("AAAA", "5", c("A1", "A2"))
  no_price$fares <- no_price$fares[0, ]
  r <- suppressMessages(netex_fares_report(list(whole, no_price), make_link_gtfs()))
  w <- r$timetables_without_fares
  why <- stats::setNames(w$reason, w$route_id)
  maybe <- stats::setNames(w$possible_fares, w$route_id)
  expect_equal(why[["r3"]], "only fares that name no line")
  expect_equal(maybe[["r3"]], "adult single (1.50 to 2.00)")
  # it covers only one of the four stops
  expect_equal(why[["r4"]], "line not in the operator's fares files")
  expect_true(is.na(maybe[["r4"]]))
  expect_equal(why[["r1"]], "fares for this line have no prices")
  # the same number, but nowhere near those stops
  expect_equal(why[["r2"]], "line not in the operator's fares files")
})

test_that("adding fares warns about what is missing, and why", {
  gtfs <- make_link_gtfs()
  nx <- list(make_fares("AAAA", "5", c("A1", "B1")),
             make_fares("AAAA", "99", c("A1", "A2")),
             make_fares("QQQQ", "8", c("Q1", "Q2")),
             make_fares("BBBB", "61", c("C1", "C2"), user = "child"))
  for (v in 1:2) {
    w <- testthat::capture_warnings(
      out <- gtfs_add_fares(gtfs, nx, fares_version = v, user_type = "adult"))
    w <- grep("without", w, value = TRUE)   # v1 also warns about shared stops
    expect_length(w, 2)
    expect_match(w[1], "Fares without a timetable: 2 of 3 lines", fixed = TRUE)
    expect_match(w[1], "1: line is outside the area of the timetable (QQQQ 8)", fixed = TRUE)
    expect_match(w[1], "Add the timetable of the next region", fixed = TRUE)
    expect_match(w[2], "Timetables without fares: 3 of 5 routes (50% of trips)", fixed = TRUE)
    expect_match(w[2], "1: only other kinds of fare (BBBB 61)", fixed = TRUE)
    expect_match(w[2], "1: operator has no fares files (CCCC 5)", fixed = TRUE)
  }

  # nothing to say when everything has a partner
  gtfs$routes <- gtfs$routes[1:2, ]
  gtfs$trips <- gtfs$trips[route_id %in% c("r1", "r2")]
  expect_no_warning(gtfs_add_fares(gtfs, nx[1], fares_version = 2))
})

test_that("prices given for each zone pair in the fare table are read", {
  # Stagecoach's layout: no price bands, and separate zones for on and off
  x <- netex_zonal_xml()
  x <- x[!grepl("PriceGroup|GeographicalIntervalPrice|priceGroups", x) &
           !duplicated(paste(x, cumsum(grepl("<priceGroups>", x)), seq_along(x)))]
  x <- c(x[seq_len(max(grep("</fareProducts>", x)))],
         '<fareTables><FareTable id="ft"><prices>',
         '<DistanceMatrixElementPrice id="a"><Amount>2.7</Amount><DistanceMatrixElementRef ref="d1"/></DistanceMatrixElementPrice>',
         '<DistanceMatrixElementPrice id="b"><Amount>3</Amount><DistanceMatrixElementRef ref="d2"/></DistanceMatrixElementPrice>',
         '</prices></FareTable></fareTables>',
         '</FareFrame></frames></CompositeFrame></dataObjects></PublicationDelivery>')
  f <- file.path(tempfile("inline"), "FX_UK_TEST_LINE_FARE_42_I_Adult.xml")
  dir.create(dirname(f))
  writeLines(sub("Line 42 Outbound", "A - B", x), f)
  nx <- netex_read_fares(f)
  expect_equal(nx$meta$fare_kind, "zonal")
  expect_equal(nx$meta$direction, "inbound")
  expect_equal(nx$fares$amount[order(nx$fares$dme_id)], c(2.7, 3))
  expect_equal(nx$lines, data.table::data.table(operator_noc = "TEST", line_public_code = "42"))
})

test_that("one zone id used for different stops gives two areas", {
  gtfs <- make_link_gtfs()
  nx <- list(make_fares("AAAA", "5", c("A1", "A2"), file = "a"),
             make_fares("AAAA", "5", c("A2", "A3"), amount = 3, file = "b"))
  nx[[2]]$meta$line_private_code <- "5A"
  out <- suppressWarnings(gtfs_add_fares(gtfs, nx, fares_version = 2))
  a <- out$stop_areas
  expect_equal(max(table(a$area_id)), 1)
  dear <- out$fare_leg_rules[grepl("_3$", out$fare_leg_rules$fare_product_id), ]
  expect_equal(a$stop_id[a$area_id == dear$from_area_id], "A2")
  expect_false(anyDuplicated(out$networks$network_id) > 0)
})

test_that("the newest version of a file is used", {
  gtfs <- make_link_gtfs()
  nx <- list(make_fares("AAAA", "5", c("A1", "A2"), amount = 2),
             make_fares("AAAA", "5", c("A1", "A2"), amount = 2.5, from = "2026-09-01"))
  suppressWarnings({
    newest <- gtfs_add_fares(gtfs, nx, travel_date = "2026-10-01")
    all <- gtfs_add_fares(gtfs, nx, latest = FALSE)
  })
  expect_equal(newest$fare_attributes$price, 2.5)
  expect_setequal(all$fare_attributes$price, c(2, 2.5))
})

test_that("fares that start later do not replace those in force", {
  gtfs <- make_link_gtfs()
  fare <- function(amount, from, to = NA_character_) {
    x <- make_fares("AAAA", "5", c("A1", "A2"), amount = amount, from = from)
    x$meta$valid_to <- to
    x
  }
  price <- function(nx, date) {
    suppressWarnings(gtfs_add_fares(gtfs, nx, travel_date = date))$fare_attributes$price
  }
  nx <- list(fare(3, "2027-06-01T00:00:00"), fare(2, "2026-01-01T00:00:00"),
             fare(1, "2025-01-01T00:00:00"))
  expect_equal(price(nx, "2026-12-30"), 2)
  expect_equal(price(nx, as.Date("2027-06-01")), 3)
  # none has started: the first to start
  expect_equal(price(nx, "2024-01-01"), 1)
  # a short offer that has ended gives way to the fare still in force
  nx <- list(fare(2, "2026-01-01"), fare(1, "2026-07-01", "2026-08-31T23:59:59"))
  expect_equal(price(nx, "2026-08-31"), 1)
  expect_equal(price(nx, "2026-09-01"), 2)
  # all have ended: the last to start
  nx <- list(fare(2, "2025-01-01", "2025-06-30"), fare(3, "2025-07-01", "2025-12-31"))
  expect_equal(price(nx, "2026-12-30"), 3)
  # no start date counts as already started
  nx <- list(fare(2, NA_character_), fare(3, "2027-06-01"))
  expect_equal(price(nx, "2026-12-30"), 2)
  expect_error(gtfs_add_fares(gtfs, nx, travel_date = NA), "single date")
})

test_that("Fares v2 can be added to a GTFS that already has fares", {
  gtfs <- make_link_gtfs()
  adult <- list(make_fares("AAAA", "5", c("A1", "A2")))
  child <- list(make_fares("BBBB", "61", c("C1", "C2"), amount = 1, user = "child"))
  add <- function(g, nx) suppressWarnings(gtfs_add_fares(g, nx, fares_version = 2))
  out <- add(add(gtfs, adult), child)
  expect_equal(out$rider_categories$rider_category_id, c("adult", "child"))
  expect_equal(out$rider_categories$is_default_fare_category, c(1L, 0L))

  # another source's "adult", and its default, are kept
  gtfs$rider_categories <- data.table::data.table(
    rider_category_id = c("any", "adult"), rider_category_name = c("Any", "Adults"),
    is_default_fare_category = c(1L, 0L))
  out <- add(gtfs, c(adult, child))
  expect_equal(out$rider_categories$rider_category_id, c("any", "adult", "child"))
  expect_equal(out$rider_categories$rider_category_name[2], "Adults")
  expect_equal(out$rider_categories$is_default_fare_category, c(1L, 0L, 0L))

  # a route that another source has priced keeps that source's network
  gtfs$route_networks <- data.table::data.table(network_id = "other", route_id = "r3")
  expect_warning(gtfs_add_fares(gtfs, c(adult, child), fares_version = 2),
                 "already have Fares v2 fares from another source")
  out <- add(gtfs, c(adult, child))
  expect_equal(out$route_networks$route_id, c("r3", "r1"))
  expect_equal(out$route_networks$network_id, c("other", "net_r1"))
})

test_that("GTFS v1 keeps fares from files with boarding and alighting zones", {
  gtfs <- make_link_gtfs()
  x <- make_fares("AAAA", "5", c("A1", "A2"))
  x$zones <- rbind(transform(x$zones, zone_id = paste0(zone_id, "@boarding")),
                   transform(x$zones, zone_id = paste0(zone_id, "@alighting")))
  x$fares$from_zone <- "fs@1@boarding"
  x$fares$to_zone <- "fs@2@alighting"
  out <- suppressWarnings(gtfs_add_fares(gtfs, list(x)))
  expect_equal(nrow(out$fare_rules), 1)
  expect_true(all(c(out$fare_rules$origin_id, out$fare_rules$destination_id) %in% out$stops$zone_id))
})

test_that("fares can be chosen by several passenger types", {
  nx <- list(make_fares("A", "1", "S", user = "adult"), make_fares("A", "1", "S", user = "anyone"),
             make_fares("A", "1", "S", user = "child"))
  expect_length(netex_filter_fares(nx, user_type = c("adult", "anyone")), 2)
})

# Every price of every route between every pair of its stops
all_prices <- function(g, version) {
  calls <- fares_route_stops(g, as.character(g$routes$route_id))
  x <- merge(calls, calls, by = "route_id", allow.cartesian = TRUE,
             suffixes = c("_from", "_to"))
  if (version == 1) {
    zone <- function(s) g$stops$zone_id[match(s, g$stops$stop_id)]
    x$from <- zone(x$stop_id_from)
    x$to <- zone(x$stop_id_to)
    r <- merge(g$fare_rules, g$fare_attributes[, c("fare_id", "price")],
               by = "fare_id")
    x <- merge(x, r, by.x = c("route_id", "from", "to"),
               by.y = c("route_id", "origin_id", "destination_id"),
               allow.cartesian = TRUE)
  } else {
    r <- merge(g$fare_leg_rules, g$route_networks, by = "network_id",
               allow.cartesian = TRUE)
    r <- merge(r, g$fare_products[, c("fare_product_id", "amount")],
               by = "fare_product_id")
    r <- merge(r, g$stop_areas, by.x = "from_area_id", by.y = "area_id",
               allow.cartesian = TRUE)
    r <- merge(r, g$stop_areas, by.x = "to_area_id", by.y = "area_id",
               allow.cartesian = TRUE, suffixes = c("_from", "_to"))
    x <- merge(x, r, by = c("route_id", "stop_id_from", "stop_id_to"))
    x$price <- x$amount
  }
  sort(unique(paste(x$route_id, x$stop_id_from, x$stop_id_to,
                    as.numeric(x$price))))
}

test_that("v1 has the same prices as v2 where routes share stops", {
  gtfs <- make_link_gtfs()
  # X98 also calls at the stops of line 5, but in other zones
  gtfs$stop_times$stop_id[gtfs$stop_times$trip_id == "t4"] <-
    c("A1", "A2", "A3", "D4")
  first <- make_fares("AAAA", "5", c("A1", "A2", "A3"))
  first$zones$zone_id <- c("fs@1", "fs@2", "fs@2")
  # the same line in the other direction, with A2 in another zone
  back <- make_fares("AAAA", "5", c("A1", "A2", "A3"), amount = 3,
                     direction = "outbound")
  back$zones$zone_id <- c("fs@2", "fs@2", "fs@1")
  # zones for getting on and for getting off
  second <- make_fares("BBBB", "X98", c("A1", "A2", "A3", "D4"), amount = 1)
  second$zones <- data.table::data.table(
    zone_id = c("fs@1", "fs@1", "fs@2", "fs@2"), zone_name = "Z",
    stop_id = c("A1", "A2", "A2", "D4"))
  nx <- list(first, back, second)
  add <- function(g, nx, v) {
    suppressWarnings(gtfs_add_fares(g, nx, fares_version = v))
  }
  v1 <- add(gtfs, nx, 1)
  v2 <- add(gtfs, nx, 2)
  want <- all_prices(v2, 2)
  expect_true(all(c("r1 A1 A3 2", "r1 A3 A2 3", "r4 A2 A2 1", "r4 A1 D4 1") %in%
                    want))
  expect_equal(all_prices(v1, 1), want)
  # zones are stops, and stops that no fare uses have none
  expect_true(all(stats::na.omit(v1$stops$zone_id) %in% gtfs$stops$stop_id))
  expect_true(is.na(v1$stops$zone_id[v1$stops$stop_id == "B1"]))

  # the same if the files are added one at a time
  one <- Reduce(function(g, x) add(g, list(x), 1), nx, gtfs)
  expect_equal(all_prices(one, 1), want)

  # stops with the same fares share a zone
  alike <- add(gtfs, list(first), 1)$stops
  expect_equal(alike$zone_id[match(c("A1", "A2", "A3"), alike$stop_id)],
               c("A1", "A2", "A2"))
})

test_that("v1 keeps the zones and rules of other sources", {
  gtfs <- make_link_gtfs()
  gtfs$stops$zone_id <- NA_character_
  gtfs$stops$zone_id[gtfs$stops$stop_id %in% c("A1", "A2")] <- "old"
  gtfs$stops$zone_id[gtfs$stops$stop_id %in% c("Z1", "Z2")] <- "rail"
  gtfs$fare_attributes <- data.table::data.table(
    fare_id = "f", price = 9, currency_type = "GBP", payment_method = 0L,
    transfers = 0L)
  gtfs$fare_rules <- data.table::data.table(
    fare_id = "f", route_id = c("r1", "r5"), origin_id = c("old", "rail"),
    destination_id = c("old", "rail"))
  nx <- list(make_fares("AAAA", "5", c("A1", "A2")))
  out <- suppressWarnings(gtfs_add_fares(gtfs, nx))
  expect_equal(out$stops$zone_id[out$stops$stop_id %in% c("Z1", "Z2")],
               c("rail", "rail"))
  expect_equal(setdiff(all_prices(out, 1), all_prices(gtfs, 1)), "r1 A1 A2 2")
  expect_length(setdiff(all_prices(gtfs, 1), all_prices(out, 1)), 0)

  gtfs$fare_rules$contains_id <- "old"
  expect_error(suppressWarnings(gtfs_add_fares(gtfs, nx)), "contains_id")
})

test_that("stops that the fares files leave out can use the nearest listed stop", {
  gtfs <- make_link_gtfs()
  km <- 1 / 111.195
  gtfs$stops$stop_lat <- 55
  gtfs$stops$stop_lon <- -4
  # A3 is 300 m from A2, and A1 is 5 km from both
  at <- match(c("A1", "A2", "A3"), gtfs$stops$stop_id)
  gtfs$stops$stop_lat[at] <- 56 + c(0, 5, 5.3) * km
  nx <- list(make_fares("AAAA", "5", c("A1", "A2")))
  for (v in 1:2) {
    add <- function(...) {
      suppressWarnings(gtfs_add_fares(gtfs, nx, fares_version = v, ...))
    }
    expect_equal(all_prices(add(), v), "r1 A1 A2 2")
    expect_equal(all_prices(add(near_m = 200), v), "r1 A1 A2 2")
    expect_equal(all_prices(add(near_m = 400), v), c("r1 A1 A2 2", "r1 A1 A3 2"))
  }
  # a stop in another file of the route is listed, so it is left alone
  nx <- list(nx[[1]], make_fares("AAAA", "5", c("A3", "A1"), amount = 5,
                                 direction = "outbound"))
  out <- suppressWarnings(gtfs_add_fares(gtfs, nx, near_m = 400))
  expect_false("r1 A1 A3 2" %in% all_prices(out, 1))
})
