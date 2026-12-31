#' Describe a bus fare that depends on distance
#'
#' For use with [gtfs_estimate_fares()]. [bus_distance_fares()] has the presets.
#'
#' @param name character, name of the fare, which must be unique.
#' @param km numeric, increasing distances in a straight line, in kilometres.
#' @param price numeric, the adult single at each distance, in GBP.
#' @param step logical. If `FALSE` (default) prices between two distances are
#'   interpolated. If `TRUE` each price is for trips up to that distance, and the
#'   last `km` can be `Inf`.
#' @param round_to numeric, interpolated prices are rounded to this, in GBP.
#'   Default 0.10.
#' @param operators character, codes (NOC) of the operators with this fare, or
#'   `NULL` for all.
#' @param area character, the first characters of the `stop_id`s (ATCO codes) in
#'   the area of the fare, or `NULL` for everywhere. At least half of a route's
#'   stops must be in it.
#' @param routes,exclude regular expressions for the routes that have, and do not
#'   have, this fare, or `NULL`. They are matched to the operator code, a colon
#'   and the `route_short_name`, such as `"LOTH:100"`.
#' @param estimate logical, is this an estimate (default), or the operator's
#'   published price by distance? It is only used to name the fares.
#' @return a list of class `"bus_distance_fare"`. Trips longer than the last `km`
#'   get no fare.
#' @family bus fares without NeTEx
#' @export
#' @examples
#' bus_distance_fare("Test", km = c(0, 5, 20), price = c(1.5, 3, 6))
#' @md
bus_distance_fare <- function(name, km, price, step = FALSE, round_to = 0.10,
                              operators = NULL, area = NULL, routes = NULL,
                              exclude = NULL, estimate = TRUE) {
  checkmate::assert_string(name, min.chars = 1)
  checkmate::assert_flag(step)
  checkmate::assert_flag(estimate)
  checkmate::assert_numeric(km, lower = 0, any.missing = FALSE, sorted = TRUE,
                            unique = TRUE, min.len = if (step) 1 else 2,
                            finite = !step)
  checkmate::assert_numeric(price, lower = 0, any.missing = FALSE,
                            finite = TRUE, len = length(km))
  checkmate::assert_number(round_to, lower = 0.01)
  checkmate::assert_character(operators, any.missing = FALSE, null.ok = TRUE)
  checkmate::assert_character(area, any.missing = FALSE, min.chars = 1,
                              null.ok = TRUE)
  checkmate::assert_string(routes, null.ok = TRUE)
  checkmate::assert_string(exclude, null.ok = TRUE)
  structure(list(name = name, km = km, price = price, step = step,
                 round_to = round_to, operators = operators, area = area,
                 routes = routes, exclude = exclude, estimate = estimate),
            class = "bus_distance_fare")
}


#' Bus fares by distance for Scotland and Wales
#'
#' Presets for [gtfs_estimate_fares()]. All but those of First Cymru and
#' TrawsCymru are estimates.
#'
#' @details
#' **First Cymru** publishes its adult prices by distance, so these are real
#' prices, at GBP 1.70 for up to a mile and up to GBP 3.10 for more
#' than five. They are for tapping on and off, read on 31 December 2026 from
#' <https://www.firstbus.co.uk/south-west-wales/tickets/simple-tickets/single-tickets>.
#' A cash fare is GBP 3.10 for any distance. Routes 302, 322, 349, 356 and 381
#' in Pembrokeshire have lower prices, from
#' <https://www.firstbus.co.uk/south-west-wales/tickets/simple-tickets/pembrokeshire-fares>.
#' **TrawsCymru** routes also have published prices by distance, from GBP 1.50 to
#' GBP 4.00, from
#' <https://traws.cymru/en/buy-tickets-on-the-bus-and-online>. The T1C coach, T7,
#' T11, T14 and T51 are not in that table and get an estimate, if any.
#'
#' **Xplore Dundee and First Aberdeen** each have two prices, for a short and a
#' longer trip, but do not publish where the line is. It is put at 1 km here,
#' which is a guess, so these count as estimates.
#'
#' **Powys** council's local buses charge by straight-line distance up to
#' GBP 4.00, but the steps are not published. TrawsCymru's are used as an
#' estimate.
#'
#' First Cymru's student
#' (UniBus) fares in Swansea are not included.
#'
#' **The other estimates** are the median adult single at each distance in the
#' operators' published fares of October 2026, before any fare cap, weighted by
#' the number of trips. No operator has more than half the weight.
#'
#' | Estimate | Based on | Typical error |
#' | --- | --- | --- |
#' | Scotland | 11 operators, 372 lines | GBP 0.57 |
#' | Wales, Stagecoach and Arriva | 14 operators, 175 lines | GBP 0.55 |
#' | Wales, other operators | 12 small operators, 26 lines | GBP 0.66 |
#'
#' The error is the median difference from the real fares of an operator that was
#' left out of the estimate, averaged over operators by their trips. A single
#' price for every trip would be GBP 1.25 out in Scotland and GBP 1.06 in Wales.
#' Expect worse for small operators, whose real fares are usually lower than the
#' estimate in Scotland. The error is unknown for operators that publish nothing,
#' which are the ones that need estimates.
#'
#' Night buses (numbered N1 and so on), Lothian's airport buses and First
#' Glasgow's airport express are left out, because their fares are not like those
#' of other routes. There is no estimate for England, or for trips of over 60 km
#' in a straight line.
#'
#' @return a list of [bus_distance_fare()] objects, in the order they are tried.
#' @family bus fares without NeTEx
#' @export
#' @examples
#' fares <- bus_distance_fares()
#' names(fares)
#'
#' # only the prices that First Cymru publishes, and no estimates
#' published <- fares[!vapply(fares, `[[`, NA, "estimate")]
#' @md
bus_distance_fares <- function() {
  mile <- 1.609344
  km <- c(0, 0.5, 1, 2, 3, 4, 5, 7.5, 10, 15, 20, 30, 40, 60)
  special <- "^([^:]*:N[0-9]|LOTH:[1-4]00$|FGLA:500$)"
  traws <- c(1.50, 1.60, 1.90, 2.20, 2.50, 2.80, 3.10, 3.40, 3.70, 4.00)
  traws_km <- c(c(2, 3, 6, 9, 12, 15, 18, 21, 24) * mile, Inf)
  fares <- list(
    bus_distance_fare(
      "TrawsCymru", km = traws_km, price = traws, step = TRUE, area = "5",
      routes = ":(T1[AX]?|T2|T3C?|T4|T5|T6|T8|T10|T22|T28)$", estimate = FALSE),
    bus_distance_fare(
      "First Cymru Pembrokeshire", km = c(1:8 * mile, Inf),
      price = c(1.30, 1.60, 1.90, 2.10, 2.20, 2.60, 2.70, 3.00, 3.10),
      step = TRUE, operators = "FCYM", routes = ":(302|322|349|356|381)$",
      estimate = FALSE),
    bus_distance_fare(
      "First Cymru", km = c(1:5 * mile, Inf),
      price = c(1.70, 2.00, 2.30, 2.60, 2.90, 3.10),
      step = TRUE, operators = "FCYM", exclude = ":(T|N[0-9])",
      estimate = FALSE),
    # Two prices, for one fare stage and for more. The length of a stage is not
    # published, so 1 km is a guess
    bus_distance_fare(
      "Xplore Dundee", km = c(1, Inf), price = c(2.80, 3.35), step = TRUE,
      operators = "TRDU", exclude = ":(N[0-9]|FLY)"),
    bus_distance_fare(
      "First Aberdeen", km = c(1, Inf), price = c(2.25, 3.50), step = TRUE,
      operators = "FABD", exclude = ":N[0-9]"),
    # the council's fares are by straight-line distance, from 1.50 to 4.00, like
    # TrawsCymru's, but it does not publish the steps
    bus_distance_fare(
      "Powys", km = traws_km, price = traws, step = TRUE, area = "561",
      exclude = special),
    bus_distance_fare(
      "Scotland", km = km,
      price = c(2.30, 2.30, 2.50, 2.90, 2.90, 3.60, 3.70, 4.40, 5.40, 6.50,
                7.50, 8.20, 10.05, 12.30),
      area = "6", exclude = special),
    # the 60 km value of the data rests on one operator, so 40 km's is kept
    bus_distance_fare(
      "Wales Stagecoach and Arriva", km = km,
      price = c(2.00, 2.10, 2.50, 2.90, 3.40, 3.80, 4.00, 4.40, 4.90, 4.90,
                5.10, 6.40, 7.10, 7.10),
      operators = c("SSWL", "ACYM"), area = "5", exclude = special),
    bus_distance_fare(
      "Wales", km = km,
      price = c(2.10, 2.10, 2.10, 2.10, 2.50, 2.70, 2.95, 3.50, 4.10, 4.80,
                6.20, 6.20, 7.10, 7.10),
      area = "5", exclude = special))
  names(fares) <- vapply(fares, `[[`, "", "name")
  fares
}


#' Estimate bus fares from distance, where there is no actual fare
#'
#' A last resort for bus routes that have no fare from any other source. It
#' prices trips by the straight-line distance between their stops, as original
#' GTFS fares (v1), GTFS Fares v2 or both. **Most of the prices are estimates,
#' not real fares**, and their names say so.
#'
#' @details
#' **Order.** Routes that already have a fare are not changed. Add actual fares
#' first, with [gtfs_add_fares()] and then [gtfs_add_flat_fares()]. Use
#' [gtfs_cap_fares()] last, so that the estimates are capped too. No other
#' function in the package calls this one.
#'
#' **Method.** Stops are grouped in squares of `zone_km`, and the distance
#' between two groups is that between the average positions of the route's stops
#' in them. This keeps the fare tables to a manageable size, but moves each stop
#' by up to about `zone_km` / 2. In GTFS v1 a stop can only have one zone, so
#' stops that already have one keep it. Squares of 1 km put about 10% of First
#' Cymru's trips in the next price band, for an average error of 3p.
#'
#' **Missing stop pairs.** On a route where other pairs have an adult single, a
#' missing pair gets the median price of the route's own pairs of a similar
#' distance, or the general estimate scaled to the route's prices if there are
#' too few. When known fares of October 2026 were hidden as a test, the median
#' price was 30p out on average, against GBP 1.25 for the general estimate in
#' Scotland. A route with almost no fares of its own still gets the general
#' estimate: that was about a third of the trips filled in Scotland.
#'
#' **What is left out.** Coaches, trips longer than the distances in `fares`, and
#' routes outside the areas in `fares`. Nothing in a timetable shows that a route
#' is free, or is only for school pupils, so such routes get an estimate as well.
#'
#' **Finding the estimates later.** Their `fare_id` or `fare_product_id` starts
#' with `estimate_`. Prices from an operator's own distance table start with
#' `distance_`. The attribute `"distance_fare_routes"` lists the routes.
#'
#' @param gtfs a GTFS object (named list), for example from
#'   [transxchange2gtfs()].
#' @param fares_version numeric, `1` for `fare_attributes` and `fare_rules`,
#'   `2` for GTFS Fares v2, or `c(1, 2)` for both. Default `1`.
#' @param fares list of [bus_distance_fare()] objects, or one of them. A route
#'   has the first that fits it. Default [bus_distance_fares()].
#' @param zone_km numeric, size of the squares that stops are grouped in, in
#'   kilometres. Smaller is more exact but makes more fare rules. Default 1.
#' @param gaps logical, also price the stop pairs that have no fare on routes
#'   where other pairs do? Default `TRUE`. The published prices of those routes
#'   do not change.
#' @param silent logical, if `FALSE` (default) a message says how many routes
#'   were priced.
#' @return the GTFS object with fare tables added. The attribute
#'   `"distance_fare_routes"` is a data.table of the routes that were given a
#'   price: `fares_version`, `route_id`, `name` of the fare, `estimate`, and `gap`,
#'   which is `TRUE` if only stop pairs without a fare were priced.
#' @family bus fares without NeTEx
#' @export
#' @examples
#' \dontrun{
#' gtfs <- gtfs_add_fares(gtfs, netex, trip_type = "single",
#'                        user_type = c("adult", "anyone"), fares_version = 2)
#' gtfs <- gtfs_add_flat_fares(gtfs, fares_version = 2)
#' gtfs <- gtfs_estimate_fares(gtfs, fares_version = 2)
#' gtfs <- gtfs_cap_fares(gtfs)
#'
#' # which routes have only an estimate?
#' attr(gtfs, "distance_fare_routes")
#' }
#' @md
gtfs_estimate_fares <- function(gtfs,
                                fares_version = 1,
                                fares = bus_distance_fares(),
                                zone_km = 1,
                                gaps = TRUE,
                                silent = FALSE) {
  checkmate::assert_subset(fares_version, c(1, 2), empty.ok = FALSE)
  if (inherits(fares, "bus_distance_fare")) fares <- list(fares)
  checkmate::assert_list(fares, types = "bus_distance_fare", min.len = 1)
  if (anyDuplicated(vapply(fares, `[[`, "", "name"))) {
    stop("Each fare needs a different name", call. = FALSE)
  }
  checkmate::assert_number(zone_km, lower = 0.1, finite = TRUE)
  checkmate::assert_flag(gaps)

  report <- list()
  for (v in sort(unique(fares_version))) {
    priced <- fares_priced_routes(gtfs, v)
    # routes that have no fare
    use <- distance_fare_routes(gtfs, fares, priced)
    if (nrow(use) > 0) {
      zones <- distance_fare_zones(gtfs, v, use$route_id, zone_km)
      pairs <- distance_fare_pairs(zones, use, fares)
      use <- use[use$route_id %in% pairs$route_id, ]
    }
    # stop pairs that have no fare, on the other routes
    part <- use[0, ]
    if (gaps) {
      part <- distance_fare_routes(
        gtfs, fares, setdiff(as.character(gtfs$routes$route_id),
                             distance_gap_routes(gtfs, v)))
    }
    if (nrow(part) > 0) {
      gap_zones <- if (v == 1) {
        distance_fare_zones(gtfs, v, part$route_id, zone_km)
      } else {
        distance_gap_zones_v2(gtfs, part$route_id, zone_km)
      }
      gap_pairs <- distance_gap_pairs(
        gtfs, v, gap_zones, distance_fare_pairs(gap_zones, part, fares))
      part <- part[part$route_id %in% gap_pairs$route_id, ]
    }
    if (nrow(use) > 0) {
      gtfs <- if (v == 1) {
        gtfs_add_distance_fares_v1(gtfs, zones, pairs)
      } else {
        gtfs_add_distance_fares_v2(gtfs, zones, pairs)
      }
    }
    if (nrow(part) > 0) {
      gtfs <- if (v == 1) {
        gtfs_add_distance_fares_v1(gtfs, gap_zones, gap_pairs)
      } else {
        gtfs_add_distance_fares_v2(gtfs, gap_zones, gap_pairs, gap = TRUE)
      }
    }
    all <- rbind(cbind(use, gap = rep(FALSE, nrow(use))),
                 cbind(part, gap = rep(TRUE, nrow(part))))
    if (nrow(all) > 0) {
      report[[as.character(v)]] <- data.table::data.table(
        fares_version = v, all[, c("route_id", "name", "estimate", "gap")])
    }
    if (!silent) {
      message("GTFS v", v, ": added fares by distance to ", nrow(use),
              " routes, of which ", sum(use$estimate), " are estimates, and to ",
              "stop pairs without a fare on ", nrow(part), " others")
    }
  }
  if (length(report) == 0) {
    warning("No routes to give a fare by distance to.", call. = FALSE)
    return(gtfs)
  }
  attr(gtfs, "distance_fare_routes") <- data.table::rbindlist(report)
  gtfs
}


#' Routes with zonal fares, which may have stop pairs without one
#' @param gtfs GTFS object
#' @param version 1 or 2
#' @return character, route_ids
#' @noRd
distance_gap_routes <- function(gtfs, version) {
  if (version == 1) {
    r <- gtfs$fare_rules
    route <- as.character(r$route_id)
    any_stop <- is.na(fares_blank_na(r[["origin_id"]])) |
      is.na(fares_blank_na(r[["destination_id"]]))
    # a rule without a route is for all of them
    if (is.null(r) || anyNA(fares_blank_na(route))) return(character())
    return(setdiff(route, if (length(any_stop) > 0) route[any_stop] else route))
  }
  r <- gtfs$fare_leg_rules
  if (is.null(r)) return(character())
  any_stop <- is.na(fares_blank_na(r$from_area_id)) |
    is.na(fares_blank_na(r$to_area_id))
  zonal <- setdiff(r$network_id, r$network_id[any_stop])
  rn <- gtfs$route_networks
  # new rules are for a whole network, so it must have only this route
  shared <- rn$network_id[duplicated(rn$network_id)]
  as.character(rn$route_id[rn$network_id %in% setdiff(zonal, shared)])
}


#' Group the stops of routes that have some Fares v2 fares
#'
#' Stops are together if they are in the same square and the same areas of the
#' route's fares, so that each pair of groups either has a fare or has not.
#' @inheritParams distance_fare_zones
#' @return as distance_fare_zones(), with zones that belong to one route
#' @noRd
distance_gap_zones_v2 <- function(gtfs, route_ids, zone_km) {
  area_id <- NULL
  calls <- distance_fare_zones(gtfs, 2, route_ids, zone_km)
  member <- distance_gap_members(gtfs, calls)
  key <- member[order(member$area_id),
                list(key = paste(area_id, collapse = " ")),
                by = c("route_id", "stop_id")]
  key <- key$key[match(paste(calls$route_id, calls$stop_id),
                       paste(key$route_id, key$stop_id))]
  group <- paste(calls$zone, key)
  n <- stats::ave(match(group, unique(group)), calls$route_id,
                  FUN = function(x) match(x, unique(x)))
  calls$zone <- paste("distance_gap", netex_sanitize_id(calls$route_id), n,
                      sep = "_")
  calls
}


#' The areas of each route's own Fares v2 fares that its stops are in
#' @param calls data.table with route_id and stop_id
#' @return data.table of route_id, stop_id, network_id and area_id
#' @noRd
distance_gap_members <- function(gtfs, calls) {
  r <- gtfs$fare_leg_rules
  rn <- gtfs$route_networks
  x <- unique(data.table::data.table(
    network_id = c(r$network_id, r$network_id),
    area_id = c(r$from_area_id, r$to_area_id)))
  x$route_id <- as.character(rn$route_id)[match(x$network_id, rn$network_id)]
  x <- x[x$route_id %in% calls$route_id, ]
  sa <- gtfs$stop_areas
  x <- merge(x, data.table::data.table(area_id = sa$area_id,
                                       stop_id = as.character(sa$stop_id)),
             by = "area_id", allow.cartesian = TRUE)
  unique(merge(x, calls[, c("route_id", "stop_id")],
               by = c("route_id", "stop_id")))
}


#' Keep the zone pairs that a bus serves and that have no fare
#' @param gtfs GTFS object
#' @param version 1 or 2
#' @param zones,pairs from distance_fare_zones() or distance_gap_zones_v2(), and
#'   distance_fare_pairs()
#' @return the rows of `pairs` to add
#' @noRd
distance_gap_pairs <- function(gtfs, version, zones, pairs) {
  id <- function(...) paste(..., sep = "\r")
  go <- distance_served_pairs(gtfs, zones)
  if (version == 1) {
    r <- gtfs$fare_rules
    fa <- gtfs$fare_attributes
    have <- data.table::data.table(
      pair = id(r$route_id, r$origin_id, r$destination_id), fare = r$fare_id,
      price = as.numeric(fa$price)[match(r$fare_id, fa$fare_id)])
  } else {
    have <- distance_zone_fares_v2(gtfs, zones)
  }
  pairs$key <- id(pairs$route_id, pairs$from, pairs$to)
  pairs <- pairs[pairs$key %in% go, ]
  # only adult singles show what an adult single costs on this route
  adult <- have[grepl("(adult|anyone|any)_single", have$fare), ]
  adult <- adult[order(adult$price), ]
  pairs$real <- adult$price[match(pairs$key, adult$pair)]
  gap <- !pairs$key %in% have$pair
  pairs <- distance_gap_price(pairs, gap)
  pairs[gap, setdiff(names(pairs), c("key", "real")), with = FALSE]
}


#' The zone pairs of each route that a bus serves
#' @param zones data.table of route_id, stop_id and zone
#' @return character, route_id, from and to, separated by a carriage return
#' @noRd
distance_served_pairs <- function(gtfs, zones) {
  zone <- function(route, stop) {
    zones$zone[match(paste(route, stop, sep = "\r"),
                     paste(zones$route_id, zones$stop_id, sep = "\r"))]
  }
  go <- fares_travelled_pairs(gtfs, unique(zones$route_id))
  unique(paste(go$route_id, zone(go$route_id, go$from),
               zone(go$route_id, go$to), sep = "\r"))
}


#' The Fares v2 fares between groups of stops
#' @param zones data.table of route_id, stop_id and zone. The stops of a zone must
#'   be in the same areas of the route's fares
#' @return data.table of route_id, from, to, pair (the three together), fare (id)
#'   and price
#' @noRd
distance_zone_fares_v2 <- function(gtfs, zones) {
  member <- distance_gap_members(gtfs, zones)
  member$zone <- zones$zone[match(
    paste(member$route_id, member$stop_id, sep = "\r"),
    paste(zones$route_id, zones$stop_id, sep = "\r"))]
  member <- unique(member[, c("route_id", "network_id", "area_id", "zone")])
  r <- unique(data.table::as.data.table(gtfs$fare_leg_rules)[
    , c("network_id", "from_area_id", "to_area_id", "fare_product_id")])
  x <- merge(r, member, by.x = c("network_id", "from_area_id"),
             by.y = c("network_id", "area_id"), allow.cartesian = TRUE)
  x <- merge(x, member[, c("network_id", "area_id", "zone")],
             by.x = c("network_id", "to_area_id"),
             by.y = c("network_id", "area_id"), allow.cartesian = TRUE,
             suffixes = c("_from", "_to"))
  fp <- gtfs$fare_products
  data.table::data.table(
    route_id = x$route_id, from = x$zone_from, to = x$zone_to,
    pair = paste(x$route_id, x$zone_from, x$zone_to, sep = "\r"),
    fare = x$fare_product_id,
    price = as.numeric(fp$amount)[match(x$fare_product_id,
                                        fp$fare_product_id)])
}


#' Price missing pairs like the other pairs of the same route
#'
#' With the median price of the route's own pairs of a similar distance or, if
#' there are fewer than 3, the general estimate multiplied by how much dearer
#' than it the route's pairs are, if there are at least 10. Prices that come from
#' an operator's own distance table are not changed.
#' @param pairs data.table with route_id, km, price (by distance), real (from the
#'   route's fares, or NA), estimate and fare
#' @param gap logical, which rows to price
#' @return `pairs` with new price and fare
#' @noRd
distance_gap_price <- function(pairs, gap) {
  band <- findInterval(pairs$km, c(0, 1, 2, 3, 5, 7.5, 10, 15, 20, 30))
  use <- !is.na(pairs$real) & pairs$real > 0
  own <- function(value, group, least) {
    n <- table(group[use])
    m <- tapply(value[use], group[use], stats::median)
    m[n[names(m)] < least] <- NA
    as.numeric(m[group])
  }
  like <- own(pairs$real, paste(pairs$route_id, band), 3)
  scale <- own(pairs$real / pairs$price, pairs$route_id, 10)
  new <- ifelse(is.na(like), pairs$price * scale, like)
  change <- gap & pairs$estimate & !is.na(new)
  new <- round(round(new[change] / 0.05) * 0.05, 2)
  pairs$price[change] <- new
  pairs$fare[change] <- paste0("estimate_own_route_adult_single_",
                               round(new * 100))
  pairs$name[change] <- "Like the rest of the route,"
  pairs
}


#' Which routes have a fare by distance, and which one?
#' @param gtfs GTFS object
#' @param fares list of bus_distance_fare
#' @param priced route_ids that already have a fare
#' @return data.table of route_id, agency_id, k (which of `fares`), name and
#'   estimate
#' @noRd
distance_fare_routes <- function(gtfs, fares, priced) {
  type <- as.integer(as.character(gtfs$routes$route_type))
  x <- data.table::data.table(
    route_id = as.character(gtfs$routes$route_id),
    agency_id = as.character(gtfs$routes$agency_id),
    number = as.character(gtfs$routes$route_short_name),
    operator = tfl_operator_code(gtfs),
    k = NA_integer_)
  x <- x[type %in% c(3L, 700:799) & !x$route_id %in% priced, ]
  calls <- fares_route_stops(gtfs, x$route_id)
  x <- x[x$route_id %in% calls$route_id, ]
  for (k in seq_along(fares)) {
    f <- fares[[k]]
    ok <- is.na(x$k)
    if (!is.null(f$operators)) ok <- ok & x$operator %in% f$operators
    label <- paste0(x$operator, ":", x$number)
    if (!is.null(f$routes)) ok <- ok & grepl(f$routes, label)
    if (!is.null(f$exclude)) ok <- ok & !grepl(f$exclude, label)
    if (!is.null(f$area) && any(ok)) {
      share <- tapply(fares_has_prefix(calls$stop_id, f$area), calls$route_id,
                      mean)
      ok <- ok & as.numeric(share[x$route_id]) >= 0.5
    }
    x$k[ok] <- k
  }
  x <- x[!is.na(x$k), ]
  x$name <- vapply(fares, `[[`, "", "name")[x$k]
  x$estimate <- vapply(fares, `[[`, NA, "estimate")[x$k]
  x[]
}


#' Group the stops of some routes in zones
#' @param gtfs GTFS object
#' @param version 1 or 2. Version 1 keeps the zones that stops already have
#' @param route_ids character
#' @param zone_km size of a zone
#' @return data.table of route_id, stop_id, zone, lat and lon
#' @noRd
distance_fare_zones <- function(gtfs, version, route_ids, zone_km) {
  calls <- fares_route_stops(gtfs, route_ids)
  m <- match(calls$stop_id, as.character(gtfs$stops$stop_id))
  calls$lat <- as.numeric(gtfs$stops$stop_lat)[m]
  calls$lon <- as.numeric(gtfs$stops$stop_lon)[m]
  calls <- calls[!is.na(calls$lat) & !is.na(calls$lon), ]
  # a degree of latitude is 111.2 km. The width of a degree of longitude is
  # taken from the row of squares, so that a row is divided evenly
  row <- floor(calls$lat * 111.2 / zone_km)
  col <- floor(calls$lon * 111.2 * cospi((row + 0.5) * zone_km / 111.2 / 180) /
                 zone_km)
  # the size is in the name, in case the function is used again with another
  calls$zone <- paste("distance", round(zone_km * 1000), row, col, sep = "_")
  if (version == 1 && "zone_id" %in% names(gtfs$stops)) {
    old <- fares_blank_na(gtfs$stops$zone_id)[
      match(calls$stop_id, as.character(gtfs$stops$stop_id))]
    calls$zone <- ifelse(is.na(old), calls$zone, old)
  }
  calls
}


#' Price every pair of zones on each route
#' @param zones from distance_fare_zones()
#' @param use from distance_fare_routes()
#' @param fares list of bus_distance_fare
#' @return data.table of route_id, agency_id, from, to, price and fare (id)
#' @noRd
distance_fare_pairs <- function(zones, use, fares) {
  lat <- lon <- NULL
  centre <- zones[, list(lat = mean(lat), lon = mean(lon)),
                  by = c("route_id", "zone")]
  x <- merge(centre, centre, by = "route_id", allow.cartesian = TRUE,
             suffixes = c("_from", "_to"))
  m <- match(x$route_id, use$route_id)
  km <- fares_km(x$lat_from, x$lon_from, x$lat_to, x$lon_to)
  price <- rep(NA_real_, nrow(x))
  id <- rep(NA_character_, nrow(x))
  for (k in unique(use$k)) {
    sel <- which(use$k[m] == k)
    price[sel] <- distance_fare_price(fares[[k]], km[sel])
    id[sel] <- paste0(if (fares[[k]]$estimate) "estimate_" else "distance_",
                      netex_sanitize_id(fares[[k]]$name))
  }
  out <- data.table::data.table(
    route_id = x$route_id, agency_id = use$agency_id[m], name = use$name[m],
    estimate = use$estimate[m], from = x$zone_from, to = x$zone_to,
    price = price, km = km, fare = paste0(id, "_adult_single_", round(price * 100)))
  out[!is.na(out$price), ]
}


#' Great circle distance in km
#' @param lat1,lon1,lat2,lon2 degrees
#' @noRd
fares_km <- function(lat1, lon1, lat2, lon2) {
  a <- sinpi((lat2 - lat1) / 360)^2 +
    cospi(lat1 / 180) * cospi(lat2 / 180) * sinpi((lon2 - lon1) / 360)^2
  2 * 6371 * asin(pmin(1, sqrt(a)))
}


#' Price of a distance
#' @param fare a bus_distance_fare
#' @param km numeric
#' @return numeric, NA for a distance beyond the last one
#' @noRd
distance_fare_price <- function(fare, km) {
  if (fare$step) {
    return(fare$price[findInterval(km, fare$km, left.open = TRUE) + 1L])
  }
  price <- stats::approx(fare$km, fare$price, km, yleft = fare$price[1],
                         yright = NA)$y
  # avoids 2.3000000000000003
  round(round(price / fare$round_to) * fare$round_to, 2)
}


#' Add fares by distance as GTFS v1 tables
#' @param gtfs GTFS object
#' @param zones,pairs from distance_fare_zones() and distance_fare_pairs()
#' @noRd
gtfs_add_distance_fares_v1 <- function(gtfs, zones, pairs) {
  if (!"zone_id" %in% names(gtfs$stops)) gtfs$stops$zone_id <- NA_character_
  gtfs$stops$zone_id <- fares_blank_na(gtfs$stops$zone_id)
  new <- zones$zone[match(as.character(gtfs$stops$stop_id), zones$stop_id)]
  gtfs$stops$zone_id <- ifelse(is.na(gtfs$stops$zone_id), new,
                               gtfs$stops$zone_id)
  # a GTFS v1 fare belongs to one agency
  pairs$fare_id <- paste0(pairs$fare, "_", netex_sanitize_id(pairs$agency_id))
  one <- pairs[!duplicated(pairs$fare_id), ]
  gtfs$fare_attributes <- rbind_fares(
    gtfs$fare_attributes,
    data.table::data.table(
      fare_id = one$fare_id, price = one$price, currency_type = "GBP",
      payment_method = 0L, transfers = 0L, agency_id = one$agency_id))
  gtfs$fare_rules <- rbind_fares(
    gtfs$fare_rules,
    data.table::data.table(fare_id = pairs$fare_id, route_id = pairs$route_id,
                           origin_id = pairs$from, destination_id = pairs$to))
  gtfs
}


#' Add fares by distance as GTFS Fares v2 tables
#' @param gtfs GTFS object
#' @param zones,pairs from distance_fare_zones() and distance_fare_pairs()
#'   `pairs$title` is the name of the fare product, if there is such a column
#' @param gap logical, keep the routes in the networks they are in?
#' @noRd
gtfs_add_distance_fares_v2 <- function(gtfs, zones, pairs, gap = FALSE) {
  if (!gap) {
    routes <- unique(pairs[, c("route_id", "name", "estimate")])
    gtfs <- fares_set_network(gtfs, paste0("distance_", routes$route_id),
                              routes$name, routes$route_id)
  }
  rn <- gtfs$route_networks
  zones <- zones[zones$zone %in% c(pairs$from, pairs$to), ]
  gtfs$areas <- tfl_add_new(gtfs$areas, data.table::data.table(
    area_id = unique(zones$zone), area_name = NA_character_), "area_id")
  gtfs$stop_areas <- rbind_fares(gtfs$stop_areas, unique(
    data.table::data.table(area_id = zones$zone, stop_id = zones$stop_id)))
  gtfs$rider_categories <- netex_add_riders(
    gtfs$rider_categories,
    data.table::data.table(rider_category_id = "adult",
                           rider_category_name = "Adult"))
  one <- pairs[!duplicated(pairs$fare), ]
  title <- one[["title"]]
  if (is.null(title)) {
    title <- paste0(one$name, " adult single by distance",
                    ifelse(one$estimate, " (estimate)", ""))
  }
  gtfs$fare_products <- rbind_fares(gtfs$fare_products, data.table::data.table(
    fare_product_id = one$fare,
    fare_product_name = title,
    rider_category_id = "adult",
    fare_media_id = NA_character_,
    amount = one$price,
    currency = "GBP"))
  network <- rn$network_id[match(pairs$route_id, as.character(rn$route_id))]
  gtfs$fare_leg_rules <- rbind_fares(
    gtfs$fare_leg_rules, data.table::data.table(
      leg_group_id = network, network_id = network, from_area_id = pairs$from,
      to_area_id = pairs$to, fare_product_id = pairs$fare))
  gtfs
}
