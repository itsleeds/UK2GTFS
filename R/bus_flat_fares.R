#' Flat single fares of bus and metro operators in Scotland and Wales
#'
#' Preset adult single fares for operators that charge one price for a trip of
#' any length and that do not publish fares in the Bus Open Data Service, for
#' use with [gtfs_add_flat_fares()]. Edit the table, or add rows, to change
#' them.
#'
#' @details The prices were read on 31 December 2026 from the pages in `source`.
#'   The package does not check for later changes, so compare them with those
#'   pages before relying on them. These simplifications apply:
#'
#'   * *Lothian City Buses*: not the airport buses numbered 100, 200, 300 and
#'     400. Night buses and the Airlink (100) have rows of their own.
#'   * *Lothian Airlink*: the fare to or from the airport. Trips between Maybury
#'     and the city centre or the airport are GBP 3.50, which is not included.
#'   * *East Coast Buses and Lothian Country* charge by zone. Only routes that
#'     stay in the City of Edinburgh are priced. The council area stands in for
#'     zones A and B.
#'   * *Glasgow Subway*: the smartcard price. A paper ticket is GBP 1.85.
#'   * *Cardiff Bus*: the Cardiff, Penarth and Llandough fare. Routes to Barry,
#'     Dinas Powys, Sully and Wenvoe are left out. Three local zones have a
#'     cheaper fare of GBP 2.20, which is not included.
#'   * *Newport Bus*: the City Single. Routes that leave the city are left out,
#'     as is the cheaper CityHop fare for two or three stops.
#'   * *First Glasgow*: it charges GBP 2 for every single because of the fare
#'     cap in Strathclyde, so this fare lasts only as long as the cap. That
#'     includes the airport express (500). Night buses are left out.
#'   * *McGill's in Strathclyde*: its cheapest single was GBP 1.95 even before
#'     its last known price rise (January 2025), so in practice every single
#'     costs the GBP 2 of the cap, on night buses too.
#'
#'   Edinburgh Trams is not included, because its one line has a different fare
#'   to the airport.
#'
#' @return a data frame with one row per fare:
#'   \describe{
#'     \item{name}{name of the fare. It is used in the ids of the fare tables,
#'       so it must be unique.}
#'     \item{operator}{operator code (NOC).}
#'     \item{price}{adult single, in GBP.}
#'     \item{area}{the first characters of the `stop_id`s (ATCO codes) in the
#'       area of the fare, separated by spaces, or `NA` for no limit. A route is
#'       only priced if all its stops are in the area.}
#'     \item{exclude}{Perl regular expression for the `route_short_name`s that do
#'       not have this fare, or `NA`.}
#'     \item{from_date,to_date}{first and last day of the fare. `NA` in
#'       `to_date` means that no end is known.}
#'     \item{source}{web page with the price.}
#'   }
#' @family bus fares without NeTEx
#' @export
#' @examples
#' fares <- bus_flat_fares()
#' fares[, c("name", "operator", "price")]
#'
#' # a different price
#' fares$price[fares$operator == "LOTH"] <- 2.50
#' @md
bus_flat_fares <- function() {
  lothian <- "https://www.lothianbuses.com/news/2026/01/fares-revision/"
  cap <- "https://www.firstbus.co.uk/greater-glasgow/tickets/ps2-fare-cap"
  strathclyde <- paste(c("607", fare_cap_prefixes("Strathclyde")),
                       collapse = " ")
  x <- list(
    list("Lothian City Buses", "LOTH", 2.40, NA, "^(N|[1-4]00$)",
         "2026-02-22", lothian),
    list("Lothian NightBus", "LOTH", 3.50, NA, "^[^N]", "2026-02-22",
         "https://www.lothianbuses.com/nightbus/"),
    list("Lothian Airlink", "LOTH", 6.00, NA, "^(?!100$)", "2026-02-22",
         "https://lothianbuses.com/airport"),
    list("East Coast Buses in Edinburgh", "ECBU", 2.40, "620", "^N",
         "2026-02-22", lothian),
    list("Lothian Country in Edinburgh", "NELB", 2.40, "620", "^N",
         "2026-02-22", lothian),
    list("Glasgow Subway", "SPTU", 1.80, NA, NA, "2026-01-05",
         "https://www.spt.co.uk/about-us/news/subway-fares-revised-for-2026/"),
    list("Cardiff Bus", "CBUS", 2.60, "571 572", "^(N|9[3-6]$|B[0-9]|305$)",
         NA, "https://www.cardiffbus.com/on-the-bus-fares"),
    list("Newport Bus city", "NWPT", 2.75, "531", "^N", "2026-03-29",
         "https://www.newportbus.co.uk/fares-newport-zone"),
    list("First Glasgow", "FGLA", 2.00, strathclyde, "^N", "2026-09-07", cap),
    list("McGill's in Strathclyde", "MCGL", 2.00, strathclyde, NA,
         "2026-09-07", "https://www.mcgillsbuses.co.uk/ps2-fare-cap"))
  col <- function(i) unlist(lapply(x, `[[`, i))
  data.frame(name = col(1), operator = col(2), price = as.numeric(col(3)),
             area = as.character(col(4)), exclude = as.character(col(5)),
             from_date = as.Date(col(6)), to_date = as.Date(NA),
             source = col(7), stringsAsFactors = FALSE)
}


#' Add flat bus fares to a GTFS object
#'
#' Gives an adult single fare to the routes of operators that charge one price
#' for a trip of any length, as original GTFS fares (v1), GTFS Fares v2 or both.
#' Use it for operators whose fares are not in the Bus Open Data Service. The
#' presets in [bus_flat_fares()] are for Scotland and Wales.
#'
#' @details Routes that already have fares keep them, so add the published fares
#'   with [gtfs_add_fares()] first. That is so even if the published fares are
#'   only for some of the route's stops: the other trips stay without a fare. A
#'   route is priced when its operator is in
#'   `fares`, its number is not excluded and all its stops are in the area of
#'   the fare. A route that is only partly in the area is left without a fare,
#'   which GTFS defines as unknown, not free.
#'
#'   Each fare is for one bus. Day tickets, caps on a day's spending and
#'   children's fares are not included.
#'
#' @param gtfs a GTFS object (named list), for example from
#'   [transxchange2gtfs()].
#' @param fares_version numeric, `1` for `fare_attributes` and `fare_rules`,
#'   `2` for GTFS Fares v2, or `c(1, 2)` for both. Default `1`.
#' @param fares data frame of fares, see [bus_flat_fares()].
#' @param travel_date Date or character (`"YYYY-MM-DD"`), the day the fares are
#'   for. Fares that are not in force on that day are not used. Default today.
#' @param silent logical, if `FALSE` (default) a message says how many routes
#'   were priced.
#' @return the GTFS object with fare tables added. A data.table with the routes
#'   of the operators in `fares`, and why each has the fare or not, is attached
#'   as the attribute `"flat_fare_routes"`. With both fares versions it
#'   describes the last one, v2.
#' @family bus fares without NeTEx
#' @export
#' @examples
#' \dontrun{
#' gtfs <- transxchange2gtfs("S.zip", ncores = 2)
#' gtfs <- gtfs_add_fares(gtfs, netex, trip_type = "single",
#'                        user_type = c("adult", "anyone"))
#' gtfs <- gtfs_add_flat_fares(gtfs)
#' gtfs <- gtfs_cap_fares(gtfs)
#' }
#' @md
gtfs_add_flat_fares <- function(gtfs,
                                fares_version = 1,
                                fares = bus_flat_fares(),
                                travel_date = Sys.Date(),
                                silent = FALSE) {
  checkmate::assert_subset(fares_version, c(1, 2), empty.ok = FALSE)
  checkmate::assert_data_frame(fares, min.rows = 1)
  checkmate::assert_names(names(fares), must.include = c(
    "name", "operator", "price", "area", "exclude", "from_date", "to_date"))
  checkmate::assert_character(fares$name, any.missing = FALSE, unique = TRUE)
  checkmate::assert_numeric(fares$price, lower = 0, finite = TRUE,
                            any.missing = FALSE)
  travel_date <- fares_one_date(travel_date)

  in_force <- fares_in_force(fares$from_date, fares$to_date, travel_date)
  if (!any(in_force)) {
    warning("No flat fare is in force on ", travel_date, "; GTFS unchanged.",
            call. = FALSE)
    return(gtfs)
  }
  fares <- fares[in_force, ]
  added <- 0L
  for (v in sort(unique(fares_version))) {
    chosen <- flat_fare_routes(gtfs, fares, fares_priced_routes(gtfs, v))
    use <- chosen[chosen$reason == "flat fare", ]
    added <- added + nrow(use)
    if (nrow(use) > 0) {
      gtfs <- if (v == 1) {
        gtfs_add_flat_fares_v1(gtfs, use)
      } else {
        gtfs_add_flat_fares_v2(gtfs, use)
      }
    }
    if (!silent) {
      left <- table(chosen$reason[chosen$reason != "flat fare"])
      message("GTFS v", v, ": added flat fares to ", nrow(use), " routes",
              if (length(left) > 0) {
                paste0("; not priced: ",
                       paste0(left, " ", names(left), collapse = ", "))
              })
    }
  }
  if (added == 0) {
    warning("No routes to give a flat fare to. See bus_flat_fares().",
            call. = FALSE)
  }
  attr(gtfs, "flat_fare_routes") <- chosen
  gtfs
}


#' Check a date argument
#' @param x Date or character
#' @noRd
fares_one_date <- function(x) {
  x <- as.Date(x)
  if (length(x) != 1 || is.na(x)) {
    stop("travel_date must be a single date", call. = FALSE)
  }
  x
}


#' Is a date in each period? NA means no limit
#' @param from,to Date vectors
#' @param date a Date
#' @noRd
fares_in_force <- function(from, to, date) {
  (is.na(from) | as.Date(from) <= date) & (is.na(to) | as.Date(to) >= date)
}


#' Stop pairs that passengers can travel between on each route
#' @param gtfs GTFS object
#' @param route_ids character
#' @return data.table of route_id, from and to (stop_ids), with `from` called at
#'   before `to` on some trip
#' @noRd
fares_travelled_pairs <- function(gtfs, route_ids) {
  route_id <- stop_id <- trip_id <- NULL
  m <- match(gtfs$stop_times$trip_id, gtfs$trips$trip_id)
  x <- data.table::data.table(
    route_id = as.character(gtfs$trips$route_id)[m],
    trip_id = as.character(gtfs$stop_times$trip_id),
    stop_id = as.character(gtfs$stop_times$stop_id),
    seq = as.integer(gtfs$stop_times$stop_sequence))
  x <- x[x$route_id %in% route_ids, ]
  x <- x[order(x$trip_id, x$seq), ]
  # most trips of a route call at the same stops, so do each list once
  lists <- x[, list(stops = paste(stop_id, collapse = "\r")),
             by = c("route_id", "trip_id")]
  lists <- unique(lists[, c("route_id", "stops")])
  stops <- strsplit(lists$stops, "\r", fixed = TRUE)
  out <- lapply(seq_along(stops), function(i) {
    n <- length(stops[[i]])
    from <- rep(seq_len(n), n - seq_len(n))
    to <- from + sequence(n - seq_len(n))
    data.table::data.table(route_id = lists$route_id[i],
                           from = stops[[i]][from], to = stops[[i]][to])
  })
  if (length(out) == 0) {
    return(data.table::data.table(route_id = character(), from = character(),
                                  to = character()))
  }
  out <- unique(data.table::rbindlist(out))
  out[out$from != out$to, ]
}


#' Routes that already have a fare
#' @param gtfs GTFS object
#' @param version 1 or 2
#' @noRd
fares_priced_routes <- function(gtfs, version) {
  if (version == 1) return(as.character(gtfs$fare_rules$route_id))
  rn <- gtfs$route_networks
  as.character(rn$route_id[rn$network_id %in% gtfs$fare_leg_rules$network_id])
}


#' The stops that each route calls at
#' @param gtfs GTFS object
#' @param route_ids character
#' @return data.table of route_id and stop_id, both character
#' @noRd
fares_route_stops <- function(gtfs, route_ids) {
  sel <- as.character(gtfs$trips$route_id) %in% route_ids
  trip_id <- gtfs$trips$trip_id[sel]
  route_id <- as.character(gtfs$trips$route_id)[sel]
  m <- match(gtfs$stop_times$trip_id, trip_id)
  unique(data.table::data.table(
    route_id = route_id[m[!is.na(m)]],
    stop_id = as.character(gtfs$stop_times$stop_id)[!is.na(m)]))
}


#' Which routes have a flat fare?
#' @param gtfs GTFS object
#' @param fares fares in force
#' @param priced route_ids that already have a fare
#' @return data.table of route_id, route_short_name, agency_id, name, price and
#'   reason, for the routes of the operators in `fares`
#' @noRd
flat_fare_routes <- function(gtfs, fares, priced) {
  routes <- data.table::data.table(
    route_id = as.character(gtfs$routes$route_id),
    route_short_name = as.character(gtfs$routes$route_short_name),
    agency_id = as.character(gtfs$routes$agency_id),
    operator = tfl_operator_code(gtfs))
  calls <- fares_route_stops(
    gtfs, routes$route_id[routes$operator %in% fares$operator])

  out <- lapply(seq_len(nrow(fares)), function(k) {
    x <- routes[routes$operator %in% fares$operator[k], ]
    stops <- calls[calls$route_id %in% x$route_id, ]
    inside <- rep(TRUE, nrow(stops))
    if (!is.na(fares$area[k])) {
      inside <- fares_has_prefix(stops$stop_id,
                                 strsplit(fares$area[k], " +")[[1]])
    }
    leaves <- unique(stops$route_id[!inside])
    excluded <- !is.na(fares$exclude[k]) &
      grepl(fares$exclude[k], x$route_short_name, perl = TRUE)
    reason <- rep("flat fare", nrow(x))
    reason[x$route_id %in% leaves] <- "leaves the area of the fare"
    reason[!x$route_id %in% stops$route_id] <- "no stops"
    reason[excluded] <- "excluded route number"
    reason[x$route_id %in% priced] <- "already has fares"
    data.table::data.table(x[, c("route_id", "route_short_name", "agency_id")],
                           name = fares$name[k], price = fares$price[k],
                           reason = reason)
  })
  out <- data.table::rbindlist(out)
  # an operator can have several fares, for different areas; use the first
  out <- out[order(out$reason != "flat fare"), ]
  out[!duplicated(out$route_id), ]
}


#' Does each string start with any of these?
#' @param x character
#' @param prefixes character
#' @noRd
fares_has_prefix <- function(x, prefixes) {
  Reduce(`|`, lapply(prefixes, function(p) startsWith(x, p)),
         rep(FALSE, length(x)))
}


#' Add flat fares as GTFS v1 tables
#' @param gtfs GTFS object
#' @param use routes to price, from flat_fare_routes()
#' @noRd
gtfs_add_flat_fares_v1 <- function(gtfs, use) {
  # a GTFS v1 fare belongs to one agency
  use$fare_id <- paste0("flat_", netex_sanitize_id(use$name), "_",
                        netex_sanitize_id(use$agency_id), "_adult_single")
  one <- use[!duplicated(use$fare_id), ]
  gtfs$fare_attributes <- rbind_fares(
    gtfs$fare_attributes,
    data.table::data.table(
      fare_id = one$fare_id, price = one$price, currency_type = "GBP",
      payment_method = 0L, transfers = 0L, agency_id = one$agency_id))
  gtfs$fare_rules <- rbind_fares(
    gtfs$fare_rules,
    data.table::data.table(fare_id = use$fare_id, route_id = use$route_id))
  gtfs
}


#' Add flat fares as GTFS Fares v2 tables
#' @param gtfs GTFS object
#' @param use routes to price, from flat_fare_routes()
#' @noRd
gtfs_add_flat_fares_v2 <- function(gtfs, use) {
  use$network_id <- paste0("flat_", netex_sanitize_id(use$name))
  one <- use[!duplicated(use$network_id), ]
  product <- paste0(one$network_id, "_adult_single")
  gtfs <- fares_set_network(gtfs, use$network_id, use$name, use$route_id)
  gtfs$rider_categories <- netex_add_riders(
    gtfs$rider_categories,
    data.table::data.table(rider_category_id = "adult",
                           rider_category_name = "Adult"))
  gtfs$fare_products <- rbind_fares(gtfs$fare_products, data.table::data.table(
    fare_product_id = product,
    fare_product_name = paste(one$name, "adult single"),
    rider_category_id = "adult",
    fare_media_id = NA_character_,
    amount = one$price,
    currency = "GBP"))
  gtfs$fare_leg_rules <- rbind_fares(
    gtfs$fare_leg_rules, data.table::data.table(
      leg_group_id = one$network_id,
      network_id = one$network_id,
      from_area_id = NA_character_,
      to_area_id = NA_character_,
      fare_product_id = product))
  gtfs
}


#' Put routes that have no Fares v2 fare in new networks
#' @param gtfs GTFS object
#' @param network_id,network_name,route_id character, one of each per route
#' @noRd
fares_set_network <- function(gtfs, network_id, network_name, route_id) {
  gtfs <- tfl_drop_route_network_id(gtfs)
  # gtfs_add_fares() can leave a route in a network that has no fares, and a
  # route may only be in one network
  old <- gtfs$route_networks
  empty <- unique(old$network_id[as.character(old$route_id) %in% route_id])
  gtfs[["route_networks"]] <- tfl_drop_rows(old, "route_id", route_id)
  gtfs[["networks"]] <- tfl_drop_rows(
    gtfs$networks, "network_id",
    setdiff(empty, gtfs$route_networks$network_id))

  one <- !duplicated(network_id)
  gtfs$networks <- rbind_fares(gtfs$networks, data.table::data.table(
    network_id = network_id[one], network_name = network_name[one]))
  gtfs$route_networks <- rbind_fares(
    gtfs$route_networks,
    data.table::data.table(network_id = network_id, route_id = route_id))
  gtfs
}
