# Add the fares of London's river buses, cable car and Woolwich Ferry.
#
# None of these use the zones of the Tube, and all are outside the daily cap.
# River buses have three zones of their own, the cable car has one price and
# the Woolwich Ferry is free. As with the other TfL fares there is no feed, so
# the prices are presets in this file.


#' River bus fares by zone
#'
#' The preset adult prices of Uber Boat by Thames Clippers, used by
#' [tfl_river_fare_settings()]. Edit the table and pass it back to change them.
#'
#' @details Read on 25 December 2026 from
#'   <https://www.thamesclippers.com/plan-your-journey/ticket-information>,
#'   which does not say when they came in. The package does not check for later
#'   changes. The operator's page for commuters gives GBP 12.50, not 12.20, for
#'   an online ticket in two zones including Central.
#'
#'   The operator gives no price for a Cross River ticket bought at a pier, so
#'   the price of the East zone ticket, which covers the same piers, is used.
#'
#' @return a data frame with one row for each choice of `zones` and the prices
#'   in GBP: `payg_peak` and `payg_offpeak` with Oyster or contactless,
#'   `online` for a ticket from the website or app, and `ticket` for one bought
#'   at the pier.
#' @family TfL fares
#' @export
#' @examples
#' tfl_river_zone_fares()
#' @md
tfl_river_zone_fares <- function() {
  data.frame(
    zones = c("East", "West", "Central", "Central & East", "Central & West",
              "All", "Cross River"),
    payg_peak = c(6.70, 6.70, 10.80, 12.40, 12.40, 22.90, 4.10),
    payg_offpeak = c(6.20, 6.20, 9.90, 11.40, 11.40, 19.30, 4.10),
    online = c(6.50, 6.50, 10.60, 12.20, 12.20, 20.50, 4.10),
    ticket = c(8.50, 8.50, 14.80, 16.00, 16.00, 23.50, 8.50),
    stringsAsFactors = FALSE)
}


#' River bus piers and their zones
#'
#' The piers [gtfs_add_tfl_river_fares()] knows. Edit the table and pass it
#' back to add or move one.
#'
#' @return a data frame of `pier_id` (the first seven characters of the pier's
#'   ATCO codes in the TNDS London file), `pier_name` and `zone`: `"West"`,
#'   `"Central"`, `"East"` or, for Canary Wharf, `"Central or East"`.
#' @family TfL fares
#' @export
#' @examples
#' tfl_piers()
#' @md
tfl_piers <- function() {
  x <- c(
    "9300PUT", "Putney", "West",
    "9300WRQ", "Wandsworth Riverside Quarter", "West",
    "9300PLW", "St Mary's Wandsworth", "West",
    "9300CHP", "Chelsea Harbour", "West",
    "9300BSE", "Cadogan", "West",
    "9300BSP", "Battersea Power Station", "Central",
    "9300SGW", "Vauxhall (St George Wharf)", "Central",
    "9300MBK", "Millbank", "Central",
    "9300WMP", "London Eye (Waterloo)", "Central",
    "9300WMR", "Westminster", "Central",
    "9300EMB", "Embankment", "Central",
    "9300BFR", "Blackfriars", "Central",
    "9300SWK", "Bankside", "Central",
    "9300LBR", "London Bridge City", "Central",
    "9300TMP", "Tower", "Central",
    "9300CAW", "Canary Wharf", "Central or East",
    "9300NEL", "Rotherhithe", "East",
    "9300GLP", "Greenland (Surrey Quays)", "East",
    "9300MHT", "Masthouse Terrace", "East",
    "9300GNW", "Greenwich", "East",
    "9300MIL", "North Greenwich", "East",
    "9300WRF", "Royal Wharf", "East",
    "9300WAS", "Woolwich (Royal Arsenal)", "East",
    "9300BRV", "Barking Riverside", "East")
  x <- matrix(x, ncol = 3, byrow = TRUE)
  data.frame(pier_id = x[, 1], pier_name = x[, 2], zone = x[, 3],
             stringsAsFactors = FALSE)
}


#' River bus, cable car and Woolwich Ferry fare settings
#'
#' Preset prices and rules for use with [gtfs_add_tfl_river_fares()]. Every
#' value can be changed.
#'
#' @param zone_fares data frame of river bus prices, see
#'   [tfl_river_zone_fares()].
#' @param child numeric, the share of the adult river bus fare paid by children
#'   aged 5-15. Default 0.5. It does not apply to Cross River tickets.
#' @param cable_car,cable_car_child numeric, the one-way fare in GBP on the IFS
#'   Cloud Cable Car for adults and for children aged 5-15. Defaults 7.00 and
#'   3.50, from Mayoral Decision 3464 (March 2026).
#' @param woolwich_ferry numeric, the fare on the Woolwich Ferry. Default 0.
#' @param offpeak character, the start and end of the river buses' off-peak
#'   time on Mondays to Fridays that are not bank holidays, as `"HH:MM:SS"`. It
#'   is the opposite of the Tube's: the morning rush is cheaper, and every
#'   other time, weekends included, is peak.
#' @param cross_river a list of pairs of `pier_id`s between which the cheaper
#'   Cross River fare is charged.
#' @return a list of class `tfl_river_fare_settings`
#' @family TfL fares
#' @export
#' @examples
#' tfl_river_fare_settings()
#' # a cheaper cable car
#' tfl_river_fare_settings(cable_car = 5, cable_car_child = 2.5)
#' @md
tfl_river_fare_settings <- function(
    zone_fares = tfl_river_zone_fares(),
    child = 0.5,
    cable_car = 7,
    cable_car_child = 3.5,
    woolwich_ferry = 0,
    offpeak = c("06:35:00", "09:27:00"),
    cross_river = list(c("9300NEL", "9300CAW"), c("9300GLP", "9300CAW"),
                       c("9300BRV", "9300WAS"))) {
  checkmate::assert_data_frame(zone_fares)
  prices <- c("payg_peak", "payg_offpeak", "online", "ticket")
  checkmate::assert_names(names(zone_fares), must.include = c("zones", prices))
  checkmate::assert_subset(tfl_river_zone_fares()$zones, zone_fares$zones)
  checkmate::assert_character(zone_fares$zones, unique = TRUE)
  for (p in prices) {
    checkmate::assert_numeric(zone_fares[[p]], lower = 0, finite = TRUE,
                              any.missing = FALSE, .var.name = p)
  }
  checkmate::assert_number(child, lower = 0, upper = 1)
  checkmate::assert_number(cable_car, lower = 0, finite = TRUE)
  checkmate::assert_number(cable_car_child, lower = 0, finite = TRUE)
  checkmate::assert_number(woolwich_ferry, lower = 0, finite = TRUE)
  checkmate::assert_character(offpeak, len = 2, any.missing = FALSE,
                              pattern = "^([01][0-9]|2[0-3])(:[0-5][0-9]){2}$")
  if (offpeak[1] >= offpeak[2]) stop("offpeak must end after it starts")
  checkmate::assert_list(cross_river, types = "character")
  structure(list(zone_fares = as.data.frame(zone_fares), child = child,
                 cable_car = cable_car, cable_car_child = cable_car_child,
                 woolwich_ferry = woolwich_ferry, offpeak = offpeak,
                 cross_river = cross_river),
            class = "tfl_river_fare_settings")
}


#' Add river bus, cable car and Woolwich Ferry fares to a GTFS object
#'
#' Prices London's river buses, the IFS Cloud Cable Car and the Woolwich Ferry,
#' as original GTFS fares (v1), GTFS Fares v2 or both. Use it on the output of
#' [transxchange2gtfs()] for the London file (`L.zip`) of the Traveline
#' National Dataset, with [gtfs_add_tfl_fares()] and
#' [gtfs_add_tfl_rail_fares()].
#'
#' @details
#' **What is priced**
#'
#' Every route whose stops are all piers in `piers`, all cable car stations or
#' all Woolwich Ferry piers. Sightseeing boats are not in the TNDS London file.
#'
#' **Choosing a fare type**
#'
#' `payment` chooses between pay as you go, tickets bought online and tickets
#' bought at the pier. Return, carnet and season tickets, the hop-on hop-off
#' ticket and advance purchase discounts are not modelled.
#'
#' **Assumptions**
#'
#' * *River buses charge by the zones passed through*, and changing boats is one
#'   journey.
#' * *Peak times are by the timetable*: the time the first boat leaves stands in
#'   for the time of touching in.
#' * *Discounts.* Children pay half and the 5-10 Zip photocard, which is free
#'   travel on buses and the Tube, is also half fare here. Discounts for
#'   holders of Travelcards, Freedom Passes and 60+ photocards are not
#'   modelled. Railcards and the 50% discount photocards give nothing off.
#' * *The daily cap does not cover these services*, so their fares are always
#'   paid in full.
#'
#' GTFS v1 holds one price, chosen by `rider` and `time`, and needs
#' `stops.zone_id`, which is set to the pier.
#'
#' Calling the function again replaces the fares it added before.
#'
#' @inheritParams gtfs_add_tfl_rail_fares
#' @param fares fare settings from [tfl_river_fare_settings()].
#' @param rider character, whose fare to use in GTFS v1: `"adult"` (default) or
#'   `"child"`.
#' @param time character, which pay as you go river bus fare to use in GTFS v1:
#'   `"offpeak"` (default) or `"peak"`. Ignored if there is a `travel_date`.
#'   Most of the day is peak, see [tfl_river_fare_settings()].
#' @param payment character, `"payg"` (default) for Oyster and contactless,
#'   `"online"` for a ticket from the website or app, or `"ticket"` for one
#'   bought at the pier. The cable car charges the same for each.
#' @param piers data frame, see [tfl_piers()].
#' @param silent logical, if `FALSE` (default) a message says what was priced.
#' @return the GTFS object with fare tables added
#' @family TfL fares
#' @export
#' @examples
#' \dontrun{
#' gtfs <- transxchange2gtfs("L.zip", ncores = 2)
#' gtfs <- gtfs_add_tfl_fares(gtfs, fares_version = 2)
#' gtfs <- gtfs_add_tfl_rail_fares(gtfs, fares_version = 2)
#' gtfs <- gtfs_add_tfl_river_fares(gtfs, fares_version = 2)
#' }
#' @md
gtfs_add_tfl_river_fares <- function(gtfs,
                                     fares_version = 1,
                                     fares = tfl_river_fare_settings(),
                                     rider = c("adult", "child"),
                                     time = c("offpeak", "peak"),
                                     payment = c("payg", "online", "ticket"),
                                     travel_date = NULL,
                                     travel_time = NULL,
                                     bank_holidays = get_bank_holidays(),
                                     piers = tfl_piers(),
                                     fare_agency = "TFL",
                                     silent = FALSE) {
  checkmate::assert_subset(fares_version, c(1, 2), empty.ok = FALSE)
  checkmate::assert_class(fares, "tfl_river_fare_settings")
  checkmate::assert_string(fare_agency, na.ok = TRUE, min.chars = 1)
  rider <- match.arg(rider)
  time <- match.arg(time)
  payment <- match.arg(payment)
  checkmate::assert_data_frame(piers)
  checkmate::assert_names(names(piers), must.include = c(
    "pier_id", "pier_name", "zone"))
  checkmate::assert_subset(piers$zone, c("West", "Central", "East",
                                         "Central or East"))
  scenario <- tfl_check_scenario(gtfs, travel_date, travel_time)

  found <- tfl_river_routes(gtfs, piers)
  if (nrow(found$routes) == 0) {
    warning("No river bus, cable car or Woolwich Ferry routes found; GTFS ",
            "unchanged.")
    return(gtfs)
  }
  od <- tfl_river_od(unique(found$stops$station_id), piers, fares)

  # the column of zone_fares to use, NULL if it depends on the time
  column <- if (payment != "payg") payment else if (!is.null(scenario)) {
    at <- scenario$travel_time
    cheap <- at >= fares$offpeak[1] && at < fares$offpeak[2] &&
      tfl_working_day(scenario$travel_date, bank_holidays)
    if (cheap) "payg_offpeak" else "payg_peak"
  }

  if (1 %in% fares_version) {
    v1 <- if (is.null(column)) paste0("payg_", time) else column
    gtfs <- gtfs_add_tfl_river_fares_v1(gtfs, found, od, fares, rider, v1,
                                        fare_agency)
  }
  if (2 %in% fares_version) {
    gtfs <- gtfs_add_tfl_river_fares_v2(gtfs, found, od, piers, fares, payment,
                                        column, bank_holidays)
  }
  if (!silent) {
    n <- table(found$routes$mode)
    message("Added fares to ", paste(n, names(n), collapse = ", "), " route(s)")
  }
  gtfs
}


#' Find river bus, cable car and Woolwich Ferry routes
#' @param gtfs GTFS object
#' @param piers data frame like tfl_piers()
#' @return list of routes (route_id, mode) and stops (stop_id, station_id) of
#'   the river buses
#' @noRd
tfl_river_routes <- function(gtfs, piers) {
  stop_id <- as.character(gtfs$stops$stop_id)
  mode <- rep(NA_character_, length(stop_id))
  mode[substr(stop_id, 1, 7) %in% piers$pier_id] <- "river bus"
  mode[grepl("^940[0G]ZZAL", stop_id)] <- "cable car"
  mode[grepl("^9300WW[CS]", stop_id)] <- "Woolwich Ferry"
  known <- stop_id[!is.na(mode)]

  sel <- as.character(gtfs$stop_times$stop_id) %in% known
  route <- as.character(gtfs$trips$route_id)[
    match(gtfs$stop_times$trip_id, gtfs$trips$trip_id)]
  calls <- unique(data.table::data.table(
    route_id = route[sel],
    stop_id = as.character(gtfs$stop_times$stop_id)[sel]))
  # a route that calls anywhere else has unknown fares
  calls <- calls[!calls$route_id %in% unique(route[!sel]), ]
  calls$mode <- mode[match(calls$stop_id, stop_id)]
  routes <- unique(calls[, c("route_id", "mode")])
  boats <- unique(calls$stop_id[calls$mode == "river bus"])
  list(routes = routes[!duplicated(routes$route_id), ],
       stops = data.table::data.table(stop_id = boats,
                                      station_id = substr(boats, 1, 7)))
}


#' River bus zones for every ordered pair of piers
#' @param ids pier_ids in the feed
#' @param piers,fares see gtfs_add_tfl_river_fares()
#' @return data.table of from, to and zones
#' @noRd
tfl_river_od <- function(ids, piers, fares) {
  od <- data.table::CJ(from = ids, to = ids)
  od <- od[od$from != od$to, ]
  a <- piers$zone[match(od$from, piers$pier_id)]
  b <- piers$zone[match(od$to, piers$pier_id)]
  # the zones run West, Central, East along the river
  either <- "Central or East"
  east <- a == "East" | b == "East" | (a == either & b == either)
  west <- a == "West" | b == "West"
  central <- a == "Central" | b == "Central" | (west & (a != b))
  od$zones <- ifelse(
    west & east, "All",
    ifelse(west & central, "Central & West",
           ifelse(central & east, "Central & East",
                  ifelse(west, "West", ifelse(east, "East", "Central")))))
  cross <- vapply(fares$cross_river, function(x) paste(sort(x), collapse = " "),
                  "")
  od$zones[paste(pmin(od$from, od$to), pmax(od$from, od$to)) %in% cross] <-
    "Cross River"
  od[]
}


#' Fare id of a river bus zone and price column
#' @noRd
tfl_river_id <- function(zones, column) {
  zones <- gsub("[^a-z]+", "_", tolower(zones))
  paste("tfl_river", zones, sub("^payg_", "", column), sep = "_")
}


#' River bus prices for one passenger type
#' @noRd
tfl_river_price <- function(fares, rider, column) {
  zf <- fares$zone_fares
  half <- rider %in% c("child", "free") & zf$zones != "Cross River"
  round(zf[[column]] * ifelse(half, fares$child, 1), 2)
}


#' Prices of the single-price services for one passenger type
#' @return data.table of mode, id, name and amount
#' @noRd
tfl_river_flat <- function(fares, rider) {
  young <- rider %in% c("child", "free")
  data.table::data.table(
    mode = c("cable car", "Woolwich Ferry"),
    id = c("tfl_cable_car", "tfl_woolwich_ferry"),
    name = c("IFS Cloud Cable Car", "Woolwich Ferry"),
    amount = c(if (young) fares$cable_car_child else fares$cable_car,
               fares$woolwich_ferry))
}


#' Add river fares as GTFS v1 tables
#' @noRd
gtfs_add_tfl_river_fares_v1 <- function(gtfs, found, od, fares, rider, column,
                                        fare_agency) {
  flat <- tfl_river_flat(fares, rider)
  flat <- flat[flat$mode %in% found$routes$mode, ]
  for (tb in c("fare_attributes", "fare_rules")) {
    ids <- unique(as.character(gtfs[[tb]]$fare_id))
    gtfs[[tb]] <- tfl_drop_rows(
      gtfs[[tb]], "fare_id",
      ids[startsWith(ids, "tfl_river_") |
            ids %in% c("tfl_cable_car", "tfl_woolwich_ferry")])
  }
  tfl_check_unpriced(gtfs$fare_rules$route_id, found$routes$route_id)
  gtfs <- tfl_add_agency(gtfs, fare_agency)

  rules <- data.table::data.table(
    fare_id = tfl_river_id(od$zones, rep(column, nrow(od))),
    origin_id = od$from, destination_id = od$to)
  if (nrow(rules) > 0) {
    gtfs$stops <- data.table::as.data.table(gtfs$stops)
    zone <- as.character(gtfs$stops[["zone_id"]])
    if (length(zone) == 0) zone <- rep(NA_character_, nrow(gtfs$stops))
    at <- match(found$stops$stop_id, as.character(gtfs$stops$stop_id))
    if (any(!is.na(zone[at]) & zone[at] != "" &
              zone[at] != found$stops$station_id)) {
      stop("River bus piers already have a zone_id from another source",
           call. = FALSE)
    }
    zone[at] <- found$stops$station_id
    gtfs$stops$zone_id <- zone
  }
  at <- match(found$routes$mode, flat$mode)
  rules <- data.table::rbindlist(list(rules, data.table::data.table(
    fare_id = flat$id[at], route_id = found$routes$route_id)[!is.na(at), ]),
    fill = TRUE)

  attributes <- data.table::data.table(
    fare_id = c(tfl_river_id(fares$zone_fares$zones, column), flat$id),
    price = c(tfl_river_price(fares, rider, column), flat$amount),
    currency_type = "GBP",
    payment_method = 1L,  # paid before boarding
    # changing boats is free, but another cable car or ferry trip is not
    transfers = c(rep(NA_integer_, nrow(fares$zone_fares)),
                  rep(0L, nrow(flat))),
    agency_id = fare_agency)
  attributes <- attributes[attributes$fare_id %in% rules$fare_id, ]
  gtfs$fare_attributes <- rbind_fares(gtfs$fare_attributes, attributes)
  gtfs$fare_rules <- rbind_fares(gtfs$fare_rules, rules)
  gtfs
}


#' Add river fares as GTFS Fares v2 tables
#' @noRd
gtfs_add_tfl_river_fares_v2 <- function(gtfs, found, od, piers, fares, payment,
                                        column, bank_holidays) {
  river <- "tfl_river"
  network <- c("river bus" = river, "cable car" = "tfl_cable_car",
               "Woolwich Ferry" = "tfl_woolwich_ferry")
  gtfs <- tfl_drop_route_network_id(gtfs)

  # remove what an earlier call added
  for (tb in c("route_networks", "fare_leg_rules")) {
    gtfs[[tb]] <- tfl_drop_rows(gtfs[[tb]], "network_id", network)
  }
  gtfs[["fare_leg_join_rules"]] <- tfl_drop_rows(
    gtfs$fare_leg_join_rules, "from_network_id", river)
  products <- unique(as.character(gtfs$fare_products$fare_product_id))
  gtfs[["fare_products"]] <- tfl_drop_rows(
    gtfs$fare_products, "fare_product_id",
    products[startsWith(products, "tfl_river_") | products %in% network])
  gtfs[["timeframes"]] <- tfl_drop_rows(
    gtfs$timeframes, "timeframe_group_id",
    c("tfl_river_peak", "tfl_river_offpeak"))
  tfl_check_unpriced(gtfs$route_networks$route_id, found$routes$route_id)

  used <- unique(found$routes$mode)
  gtfs$networks <- tfl_add_new(gtfs$networks, data.table::data.table(
    network_id = unname(network[used]),
    network_name = c("river bus" = "London river buses",
                     "cable car" = "IFS Cloud Cable Car",
                     "Woolwich Ferry" = "Woolwich Ferry")[used]), "network_id")
  gtfs$route_networks <- rbind_fares(
    gtfs$route_networks,
    data.table::data.table(network_id = unname(network[found$routes$mode]),
                           route_id = found$routes$route_id))

  riders <- tfl_riders()$rider
  flat <- data.table::rbindlist(lapply(riders, function(r) {
    data.table::data.table(tfl_river_flat(fares, r), rider = r)
  }))
  flat <- flat[flat$mode %in% used, ]
  prices <- data.table::data.table(
    fare_product_id = flat$id, fare_product_name = flat$name,
    rider = flat$rider, amount = flat$amount)
  rules <- data.table::data.table(
    leg_group_id = unique(flat$id), network_id = unique(flat$id),
    fare_product_id = unique(flat$id))

  if (nrow(od) > 0) {
    ids <- unique(found$stops$station_id)
    gtfs$areas <- tfl_add_new(gtfs$areas, data.table::data.table(
      area_id = ids,
      area_name = paste(piers$pier_name[match(ids, piers$pier_id)], "Pier")),
      "area_id")
    gtfs$stop_areas <- rbind_fares(
      gtfs$stop_areas,
      data.table::data.table(area_id = found$stops$station_id,
                             stop_id = found$stops$stop_id))

    if (is.null(column)) {
      off <- fares$offpeak
      gtfs <- tfl_add_timeframes(
        gtfs,
        rbind(c("tfl_river_offpeak", off),
              c("tfl_river_peak", "00:00:00", off[1]),
              c("tfl_river_peak", off[2], "24:00:00")),
        "tfl_river_peak", bank_holidays)
      columns <- c("payg_peak", "payg_offpeak")
    } else {
      columns <- column
    }
    legs <- data.table::rbindlist(lapply(columns, function(p) {
      x <- data.table::data.table(
        leg_group_id = river, network_id = river,
        from_area_id = od$from, to_area_id = od$to,
        fare_product_id = tfl_river_id(od$zones, p))
      if (is.null(column)) {
        x$from_timeframe_group_id <- sub("payg", "tfl_river", p)
      }
      x
    }))
    rules <- data.table::rbindlist(list(legs, rules), fill = TRUE)

    zones <- fares$zone_fares$zones
    label <- c(payg_peak = "peak", payg_offpeak = "off-peak",
               online = "online ticket", ticket = "ticket")
    boats <- data.table::rbindlist(lapply(riders, function(r) {
      data.table::rbindlist(lapply(columns, function(p) {
        data.table::data.table(
          fare_product_id = tfl_river_id(zones, p),
          fare_product_name = paste0("River bus ", zones, ", ", label[[p]]),
          rider = r, amount = tfl_river_price(fares, r, p))
      }))
    }))
    boats <- boats[boats$fare_product_id %in% rules$fare_product_id, ]
    prices <- data.table::rbindlist(list(prices, boats))
    gtfs <- tfl_add_join_rules(gtfs, found, 0, river)
  }
  gtfs$fare_leg_rules <- rbind_fares(gtfs$fare_leg_rules, rules)
  tfl_add_products(gtfs, prices, payment)
}


#' The fare types the TfL functions can use
#'
#' TfL charges the same journey differently by passenger, time and way of
#' paying, and GTFS cannot hold all of that. This lists the choices to make when
#' adding the fares, like [netex_fare_types()] does for bus operators' fares.
#'
#' @return a data frame of `function_name`, `argument`, `value`, whether it
#'   applies to GTFS `v1` and `v2`, and what it `means`
#' @family TfL fares
#' @export
#' @examples
#' tfl_fare_types()
#' @md
tfl_fare_types <- function() {
  bus <- "gtfs_add_tfl_fares"
  rail <- "gtfs_add_tfl_rail_fares"
  river <- "gtfs_add_tfl_river_fares"
  # Fares v2 holds every rider and, without a travel_date, every time
  x <- c(
    bus, "rider", "adult", "v1", "Adult pay as you go",
    bus, "rider", "half_fare", "v1", "50% discount photocards",
    bus, "rider", "free", "v1", "Free travel, including children aged 5-15",
    rail, "payment", "payg", "both", "Oyster or contactless pay as you go",
    rail, "payment", "ticket", "both", "Paper single ticket",
    rail, "rider", "adult", "v1", "Adult",
    rail, "rider", "child", "v1", "11-15 Zip Oyster photocard",
    rail, "rider", "half_fare", "v1", "50% discount photocards",
    rail, "rider", "railcard", "v1",
    "16-25, 26-30, Senior, HM Forces or Veterans Railcard",
    rail, "rider", "disabled_railcard", "v1", "Disabled Persons Railcard",
    rail, "time", "offpeak", "v1", "Off-peak",
    rail, "time", "peak", "v1", "Peak",
    rail, "travel_date", "a date", "both",
    "With travel_time, only the fares at that moment",
    river, "payment", "payg", "both", "Oyster or contactless pay as you go",
    river, "payment", "online", "both", "Ticket from the website or app",
    river, "payment", "ticket", "both", "Ticket bought at the pier",
    river, "rider", "adult", "v1", "Adult",
    river, "rider", "child", "v1", "Aged 5-15",
    river, "time", "offpeak", "v1", "Monday to Friday mornings",
    river, "time", "peak", "v1", "All other times",
    river, "travel_date", "a date", "both",
    "With travel_time, only the fares at that moment")
  x <- matrix(x, ncol = 5, byrow = TRUE)
  data.frame(function_name = x[, 1], argument = x[, 2], value = x[, 3],
             v1 = TRUE, v2 = x[, 4] == "both", means = x[, 5],
             stringsAsFactors = FALSE)
}
