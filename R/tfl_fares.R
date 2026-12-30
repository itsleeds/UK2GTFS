# Add Transport for London bus and tram fares to a GTFS object.
#
# TfL publishes no fares feed: there is nothing to import, and the prices are
# set by Mayoral Decision. They are also simple enough to write down. Every TfL
# bus and tram charges one flat fare, and the Hopper fare makes further bus and
# tram journeys free for an hour. So the price, the Hopper rules and the list
# of operators are presets in this file, all of which the caller can replace.
#
#   GTFS v1                               GTFS v2
#   -------                               -------
#   fare_attributes   <- adult fare       fare_products + rider_categories
#   fare_rules        <- priced routes    networks + route_networks
#   transfers +       <- Hopper           fare_transfer_rules
#    transfer_duration


#' Transport for London bus and tram fare settings
#'
#' Preset prices and Hopper fare rules for TfL buses and trams, for use with
#' [gtfs_add_tfl_fares()]. Every value can be changed.
#'
#' @details The presets are the pay as you go fares from 1 November 2026, as
#'   published at
#'   <https://tfl.gov.uk/how-to-pay/check-travel-costs/bus-and-tram-fares> and
#'   read on 25 December 2026. The package does not check for later changes, so
#'   compare them with that page before relying on them. Immediately before
#'   1 November 2026 the adult fare was GBP 1.75.
#'
#'   The daily and weekly caps (GBP 5.55 and GBP 26.10 for adults) and the Bus
#'   & Tram Pass season tickets are not settings, because neither version of
#'   GTFS fares can express a cap on a day's or a week's spending.
#'
#' @param adult numeric, adult pay as you go single fare in GBP. Default 1.85.
#' @param half_fare numeric, the 50% discounted single fare in GBP, paid by
#'   holders of several photocards including Jobcentre Plus Travel Discount
#'   and 18-25 Care Leaver. Default 0.90. `NULL` leaves this category out.
#' @param free numeric, the fare in GBP for people who travel free, such as
#'   children aged 5-10 and holders of an 11-15 Zip Oyster photocard. Default
#'   0. `NULL` leaves this category out.
#' @param hopper_minutes numeric, how long the Hopper fare lasts, in minutes.
#'   Default 60. `NULL` turns the Hopper fare off, so every bus or tram boarded
#'   is charged.
#' @param hopper_transfers numeric, how many free changes the Hopper fare
#'   allows. Default `Inf`, TfL's rule. GTFS v1 can only express 0, 1, 2 or
#'   unlimited.
#' @param hopper_measure character, what has to happen before the Hopper time
#'   runs out. `"boarding"` (default) is TfL's rule: the last vehicle must be
#'   boarded in time. `"arrival"` is a stricter rule: the last vehicle must
#'   also arrive in time. GTFS Fares v2 only.
#' @return a list of class `tfl_fare_settings`
#' @family TfL fares
#' @export
#' @examples
#' tfl_fare_settings()
#' # test a price rise
#' tfl_fare_settings(adult = 1.95, half_fare = 0.95)
#' # allow 10 minutes for buses running late
#' tfl_fare_settings(hopper_minutes = 50)
#' # no Hopper fare
#' tfl_fare_settings(hopper_minutes = NULL)
#' @md
tfl_fare_settings <- function(adult = 1.85,
                              half_fare = 0.90,
                              free = 0,
                              hopper_minutes = 60,
                              hopper_transfers = Inf,
                              hopper_measure = c("boarding", "arrival")) {
  checkmate::assert_number(adult, lower = 0, finite = TRUE)
  checkmate::assert_number(half_fare, lower = 0, finite = TRUE, null.ok = TRUE)
  checkmate::assert_number(free, lower = 0, finite = TRUE, null.ok = TRUE)
  checkmate::assert_number(hopper_minutes, lower = 1, finite = TRUE,
                           null.ok = TRUE)
  checkmate::assert_number(hopper_transfers, lower = 1)
  if (is.finite(hopper_transfers)) checkmate::assert_count(hopper_transfers)
  hopper_measure <- match.arg(hopper_measure)
  structure(list(adult = adult, half_fare = half_fare, free = free,
                 hopper_minutes = hopper_minutes,
                 hopper_transfers = hopper_transfers,
                 hopper_measure = hopper_measure),
            class = "tfl_fare_settings")
}


#' Operators of Transport for London buses and trams
#'
#' The operators whose routes [tfl_fare_routes()] considers for the TfL bus
#' and tram fare. Edit the table and pass it back to change them.
#'
#' @details TfL's buses are run by contractors, so no single operator code
#'   marks a TfL service. `code` is the operator's National Operator Code, or
#'   the short code in TfL's own TransXChange files, which is what the TNDS
#'   London file holds and [transxchange2gtfs()] keeps as the `agency_id`. TfL's
#'   files only cover an operator's TfL work, so an operator can be `"all"`
#'   under its short code and `"listed"` under its National Operator Code.
#'   `routes` says which of an operator's routes count:
#'
#'   * `"all"`: the operator's London business is TfL work, so every tram
#'     route it runs is included, and every bus route with a stop in Greater
#'     London.
#'   * `"listed"`: the operator also runs its own buses at its own fares. Only
#'     routes numbered in [tfl_bus_routes], with enough of their stops in
#'     Greater London, are included.
#'
#' @return a data frame of `code`, `operator` and `routes`
#' @family TfL fares
#' @export
#' @examples
#' tfl_operators()
#' @md
tfl_operators <- function() {
  # National Operator Codes, then the codes in TfL's own files. Every code in
  # the October 2026 TNDS London file is here except those of services that do
  # not charge the TfL fare: hotel and airport buses, rail replacement, the
  # Underground, the DLR, the cable car and boats.
  x <- c(
    "ABLO", "Transport UK London Bus", "all",
    "ALNO", "Arriva London North", "all",
    "ALSO", "Arriva London South", "all",
    "ARVA", "Arriva London North", "all",
    "AVLO", "Arriva London", "all",
    "DLBU", "Docklands Buses", "all",
    "ELBG", "Stagecoach London", "all",
    "GAHL", "Go-Ahead London", "all",
    "LIBC", "Lea Interchange Bus Company", "all",
    "LOTR", "London Transit", "all",
    "LSOV", "London Sovereign", "all",
    "LUTD", "London United", "all",
    "MTLN", "Metroline", "all",
    "QULN", "Quality Line", "all",
    "TRAM", "London Trams", "all",
    "FALC", "Falcon Coaches", "listed",
    "GOCH", "Go-Coach Hire", "listed",
    "METR", "Metrobus", "listed",
    "SULV", "Sullivan Buses", "listed",
    "UNIB", "Uno", "listed",
    "BE",   "Blue Triangle", "all",
    "CC",   "First Capital East", "all",
    "CX",   "Transport UK London Bus", "all",
    "DC",   "Docklands Buses", "all",
    "EB",   "Quality Line", "all",
    "FB",   "Falcon Coaches", "all",
    "IF",   "East London Bus & Coach Company", "all",
    "LC",   "London Central", "all",
    "LG",   "London General", "all",
    "LI",   "Lea Interchange Bus Company", "all",
    "LO",   "London Transit", "all",
    "LU",   "London United", "all",
    "ME",   "Metrobus", "all",
    "ML",   "Metroline Travel", "all",
    "MN",   "Arriva London North", "all",
    "MT",   "Metroline West", "all",
    "SK",   "South East London & Kent Bus Company", "all",
    "SL",   "Arriva London South", "all",
    "SN",   "Sullivan Buses", "all",
    "SV",   "London Sovereign", "all",
    "TCL",  "London Trams", "all",
    "TE",   "Transport UK London Bus", "all",
    "UN",   "Uno", "all")
  x <- matrix(x, ncol = 3, byrow = TRUE)
  data.frame(code = x[, 1], operator = x[, 2], routes = x[, 3],
             stringsAsFactors = FALSE)
}


#' Find the routes that charge the TfL bus and tram fare
#'
#' London's timetable data mixes TfL buses with other services that do not
#' charge the TfL fare: coaches, buses crossing the boundary, the Underground,
#' the Docklands Light Railway, river buses and rail replacement buses. This
#' reports, for every route, whether [gtfs_add_tfl_fares()] would price it and
#' why.
#'
#' @details A route is priced when it is a bus or tram, its operator is in
#'   `operators` and it serves London. For operators marked `"all"`, one stop in
#'   Greater London is enough for a bus, and trams are not checked because
#'   their stops carry national codes. For operators marked `"listed"`, the
#'   route's number must be in `route_list` and at least `min_london_share` of
#'   its stops must be in Greater London (their ATCO code starts with 490). The
#'   share matters because numbers are reused: Metrobus and TfL run different
#'   routes called 411. Rail replacement buses, numbered like `DL-3`, are left
#'   out.
#'
#'   The operator is read from `agency_noc` where the feed has one, as the Bus
#'   Open Data Service's GTFS does, and otherwise from `agency_id`, which is
#'   where [transxchange2gtfs()] puts it.
#'
#' @param gtfs a GTFS object (named list), for example from
#'   [transxchange2gtfs()].
#' @param operators data frame, see [tfl_operators()].
#' @param route_list character, TfL route numbers, used for operators marked
#'   `"listed"`. Default [tfl_bus_routes].
#' @param min_london_share numeric from 0 to 1, see Details. Default 0.45.
#' @param include,exclude character, optional `route_id`s to price, or not to
#'   price, whatever the rules say.
#' @return a data.table with one row per route: `route_id`,
#'   `route_short_name`, `route_type`, `operator`, `london_share`, `tfl_fare`
#'   (logical) and `reason`. `london_share` is only calculated for
#'   buses of the operators in `operators`.
#' @family TfL fares
#' @export
#' @md
tfl_fare_routes <- function(gtfs,
                            operators = tfl_operators(),
                            route_list = NULL,
                            min_london_share = 0.45,
                            include = NULL,
                            exclude = NULL) {
  checkmate::assert_data_frame(operators)
  checkmate::assert_names(names(operators), must.include = c("code", "routes"))
  checkmate::assert_subset(operators$routes, c("all", "listed"))
  checkmate::assert_number(min_london_share, lower = 0, upper = 1)
  if (is.null(route_list)) route_list <- UK2GTFS::tfl_bus_routes$route

  routes <- gtfs$routes
  out <- data.table::data.table(
    route_id = as.character(routes$route_id),
    route_short_name = as.character(routes$route_short_name),
    route_type = as.integer(as.character(routes$route_type)),
    operator = tfl_operator_code(gtfs),
    london_share = NA_real_)

  unknown <- setdiff(as.character(c(include, exclude)), out$route_id)
  if (length(unknown) > 0) {
    stop("route_id not in this GTFS: ", paste(unknown, collapse = ", "))
  }
  both <- intersect(as.character(include), as.character(exclude))
  if (length(both) > 0) {
    stop("route_id in both include and exclude: ", paste(both, collapse = ", "))
  }

  # 0 and 3 are the basic types; 700-799 and 900-999 are the extended bus and
  # tram types. Coaches are 200 and so are left out.
  street <- out$route_type %in% c(0L, 3L, 700:799, 900:999)
  rule <- operators$routes[match(toupper(out$operator),
                                 toupper(operators$code))]
  listed <- toupper(out$route_short_name) %in% toupper(route_list)

  tram <- out$route_type %in% c(0L, 900:999)
  check <- which(street & !tram & !is.na(rule))
  if (length(check) > 0) {
    out$london_share[check] <- tfl_london_share(gtfs, out$route_id[check])
  }
  share <- ifelse(is.na(out$london_share), 0, out$london_share)
  in_london <- ifelse(rule %in% "listed", share >= min_london_share,
                      tram | share > 0)

  reason <- rep("TfL operator", nrow(out))
  reason[rule %in% "listed"] <- "TfL route number, in London"
  reason[!in_london] <- "too few stops in London"
  reason[rule %in% "listed" & !listed] <- "not a TfL route number"
  reason[is.na(rule)] <- "not a TfL operator"
  # A few rail replacement buses are filed under the bus company running them,
  # e.g. DL-3 under Metroline. TfL numbers no ordinary route this way.
  replacement <- grepl("^[A-Z]{2}-[0-9]+$", out$route_short_name)
  reason[!is.na(rule) & replacement] <- "rail replacement"
  reason[!street] <- "not a bus or tram"
  priced <- reason %in% c("TfL operator", "TfL route number, in London")

  inc <- out$route_id %in% as.character(include)
  exc <- out$route_id %in% as.character(exclude)
  reason[inc] <- "included by request"
  reason[exc] <- "excluded by request"
  priced <- (priced | inc) & !exc

  out$tfl_fare <- priced
  out$reason <- reason
  out[]
}


#' Operator code of each route, from agency_noc or agency_id
#' @param gtfs GTFS object
#' @return character vector, one per row of routes
#' @noRd
tfl_operator_code <- function(gtfs) {
  id <- as.character(gtfs$routes$agency_id)
  noc <- gtfs$agency[["agency_noc"]]
  if (is.null(noc)) return(id)
  noc <- as.character(noc)[match(id, as.character(gtfs$agency$agency_id))]
  ifelse(is.na(noc) | noc == "", id, noc)
}


#' Share of each route's stops that are in Greater London
#' @param gtfs GTFS object
#' @param route_ids character
#' @return numeric vector, NA for a route with no stops
#' @noRd
tfl_london_share <- function(gtfs, route_ids) {
  sel <- as.character(gtfs$trips$route_id) %in% route_ids
  trips <- data.table::data.table(
    route = as.character(gtfs$trips$route_id)[sel],
    trip_id = gtfs$trips$trip_id[sel])
  sel <- gtfs$stop_times$trip_id %in% trips$trip_id
  calls <- unique(data.table::data.table(
    route = trips$route[match(gtfs$stop_times$trip_id[sel], trips$trip_id)],
    stop_id = as.character(gtfs$stop_times$stop_id)[sel]))
  share <- tapply(startsWith(calls$stop_id, "490"), calls$route, mean)
  as.numeric(share[route_ids])
}


#' Add Transport for London bus and tram fares to a GTFS object
#'
#' Prices the TfL bus and tram routes in a GTFS object, including the Hopper
#' fare, as original GTFS fares (v1), GTFS Fares v2 or both. Use it on the
#' output of [transxchange2gtfs()] for the London file (`L.zip`) of the
#' Traveline National Dataset.
#'
#' @details
#' **What is priced**
#'
#' TfL buses and trams only. For the Underground and Docklands Light Railway,
#' use [gtfs_add_tfl_rail_fares()] as well, and for river buses, the cable car
#' and the Woolwich Ferry use [gtfs_add_tfl_river_fares()]. Coaches and other
#' operators' buses charge different fares and are left without one, which GTFS
#' defines as an unknown fare, not a free one. See [tfl_fare_routes()] for how
#' routes are chosen and how to change the choice.
#'
#' **How the Hopper fare is modelled**
#'
#' One fare buys unlimited bus and tram journeys within an hour of first
#' touching in. In GTFS v1 this is one fare with `transfers` and
#' `transfer_duration`. In Fares v2 it is a free transfer in
#' `fare_transfer_rules` with a `duration_limit`. These simplifications apply:
#'
#' * *Times are timetabled, not actual.* A journey planner decides whether a
#'   change is in time from the scheduled departures. Someone who touches in
#'   for a late bus may still be, or no longer be, within the hour. Changes
#'   close to the limit are the uncertain ones; try a shorter or longer
#'   `hopper_minutes` to see how much they matter.
#' * *The clock starts when the first vehicle leaves its stop*, standing in
#'   for touching in. In Fares v2 it stops when the last vehicle leaves, or
#'   when it arrives with `hopper_measure = "arrival"`. GTFS v1 does not define
#'   this, so it is up to the journey planner.
#' * *Going by Tube or train between two buses.* TfL still allows the Hopper
#'   fare. Fares v2 transfer rules only join consecutive legs, so the second
#'   bus is charged again. In v1 it depends on the journey planner.
#' * *Payment.* It assumes the same card or device is used throughout and has
#'   enough credit.
#' * *Caps and season tickets are not modelled*, so several journeys in one
#'   day can add up to more than TfL would charge.
#'
#' **Differences between the versions**
#'
#' GTFS v1 has no passenger types, so it carries the one price chosen by
#' `rider`. Fares v2 carries them all, with adult as the default.
#'
#' GTFS v1 also needs an agency for each fare when the feed has several, but
#' the Hopper fare works across operators, so the fare cannot belong to any one
#' of them. By default a "Transport for London" agency is added to own it. A
#' journey planner that only applies a fare to its own agency's routes would
#' then find no fare; for those, set `fare_agency = NA` to leave the agency
#' blank, which a strict GTFS validator will report.
#'
#' Calling the function again replaces the TfL fares it added before.
#'
#' @param gtfs a GTFS object (named list).
#' @param fares_version numeric, `1` for `fare_attributes` and `fare_rules`,
#'   `2` for GTFS Fares v2, or `c(1, 2)` for both. Default `1`.
#' @param fares fare settings from [tfl_fare_settings()].
#' @param rider character, whose fare to use in GTFS v1: `"adult"` (default),
#'   `"half_fare"` or `"free"`.
#' @param fare_agency character, the `agency_id` that owns the GTFS v1 fare,
#'   added to `agency` if it is not there. Default `"TFL"`. See Details for
#'   `NA`.
#' @param silent logical, if `FALSE` (default) a message says how many routes
#'   were priced and how many were not.
#' @param ... passed to [tfl_fare_routes()] to change which routes are priced.
#' @return the GTFS object with fare tables added. The table from
#'   [tfl_fare_routes()] is attached as the attribute `"tfl_fare_routes"`.
#' @family TfL fares
#' @export
#' @examples
#' \dontrun{
#' gtfs <- transxchange2gtfs("L.zip", ncores = 2)
#' gtfs_v1 <- gtfs_add_tfl_fares(gtfs, fares_version = 1)
#' gtfs_v2 <- gtfs_add_tfl_fares(gtfs, fares_version = 2)
#'
#' # different prices and a shorter Hopper period
#' gtfs_v2 <- gtfs_add_tfl_fares(
#'   gtfs, fares_version = 2,
#'   fares = tfl_fare_settings(adult = 1.95, hopper_minutes = 50))
#'
#' # which routes were not priced, and why
#' routes <- attr(gtfs_v2, "tfl_fare_routes")
#' routes[!routes$tfl_fare, ]
#' }
#' @md
gtfs_add_tfl_fares <- function(gtfs,
                               fares_version = 1,
                               fares = tfl_fare_settings(),
                               rider = c("adult", "half_fare", "free"),
                               fare_agency = "TFL",
                               silent = FALSE,
                               ...) {
  checkmate::assert_subset(fares_version, c(1, 2), empty.ok = FALSE)
  checkmate::assert_class(fares, "tfl_fare_settings")
  checkmate::assert_string(fare_agency, na.ok = TRUE, min.chars = 1)
  rider <- match.arg(rider)

  chosen <- tfl_fare_routes(gtfs, ...)
  ids <- chosen$route_id[chosen$tfl_fare]
  if (length(ids) == 0) {
    warning("No TfL bus or tram routes found; GTFS unchanged. ",
            "See tfl_fare_routes().")
    return(gtfs)
  }

  if (1 %in% fares_version) {
    gtfs <- gtfs_add_tfl_fares_v1(gtfs, ids, fares, rider, fare_agency)
  }
  if (2 %in% fares_version) {
    gtfs <- gtfs_add_tfl_fares_v2(gtfs, ids, fares)
  }

  if (!silent) {
    left <- table(chosen$reason[!chosen$tfl_fare])
    message("Added the TfL bus and tram fare to ", length(ids), " of ",
            nrow(chosen), " routes",
            if (length(left) > 0) {
              paste0("; not priced: ",
                     paste0(left, " ", names(left), collapse = ", "))
            })
  }
  attr(gtfs, "tfl_fare_routes") <- chosen
  gtfs
}


#' Drop the rows of a GTFS table that match, and the table if none are left
#' @param x table or NULL
#' @param col column to match
#' @param values values to drop
#' @noRd
tfl_drop_rows <- function(x, col, values) {
  if (is.null(x) || !col %in% names(x)) return(x)
  x <- data.table::as.data.table(x)
  x <- x[!as.character(x[[col]]) %in% values, ]
  if (nrow(x) == 0) NULL else x
}


#' Stop if another fare source already prices any of these routes
#' @param taken route_ids that already have a fare
#' @param ids route_ids about to be priced
#' @noRd
tfl_check_unpriced <- function(taken, ids) {
  clash <- intersect(ids, as.character(taken))
  if (length(clash) > 0) {
    stop(length(clash), " TfL route(s) already have fares from another source,",
         " e.g. route_id ", clash[1], ". Add the TfL fares first, or leave ",
         "these routes out with `exclude`.", call. = FALSE)
  }
}


#' Add TfL fares as GTFS v1 tables
#' @param gtfs GTFS object
#' @param ids route_ids to price
#' @param fares tfl_fare_settings
#' @param rider which price to use
#' @param fare_agency agency_id or NA
#' @noRd
gtfs_add_tfl_fares_v1 <- function(gtfs, ids, fares, rider, fare_agency) {
  fare_id <- "tfl_bus_tram"
  price <- fares[[rider]]
  if (is.null(price)) {
    stop("The fare settings have no price for rider \"", rider, "\"")
  }

  hopper <- !is.null(fares$hopper_minutes)
  transfers <- if (!hopper) 0L else fares$hopper_transfers
  if (is.finite(transfers) && transfers > 2) {
    warning("GTFS v1 cannot limit a fare to ", transfers, " transfers; ",
            "using unlimited transfers within the Hopper period.")
    transfers <- Inf
  }
  # an empty value means unlimited
  transfers <- if (is.finite(transfers)) as.integer(transfers) else NA_integer_

  # [[<- NULL removes a table, so that a re-run starts clean
  gtfs[["fare_attributes"]] <- tfl_drop_rows(gtfs$fare_attributes, "fare_id",
                                             fare_id)
  gtfs[["fare_rules"]] <- tfl_drop_rows(gtfs$fare_rules, "fare_id", fare_id)
  tfl_check_unpriced(gtfs$fare_rules$route_id, ids)

  gtfs <- tfl_add_agency(gtfs, fare_agency)
  gtfs$fare_attributes <- rbind_fares(
    gtfs$fare_attributes,
    data.table::data.table(
      fare_id = fare_id,
      price = price,
      currency_type = "GBP",
      payment_method = 0L,  # paid by touching in on board
      transfers = transfers,
      agency_id = fare_agency,
      transfer_duration = if (hopper) {
        as.integer(round(fares$hopper_minutes * 60))
      } else {
        NA_integer_
      }))
  gtfs$fare_rules <- rbind_fares(
    gtfs$fare_rules,
    data.table::data.table(fare_id = fare_id, route_id = ids))
  gtfs
}


#' Add TfL fares as GTFS Fares v2 tables
#' @param gtfs GTFS object
#' @param ids route_ids to price
#' @param fares tfl_fare_settings
#' @noRd
gtfs_add_tfl_fares_v2 <- function(gtfs, ids, fares) {
  network <- "tfl_bus_tram"
  product <- "tfl_bus_tram_single"

  gtfs <- tfl_drop_route_network_id(gtfs)

  gtfs[["route_networks"]] <- tfl_drop_rows(gtfs$route_networks, "network_id",
                                            network)
  gtfs[["fare_leg_rules"]] <- tfl_drop_rows(gtfs$fare_leg_rules, "network_id",
                                            network)
  gtfs[["fare_products"]] <- tfl_drop_rows(gtfs$fare_products,
                                           "fare_product_id", product)
  gtfs[["fare_transfer_rules"]] <- tfl_drop_rows(
    gtfs$fare_transfer_rules, "from_leg_group_id", network)
  # GTFS allows a route in only one network
  tfl_check_unpriced(gtfs$route_networks$route_id, ids)

  gtfs$networks <- tfl_add_new(gtfs$networks, data.table::data.table(
    network_id = network, network_name = "TfL buses and trams"), "network_id")
  gtfs$route_networks <- rbind_fares(
    gtfs$route_networks,
    data.table::data.table(network_id = network, route_id = ids))

  # 11-15 year olds are a category of their own because they pay on the Tube
  prices <- data.table::data.table(
    rider = c("adult", "child", "half_fare", "free", "railcard",
              "disabled_railcard"),
    # railcards give no discount on buses
    price = c("adult", "free", "half_fare", "free", "adult", "adult"))
  prices <- prices[!vapply(fares[prices$price], is.null, NA), ]
  gtfs <- tfl_add_products(gtfs, data.table::data.table(
    fare_product_id = product,
    fare_product_name = "TfL bus and tram pay as you go",
    rider = prices$rider,
    amount = as.numeric(unlist(fares[prices$price]))))

  gtfs$fare_leg_rules <- rbind_fares(
    gtfs$fare_leg_rules,
    data.table::data.table(
      leg_group_id = network,
      network_id = network,
      from_area_id = NA_character_,
      to_area_id = NA_character_,
      fare_product_id = product))

  if (!is.null(fares$hopper_minutes)) {
    # 1: first departure to last departure, 0: first departure to last arrival
    limit_type <- if (fares$hopper_measure == "boarding") 1L else 0L
    gtfs$fare_transfer_rules <- rbind_fares(
      gtfs$fare_transfer_rules,
      data.table::data.table(
        from_leg_group_id = network,
        to_leg_group_id = network,
        transfer_count = if (is.finite(fares$hopper_transfers)) {
          as.integer(fares$hopper_transfers)
        } else {
          -1L  # unlimited
        },
        duration_limit = as.integer(round(fares$hopper_minutes * 60)),
        duration_limit_type = limit_type,
        # 0: pay for the first leg plus the transfer, and with no
        # fare_product_id the transfer is free
        fare_transfer_type = 0L,
        fare_product_id = NA_character_))
  }
  gtfs
}


#' Add rows whose id is not already in a table
#' @param existing table or NULL
#' @param new rows to add
#' @param key id column
#' @noRd
tfl_add_new <- function(existing, new, key) {
  new <- new[!new[[key]] %in% as.character(existing[[key]]), ]
  if (nrow(new) == 0) return(existing)
  rbind_fares(existing, new)
}


#' Add Transport for London as an agency, to own GTFS v1 fares
#' @param gtfs GTFS object
#' @param fare_agency agency_id or NA
#' @noRd
tfl_add_agency <- function(gtfs, fare_agency) {
  if (is.na(fare_agency) ||
        fare_agency %in% as.character(gtfs$agency$agency_id)) {
    return(gtfs)
  }
  gtfs$agency <- data.table::rbindlist(list(
    data.table::as.data.table(gtfs$agency),
    data.table::data.table(
      agency_id = fare_agency,
      agency_name = "Transport for London",
      agency_url = "https://tfl.gov.uk",
      agency_timezone = "Europe/London",
      agency_lang = "en")), fill = TRUE)
  gtfs
}


#' Remove an empty routes.network_id, which GTFS forbids alongside networks
#' @param gtfs GTFS object
#' @noRd
tfl_drop_route_network_id <- function(gtfs) {
  if (!"network_id" %in% names(gtfs$routes)) return(gtfs)
  old <- as.character(gtfs$routes$network_id)
  if (any(!is.na(old) & old != "")) {
    stop("routes already has network_id values. GTFS does not allow these ",
         "together with the networks table; remove the column first.",
         call. = FALSE)
  }
  gtfs$routes <- data.table::as.data.table(gtfs$routes)[
    , setdiff(names(gtfs$routes), "network_id"), with = FALSE]
  gtfs
}


#' Passenger types of the TfL fares
#' @return data.table of rider (as in the functions' arguments),
#'   rider_category_id and rider_category_name
#' @noRd
tfl_riders <- function() {
  data.table::data.table(
    rider = c("adult", "child", "half_fare", "free", "railcard",
              "disabled_railcard"),
    rider_category_id = c("adult", "tfl_child", "tfl_half_fare", "tfl_free",
                          "tfl_railcard", "tfl_disabled_railcard"),
    rider_category_name = c(
      "Adult",
      "TfL child (11-15 Zip Oyster photocard)",
      "TfL 50% discount (e.g. Jobcentre Plus or 18-25 Care Leaver)",
      "TfL free travel (e.g. 5-10 Zip Oyster photocard)",
      "Railcard on Oyster (16-25, 26-30, Senior, HM Forces or Veterans)",
      "Disabled Persons Railcard on Oyster"))
}


#' Add Fares v2 products, with the passenger types and payment methods they use
#'
#' Shared by the bus and tram fares and the Tube and DLR fares, so that both
#' use the same passenger types.
#' @param gtfs GTFS object
#' @param prices data.table of fare_product_id, fare_product_name, rider
#'   (see tfl_riders()) and amount
#' @param payment "payg", or "ticket" or "online" for one kind of ticket
#' @noRd
tfl_add_products <- function(gtfs, prices, payment = "payg") {
  categories <- tfl_riders()
  if (payment == "payg") {
    # Discounted and free travel need a photocard or a railcard loaded on an
    # Oyster card, so only adults can use a contactless bank card
    adult <- prices[prices$rider == "adult", ]
    sold <- data.table::rbindlist(list(
      data.table::data.table(prices, fare_media_id = "oyster"),
      data.table::data.table(adult, fare_media_id = "contactless")))
  } else {
    sold <- data.table::data.table(
      prices, fare_media_id = if (payment == "online") "tfl_app" else
        "tfl_ticket")
  }
  media <- data.table::data.table(
    fare_media_id = c("oyster", "contactless", "tfl_ticket", "tfl_app"),
    fare_media_name = c("Oyster card", "Contactless card or device",
                        "Paper ticket", "Online or app ticket"),
    fare_media_type = c(2L, 3L, 1L, 4L))
  gtfs$fare_media <- tfl_add_new(
    gtfs$fare_media, media[media$fare_media_id %in% sold$fare_media_id, ],
    "fare_media_id")
  gtfs$fare_products <- rbind_fares(
    gtfs$fare_products,
    data.table::data.table(
      fare_product_id = sold$fare_product_id,
      fare_product_name = sold$fare_product_name,
      rider_category_id = categories$rider_category_id[
        match(sold$rider, categories$rider)],
      fare_media_id = sold$fare_media_id,
      # GTFS wants every decimal place of the currency, i.e. 0.90 not 0.9
      amount = sprintf("%.2f", sold$amount),
      currency = "GBP"))

  # keep the TfL categories that a product still uses, and no others
  gtfs[["rider_categories"]] <- tfl_drop_rows(
    gtfs$rider_categories, "rider_category_id",
    setdiff(categories$rider_category_id, "adult"))
  categories <- categories[categories$rider_category_id %in%
                             gtfs$fare_products$rider_category_id,
                           c("rider_category_id", "rider_category_name")]
  # a feed may only have one default category, so keep any it already has
  has_default <- any(gtfs$rider_categories$is_default_fare_category %in% 1)
  categories$is_default_fare_category <- as.integer(
    categories$rider_category_id == "adult" & !has_default)
  gtfs$rider_categories <- tfl_add_new(gtfs$rider_categories, categories,
                                       "rider_category_id")
  gtfs
}
