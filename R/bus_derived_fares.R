#' Work out missing adult fares from a discounted fare
#'
#' An optional step for an operator that publishes a discounted single, such as a
#' half-price one for job seekers, for more stops than its adult single. Adds the
#' discounted fare multiplied by `factor` as an adult single, only between stops
#' that have no fare yet, on the routes of the operators in `netex_list`.
#'
#' @details
#' **These are not published adult fares.** Use this only where you know the
#' discount. To leave them out, do not call the function: no other function does.
#' Their ids contain `adult_single_derived`, and their names in GTFS Fares v2 say
#' that they are worked out, so they can be told from published fares and from
#' the estimates of [gtfs_estimate_fares()]. Use it after [gtfs_add_fares()] and
#' before [gtfs_add_flat_fares()], [gtfs_estimate_fares()] and
#' [gtfs_cap_fares()].
#'
#' **Stagecoach East Scotland** is what it was written for. Its adult fares of
#' October 2026 cover only part of some lines, such as the X59, while its file of
#' December 2026 has whole lines but few adult singles. Twice the job seeker
#' single of December was the same as the adult single of October for 99.8% of the
#' 318,667 stop pairs that have both, and within the October files it was the same
#' for all of them. No published rule was found that says the discount is always
#' half, and other Stagecoach companies were not checked. The file is on
#' <https://www.stagecoachbus.com/open-data>. Choose the fares by `product_id`, as
#' in the example, because `user_type` is `"adult"` for job seekers too and the
#' school services in Fife have another product with the same name.
#'
#' Fares that start after `travel_date` are used if there are no others, with a
#' message, as the December ones are for a timetable of October.
#'
#' @param gtfs a GTFS object (named list) with the published fares added.
#' @param netex_list list of parsed NeTEx fare objects, from
#'   [netex_read_fares_multiple()], with only the discounted single, see
#'   [netex_fare_types()] and the example.
#' @param factor numeric, what to multiply the prices by. Default 2, for a
#'   half-price fare.
#' @param fares_version numeric, `1` for `fare_attributes` and `fare_rules`,
#'   `2` for GTFS Fares v2, or `c(1, 2)` for both. Default `1`.
#' @param travel_date,near_m see [gtfs_add_fares()].
#' @param silent logical, if `FALSE` (default) a message says how many routes
#'   were given these fares.
#' @return the GTFS object with fares added. The attribute
#'   `"derived_fare_routes"` is a data.table of the routes that were given some:
#'   `fares_version` and `route_id`.
#' @family bus fares without NeTEx
#' @export
#' @examples
#' \dontrun{
#' december <- netex_read_fares_multiple(netex_unzip("stagecoach_east.zip"))
#' types <- netex_fare_types(december)
#' half <- december[types$idx[types$product_id %in% "trip@BusforJobs_Single"]]
#' gtfs <- gtfs_add_derived_fares(gtfs, half, factor = 2)
#' }
#' @md
gtfs_add_derived_fares <- function(gtfs,
                                   netex_list,
                                   factor = 2,
                                   fares_version = 1,
                                   travel_date = Sys.Date(),
                                   near_m = 0,
                                   silent = FALSE) {
  checkmate::assert_list(netex_list, min.len = 1)
  checkmate::assert_number(factor, lower = 0.01, finite = TRUE)
  checkmate::assert_subset(fares_version, c(1, 2), empty.ok = FALSE)
  travel_date <- fares_one_date(travel_date)
  type <- vapply(netex_list, function(x) as.character(x$meta$trip_type)[1], "")
  if (!all(tolower(type) %in% "single")) {
    stop("netex_list must have only single fares, see netex_fare_types()",
         call. = FALSE)
  }

  # the newest of each, while the products still have their own names
  netex_list <- netex_latest_fares(netex_list, travel_date)
  from <- as.Date(substr(vapply(
    netex_list, function(x) as.character(x$meta$valid_from)[1], ""), 1, 10))
  later <- !is.na(from) & from > travel_date
  if (any(later) && !silent) {
    message(sum(later), " of ", length(later), " fares files start after ",
            travel_date, ", the first on ", min(from[later]),
            ", but are used anyway")
  }
  scaled <- lapply(netex_list, function(x) {
    x$meta <- data.table::copy(x$meta)
    x$meta$user_type <- "adult"
    x$meta$user_name <- "Adult"
    # part of the ids
    x$meta$trip_type <- "single_derived"
    x$fares <- data.table::copy(x$fares)
    x$fares$amount <- round(x$fares$amount * factor, 2)
    x
  })
  add <- function(g, v) {
    # its warnings are about routes that these files are not meant to cover
    suppressWarnings(suppressMessages(gtfs_add_fares(
      g, scaled, fares_version = v, latest = FALSE, near_m = near_m)))
  }

  # a fares file can match another operator's route with the same line and
  # stops, but nothing shows that it has the same discount
  noc <- unique(unlist(lapply(netex_list, function(x) {
    c(x$meta$operator_noc, x$lines$operator_noc)
  })))
  own <- as.character(gtfs$routes$route_id)[tfl_operator_code(gtfs) %in% noc]
  report <- list()
  for (v in sort(unique(fares_version))) {
    out <- if (v == 1) {
      # derived fares from an earlier call count as fares that are there already,
      # so give them another id for now
      now <- "_adult_single_derived_"
      old <- "_adult_single_derived-before_"
      out <- derived_fares_v1(gtfs, add(derived_rename_v1(gtfs, now, old), 1),
                              own)
      out$gtfs <- derived_rename_v1(out$gtfs, old, now)
      out
    } else {
      derived_fares_v2(gtfs, add(fares_strip_v2(gtfs), 2), own)
    }
    gtfs <- out$gtfs
    report[[as.character(v)]] <- data.table::data.table(
      fares_version = rep(v, length(out$route_id)), route_id = out$route_id)
    if (!silent) {
      message("GTFS v", v, ": added fares worked out from a discounted fare to ",
              length(out$route_id), " routes")
    }
  }
  report <- data.table::rbindlist(report)
  if (nrow(report) == 0) {
    warning("No stop pairs to give a derived fare to.", call. = FALSE)
  }
  attr(gtfs, "derived_fare_routes") <- report
  gtfs
}


#' Change part of the ids of GTFS v1 fares
#' @noRd
derived_rename_v1 <- function(gtfs, from, to) {
  for (x in intersect(c("fare_attributes", "fare_rules"), names(gtfs))) {
    gtfs[[x]] <- data.table::copy(gtfs[[x]])
    gtfs[[x]]$fare_id <- sub(from, to, gtfs[[x]]$fare_id, fixed = TRUE)
  }
  # two rows for one fare if it was both there and added
  if (!is.null(gtfs$fare_attributes)) {
    gtfs$fare_attributes <-
      gtfs$fare_attributes[!duplicated(gtfs$fare_attributes$fare_id), ]
  }
  gtfs
}


#' A GTFS object without its Fares v2 tables
#' @noRd
fares_strip_v2 <- function(gtfs) {
  gtfs[setdiff(names(gtfs), c("areas", "stop_areas", "networks",
                              "route_networks", "rider_categories",
                              "fare_media", "fare_products",
                              "fare_leg_rules"))]
}


#' Keep derived GTFS v1 fares only where there is no other fare
#' @param gtfs GTFS object
#' @param new the same with the derived fares added
#' @param own route_ids that may be given derived fares
#' @return list of gtfs, and route_id of the routes that keep some
#' @noRd
derived_fares_v1 <- function(gtfs, new, own) {
  r <- data.table::as.data.table(new$fare_rules)
  derived <- grepl("_adult_single_derived_", r$fare_id, fixed = TRUE)
  if (!any(derived)) return(list(gtfs = gtfs, route_id = character()))
  key <- paste(r$route_id, r$origin_id, r$destination_id, sep = "\r")
  whole <- is.na(fares_blank_na(r$origin_id)) |
    is.na(fares_blank_na(r$destination_id))
  price <- new$fare_attributes$price[match(r$fare_id,
                                           new$fare_attributes$fare_id)]
  calls <- fares_route_stops(new, intersect(own, r$route_id[derived]))
  calls$zone <- new$stops$zone_id[match(calls$stop_id,
                                        as.character(new$stops$stop_id))]
  # a discounted fare for the whole route is not used: it could not be limited
  # to the pairs without a fare
  ok <- derived & !whole & !key %in% key[!derived] &
    key %in% distance_served_pairs(new, calls) &
    !r$route_id %in% r$route_id[!derived & whole]
  # the cheapest, if there are several
  at <- which(ok)[order(price[ok])]
  at <- at[!duplicated(key[at])]
  if (length(at) == 0) return(list(gtfs = gtfs, route_id = character()))
  new$fare_rules <- r[sort(c(which(!derived), at)), ]
  fa <- new$fare_attributes
  mine <- grepl("_adult_single_derived_", fa$fare_id, fixed = TRUE)
  fa$transfers[mine] <- 0L
  new$fare_attributes <- fa[!mine | fa$fare_id %in% r$fare_id[at], ]
  list(gtfs = new, route_id = unique(as.character(r$route_id[at])))
}


#' Add derived GTFS Fares v2 fares where there is no other fare
#' @param gtfs GTFS object
#' @param new GTFS object with the derived fares and no others
#' @param own route_ids that may be given derived fares
#' @return list of gtfs, and route_id of the routes that get some
#' @noRd
derived_fares_v2 <- function(gtfs, new, own) {
  none <- list(gtfs = gtfs, route_id = character())
  priced <- fares_priced_routes(gtfs, 2)
  routes <- intersect(distance_gap_routes(new, 2),
                      c(distance_gap_routes(gtfs, 2),
                        setdiff(as.character(gtfs$routes$route_id), priced)))
  routes <- intersect(routes, own)
  if (length(routes) == 0) return(none)
  calls <- fares_route_stops(gtfs, routes)

  # group stops that are in the same areas of both sets of fares
  areas <- function(g) {
    area_id <- NULL
    if (is.null(g$fare_leg_rules)) return(rep(NA_character_, nrow(calls)))
    m <- distance_gap_members(g, calls)
    m <- m[order(m$area_id), list(key = paste(area_id, collapse = " ")),
           by = c("route_id", "stop_id")]
    m$key[match(paste(calls$route_id, calls$stop_id),
                paste(m$route_id, m$stop_id))]
  }
  group <- paste(areas(gtfs), areas(new), sep = "\r")
  n <- stats::ave(match(group, unique(group)), calls$route_id,
                  FUN = function(x) match(x, unique(x)))
  calls$zone <- paste("derived", netex_sanitize_id(calls$route_id), n, sep = "_")

  mine <- distance_zone_fares_v2(new, calls)
  mine <- mine[order(mine$price), ]
  mine <- mine[!duplicated(mine$pair), ]
  have <- if (!is.null(gtfs$fare_leg_rules)) {
    distance_zone_fares_v2(gtfs, calls)$pair
  }
  mine <- mine[mine$pair %in% distance_served_pairs(gtfs, calls) &
                 !mine$pair %in% have, ]
  if (nrow(mine) == 0) return(none)
  mine$fare <- paste0("adult_single_derived_", round(mine$price * 100))
  mine$title <- "Adult single, worked out from a discounted fare"

  got <- unique(mine$route_id)
  bare <- setdiff(got, priced)
  if (length(bare) > 0) {
    gtfs <- fares_set_network(gtfs, paste0("net_", bare), rep(
      "Fares worked out from a discounted fare", length(bare)), bare)
  }
  list(gtfs = gtfs_add_distance_fares_v2(gtfs, calls, mine, gap = TRUE),
       route_id = got)
}
