# Convert NeTEx fares into GTFS fares (v1 and v2)
#
# Takes a GTFS object (from transxchange2gtfs()) plus parsed NeTEx fare files
# (from netex_read_fares_multiple()) and adds fare information, either in the
# original GTFS fares specification ("v1": fare_attributes + fare_rules) or the
# GTFS-Fares-v2 specification (areas, fare_products, fare_leg_rules, ...).
#
# The NeTEx fares are a zone-to-zone "fare triangle": every origin-zone /
# destination-zone pair on a line has a price. This maps naturally onto GTFS:
#
#   GTFS v1                               GTFS v2
#   -------                               -------
#   stops.zone_id      <- fare zone       areas + stop_areas   <- fare zone
#   fare_attributes    <- price band      fare_products        <- price band
#   fare_rules         <- O/D + route     fare_leg_rules       <- O/D + network
#                                         rider_categories     <- user type
#                                         fare_media           <- ticket type
#
# GTFS v1 has no concept of passenger category, so it can only represent a
# single fare product (by default the adult single) per route. GTFS v2 can
# represent several products (adult/child, single/return) at once.
#
# See netex_fares_read.R (reading) and netex_fares_match.R (choosing a product
# and matching lines to routes).


#' Make a safe GTFS identifier
#' @param x character vector
#' @noRd
netex_sanitize_id <- function(x) {
  x <- gsub("[^A-Za-z0-9]+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}


#' NeTEx files matched to a GTFS route
#'
#' Returns each file and route that matched, and reports once how many files
#' were skipped (nationally most files belong to lines not in a given GTFS,
#' so a per-file warning would flood the log).
#'
#' @param match_tbl output of [netex_match_routes()].
#' @return the rows of `match_tbl` with a route, one for each file and route.
#' @noRd
netex_matched_rows <- function(match_tbl) {
  used <- unique(match_tbl$idx[match_tbl$matched])
  n_unmatched <- length(setdiff(match_tbl$idx, used))
  if (n_unmatched > 0) {
    message(n_unmatched, " NeTEx fare file(s) had no matching GTFS route and ",
            "were skipped (", length(used), " matched).")
  }
  unique(match_tbl[match_tbl$matched, ], by = c("idx", "route_id"))
}


#' Keep one of several versions of the same fares
#'
#' An archive often has last month's and this month's file for a line, and next
#' month's if the operator publishes early. Files are versions of each other
#' when the operator, line, direction and product are the same. The version in
#' force on `travel_date` with the latest start date is kept. If none is in
#' force, it is the last one to have started, or else the first one to start.
#' @param netex_list list of parsed NeTEx fare objects.
#' @param travel_date Date, the day the fares are for.
#' @noRd
netex_latest_fares <- function(netex_list, travel_date = Sys.Date()) {
  if (length(netex_list) < 2) return(netex_list)
  m <- data.table::rbindlist(lapply(unname(netex_list), `[[`, "meta"), fill = TRUE)
  key <- do.call(paste, c(m[, c("operator_noc", "line_id", "line_private_code", "line_name",
                                "direction", "product_id", "product_name", "trip_type",
                                "user_type")], sep = "|"))
  # dates are ISO 8601, so they sort as numbers once the dashes are removed
  day <- function(x) as.numeric(gsub("-", "", substr(as.character(x), 1, 10)))
  today <- day(travel_date)
  from <- day(m$valid_from)
  from[is.na(from)] <- 0
  to <- day(m$valid_to)
  to[is.na(to)] <- Inf
  started <- from <= today
  # 3: in force, 2: ended, 1: not started
  state <- ifelse(started, ifelse(to >= today, 3, 2), 1)
  # among those not started the earliest is best, otherwise the latest
  start <- ifelse(started, from, -from)
  best_state <- tapply(state, key, max)[key]
  start[state != best_state] <- -Inf
  best_start <- tapply(start, key, max)[key]
  netex_list[state == best_state & start == best_start]
}


#' Name the areas of a fares file
#'
#' Two files for one route can use the same zone id for different stops. This
#' returns a function that gives those zones different area ids, while zones
#' that are the same keep the same id.
#' @noRd
netex_area_namer <- function() {
  seen <- new.env(parent = emptyenv())
  function(zones, prefix) {
    stops <- split(zones$stop_id, zones$zone_id)
    vapply(names(stops), function(z) {
      sig <- paste(sort(unique(stops[[z]])), collapse = " ")
      base <- id <- paste0(prefix, netex_sanitize_id(z))
      n <- 1L
      while (!is.null(seen[[id]]) && seen[[id]] != sig) {
        n <- n + 1L
        id <- paste0(base, "_v", n)
      }
      assign(id, sig, envir = seen)
      id
    }, character(1))
  }
}


#' Normalise a NeTEx zones table
#'
#' Guarantees a zones table with the expected columns. Some NeTEx files declare
#' a zonal fare but list no zone members, leaving an empty, column-less table;
#' this returns a correctly typed empty table so downstream column access is
#' safe (such a file simply yields no fare rules).
#'
#' @param zones the `zones` element from [netex_read_fares()].
#' @noRd
netex_zones_norm <- function(zones) {
  cols <- c("zone_id", "zone_name", "stop_id")
  if (is.null(zones) || nrow(zones) == 0 || !all(cols %in% names(zones))) {
    return(data.table::data.table(zone_id = character(), zone_name = character(),
                                  stop_id = character()))
  }
  zones
}


#' Add NeTEx fares to a GTFS object straight from a BODS archive
#'
#' End-to-end convenience wrapper for the national work flow: unpack a BODS
#' NeTEx fare archive, read every fare file (in parallel), report what was
#' found and how many lines match the GTFS, then add the chosen fares to the
#' GTFS object. Equivalent to calling [netex_unzip()],
#' [netex_read_fares_multiple()], [netex_fares_report()] and
#' [gtfs_add_fares()] in turn.
#'
#' @param archive path to a BODS NeTEx fare `.zip` archive (or a folder of
#'   NeTEx files).
#' @param gtfs a GTFS object (named list) to which fares will be added, for
#'   example the national feed produced by [transxchange2gtfs()].
#' @param fares_version numeric, `1` or `2` (see [gtfs_add_fares()]).
#' @param ncores integer, cores for the parallel read step (default `1`).
#' @param pattern optional regex to restrict which archive entries are
#'   extracted (e.g. an operator name), passed to [netex_unzip()].
#' @param exdir directory to extract into (default a temp folder).
#' @param report logical, print a [netex_fares_report()] summary of the chosen
#'   fares, with the number of fares that have no timetable and of timetables
#'   that have no fares (default `TRUE`).
#' @param trip_type,user_type,product_name,direction optional fare-type filters
#'   passed to [gtfs_add_fares()].
#' @param operator_wide logical, see [netex_match_routes()].
#' @param travel_date the day the fares are for, see [gtfs_add_fares()].
#' @return the GTFS object with fare tables added. The parsed NeTEx list and the
#'   report are attached as attributes `"netex"` and `"report"` for inspection.
#' @export
netex_fares_from_archive <- function(archive,
                                     gtfs,
                                     fares_version = 1,
                                     ncores = 1,
                                     pattern = NULL,
                                     exdir = tempfile("netex_"),
                                     report = TRUE,
                                     trip_type = NULL,
                                     user_type = NULL,
                                     product_name = NULL,
                                     direction = NULL,
                                     operator_wide = FALSE,
                                     travel_date = Sys.Date()) {
  xmls <- netex_unzip(archive, exdir = exdir, pattern = pattern)
  message("Reading ", length(xmls), " NeTEx fare files on ", ncores, " core(s)")
  netex <- netex_read_fares_multiple(xmls, ncores = ncores)
  rep <- if (report) {
    netex_fares_report(netex, gtfs, trip_type = trip_type, user_type = user_type,
                       product_name = product_name, direction = direction,
                       operator_wide = operator_wide)
  }
  gtfs <- gtfs_add_fares(gtfs, netex, fares_version = fares_version,
                         trip_type = trip_type, user_type = user_type,
                         product_name = product_name, direction = direction,
                         operator_wide = operator_wide,
                         travel_date = travel_date)
  attr(gtfs, "netex") <- netex
  attr(gtfs, "report") <- rep
  gtfs
}


#' Add fares to a GTFS object from NeTEx fare files
#'
#' High level wrapper that filters the supplied NeTEx fare files to the desired
#' product(s), matches each line to a GTFS route, and adds the corresponding
#' GTFS fare tables. Use `fares_version` to choose between the original GTFS
#' fares specification and GTFS-Fares-v2.
#'
#' @param gtfs a GTFS object (named list) as produced by
#'   [transxchange2gtfs()].
#' @param netex_list list of parsed NeTEx fare objects, from
#'   [netex_read_fares_multiple()].
#' @param fares_version numeric, `1` for the original GTFS fares
#'   (fare_attributes / fare_rules) or `2` for GTFS-Fares-v2. Default `1`.
#' @param trip_type,user_type,product_name,direction optional filters passed to
#'   [netex_filter_fares()] to choose which fare product(s) to convert. For
#'   `fares_version = 1` you should select a single product type (e.g.
#'   `trip_type = "single", user_type = "adult"`); if several products remain
#'   they will all be emitted but GTFS v1 cannot distinguish passenger types.
#' @param latest logical, where there are several versions of the fares for one
#'   operator, line, direction and product, use only the newest one in force on
#'   `travel_date`? Default `TRUE`. If none is in force, the last one to have
#'   started is used, or else the first one to start.
#' @param travel_date Date or character (`"YYYY-MM-DD"`), the day the fares are
#'   for when `latest = TRUE`. Default today, so set it to get the same result
#'   from the same files later.
#' @param near_m numeric, a stop that a route calls at but that none of its fares
#'   files list is put in the same fare zones as the nearest listed stop, if that
#'   is within this many metres. Timetables often have newer stops than the fares
#'   files. Default 0, for listed stops only. With 400, the prices of stops in
#'   Scotland and Wales that were left out as a test were exactly right for 95\%
#'   and 90\% of stop pairs.
#' @param operator_wide logical, give singles and returns that name no line to
#'   the operator's routes? Default `FALSE`, see [netex_match_routes()].
#' @return the GTFS object with fare tables added. There is a warning if some of
#'   the fares have no timetable, and another if some of the routes have no
#'   fares, each with the reasons. [netex_fares_report()] explains the reasons
#'   and gives the full lists.
#' @export
gtfs_add_fares <- function(gtfs,
                           netex_list,
                           fares_version = 1,
                           trip_type = NULL,
                           user_type = NULL,
                           product_name = NULL,
                           direction = NULL,
                           latest = TRUE,
                           operator_wide = FALSE,
                           travel_date = Sys.Date(),
                           near_m = 0) {
  travel_date <- as.Date(travel_date)
  if (length(travel_date) != 1 || is.na(travel_date)) {
    stop("travel_date must be a single date")
  }
  all_fares <- netex_list
  netex_list <- netex_filter_fares(netex_list,
                                   trip_type = trip_type,
                                   user_type = user_type,
                                   product_name = product_name,
                                   direction = direction)
  if (length(netex_list) == 0) {
    warning("No NeTEx fare files matched the requested filters; GTFS unchanged.")
    return(gtfs)
  }
  if (latest) netex_list <- netex_latest_fares(netex_list, travel_date)

  if (fares_version == 1) {
    gtfs_add_fares_v1(gtfs, netex_list, operator_wide = operator_wide,
                      all_fares = all_fares, near_m = near_m)
  } else if (fares_version == 2) {
    gtfs_add_fares_v2(gtfs, netex_list, operator_wide = operator_wide,
                      all_fares = all_fares, near_m = near_m)
  } else {
    stop("fares_version must be 1 or 2")
  }
}


#' The stops of each route that its fares files leave out
#' @param netex_list list of parsed NeTEx fare objects
#' @param links data.table of idx (in netex_list) and route_id
#' @param gtfs GTFS object
#' @param near_m numeric, longest distance to a listed stop in metres
#' @return list, named by route_id, each with stop_id, lat, lon and near_m of the
#'   stops that none of the route's files list. Empty if near_m is 0.
#' @noRd
netex_near_stops <- function(netex_list, links, gtfs, near_m) {
  checkmate::assert_number(near_m, lower = 0, finite = TRUE)
  if (near_m == 0 || nrow(links) == 0) return(list())
  xy <- data.table::data.table(stop_id = as.character(gtfs$stops$stop_id),
                               lat = as.numeric(gtfs$stops$stop_lat),
                               lon = as.numeric(gtfs$stops$stop_lon))
  xy <- xy[!is.na(xy$lat) & !is.na(xy$lon), ]
  calls <- fares_route_stops(gtfs, unique(links$route_id))
  calls <- split(calls$stop_id, calls$route_id)
  files <- split(links$idx, links$route_id)
  out <- lapply(names(files), function(r) {
    listed <- unlist(lapply(files[[r]], function(k) {
      netex_zones_norm(netex_list[[k]]$zones)$stop_id
    }))
    list(new = xy[xy$stop_id %in% setdiff(calls[[r]], listed), ], xy = xy,
         near_m = near_m)
  })
  names(out) <- names(files)
  out[vapply(out, function(x) nrow(x$new) > 0, NA)]
}


#' Put stops that a fares file leaves out in the zones of the nearest one in it
#' @param zones zones table of a parsed NeTEx fare object
#' @param near an element of netex_near_stops(), or NULL
#' @return `zones` with rows added
#' @noRd
netex_add_near <- function(zones, near) {
  if (is.null(near) || nrow(zones) == 0) return(zones)
  listed <- near$xy[near$xy$stop_id %in% zones$stop_id, ]
  if (nrow(listed) == 0) return(zones)
  best <- vapply(seq_len(nrow(near$new)), function(i) {
    km <- fares_km(near$new$lat[i], near$new$lon[i], listed$lat, listed$lon)
    k <- which.min(km)
    if (km[k] * 1000 <= near$near_m) listed$stop_id[k] else NA_character_
  }, "")
  add <- lapply(which(!is.na(best)), function(i) {
    z <- zones[zones$stop_id == best[i], ]
    z$stop_id <- near$new$stop_id[i]
    z
  })
  data.table::rbindlist(c(list(zones), add), fill = TRUE)
}


#' Add GTFS v1 fares (fare_attributes + fare_rules) from NeTEx
#'
#' Builds the original-specification GTFS fare tables from parsed NeTEx fare
#' files and attaches them to a GTFS object. A `zone_id` column is added to
#' `stops` giving each stop its fare zone, and `fare_rules` maps each
#' origin-zone / destination-zone pair on a route to a fare.
#'
#' GTFS v1 allows a stop only one `zone_id`, but each NeTEx file has its own fare
#' zones, so a stop shared by several routes is in several of them. The stops are
#' therefore regrouped: two stops share a `zone_id` only if every fare zone that
#' has one of them has the other too, and each price is written for every pair of
#' these smaller zones. No published price is lost, but `fare_rules` is longer
#' than it would be with the operators' own zones. Each `zone_id` is the
#' `stop_id` of one of its stops.
#'
#' Zones from another source, such as [gtfs_add_railfares()], are kept. If bus
#' fares divide one of them, its earlier `fare_rules` are repeated for each part.
#'
#' @param gtfs a GTFS object (named list).
#' @param netex_list list of parsed NeTEx fare objects (already filtered to the
#'   product(s) you want, see [netex_filter_fares()]).
#' @param payment_method integer, GTFS `payment_method` (0 = paid on board,
#'   1 = paid before boarding). Default 0, matching on-board bus ticket sales.
#' @param operator_wide logical, see [netex_match_routes()].
#' @param all_fares list of parsed NeTEx fare objects before any were filtered
#'   out. Only used to say in a warning which routes have other kinds of fare.
#' @param near_m numeric, see [gtfs_add_fares()].
#' @return the GTFS object with `fare_attributes`, `fare_rules` and a
#'   `stops$zone_id` column added.
#' @export
gtfs_add_fares_v1 <- function(gtfs, netex_list, payment_method = 0L,
                              operator_wide = FALSE, all_fares = netex_list,
                              near_m = 0) {
  match_tbl <- netex_match_routes(netex_list, gtfs, operator_wide = operator_wide)
  links <- netex_matched_rows(match_tbl)
  netex_warn_gaps(match_tbl, netex_list, gtfs, all_fares)
  near <- netex_near_stops(netex_list, links, gtfs, near_m)
  all_stops <- as.character(gtfs$stops$stop_id)
  calls <- fares_route_stops(gtfs, unique(links$route_id))
  calls <- split(calls$stop_id, calls$route_id)
  agency_by_route <- stats::setNames(gtfs$routes$agency_id, as.character(gtfs$routes$route_id))

  fare_attributes <- list()
  # a typed empty table first, for when no file has a usable price
  fare_rules <- list(data.table::data.table(
    fare_id = character(), route_id = character(), origin_id = integer(),
    destination_id = integer()))
  n_areas <- 0L
  members <- list()   # the stops of each fare zone of each file and route

  for (k in seq_len(nrow(links))) {
    nx <- netex_list[[links$idx[k]]]
    m <- nx$meta
    route_id <- links$route_id[k]
    agency_id <- agency_by_route[[route_id]]

    ptag <- netex_sanitize_id(paste(m$user_type, m$trip_type, sep = "_"))

    # One fare per distinct price. Key the fare by route + product + amount, so
    # that the same amount is one fare and a fare_id always has one price. Drop
    # fares with no usable amount.
    fares_i <- data.table::copy(nx$fares)
    fares_i <- fares_i[!is.na(fares_i$amount), ]
    if (nrow(fares_i) == 0) next
    is_flat <- isTRUE(m$fare_kind == "flat") || all(is.na(fares_i$from_zone))
    fares_i$fare_id <- paste0(route_id, "_", ptag, "_",
                              netex_sanitize_id(as.character(fares_i$amount)))
    bands <- unique(fares_i[, c("fare_id", "amount")])

    fare_attributes[[length(fare_attributes) + 1]] <- data.table::data.table(
      fare_id = bands$fare_id,
      price = bands$amount,
      currency_type = m$currency,
      payment_method = payment_method,
      transfers = if (isTRUE(tolower(m$trip_type) == "single")) 0L else NA_integer_,
      agency_id = agency_id
    )

    if (is_flat) {
      # Flat fare applies to the whole route; no origin/destination zones.
      fare_rules[[length(fare_rules) + 1]] <- data.table::data.table(
        fare_id = unique(fares_i$fare_id),
        route_id = route_id,
        origin_id = NA_integer_,
        destination_id = NA_integer_
      )
    } else {
      # only the stops of this route matter for its fares
      zm <- netex_add_near(netex_zones_norm(nx$zones), near[[route_id]])
      zm <- unique(zm[, c("stop_id", "zone_id")])
      on_route <- calls[[route_id]]
      if (is.null(on_route)) on_route <- all_stops
      zm <- zm[zm$stop_id %in% on_route, ]
      if (nrow(zm) == 0) next
      zones <- unique(zm$zone_id)
      # zone ids are reused between files, so number them across all of them
      members[[length(members) + 1]] <- data.table::data.table(
        stop_id = zm$stop_id, area = n_areas + match(zm$zone_id, zones))
      fr <- data.table::data.table(
        fare_id = fares_i$fare_id,
        route_id = route_id,
        origin_id = n_areas + match(fares_i$from_zone, zones),
        destination_id = n_areas + match(fares_i$to_zone, zones))
      fr <- unique(fr[!is.na(fr$origin_id) & !is.na(fr$destination_id), ])
      n_areas <- n_areas + length(zones)
      if (nrow(fr) > 0) fare_rules[[length(fare_rules) + 1]] <- fr
    }
  }

  if (length(fare_attributes) == 0) {
    warning("No NeTEx fares could be matched to routes; GTFS unchanged.")
    return(gtfs)
  }

  fare_attributes <- unique(data.table::rbindlist(fare_attributes, fill = TRUE))
  fare_attributes <- fare_attributes[!duplicated(fare_attributes$fare_id), ]
  fare_rules <- unique(data.table::rbindlist(fare_rules, fill = TRUE))

  if (length(members) > 0) {
    members <- unique(data.table::rbindlist(members))
    gtfs <- fares_v1_split_zones(gtfs, members)
    fare_rules <- fares_v1_zone_rules(
      fare_rules, members, stats::setNames(gtfs$stops$zone_id,
                                           as.character(gtfs$stops$stop_id)))
  } else {
    if (!"zone_id" %in% names(gtfs$stops)) gtfs$stops$zone_id <- NA_character_
    fare_rules$origin_id <- as.character(fare_rules$origin_id)
    fare_rules$destination_id <- as.character(fare_rules$destination_id)
  }
  fare_attributes <- fare_attributes[fare_attributes$fare_id %in% fare_rules$fare_id, ]

  gtfs$fare_attributes <- rbind_fares(gtfs$fare_attributes, fare_attributes)
  gtfs$fare_rules <- rbind_fares(gtfs$fare_rules, fare_rules)
  gtfs
}


#' Give each stop a zone_id that fits all the fare zones it is in
#'
#' Stops get the same zone_id if they are in exactly the same fare zones, so any
#' fare zone is a whole number of the new zones. The zone_ids that stops already
#' have count as fare zones as well. Where one of those has to be divided, the
#' fare_rules that use it are repeated for each part.
#' @param gtfs GTFS object
#' @param members data.table of stop_id and area (integer), no duplicates
#' @return the GTFS object with new stops$zone_id and, if needed, fare_rules
#' @noRd
fares_v1_split_zones <- function(gtfs, members) {
  area <- stop_id <- zone_id <- NULL
  stop_ids <- as.character(gtfs$stops$stop_id)
  old <- fares_blank_na(gtfs$stops[["zone_id"]])
  if (is.null(gtfs$stops[["zone_id"]])) old <- rep(NA_character_, length(stop_ids))

  members <- members[order(members$stop_id, members$area), ]
  key <- members[, list(key = paste(area, collapse = " ")), by = stop_id]
  key <- key$key[match(stop_ids, key$stop_id)]
  priced <- !is.na(key) | !is.na(old)
  x <- data.table::data.table(stop_id = stop_ids, old = old, sig = key)[priced, ]
  # methods that do not depend on the locale, so that ids are always the same
  data.table::setorderv(x, "stop_id")
  x$zone_id <- x$stop_id[match(paste(x$old, x$sig), paste(x$old, x$sig))]

  # keep the name of an old zone that is still whole
  parts <- unique(x[!is.na(x$old), c("old", "zone_id")])
  split <- unique(parts$old[duplicated(parts$old)])
  whole <- !is.na(x$old) & !x$old %in% split
  clash <- !whole & x$zone_id %in% x$old[whole]
  x$zone_id[clash] <- paste0(x$zone_id[clash], "_zone")
  x$zone_id[whole] <- x$old[whole]

  zone <- old
  zone[match(x$stop_id, stop_ids)] <- x$zone_id
  gtfs$stops$zone_id <- zone

  rules <- gtfs$fare_rules
  if (length(split) > 0 && !is.null(rules)) {
    if (any(rules[["contains_id"]] %in% split)) {
      stop("Fare rules with a contains_id use zones that the new fares divide, ",
           "which is not supported in GTFS v1. Use fares_version = 2.",
           call. = FALSE)
    }
    parts <- unique(x[x$old %in% split, c("old", "zone_id")])
    for (col in intersect(c("origin_id", "destination_id"), names(rules))) {
      to <- split(parts$zone_id, parts$old)[as.character(rules[[col]])]
      n <- pmax(lengths(to), 1L)
      new <- rep(as.character(rules[[col]]), n)
      new[rep(lengths(to) > 0, n)] <- unlist(to, use.names = FALSE)
      rules <- rules[rep(seq_len(nrow(rules)), n), ]
      rules[[col]] <- new
    }
    gtfs$fare_rules <- rules
  }
  gtfs
}


#' Write fare rules between fare zones as rules between zone_ids
#' @param rules data.table of fare_id, route_id, origin_id and destination_id,
#'   the last two as in members$area, or NA for a fare for the whole route
#' @param members data.table of stop_id and area
#' @param zone named character, the zone_id of each stop_id
#' @noRd
fares_v1_zone_rules <- function(rules, members, zone) {
  parts <- unique(data.table::data.table(
    area = members$area, zone_id = unname(zone[members$stop_id])))
  flat <- is.na(rules$origin_id)
  x <- merge(rules[!flat, ], parts, by.x = "origin_id", by.y = "area",
             allow.cartesian = TRUE)
  x <- merge(x, parts, by.x = "destination_id", by.y = "area",
             allow.cartesian = TRUE, suffixes = c("_from", "_to"))
  unique(rbind(
    data.table::data.table(
      fare_id = rules$fare_id[flat], route_id = rules$route_id[flat],
      origin_id = NA_character_, destination_id = NA_character_),
    data.table::data.table(
      fare_id = x$fare_id, route_id = x$route_id,
      origin_id = x$zone_id_from, destination_id = x$zone_id_to)))
}


#' Add GTFS-Fares-v2 tables from NeTEx
#'
#' Builds GTFS-Fares-v2 tables (areas, stop_areas, networks, route_networks,
#' rider_categories, fare_media, fare_products and fare_leg_rules) from parsed
#' NeTEx fare files and attaches them to a GTFS object.
#'
#' Unlike v1, this can represent several fare products (e.g. adult and child,
#' single and return) at the same time, because passenger type is carried by
#' `rider_categories` / `fare_products` rather than by the stop.
#'
#' @param gtfs a GTFS object (named list).
#' @param netex_list list of parsed NeTEx fare objects.
#' @param fare_media_name,fare_media_type the ticket medium recorded in
#'   `fare_media`. Defaults describe a cash on-board paper ticket
#'   (`fare_media_type = 0`).
#' @param operator_wide logical, see [netex_match_routes()].
#' @param all_fares list of parsed NeTEx fare objects before any were filtered
#'   out. Only used to say in a warning which routes have other kinds of fare.
#' @param near_m numeric, see [gtfs_add_fares()].
#' @return the GTFS object with GTFS-Fares-v2 tables added.
#' @export
gtfs_add_fares_v2 <- function(gtfs, netex_list,
                              fare_media_name = "cash",
                              fare_media_type = 0L,
                              operator_wide = FALSE, all_fares = netex_list,
                              near_m = 0) {
  match_tbl <- netex_match_routes(netex_list, gtfs, operator_wide = operator_wide)
  gtfs_stops <- unique(as.character(gtfs$stops$stop_id))
  links <- netex_matched_rows(match_tbl)
  netex_warn_gaps(match_tbl, netex_list, gtfs, all_fares)
  name_areas <- netex_area_namer()

  # a route may be in only one network, so leave alone those that another
  # source, such as gtfs_add_tfl_fares(), has already priced
  others <- gtfs$route_networks
  others <- others$route_id[others$network_id != paste0("net_", others$route_id)]
  priced <- links$route_id %in% others
  if (any(priced)) {
    warning(length(unique(links$route_id[priced])), " route(s) already have ",
            "Fares v2 fares from another source, which are kept, e.g. route_id ",
            links$route_id[priced][1], call. = FALSE)
    links <- links[!priced, ]
  }

  near <- netex_near_stops(netex_list, links, gtfs, near_m)
  areas <- list()
  stop_areas <- list()
  networks <- list()
  route_networks <- list()
  rider_categories <- list()
  fare_products <- list()
  fare_leg_rules <- list()

  media_id <- netex_sanitize_id(fare_media_name)
  fare_media <- data.table::data.table(
    fare_media_id = media_id,
    fare_media_name = fare_media_name,
    fare_media_type = fare_media_type
  )

  for (k in seq_len(nrow(links))) {
    nx <- netex_list[[links$idx[k]]]
    m <- nx$meta
    route_id <- links$route_id[k]

    # Zone ids are reused between directions for different stop sets, so
    # namespace areas by route AND direction to keep them distinct.
    dtag <- netex_sanitize_id(ifelse(is.na(m$direction), "d", m$direction))
    prefix <- paste0(route_id, "_", dtag, "_")
    network_id <- paste0("net_", route_id)
    rc_id <- netex_sanitize_id(ifelse(is.na(m$user_type), "any", m$user_type))
    ptag <- netex_sanitize_id(paste(m$user_type, m$trip_type, sep = "_"))

    # network for this route
    networks[[length(networks) + 1]] <- data.table::data.table(
      network_id = network_id,
      network_name = m$line_name)
    route_networks[[length(route_networks) + 1]] <- data.table::data.table(
      network_id = network_id, route_id = route_id)

    fares_i <- data.table::copy(nx$fares)
    fares_i <- fares_i[!is.na(fares_i$amount), ]
    if (nrow(fares_i) == 0) next
    is_flat <- isTRUE(m$fare_kind == "flat") || all(is.na(fares_i$from_zone))

    # rider category
    rider_categories[[length(rider_categories) + 1]] <- data.table::data.table(
      rider_category_id = rc_id,
      rider_category_name = ifelse(is.na(m$user_name), m$user_type, m$user_name))

    # One product per (rider category, amount) - a v2 fare product is defined by
    # its price and who can use it, so key it that way to keep ids globally
    # consistent (the same GBP 2 adult single is one product across operators).
    fares_i$fare_product_id <- paste0(ptag, "_",
                                      netex_sanitize_id(as.character(fares_i$amount)))
    bands <- unique(fares_i[, c("fare_product_id", "amount")])
    fare_products[[length(fare_products) + 1]] <- data.table::data.table(
      fare_product_id = bands$fare_product_id,
      fare_product_name = paste0(m$product_name, " ", bands$amount),
      rider_category_id = rc_id,
      fare_media_id = media_id,
      amount = bands$amount,
      currency = m$currency)

    if (is_flat) {
      # Flat fare: one leg rule for the whole network, no areas.
      fare_leg_rules[[length(fare_leg_rules) + 1]] <- data.table::data.table(
        leg_group_id = paste0(network_id, "_", ptag),
        network_id = network_id,
        from_area_id = NA_character_,
        to_area_id = NA_character_,
        fare_product_id = unique(fares_i$fare_product_id))
    } else {
      # areas + stop areas, restricted to stops present in this GTFS feed
      zn <- netex_add_near(netex_zones_norm(nx$zones), near[[route_id]])
      zn <- unique(zn[, c("zone_id", "zone_name", "stop_id")])
      zn <- zn[zn$stop_id %in% gtfs_stops, ]
      area <- name_areas(zn, prefix)
      areas[[length(areas) + 1]] <- unique(data.table::data.table(
        area_id = unname(area[zn$zone_id]), area_name = zn$zone_name))
      stop_areas[[length(stop_areas) + 1]] <- unique(data.table::data.table(
        area_id = unname(area[zn$zone_id]), stop_id = zn$stop_id))
      valid_areas <- unname(area)

      fares_i$from_area_id <- unname(area[fares_i$from_zone])
      fares_i$to_area_id <- unname(area[fares_i$to_zone])
      fr <- fares_i[fares_i$from_area_id %in% valid_areas &
                      fares_i$to_area_id %in% valid_areas, ]
      if (nrow(fr) > 0) {
        fare_leg_rules[[length(fare_leg_rules) + 1]] <- data.table::data.table(
          leg_group_id = paste0(network_id, "_", ptag),
          network_id = network_id,
          from_area_id = fr$from_area_id,
          to_area_id = fr$to_area_id,
          fare_product_id = fr$fare_product_id)
      }
    }
  }

  if (length(fare_products) == 0) {
    warning("No NeTEx fares could be matched to routes; GTFS unchanged.")
    return(gtfs)
  }

  areas <- unique(data.table::rbindlist(areas, fill = TRUE))
  stop_areas <- unique(data.table::rbindlist(stop_areas, fill = TRUE))
  fare_products <- unique(data.table::rbindlist(fare_products, fill = TRUE))
  fare_leg_rules <- unique(data.table::rbindlist(fare_leg_rules, fill = TRUE))
  # area_id / fare_product_id must be unique keys, but the same id can arrive
  # with slightly different names (zone/product names vary between files); keep
  # the first occurrence of each id.
  areas <- areas[!duplicated(areas$area_id), ]
  fare_products <- fare_products[!duplicated(fare_products$fare_product_id), ]
  # drop products left with no leg rule (all their O/D areas were absent)
  fare_products <- fare_products[fare_products$fare_product_id %in% fare_leg_rules$fare_product_id, ]

  # rider_category_id must be unique (names for the same user type vary between
  # files, so unique() alone can leave duplicate ids)
  rider_categories <- unique(data.table::rbindlist(rider_categories, fill = TRUE))
  rider_categories <- rider_categories[!duplicated(rider_categories$rider_category_id), ]

  gtfs$areas <- rbind_fares(gtfs$areas, areas)
  gtfs$stop_areas <- rbind_fares(gtfs$stop_areas, stop_areas)
  networks <- data.table::rbindlist(networks, fill = TRUE)
  networks <- networks[!duplicated(networks$network_id), ]
  gtfs$networks <- rbind_fares(gtfs$networks, networks)
  gtfs$route_networks <- rbind_fares(gtfs$route_networks, unique(data.table::rbindlist(route_networks, fill = TRUE)))
  gtfs$rider_categories <- netex_add_riders(gtfs$rider_categories, rider_categories)
  gtfs$fare_media <- rbind_fares(gtfs$fare_media, fare_media)
  gtfs$fare_products <- rbind_fares(gtfs$fare_products, fare_products)
  gtfs$fare_leg_rules <- rbind_fares(gtfs$fare_leg_rules, fare_leg_rules)
  gtfs
}


#' Add rider categories to those a GTFS already has
#'
#' Fares from another source, such as [gtfs_add_tfl_fares()], can already have
#' an "adult" category. Existing categories are kept as they are, and GTFS
#' Fares v2 requires exactly one to be the default.
#' @param existing rider_categories table or NULL
#' @param new table of rider_category_id and rider_category_name
#' @noRd
netex_add_riders <- function(existing, new) {
  new <- new[!new$rider_category_id %in% as.character(existing$rider_category_id), ]
  out <- rbind_fares(existing, new)
  default <- which(out$is_default_fare_category %in% 1)[1]
  if (is.na(default)) default <- match("adult", out$rider_category_id)
  if (is.na(default)) default <- 1L
  out$is_default_fare_category <- as.integer(seq_len(nrow(out)) == default)
  out
}


#' Append fare rows to an existing (possibly NULL) GTFS table
#' @param existing existing table or NULL
#' @param new new table
#' @noRd
rbind_fares <- function(existing, new) {
  if (is.null(existing) || nrow(existing) == 0) return(unique(new))
  unique(data.table::rbindlist(list(existing, new), fill = TRUE))
}
