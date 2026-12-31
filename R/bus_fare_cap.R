#' Describe a bus fare cap
#'
#' A government scheme that limits the price of a single bus ticket, for use
#' with [gtfs_cap_fares()]. [scotland_fare_caps()] has the ones in Scotland.
#'
#' @param name character, name of the scheme.
#' @param max_price numeric, the most that a single costs, in GBP.
#' @param area where the cap applies: the first characters of the `stop_id`s
#'   (ATCO codes) of the stops in it, a function that is given the GTFS `stops`
#'   table and returns `TRUE` for each stop in it, or `NULL` for everywhere. The
#'   first three characters of an ATCO code are the local authority.
#' @param operators character, codes (NOC) of the operators taking part, or
#'   `NULL` for all.
#' @param exclude regular expression for the `route_short_name`s that are not
#'   capped, or `NULL`.
#' @param from_date,to_date Date or character (`"YYYY-MM-DD"`), first and last
#'   day. `NA` means no limit.
#' @return a list of class `"bus_fare_cap"`.
#' @family bus fares without NeTEx
#' @export
#' @examples
#' # England outside London in 2027. Taking part is voluntary, so give the
#' # operators if you know them. English ATCO areas start with 0 to 4, and
#' # London is 490.
#' england <- bus_fare_cap(
#'   "England", max_price = 2,
#'   area = function(stops) grepl("^(?!490)[0-4]", stops$stop_id, perl = TRUE),
#'   from_date = "2027-01-01", to_date = "2027-12-31")
#' @md
bus_fare_cap <- function(name, max_price, area = NULL, operators = NULL,
                         exclude = NULL, from_date = NA, to_date = NA) {
  checkmate::assert_string(name, min.chars = 1)
  checkmate::assert_number(max_price, lower = 0, finite = TRUE)
  if (!is.function(area)) {
    checkmate::assert_character(area, min.chars = 1, any.missing = FALSE,
                                min.len = 1, null.ok = TRUE)
  }
  checkmate::assert_character(operators, any.missing = FALSE, null.ok = TRUE)
  checkmate::assert_string(exclude, null.ok = TRUE)
  structure(list(name = name, max_price = max_price, area = area,
                 operators = operators, exclude = exclude,
                 from_date = as.Date(from_date), to_date = as.Date(to_date)),
            class = "bus_fare_cap")
}


#' The GBP 2 bus fare caps in Scotland
#'
#' The Scottish Government's caps in the Highlands and Islands and in
#' Strathclyde, for use with [gtfs_cap_fares()].
#'
#' @details The areas and operators are from
#'   <https://www.transport.gov.scot/public-transport/buses/2-bus-fare-cap>, read
#'   on 31 December 2026. The package does not check for later changes. A cap in
#'   the North East is to follow in April 2027.
#'
#'   * *Dates.* The Highlands and Islands cap began at different times: Shetland
#'     on 30 January 2026, the Western Isles on 23 February, Orkney on 9 March,
#'     and Highland, Moray and Argyll and Bute on 23 March. The last is used for
#'     them all. Strathclyde began on 7 September 2026. The Highlands and Islands
#'     cap was announced for 12 months and no end date was found, so neither has
#'     one here.
#'   * *Operators.* The page gives names, not codes. They were matched to the
#'     operators in the Traveline timetable for Scotland of October 2026. These
#'     had no clear match, so their fares are not capped: Citylink, Parks of
#'     Hamilton, Assynt Taxi, Douglas L Jack, Harvey MacDonald, Hugh MacKay,
#'     MacDonald Coaches (Skye), Ormlie & Violets Taxis, The Bradbury Centre,
#'     Firnderne Development Trust, M & J Harcus, Westray and Sanday Development
#'     Trust, and all those in Shetland.
#'   * *Argyll and Bute* is in both areas: Helensburgh and Lomond is in
#'     Strathclyde and the rest is in the Highlands and Islands. All its stops
#'     have the same ATCO area, so they are divided by an approximate line along
#'     Loch Long, not by the official boundary.
#'   * Routes numbered N, such as N1, are taken to be night buses, which are not
#'     capped.
#'
#' @return a list of two [bus_fare_cap()] objects.
#' @family bus fares without NeTEx
#' @export
#' @examples
#' caps <- scotland_fare_caps()
#' caps[["Strathclyde"]]$operators
#' @md
scotland_fare_caps <- function() {
  # Stagecoach (SBLB, SCFI, STWS), West Coast Motors, Ember and Garelochhead
  # are in both
  highland <- c("SBLB", "SCFI", "EMBR", "WCMO", "GLHD", "BNCM", "DECO", "DMKM",
                "DUTR", "GRTL", "HETR", "HIGH", "ISLY", "LCGG", "LMTR", "MCOL",
                "MMIV", "NLAD", "NNIH", "ORKT", "SHIL", "STFT", "WAEN", "WESB")
  strathclyde <- c("STWS", "SCFI", "EMBR", "WCMO", "GLHD", "ARGT", "AVOD",
                   "CLAS", "COLC", "FGLA", "HNMI", "HOBS", "MBLB", "MCGL",
                   "MCLS", "MCNN", "NJMT", "PCVN", "PVTT", "SACT", "SHUT",
                   "STTL", "STUR", "WHTL", "WRHU")
  list(
    "Highlands and Islands" = bus_fare_cap(
      "Highlands and Islands", 2,
      area = function(stops) {
        fares_has_prefix(stops$stop_id,
                         fare_cap_prefixes("Highlands and Islands")) |
          (startsWith(stops$stop_id, "607") & !fare_cap_lomond(stops))
      },
      operators = highland, exclude = "^N[0-9]", from_date = "2026-03-23"),
    "Strathclyde" = bus_fare_cap(
      "Strathclyde", 2,
      area = function(stops) {
        fares_has_prefix(stops$stop_id, fare_cap_prefixes("Strathclyde")) |
          (startsWith(stops$stop_id, "607") & fare_cap_lomond(stops))
      },
      operators = strathclyde, exclude = "^N[0-9]", from_date = "2026-09-07"))
}


#' ATCO areas wholly in each cap area, so without Argyll and Bute (607)
#' @param area name of the cap area
#' @noRd
fare_cap_prefixes <- function(area) {
  switch(area,
         # Western Isles, Orkney, Shetland, Moray, Highland
         "Highlands and Islands" = c("601", "602", "603", "638", "670"),
         # West Dunbartonshire, Glasgow, East Dunbartonshire, East Renfrewshire,
         # Inverclyde, Renfrewshire, South and North Lanarkshire, and North,
         # East and South Ayrshire
         "Strathclyde" = c("608", "609", as.character(611:619)))
}


#' Is a stop in Argyll and Bute in its Helensburgh and Lomond part?
#'
#' East of a line up Loch Long, which has Cove, Coulport and Arrochar on its
#' east side, and Dunoon, Ardentinny and Ardgartan on its west.
#' @param stops GTFS stops table
#' @noRd
fare_cap_lomond <- function(stops) {
  line <- stats::approx(x = c(55.90, 55.99, 56.05, 56.17, 56.40),
                        y = c(-4.870, -4.880, -4.898, -4.765, -4.765),
                        xout = as.numeric(stops$stop_lat), rule = 2)$y
  east <- as.numeric(stops$stop_lon) > line
  !is.na(east) & east
}


#' Limit bus fares to a government fare cap
#'
#' Lowers the single bus fares in a GTFS object to the most that a fare cap
#' allows. It works on fares that are already there, from [gtfs_add_fares()] or
#' [gtfs_add_flat_fares()], in GTFS v1, GTFS Fares v2 or both. Fares below the
#' cap are kept, and routes without fares stay without.
#'
#' @details
#' **What is capped.** Single fares, for any passenger type, on the routes of
#' the operators taking part, between two stops that are both in the area of a
#' cap. A fare from the area of one cap to that of another is limited to the two
#' caps added together, as in Scotland, where a trip from Strathclyde to the
#' Highlands and Islands costs up to GBP 4.
#'
#' **Trips that leave the area are not capped.** The passenger pays the cap for
#' the part inside and the ordinary fare for the rest, and the operators' data
#' does not say how they divide the two. A trial of this rule on Stagecoach
#' Bluebird's route 35 matched its real fares only 56% of the time, no better
#' than leaving them alone. The full fare is therefore kept, which can be too
#' high. The message says how many fares this affects.
#'
#' **Other simplifications.** Only the two ends of a trip are checked, not
#' whether the bus leaves the area and comes back. Fares are stored by zone, so a
#' fare zone with stops on both sides of the boundary counts as outside. In
#' Fares v2, routes that share a fare network are capped only if the cap covers
#' them all.
#'
#' Published fares may already be capped. Capping them again changes nothing.
#'
#' @param gtfs a GTFS object (named list) with fares.
#' @param caps list of [bus_fare_cap()] objects, or one of them. Default
#'   [scotland_fare_caps()].
#' @param travel_date Date or character (`"YYYY-MM-DD"`), the day the fares are
#'   for. Caps that are not in force on that day are not used. Default today.
#' @param single regular expression that finds the single fares in `fare_id`
#'   (v1), or in `fare_product_id` and `fare_product_name` (v2). The case does
#'   not matter. Default `"single"`, which is in the ids that this package makes.
#' @param silent logical, if `FALSE` (default) a message says how many fares were
#'   capped.
#' @return the GTFS object with lower fares. The attribute `"fare_cap"` is a
#'   data.table that counts the fare rules by `fares_version` and `result`.
#' @family bus fares without NeTEx
#' @export
#' @examples
#' \dontrun{
#' gtfs <- gtfs_cap_fares(gtfs, travel_date = "2026-10-07")
#' attr(gtfs, "fare_cap")
#' }
#' @md
gtfs_cap_fares <- function(gtfs,
                           caps = scotland_fare_caps(),
                           travel_date = Sys.Date(),
                           single = "single",
                           silent = FALSE) {
  if (inherits(caps, "bus_fare_cap")) caps <- list(caps)
  checkmate::assert_list(caps, types = "bus_fare_cap", min.len = 1)
  checkmate::assert_string(single)
  travel_date <- fares_one_date(travel_date)
  if (is.null(gtfs$fare_rules) && is.null(gtfs$fare_leg_rules)) {
    warning("This GTFS has no fares to cap; GTFS unchanged.")
    return(gtfs)
  }

  on <- vapply(caps, function(x) {
    fares_in_force(x$from_date, x$to_date, travel_date)
  }, NA)
  if (!any(on)) {
    warning("No fare cap is in force on ", travel_date, "; GTFS unchanged.")
    return(gtfs)
  }
  caps <- caps[on]

  report <- list()
  if (!is.null(gtfs$fare_rules)) {
    res <- gtfs_cap_fares_v1(gtfs, caps, single)
    gtfs <- res$gtfs
    report[["1"]] <- res$result
  }
  if (!is.null(gtfs$fare_leg_rules)) {
    res <- gtfs_cap_fares_v2(gtfs, caps, single)
    gtfs <- res$gtfs
    report[["2"]] <- res$result
  }
  report <- data.table::rbindlist(lapply(names(report), function(v) {
    n <- table(report[[v]])
    data.table::data.table(fares_version = as.integer(v), result = names(n),
                           rules = as.integer(n))
  }))
  if (!silent) {
    for (v in unique(report$fares_version)) {
      x <- report[report$fares_version == v, ]
      message("GTFS v", v, " fare rules: ",
              paste0(x$rules, " ", x$result, collapse = ", "))
    }
  }
  attr(gtfs, "fare_cap") <- report
  gtfs
}


#' Cap GTFS v1 fares
#' @return list of the GTFS object and the result for each fare rule
#' @noRd
gtfs_cap_fares_v1 <- function(gtfs, caps, single) {
  rules <- data.table::as.data.table(gtfs$fare_rules)
  fares <- data.table::as.data.table(gtfs$fare_attributes)
  col <- function(x) {
    if (x %in% names(rules)) fares_blank_na(rules[[x]]) else
      rep(NA_character_, nrow(rules))
  }
  route <- col("route_id")
  zones <- data.table::data.table(
    zone = fares_blank_na(gtfs$stops[["zone_id"]]),
    stop_id = if ("zone_id" %in% names(gtfs$stops)) {
      as.character(gtfs$stops$stop_id)
    } else {
      character()
    })
  limit <- fare_cap_limits(
    gtfs, caps,
    data.table::data.table(group = route, from = col("origin_id"),
                           to = col("destination_id")),
    data.table::data.table(group = unique(stats::na.omit(route)),
                           route_id = unique(stats::na.omit(route))),
    zones)
  # contains_id lists zones passed through, which bus fares do not use
  limit$limit[!is.na(col("contains_id"))] <- NA

  id <- as.character(rules$fare_id)
  price <- as.numeric(fares$price)[match(id, as.character(fares$fare_id))]
  is_single <- grepl(single, id, ignore.case = TRUE)
  result <- fare_cap_result(limit, is_single, price)
  hit <- result == "capped"
  if (any(hit)) {
    new <- fare_cap_ids(id[hit], limit$limit[hit])
    made <- unique(data.table::data.table(old = id[hit], new = new,
                                          limit = limit$limit[hit]))
    extra <- fares[match(made$old, as.character(fares$fare_id)), ]
    extra$fare_id <- made$new
    extra$price <- fares_like(made$limit, fares$price)
    rules$fare_id <- replace(id, hit, new)
    unused <- setdiff(id[hit], rules$fare_id)
    gtfs$fare_rules <- rules
    gtfs$fare_attributes <- rbind_fares(
      fares[!as.character(fares$fare_id) %in% unused, ], extra)
  }
  list(gtfs = gtfs, result = result)
}


#' Cap GTFS Fares v2 fares
#' @return list of the GTFS object and the result for each fare leg rule
#' @noRd
gtfs_cap_fares_v2 <- function(gtfs, caps, single) {
  rules <- data.table::as.data.table(gtfs$fare_leg_rules)
  products <- data.table::as.data.table(gtfs$fare_products)
  col <- function(x) {
    if (x %in% names(rules)) fares_blank_na(rules[[x]]) else
      rep(NA_character_, nrow(rules))
  }
  limit <- fare_cap_limits(
    gtfs, caps,
    data.table::data.table(group = col("network_id"), from = col("from_area_id"),
                           to = col("to_area_id")),
    data.table::data.table(
      group = as.character(gtfs$route_networks$network_id),
      route_id = as.character(gtfs$route_networks$route_id)),
    data.table::data.table(zone = as.character(gtfs$stop_areas$area_id),
                           stop_id = as.character(gtfs$stop_areas$stop_id)))

  id <- as.character(rules$fare_product_id)
  pid <- as.character(products$fare_product_id)
  # a product can have a price for each passenger type and payment method
  dearest <- tapply(as.numeric(products$amount), pid, max)
  price <- as.numeric(dearest[id])
  is_single <- grepl(single, id, ignore.case = TRUE) |
    grepl(single, products[["fare_product_name"]][match(id, pid)],
          ignore.case = TRUE)
  result <- fare_cap_result(limit, is_single, price)
  hit <- result == "capped"
  if (any(hit)) {
    new <- fare_cap_ids(id[hit], limit$limit[hit])
    made <- unique(data.table::data.table(old = id[hit], new = new,
                                          limit = limit$limit[hit]))
    extra <- data.table::rbindlist(lapply(seq_len(nrow(made)), function(k) {
      x <- products[pid == made$old[k], ]
      x$fare_product_id <- made$new[k]
      x$amount <- fares_like(pmin(as.numeric(x$amount), made$limit[k]),
                             products$amount)
      if ("fare_product_name" %in% names(x)) {
        x$fare_product_name <- paste0(x$fare_product_name, ", capped at ",
                                      sprintf("%.2f", made$limit[k]))
      }
      x
    }))
    rules$fare_product_id <- replace(id, hit, new)
    # keep products that something else, such as a transfer rule, still uses
    unused <- setdiff(id[hit], c(
      rules$fare_product_id,
      as.character(gtfs$fare_transfer_rules[["fare_product_id"]])))
    gtfs$fare_leg_rules <- rules
    gtfs$fare_products <- rbind_fares(products[!pid %in% unused, ], extra)
  }
  list(gtfs = gtfs, result = result)
}


#' The most that each fare rule can cost
#'
#' @param gtfs GTFS object
#' @param caps caps in force
#' @param rules data.table of `group` (route or network), `from` and `to` (zone
#'   or area, NA for any stop)
#' @param groups data.table of `group` and its `route_id`s
#' @param zones data.table of `zone` and its `stop_id`s
#' @return data.table, a row per rule: `limit` (NA if not capped), `scheme` (does
#'   an operator taking part run it?) and `touches` (is one end in a cap area?)
#' @noRd
fare_cap_limits <- function(gtfs, caps, rules, groups, zones) {
  groups <- unique(groups[groups$group %in% rules$group, ])
  r <- match(groups$route_id, as.character(gtfs$routes$route_id))
  operator <- tfl_operator_code(gtfs)[r]
  number <- as.character(gtfs$routes$route_short_name)[r]
  # 0-7 are the basic types, of which 3 is a bus; 200-299 and 700-799 are
  # coaches and buses
  bus <- as.integer(as.character(gtfs$routes$route_type))[r] %in%
    c(3L, 200:299, 700:799)
  # a cap covers a network only if it covers all the network's routes
  member <- lapply(caps, function(x) {
    ok <- bus &
      (is.null(x$operators) | operator %in% x$operators) &
      !(if (is.null(x$exclude)) FALSE else grepl(x$exclude, number))
    setdiff(groups$group[ok], groups$group[!ok])
  })
  keep <- rules$group %in% unlist(member)
  out <- data.table::data.table(limit = rep(NA_real_, nrow(rules)),
                                scheme = keep, touches = FALSE)
  if (!any(keep)) return(out)

  # stops of each end of each rule: those of the zone that the route calls at
  served <- fares_route_stops(gtfs, groups$route_id[groups$group %in%
                                                      unlist(member)])
  served <- unique(merge(served, groups, by = "route_id",
                         allow.cartesian = TRUE)[, c("group", "stop_id")])
  ends <- unique(data.table::data.table(
    group = rep(rules$group[keep], 2),
    zone = c(rules$from[keep], rules$to[keep])))
  zoned <- merge(served, zones[!is.na(zones$zone), ], by = "stop_id",
                 allow.cartesian = TRUE)
  anywhere <- data.table::data.table(served, zone = NA_character_)
  calls <- rbind(zoned[, c("group", "zone", "stop_id")],
                 anywhere[, c("group", "zone", "stop_id")])
  calls <- merge(calls, ends, by = c("group", "zone"))
  key <- function(group, zone) paste(group, zone, sep = "\r")
  calls_key <- key(calls$group, calls$zone)

  stops <- data.table::as.data.table(gtfs$stops)
  stops$stop_id <- as.character(stops$stop_id)
  n <- length(caps)
  from <- to <- vector("list", n)
  for (k in seq_len(n)) {
    area <- caps[[k]]$area
    inside <- if (is.null(area)) {
      rep(TRUE, nrow(stops))
    } else if (is.function(area)) {
      area(stops)
    } else {
      fares_has_prefix(stops$stop_id, area)
    }
    checkmate::assert_logical(inside, len = nrow(stops), any.missing = FALSE,
                              .var.name = paste(caps[[k]]$name, "area"))
    hit <- calls$stop_id %in% stops$stop_id[inside]
    # all, some or none of the stops at this end are inside
    whole <- setdiff(calls_key[hit], calls_key[!hit])
    some <- unique(calls_key[hit])
    of_cap <- rules$group %in% member[[k]]
    from[[k]] <- of_cap & key(rules$group, rules$from) %in% whole
    to[[k]] <- of_cap & key(rules$group, rules$to) %in% whole
    out$touches <- out$touches |
      (of_cap & (key(rules$group, rules$from) %in% some |
                   key(rules$group, rules$to) %in% some))
  }
  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      ok <- from[[i]] & to[[j]]
      most <- if (i == j) caps[[i]]$max_price else
        caps[[i]]$max_price + caps[[j]]$max_price
      out$limit[ok] <- pmin(out$limit[ok], most, na.rm = TRUE)
    }
  }
  out
}


#' What happens to each fare rule?
#' @param limit table from fare_cap_limits()
#' @param is_single logical
#' @param price numeric
#' @noRd
fare_cap_result <- function(limit, is_single, price) {
  data.table::fcase(
    !limit$scheme, "not in a cap scheme",
    !is_single, "not single fares",
    !is.na(limit$limit) & !is.na(price) & price > limit$limit, "capped",
    !is.na(limit$limit), "already within the cap",
    limit$touches, "partly outside the area, not capped",
    default = "outside the area")
}


#' Ids for capped fares
#' @param id old ids
#' @param limit numeric
#' @noRd
fare_cap_ids <- function(id, limit) {
  paste0(id, "_cap", netex_sanitize_id(format(limit, trim = TRUE,
                                              drop0trailing = TRUE)))
}


#' Blank strings to NA, as character
#' @param x vector or NULL
#' @noRd
fares_blank_na <- function(x) {
  x <- as.character(x)
  x[x %in% ""] <- NA_character_
  x
}


#' Give a price the type of the column it is for
#' @param x numeric
#' @param like the column
#' @noRd
fares_like <- function(x, like) {
  if (is.character(like)) sprintf("%.2f", x) else x
}
