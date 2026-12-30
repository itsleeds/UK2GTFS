# Matching NeTEx fares to GTFS routes and choosing a fare type
#
# A BODS NeTEx fare archive contains many files, each describing the fares for
# one line / direction / product (e.g. "Adult Single"). Before converting to
# GTFS we need to
#   1. see what fare products are available   -> netex_fare_types()
#   2. pick the product(s) we want            -> netex_filter_fares()
#   3. join each NeTEx line to a GTFS route    -> netex_match_routes()
#
# These helpers operate on a *list* of parsed NeTEx fare objects, i.e. the
# output of netex_read_fares_multiple().


#' List the fare products available in a set of NeTEx files
#'
#' Summarises a list of parsed NeTEx fare objects so the caller can see which
#' fare types (single / return, adult / child, per line and direction) are
#' present and therefore what can be selected for conversion.
#'
#' @param netex_list list of parsed NeTEx fare objects, from
#'   [netex_read_fares_multiple()].
#' @return a data.table, one row per NeTEx file, with the operator, line,
#'   direction and product attributes plus the source list index (`idx`) so a
#'   selection can be mapped back to the original list.
#' @export
netex_fare_types <- function(netex_list) {
  metas <- lapply(seq_along(netex_list), function(i) {
    m <- data.table::copy(netex_list[[i]]$meta)
    m$idx <- i
    m$n_zones <- length(unique(netex_list[[i]]$zones$zone_id))
    m$n_prices <- nrow(netex_list[[i]]$fares)
    m
  })
  out <- data.table::rbindlist(metas, fill = TRUE)
  data.table::setcolorder(out, c("idx", "operator_noc", "line_public_code",
                                 "direction", "product_name", "trip_type",
                                 "user_type"))
  out[]
}


#' Select NeTEx fare files by product attributes
#'
#' Filters a list of parsed NeTEx fare objects, keeping only those whose
#' metadata match ALL of the supplied criteria. Any criterion left `NULL`
#' is not applied. Matching is case-insensitive.
#'
#' This is how the caller chooses which kind of fare to convert (the task
#' requires being able to pick, e.g., single tickets only). All valid choices
#' are supported: pass any combination of the attributes below, and inspect
#' [netex_fare_types()] to discover the values present in your data. Give several
#' values to keep any of them: some operators label their adult tickets "anyone",
#' so `user_type = c("adult", "anyone")` finds more than "adult" does.
#'
#' @param netex_list list of parsed NeTEx fare objects.
#' @param trip_type character, e.g. "single" or "return" (matches
#'   `meta$trip_type`).
#' @param user_type character, e.g. "adult", "child", "senior" (matches
#'   `meta$user_type`).
#' @param product_name character, matched as a regular expression against
#'   `meta$product_name` (e.g. "Adult Single").
#' @param direction character, "inbound" or "outbound".
#' @param line_public_code character, the public line number (e.g. "91").
#' @param operator_noc character, the operator National Operator Code.
#' @return a filtered list of NeTEx fare objects (a subset of `netex_list`).
#' @export
netex_filter_fares <- function(netex_list,
                               trip_type = NULL,
                               user_type = NULL,
                               product_name = NULL,
                               direction = NULL,
                               line_public_code = NULL,
                               operator_noc = NULL) {
  keep <- vapply(netex_list, function(x) {
    m <- x$meta
    ok <- TRUE
    eq <- function(val, target) {
      if (is.null(target)) return(TRUE)
      !is.na(val) && tolower(val) %in% tolower(target)
    }
    ok <- ok && eq(m$trip_type, trip_type)
    ok <- ok && eq(m$user_type, user_type)
    ok <- ok && eq(m$direction, direction)
    ok <- ok && (is.null(line_public_code) ||
      any(tolower(c(m$line_public_code, x$lines$line_public_code)) %in% tolower(line_public_code)))
    ok <- ok && eq(m$operator_noc, operator_noc)
    if (!is.null(product_name)) {
      ok <- ok && !is.na(m$product_name) &&
        grepl(product_name, m$product_name, ignore.case = TRUE)
    }
    ok
  }, logical(1))
  netex_list[keep]
}


#' Summarise a set of NeTEx fare files (and optionally match to GTFS)
#'
#' Produces a high level report of what is in a collection of NeTEx fare files:
#' how many files, operators and lines are covered, the mix of products, trip
#' types and passenger types, and how many files describe a usable zonal fare
#' triangle. If a GTFS object is supplied it also reports, in both directions,
#' how well the two fit: the lines with fares but no timetable, and the routes
#' with a timetable but no fares, each with the reason.
#'
#' Choose the fares you will convert with `trip_type`, `user_type` and
#' `product_name`, or a route will count as having fares when all it has is, for
#' example, a child's ticket. Routes like that are then given the reason "only
#' other kinds of fare".
#'
#' @param netex_list list of parsed NeTEx fare objects, from
#'   [netex_read_fares_multiple()].
#' @param gtfs optional GTFS object; if supplied, the match with the timetable
#'   is included.
#' @param trip_type,user_type,product_name,direction optional filters, as in
#'   [netex_filter_fares()].
#' @param operator_wide logical, count singles and returns that name no line?
#'   See [netex_match_routes()].
#' @return a list with elements `overview` (named numeric summary),
#'   `by_product`, `by_trip_type`, `by_user_type` (data.tables of counts) and,
#'   when `gtfs` is given:
#'   \describe{
#'     \item{match}{the [netex_match_routes()] table.}
#'     \item{unmatched}{distinct operator/line pairs with no GTFS route.}
#'     \item{fares_without_timetable}{those pairs with the number of `files`, the
#'       `reason` and the `other_operator` that runs the line, if one does.
#'       `line_public_code` is `NA` for fares that name no line.}
#'     \item{timetables_without_fares}{the GTFS routes with no fares: `route_id`,
#'       `operator_noc`, `line`, number of `trips` (where the GTFS has them), the
#'       `reason`, and `possible_fares`, the operator's singles and returns that
#'       name no line but cover the stops of the route.}
#'   }
#'   The list is returned invisibly after printing a short summary.
#'
#' @section Reasons for fares without a timetable:
#' \describe{
#'   \item{line is outside the area of the timetable}{Fewer than half of the
#'     stops in the fares are used in the GTFS. The operator also runs in another
#'     region, whose timetable you need.}
#'   \item{another operator runs this line}{The GTFS has the line at the same
#'     stops, under another operator that has fares of its own. Often the line
#'     has changed hands and the old fares are still published.}
#'   \item{line not in the operator's timetable}{The stops are in the GTFS and so
#'     is the operator, but not the line. It may have ended, be seasonal, or be
#'     in another region's file or another source of timetables.}
#'   \item{operator not in the timetable}{As above, but the GTFS has nothing from
#'     the operator.}
#'   \item{stops differ from the timetable}{The operator has a line with this
#'     number, but the two have no stop in common.}
#'   \item{no prices in the file}{The operator published a file without prices.}
#'   \item{fare names no line}{See `operator_wide` in [netex_match_routes()].}
#' }
#'
#' @section Reasons for timetables without fares:
#' \describe{
#'   \item{operator has no fares files}{Nothing from the operator is in the
#'     fares.}
#'   \item{line not in the operator's fares files}{The operator has published
#'     fares, but not for this line. Common for school buses.}
#'   \item{only other kinds of fare}{The line has fares, but not of the kind you
#'     chose, for example only for under 19s.}
#'   \item{only fares that name no line}{The operator has singles or returns that
#'     may be valid here, listed in `possible_fares`. Check them before you use
#'     `operator_wide = TRUE`, as they can be excess fares or donations.}
#'   \item{fares for this line have no prices}{The operator published a file
#'     without prices.}
#' }
#' @export
netex_fares_report <- function(netex_list, gtfs = NULL, trip_type = NULL,
                               user_type = NULL, product_name = NULL,
                               direction = NULL, operator_wide = FALSE) {
  fails <- netex_read_failures(netex_list)
  everything <- netex_list
  netex_list <- netex_filter_fares(netex_list, trip_type = trip_type,
                                   user_type = user_type,
                                   product_name = product_name,
                                   direction = direction)
  if (length(netex_list) == 0) {
    warning("No NeTEx fare files matched the requested filters.")
    return(invisible(NULL))
  }
  types <- netex_fare_types(netex_list)

  count_by <- function(col) {
    d <- types[, .N, by = col]
    data.table::setorder(d, -N)
    d
  }

  fare_kind <- if ("fare_kind" %in% names(types)) types$fare_kind else rep(NA_character_, nrow(types))
  lines <- unique(netex_file_lines(netex_list)[, c("operator_noc", "line")])
  overview <- c(
    files = nrow(types),
    failed_to_parse = nrow(fails),
    operators = length(unique(types$operator_noc)),
    lines = sum(!is.na(lines$line)),
    zonal_fares = sum(fare_kind == "zonal", na.rm = TRUE),
    flat_fares = sum(fare_kind == "flat", na.rm = TRUE),
    no_fares = sum(types$n_prices == 0 | is.na(types$n_prices))
  )

  out <- list(
    overview = overview,
    by_product = count_by("product_name"),
    by_trip_type = count_by("trip_type"),
    by_user_type = count_by("user_type")
  )

  if (!is.null(gtfs)) {
    m <- netex_match_routes(netex_list, gtfs, operator_wide = operator_wide)
    out$match <- m
    key <- paste(m$operator_noc, m$line_public_code)
    named <- !is.na(m$line_public_code)
    out$fares_without_timetable <- netex_fares_left(m)
    out$unmatched <- out$fares_without_timetable[, c("operator_noc", "line_public_code")]
    r <- netex_gtfs_routes(gtfs)
    has <- r$route_id %in% m$route_id
    trips <- netex_route_trips(gtfs, r)
    out$timetables_without_fares <- netex_routes_left(m, netex_list, gtfs, everything)

    matched_key <- unique(key[m$matched & named])
    overview["lines_matched"] <- length(matched_key)
    overview["lines_unmatched"] <- length(setdiff(unique(key[named]), matched_key))
    overview["routes"] <- nrow(r)
    overview["routes_with_fares"] <- sum(has)
    overview["routes_without_fares"] <- sum(!has)
    if (!is.null(gtfs$trips)) {
      overview["trips_with_fares_percent"] <- round(100 * sum(trips[has]) / max(sum(trips), 1), 1)
    }
    out$overview <- overview
  }

  message("NeTEx fares report")
  message("  files:            ", overview["files"],
          "  (failed to parse: ", overview["failed_to_parse"], ")")
  message("  operators:        ", overview["operators"])
  message("  lines:            ", overview["lines"])
  message("  zonal fare files: ", overview["zonal_fares"])
  message("  flat  fare files: ", overview["flat_fares"])
  if (!is.null(gtfs)) {
    reasons <- function(x) {
      n <- sort(table(x$reason), decreasing = TRUE)
      for (i in names(n)) message("    ", format(n[[i]], width = 6), "  ", i)
    }
    message("  lines matched to GTFS route: ", overview["lines_matched"],
            " / ", overview["lines_matched"] + overview["lines_unmatched"])
    message("  fares without a timetable: ", overview["lines_unmatched"], " lines")
    reasons(out$fares_without_timetable[!is.na(out$fares_without_timetable$line_public_code), ])
    message("  timetables without fares: ", overview["routes_without_fares"],
            " / ", overview["routes"], " routes",
            if (!is.null(gtfs$trips)) paste0(" (", 100 - overview["trips_with_fares_percent"], "% of trips)"))
    reasons(out$timetables_without_fares)
  }
  invisible(out)
}


#' Lines with fares but no timetable
#' @param m output of [netex_match_routes()].
#' @return data.table, one row for each operator and line with no route.
#' @noRd
netex_fares_left <- function(m) {
  key <- paste(m$operator_noc, m$line_public_code)
  u <- m[!key %in% key[m$matched], ]
  # A line can have a file with no prices among others that do have them
  u <- u[order(u$reason == "no prices in the file"), ]
  u <- u[, list(files = length(unique(idx)), reason = reason[1],
                other_operator = other_operator[1]),
         by = c("operator_noc", "line_public_code")]
  u[order(-u$files), ]
}


#' Number of trips on each route
#' @param gtfs a GTFS object.
#' @param routes output of `netex_gtfs_routes()`.
#' @noRd
netex_route_trips <- function(gtfs, routes) {
  if (is.null(gtfs$trips)) return(rep(NA_integer_, nrow(routes)))
  tabulate(match(as.character(gtfs$trips$route_id), routes$route_id), nrow(routes))
}


#' Routes with a timetable but no fares
#'
#' @param m output of [netex_match_routes()] for `netex_list`.
#' @param netex_list the chosen fares.
#' @param gtfs a GTFS object.
#' @param everything the fares before any were filtered out, to tell a line with
#'   only other kinds of fare from one with none.
#' @return data.table, one row for each route that is not in `m`.
#' @noRd
netex_routes_left <- function(m, netex_list, gtfs, everything = netex_list) {
  r <- netex_gtfs_routes(gtfs)
  r$trips <- netex_route_trips(gtfs, r)
  w <- r[!r$route_id %in% m$route_id, ]
  on_route <- netex_route_stops(gtfs)

  # Files of the operator that could be for these routes, if the stops agree
  candidates <- function(x, wanted, by) {
    ll <- netex_file_lines(x)
    ll$op_key <- toupper(ll$operator_noc)
    ll$line_key <- netex_line_key(ll$line)
    p <- merge(unique(ll[wanted(ll), c("idx", by), with = FALSE]),
               w[, c("route_id", by), with = FALSE], by = by, allow.cartesian = TRUE)
    ids <- sort(unique(p$idx))
    p$share <- netex_share_of_route(
      data.table::data.table(idx = match(p$idx, ids), route_id = p$route_id),
      on_route, netex_file_stops(x[ids]))
    p
  }
  same_line <- function(x) {
    p <- candidates(x, function(ll) !is.na(ll$line) & nzchar(ll$line_key),
                    c("op_key", "line_key"))
    p$route_id[is.na(p$share) | p$share > 0]
  }
  chosen <- same_line(netex_list)
  other <- if (length(everything) == length(netex_list)) character() else same_line(everything)

  # Tickets for the whole network that would fit
  types <- netex_fare_types(netex_list)
  p <- candidates(netex_list, function(ll) {
    is.na(ll$line) & types$trip_type[ll$idx] %in% c("single", "return") &
      !is.na(types$n_prices[ll$idx]) & types$n_prices[ll$idx] > 0
  }, "op_key")
  p <- p[is.na(p$share) | p$share >= 0.9, ]
  price <- vapply(netex_list[p$idx], function(x) {
    paste(format(range(x$fares$amount), nsmall = 2, trim = TRUE)[
      seq_len(min(2, length(unique(x$fares$amount))))], collapse = " to ")
  }, character(1))
  p$ticket <- paste0(types$product_name[p$idx], " (", price, ")")
  p <- p[, list(ticket = paste(sort(unique(ticket)), collapse = "; ")), by = "route_id"]
  w$possible_fares <- p$ticket[match(w$route_id, p$route_id)]

  w$reason <- ifelse(!w$op_key %in% toupper(netex_file_lines(everything)$operator_noc),
                     "operator has no fares files",
    ifelse(w$route_id %in% chosen, "fares for this line have no prices",
    ifelse(w$route_id %in% other, "only other kinds of fare",
    ifelse(!is.na(w$possible_fares), "only fares that name no line",
           "line not in the operator's fares files"))))
  w <- w[order(-w$trips), ]
  data.table::data.table(route_id = w$route_id, operator_noc = w$noc, line = w$line,
                         trips = w$trips, reason = w$reason,
                         possible_fares = w$possible_fares)
}


#' Warn about fares with no timetable and timetables with no fares
#'
#' One warning for each side, with the number for each reason and some examples.
#' @param m,netex_list,gtfs,everything see `netex_routes_left()`.
#' @noRd
netex_warn_gaps <- function(m, netex_list, gtfs, everything = netex_list) {
  why <- function(reason, example) {
    n <- sort(table(reason), decreasing = TRUE)
    paste(vapply(names(n), function(i) {
      e <- unique(example[reason == i])
      paste0("  ", n[[i]], ": ", i, " (", paste(utils::head(e, 3), collapse = ", "),
             if (length(e) > 3) ", ...", ")")
    }, character(1)), collapse = "\n")
  }
  advice <- function(x, reasons) {
    hint <- c(
      "line is outside the area of the timetable" =
        "Add the timetable of the next region to use the fares of lines outside the area.",
      "another operator runs this line" =
        "Fares of another operator are only used if the route has none of its own.",
      "only fares that name no line" =
        "Column 'possible_fares' of the report lists tickets that may be valid, to check.")
    paste0("\n", c(hint[names(hint) %in% reasons],
                   paste0("See '", x, "' in netex_fares_report() for the full list.")),
           collapse = "")
  }

  f <- netex_fares_left(m)
  f <- f[!is.na(f$line_public_code), ]
  if (nrow(f) > 0) {
    n_lines <- nrow(unique(m[!is.na(m$line_public_code), c("operator_noc", "line_public_code")]))
    warning("Fares without a timetable: ", nrow(f), " of ", n_lines,
            " lines, which were not used.\n",
            why(f$reason, paste(f$operator_noc, f$line_public_code)),
            advice("fares_without_timetable", f$reason), call. = FALSE)
  }
  w <- netex_routes_left(m, netex_list, gtfs, everything)
  if (nrow(w) > 0) {
    n_trips <- if (is.null(gtfs$trips)) 0 else nrow(gtfs$trips)
    warning("Timetables without fares: ", nrow(w), " of ", nrow(gtfs$routes), " routes",
            if (n_trips > 0) paste0(" (", round(100 * sum(w$trips) / n_trips, 1), "% of trips)"),
            ".\n", why(w$reason, paste(w$operator_noc, w$line)),
            advice("timetables_without_fares", w$reason), call. = FALSE)
  }
  invisible(NULL)
}


#' Every operator and line in a set of NeTEx files
#'
#' @param netex_list list of parsed NeTEx fare objects.
#' @return data.table, one row per file and line. `line` is `NA` for fares that
#'   cover an operator's whole network.
#' @noRd
netex_file_lines <- function(netex_list) {
  out <- data.table::rbindlist(lapply(unname(netex_list), function(x) {
    l <- x$lines
    if (is.null(l) || nrow(l) == 0) l <- x$meta
    list(operator_noc = as.character(l$operator_noc),
         line = as.character(l$line_public_code))
  }), idcol = "idx")
  out$line[!nzchar(trimws(out$line))] <- NA_character_
  out
}


#' Simplify a line number so that spellings can be compared
#'
#' Ignores case, spaces, punctuation and leading zeros, so "x01" is "X1".
#' @param x character vector of line numbers.
#' @noRd
netex_line_key <- function(x) {
  x <- gsub("[^A-Z0-9]+", "", toupper(as.character(x)))
  gsub("(?<![0-9])0+(?=[0-9])", "", x, perl = TRUE)
}


#' Routes of a GTFS object with their operator code and line number
#'
#' The National Operator Code is the `agency_id` in feeds made by
#' [transxchange2gtfs()], but the feeds that the Bus Open Data Service makes
#' keep it in `agency_noc` and use their own `agency_id`.
#' @param gtfs a GTFS object.
#' @noRd
netex_gtfs_routes <- function(gtfs) {
  r <- data.table::as.data.table(gtfs$routes)
  id <- if ("agency_id" %in% names(r)) as.character(r$agency_id) else rep(NA_character_, nrow(r))
  noc <- id
  if ("agency_noc" %in% names(gtfs$agency)) {
    found <- as.character(gtfs$agency$agency_noc)[match(id, as.character(gtfs$agency$agency_id))]
    ok <- !is.na(found) & nzchar(found)
    noc[ok] <- found[ok]
  }
  line <- as.character(r$route_short_name)
  line[!nzchar(trimws(line))] <- NA_character_
  data.table::data.table(route_id = as.character(r$route_id), agency_id = id,
                         noc = noc, op_key = toupper(noc), line = line,
                         line_key = netex_line_key(line))
}


#' Stops served by each GTFS route
#' @param gtfs a GTFS object.
#' @return data.table of `route_id` and `stop_id`, or `NULL` where the object
#'   has no trips and stop times.
#' @noRd
netex_route_stops <- function(gtfs) {
  if (is.null(gtfs$trips) || is.null(gtfs$stop_times)) return(NULL)
  st <- data.table::data.table(trip = as.character(gtfs$stop_times$trip_id),
                               stop_id = as.character(gtfs$stop_times$stop_id))
  st$route_id <- as.character(gtfs$trips$route_id)[
    match(st$trip, as.character(gtfs$trips$trip_id))]
  st <- st[!is.na(st$route_id), ]
  unique(st, by = c("route_id", "stop_id"))[, c("route_id", "stop_id")]
}


#' Stops in the fares of each NeTEx file
#' @param netex_list list of parsed NeTEx fare objects.
#' @return data.table of `idx` and `stop_id`.
#' @noRd
netex_file_stops <- function(netex_list) {
  out <- data.table::rbindlist(lapply(unname(netex_list), function(x) {
    s <- x$zones$stop_id
    if (length(s) == 0) s <- x$stops$stop_id
    list(stop_id = unique(as.character(s)))
  }), idcol = "idx")
  if (nrow(out) == 0) {
    out <- data.table::data.table(idx = integer(), stop_id = character())
  }
  out
}


#' Share of the stops on a route that are in the fares of a file
#' @param m data.table with `idx` and `route_id`, the pairs to compare.
#' @param on_route output of `netex_route_stops()`.
#' @param in_file output of `netex_file_stops()`.
#' @return a number from 0 to 1 for each row of `m`, or `NA` where the GTFS or
#'   the file lists no stops.
#' @noRd
netex_share_of_route <- function(m, on_route, in_file) {
  if (is.null(on_route) || nrow(m) == 0) return(rep(NA_real_, nrow(m)))
  p <- unique(m[, c("idx", "route_id")])
  s <- on_route[p, on = "route_id", allow.cartesian = TRUE, nomatch = NULL]
  n_stops <- s[, .N, by = c("idx", "route_id")]
  s <- s[in_file, on = c("idx", "stop_id"), nomatch = NULL]
  s <- s[, .N, by = c("idx", "route_id")]
  key <- paste(m$idx, m$route_id)
  n <- s$N[match(key, paste(s$idx, s$route_id))]
  n[is.na(n)] <- 0L
  out <- n / n_stops$N[match(key, paste(n_stops$idx, n_stops$route_id))]
  out[!m$idx %in% in_file$idx] <- NA_real_
  out
}


#' Match NeTEx fare lines to GTFS routes
#'
#' Joins each parsed NeTEx fare object to the routes it gives fares for. NeTEx
#' and GTFS share no route identifier, so the match uses the operator, the
#' public line number and the stops. The ways to match, best first, are given in
#' `match_type`:
#' \describe{
#'   \item{operator and line}{The National Operator Code and the line number are
#'     the same. Codes are taken from `agency_noc` in `agency` where the GTFS
#'     has it, otherwise from `agency_id`.}
#'   \item{operator and similar line}{As above, but the line number is written
#'     differently ("061" and "61", "x1" and "X1").}
#'   \item{operator-wide fare}{Only with `operator_wide = TRUE`: a single or
#'     return that names no line, for a route of that operator which has no such
#'     ticket of its own, and has nearly all its stops in the area of the fare.}
#'   \item{line and stops}{The operator differs, but the line number is the same
#'     and the fares cover at least `min_overlap` of the stops of a route that
#'     has no other match. This finds lines whose fares are published under the
#'     code of a sister company.}
#'   \item{line only}{Only for a GTFS without `trips` and `stop_times`: the
#'     line number is the same, only one operator in the GTFS uses it, and the
#'     GTFS has no routes of the operator in the fares.}
#' }
#' Where the GTFS has `trips` and `stop_times`, a match always needs at least one
#' stop in common, as an operator can use one number for lines in two towns.
#'
#' @param netex_list list of parsed NeTEx fare objects.
#' @param gtfs a GTFS object (named list) containing at least `routes` (with
#'   `route_id`, `route_short_name`, `agency_id`), and ideally `agency`,
#'   `trips` and `stop_times`.
#' @param operator_wide logical, should singles and returns that name no line be
#'   matched to the operator's routes? Default `FALSE`, because as well as real
#'   flat fares these include excess fares, donations and staff discounts that
#'   operators label as adult singles. Choose the products you want with
#'   [netex_filter_fares()] first. Passes that name no line are never matched.
#' @param min_overlap number from 0 to 1, the share of a route's stops that must
#'   be in the fares of another operator for a "line and stops" match.
#' @return a data.table with columns `idx` (index into `netex_list`),
#'   `operator_noc`, `line_public_code`, `route_id`, `matched` (logical),
#'   `match_type`, `reason` (why there is no match, see [netex_fares_report()]),
#'   `other_operator` (who runs the line, where the reason is that another
#'   operator does), and the attributes of the product. A file has one row for each route it matches, so can have
#'   several. A line in a file that matches nothing has one row, with
#'   `route_id = NA`.
#' @export
netex_match_routes <- function(netex_list, gtfs, operator_wide = FALSE,
                               min_overlap = 0.7) {
  routes <- netex_gtfs_routes(gtfs)
  on_route <- netex_route_stops(gtfs)
  if (!is.null(on_route)) n_route <- on_route[, .N, by = "route_id"]

  types <- netex_fare_types(netex_list)
  ll <- netex_file_lines(netex_list)
  ll$op_key <- toupper(ll$operator_noc)
  ll$line_key <- netex_line_key(ll$line)
  ll$row <- seq_len(nrow(ll))
  ll$ticket <- paste(types$trip_type, types$user_type)[ll$idx]
  priced <- !is.na(types$n_prices) & types$n_prices > 0
  use <- ll[priced[ll$idx], ]

  in_file <- netex_file_stops(netex_list)
  share_of_route <- function(m) netex_share_of_route(m, on_route, in_file)
  cols <- c("row", "idx", "route_id")
  link <- function(x, by_x, by_r) {
    m <- merge(x, routes[, unique(c("route_id", by_r)), with = FALSE],
               by.x = by_x, by.y = by_r, allow.cartesian = TRUE)
    m[, cols, with = FALSE]
  }
  far <- integer()   # rows of ll where only the stops ruled out a match
  near <- function(m) {
    ok <- share_of_route(m)
    ok <- is.na(ok) | ok > 0
    far <<- c(far, m$row[!ok])
    m[ok, ]
  }

  # 1. operator and line, as written
  named <- use[!is.na(use$line), ]
  m1 <- near(link(named, c("op_key", "line"), c("op_key", "line")))
  # 2. operator and line, allowing for spelling
  rest <- named[!named$row %in% m1$row & nzchar(named$line_key), ]
  m2 <- near(link(rest, c("op_key", "line_key"), c("op_key", "line_key")))

  # 3. singles and returns for all of an operator's lines
  whole <- use[is.na(use$line) & types$trip_type[use$idx] %in% c("single", "return"), ]
  m3 <- m1[0, ]
  if (operator_wide && nrow(whole) > 0) {
    m3 <- link(whole, "op_key", "op_key")
    share <- share_of_route(m3)
    ok <- is.na(share) | share >= 0.9
    far <- c(far, m3$row[!ok])
    m3 <- m3[ok, ]
    own <- rbind(m1, m2)
    own <- paste(own$route_id, ll$ticket[own$row])
    m3 <- m3[!paste(m3$route_id, ll$ticket[m3$row]) %in% own, ]
  }

  # 4. another operator's fares for the same line and stops
  m4 <- m5 <- m1[0, ]
  left <- routes[!routes$route_id %in% c(m1$route_id, m2$route_id, m3$route_id) &
                   nzchar(routes$line_key) & !is.na(routes$line), ]
  one_line <- named$idx[!named$idx %in% named$idx[duplicated(named$idx)]]
  alone <- named[named$idx %in% one_line & nzchar(named$line_key), ]
  if (!is.null(on_route) && nrow(left) > 0 && nrow(alone) > 0) {
    p <- merge(alone, left[, c("route_id", "line_key", "op_key")], by = "line_key",
               allow.cartesian = TRUE, suffixes = c("", "_route"))
    p <- p[p$op_key != p$op_key_route | is.na(p$op_key_route), ]
    if (nrow(p) > 0) {
      # Directions are in separate files, so add up the files of each operator
      s <- on_route[unique(p[, c("idx", "route_id", "op_key")]), on = "route_id",
                    allow.cartesian = TRUE, nomatch = NULL]
      s <- s[in_file, on = c("idx", "stop_id"), nomatch = NULL]
      g <- unique(s[, c("route_id", "op_key", "stop_id")])[, .N, by = c("route_id", "op_key")]
      g$share <- g$N / n_route$N[match(g$route_id, n_route$route_id)]
      g <- g[g$share >= min_overlap & g$N > 1, ]
      g <- g[order(-g$share), ]
      g <- g[!duplicated(g$route_id), ]
      p <- p[paste(p$route_id, p$op_key) %in% paste(g$route_id, g$op_key), ]
      p <- p[paste(p$idx, p$route_id) %in% paste(s$idx, s$route_id), ]
      m4 <- p[, cols, with = FALSE]
    }
  }
  # 5. no stops to compare, and nothing else the line could be
  if (is.null(on_route)) {
    sole <- unique(routes[, c("line", "op_key")])
    sole <- sole$line[!sole$line %in% sole$line[duplicated(sole$line)]]
    r5 <- named[!named$op_key %in% routes$op_key & named$line %in% sole, ]
    m5 <- link(r5, "line", "line")
  }

  types_of <- c("operator and line", "operator and similar line",
                "operator-wide fare", "line and stops", "line only")
  got <- data.table::rbindlist(lapply(1:5, function(i) {
    cbind(list(m1, m2, m3, m4, m5)[[i]], how = rep(i, nrow(list(m1, m2, m3, m4, m5)[[i]])))
  }))
  got <- got[order(got$how), ]
  got <- got[!duplicated(got[, c("row", "route_id")]), ]

  none <- ll[!ll$row %in% got$row, ]
  # For the lines left over, look at the stops of all the operator's files for
  # the line: does another operator run it, or is it outside the timetable?
  none$other_operator <- NA_character_
  outside <- rep(FALSE, nrow(none))
  look <- none[!is.na(none$line) & priced[none$idx], ]
  if (!is.null(on_route) && nrow(look) > 0) {
    s <- merge(look[, c("idx", "op_key", "line_key")], in_file, by = "idx",
               allow.cartesian = TRUE)
    s <- unique(s[, c("op_key", "line_key", "stop_id")])
    known <- s[, list(share = mean(stop_id %in% on_route$stop_id)),
               by = c("op_key", "line_key")]
    none_key <- paste(none$op_key, none$line_key)
    outside <- none_key %in% paste(known$op_key, known$line_key)[known$share < 0.5]

    p <- merge(unique(s[, c("op_key", "line_key")]),
               routes[!is.na(routes$line) & nzchar(routes$line_key),
                      c("route_id", "line_key", "op_key", "noc")],
               by = "line_key", allow.cartesian = TRUE, suffixes = c("", "_route"))
    p <- p[p$op_key != p$op_key_route | is.na(p$op_key_route), ]
    if (nrow(p) > 0) {
      h <- merge(p, on_route, by = "route_id", allow.cartesian = TRUE)
      h <- h[s, on = c("op_key", "line_key", "stop_id"), nomatch = NULL]
      h <- h[, .N, by = c("route_id", "op_key", "line_key", "noc")]
      h$share <- h$N / n_route$N[match(h$route_id, n_route$route_id)]
      h <- h[h$share >= min_overlap & h$N > 1, ]
      h <- h[order(-h$share), ]
      none$other_operator <- h$noc[match(none_key, paste(h$op_key, h$line_key))]
      none$other_operator[is.na(none$line) | !priced[none$idx]] <- NA_character_
    }
  }
  none$reason <- ifelse(!priced[none$idx], "no prices in the file",
    ifelse(!is.na(none$other_operator), "another operator runs this line",
    ifelse(outside, "line is outside the area of the timetable",
    ifelse(!none$op_key %in% routes$op_key, "operator not in the timetable",
    ifelse(none$row %in% far, "stops differ from the timetable",
    ifelse(!is.na(none$line), "line not in the operator's timetable",
    ifelse(none$row %in% whole$row & operator_wide, "lines have their own fares",
           "fare names no line")))))))

  row <- c(got$row, none$row)
  t <- types[ll$idx[row], ]
  out <- data.table::data.table(
    idx = ll$idx[row],
    operator_noc = ll$operator_noc[row],
    line_public_code = ll$line[row],
    direction = t$direction,
    product_name = t$product_name,
    trip_type = t$trip_type,
    user_type = t$user_type,
    route_id = c(got$route_id, rep(NA_character_, nrow(none))),
    match_type = c(types_of[got$how], rep(NA_character_, nrow(none))),
    reason = c(rep(NA_character_, nrow(got)), none$reason),
    other_operator = c(rep(NA_character_, nrow(got)), none$other_operator))
  out$matched <- !is.na(out$route_id)
  out[order(out$idx), ]
}
