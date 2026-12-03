# Detection and removal of duplicated vehicle journeys
#
# Feeds assembled from several publishers (or from several revisions of the
# same publisher's data) routinely describe one bus, train or ferry twice. The
# duplicate is a statement about the feed rather than about the road: it
# inflates every count made from the feed, but no extra vehicle runs.
#
# Removing them is only safe if two things are true of a pair of trips: they
# really are the same journey, and the copy being removed runs on no date that
# the copy being kept does not. This file tests both, and removes nothing
# unless both hold.


#' Parse a GTFS date column
#'
#' GTFS dates arrive as `Date`, `IDate`, an eight digit integer (`fread` on a
#' raw feed) or "YYYYMMDD"/"YYYY-MM-DD" text, depending on how the feed was
#' read. `as.Date()` alone silently fails or errors on some of these.
#'
#' @param x a vector of dates
#' @return a Date vector
#'
#' @noRd
gtfs_as_date <- function(x) {
  if (inherits(x, "Date")) {
    return(as.Date(x))
  }
  if (is.numeric(x)) {
    return(as.Date(as.character(x), format = "%Y%m%d"))
  }
  if (is.character(x)) {
    nonmiss <- x[!is.na(x) & nzchar(x)]
    if (length(nonmiss) > 0 && all(grepl("^[0-9]{8}$", nonmiss))) {
      return(as.Date(x, format = "%Y%m%d"))
    }
    return(as.Date(x, format = "%Y-%m-%d"))
  }
  as.Date(x)
}


#' The dates each service actually operates on
#'
#' Expands `calendar.txt` and `calendar_dates.txt` into one row per service per
#' operating date, using GTFS semantics: the day-of-week flags apply inside
#' `start_date` to `end_date`, `exception_type = 2` removes a date and
#' `exception_type = 1` adds one (including dates outside the calendar range,
#' and for services that have no `calendar.txt` row at all).
#'
#' Dates are returned as integers (days since 1970-01-01) because the callers
#' only ever test them for equality and the tables involved can be very large.
#'
#' @param gtfs a gtfs object
#' @param service_ids optional character vector, expand only these services
#' @return a data.table of `service_id` and `date`
#'
#' @noRd
service_operating_dates <- function(gtfs, service_ids = NULL) {
  dow <- c("monday", "tuesday", "wednesday", "thursday", "friday",
           "saturday", "sunday")

  base <- data.table::data.table(service_id = character(0), date = integer(0))

  cal <- gtfs$calendar
  if (!is.null(cal) && nrow(cal) > 0 && all(dow %in% names(cal))) {
    cal <- as.data.frame(cal)
    cal$service_id <- as.character(cal$service_id)
    if (!is.null(service_ids)) {
      cal <- cal[cal$service_id %in% service_ids, , drop = FALSE]
    }
  } else {
    cal <- NULL
  }

  if (!is.null(cal) && nrow(cal) > 0) {
    start_int <- as.integer(gtfs_as_date(cal$start_date))
    end_int <- as.integer(gtfs_as_date(cal$end_date))
    len <- end_int - start_int + 1L
    ok <- !is.na(start_int) & !is.na(end_int) & !is.na(len) & len > 0L

    if (any(ok)) {
      rows <- which(ok)
      idx <- rep(rows, len[ok])
      dates <- rep(start_int[ok], len[ok]) + (sequence(len[ok]) - 1L)
      # 1970-01-01 was a Thursday, so day 0 must map to weekday 4
      wday <- ((dates + 3L) %% 7L) + 1L

      flags <- matrix(unlist(lapply(dow, function(d) {
        v <- cal[[d]]
        if (is.logical(v)) as.integer(v) else suppressWarnings(as.integer(as.character(v)))
      }), use.names = FALSE), ncol = 7L)

      runs <- flags[cbind(idx, wday)]
      runs <- !is.na(runs) & runs == 1L
      base <- data.table::data.table(service_id = cal$service_id[idx][runs],
                                     date = dates[runs])
    }
  }

  cd <- gtfs$calendar_dates
  if (!is.null(cd) && nrow(cd) > 0) {
    cd <- data.table::data.table(
      service_id = as.character(cd$service_id),
      date = as.integer(gtfs_as_date(cd$date)),
      exception_type = suppressWarnings(as.integer(cd$exception_type)))
    if (!is.null(service_ids)) {
      cd <- cd[service_id %in% service_ids]
    }
    cd <- cd[!is.na(date) & !is.na(exception_type)]
    # a date can only be added or removed once per service
    cd <- unique(cd, by = c("service_id", "date", "exception_type"))

    rem <- cd[exception_type == 2L, list(service_id, date)]
    add <- cd[exception_type == 1L, list(service_id, date)]
    if (nrow(rem) > 0) {
      base <- base[!rem, on = c("service_id", "date")]
    }
    if (nrow(add) > 0) {
      base <- unique(data.table::rbindlist(list(base, add)))
    }
  }

  base[]
}


#' Convert a GTFS time column to seconds, treating blanks as missing
#'
#' @param x a stop_times time column
#' @return numeric seconds since midnight, NA where no time is given
#'
#' @noRd
gtfs_time_secs_strict <- function(x) {
  secs <- suppressWarnings(gtfs_time_to_seconds(x))
  if (is.character(x)) {
    secs[!nzchar(x)] <- NA_real_
  }
  secs[is.na(x)] <- NA_real_
  secs
}


#' A grouping key for the operator of a route
#'
#' `agency_id` identifies an agency *record*, not an operator, and one operator
#' is regularly filed under several records in the same feed. Grouping on the
#' record therefore splits a service published twice by one operator into two
#' groups, where it can never be recognised as duplicated. Comparing the
#' operator's name instead re-joins them.
#'
#' The name is normalised to lower case with runs of non alphanumeric
#' characters collapsed to a single space, so "Go-Ahead London" and "Go Ahead
#' London" are one operator. An agency with no usable name falls back to its
#' `agency_id`, which leaves it grouped exactly as it was before.
#'
#' `"noc"` goes further and asks Traveline's register which company each record
#' belongs to, which catches the pairs no comparison of the feed's own text
#' can: TNDS files Stagecoach London both as `ELBG` and, where the operator
#' reference was never resolved to a code, as `IF` named "EAST LONDON BUS &
#' COACH COMPANY LIMITED". The two share no name and no id, and the register
#' says they are one operator.
#'
#' @param gtfs a gtfs object
#' @param agency_id character, the agency id of each route, already aligned to
#'   the trips being grouped
#' @param match_operator "name", "agency_id" or "noc"
#' @param noc the NOC database from [get_noc()], required for "noc"
#' @return a character vector the same length as `agency_id`
#' @noRd
operator_key <- function(gtfs, agency_id, match_operator = "name",
                         noc = NULL) {
  if (identical(match_operator, "agency_id")) {
    return(agency_id)
  }
  ag <- gtfs$agency
  if (is.null(ag) || nrow(ag) == 0 || !"agency_name" %in% names(ag)) {
    return(agency_id)
  }
  ag <- as.data.frame(ag)
  nm <- if ("agency_id" %in% names(ag)) {
    as.character(ag$agency_name)[match(agency_id, as.character(ag$agency_id))]
  } else if (nrow(ag) == 1L) {
    # a single agency needs no id: every route belongs to it
    rep(as.character(ag$agency_name)[1], length(agency_id))
  } else {
    return(agency_id)
  }

  if (identical(match_operator, "noc")) {
    return(noc_operator_key(agency_id, nm, noc))
  }

  nm <- tolower(gsub("[^[:alnum:]]+", " ", nm))
  nm <- trimws(nm)
  # an agency with no usable name keeps its id, so it groups as it did before
  bad <- is.na(nm) | !nzchar(nm)
  nm[bad] <- paste0("\ragency_id\r", agency_id[bad])
  nm
}


#' Remove duplicated trips from a GTFS object
#'
#' @description Finds trips that describe the same vehicle journey twice and
#'   removes the redundant copies, leaving the rest of the feed untouched. A
#'   duplicate is a property of the feed rather than of the road: two identical
#'   journeys on the same day is one vehicle described twice, and it inflates
#'   every count made from the feed.
#'
#' @param gtfs a gtfs object
#' @param match_route how much the routes of two trips must agree before they
#'   can be called duplicates. `"short_name"` (the default) requires the same
#'   operator, `route_type` and `route_short_name`, so the same service
#'   published twice under different `route_id`s is caught; `"route_id"`
#'   requires the identical `route_id`, which is stricter; `"none"` compares
#'   itineraries alone, which is the least cautious.
#' @param match_operator how two routes must agree on their operator when
#'   `match_route = "short_name"`. `"name"` (the default) compares the
#'   operator's name from `agency.txt`, ignoring case and punctuation;
#'   `"agency_id"` requires the identical `agency_id`, which is stricter; and
#'   `"noc"` asks Traveline's National Operator Codes register which company
#'   each agency record belongs to, which is the most complete. One operator is
#'   quite often filed under two `agency_id`s in the same feed - Arriva London
#'   North appears in the DfT's GTFS as both `OP401` (NOC `ARVA`) and `OP16197`
#'   (NOC `ALNO`) - and with `"agency_id"` its duplicate journeys land in
#'   different groups and survive.
#' @param fixed_track integer vector of `route_type`s whose journeys are
#'   identified by their two termini and the times there, rather than by every
#'   call in between. `c(0, 1, 2)` by default - tram, metro and rail. Two
#'   trains of one line cannot leave the same terminus at the same minute of
#'   the same day and arrive at the same terminus at the same minute and still
#'   be two trains, so on fixed track the exact test is stricter than the road
#'   requires: an operator that publishes one line twice writes the two copies
#'   from different working timetables, and they differ by a minute here and a
#'   call there without being two journeys. Buses are deliberately not in the
#'   default - a bus route's own vehicles can and do run a minute apart, so the
#'   same relaxation there would delete real service. Pass `integer(0)` to
#'   compare every mode on its whole itinerary, as before. The values are
#'   matched against `route_type` as the feed carries it, so a feed using the
#'   extended types (405 for a monorail, say) has to name those.
#' @param noc the NOC database, as returned by [get_noc()]. Required when
#'   `match_operator = "noc"` and ignored otherwise. It is a parameter rather
#'   than a download so that a caller deduplicating many feeds fetches it once.
#' @param match_block logical, whether `block_id` must agree before two trips
#'   can be called duplicates. `FALSE` by default, because feeds routinely fill
#'   `block_id` with a value generated per dataset revision rather than a
#'   stable reference to a vehicle's day: in the DfT's GTFS it is a 40
#'   character hash, so two copies of one journey never agree on it and
#'   requiring agreement would let every such duplicate through. Set `TRUE` for
#'   a feed whose `block_id` really does identify a vehicle block.
#' @param quiet logical, suppress the summary message
#' @return the gtfs object with duplicate trips, and their `stop_times` and
#'   `frequencies` rows, removed
#'
#' @details
#' Two trips are treated as the same journey only when all of the following
#' hold.
#'
#' 1. **Identical itineraries.** The whole sequence of (`stop_id`,
#'    `arrival_time`, `departure_time`) must match, in order, at every stop -
#'    together with `pickup_type` and `drop_off_type` where the feed supplies
#'    them. Times are compared as seconds since midnight, so times past
#'    24:00:00 and the different classes a time column can arrive in (lubridate
#'    Period, `ITime`, text) all compare correctly. Trips with fewer than two
#'    stops, or with fewer than two stops that carry a time, are never removed,
#'    because their signature is too weak to be sure.
#'
#'    On the modes named by `fixed_track` this test is relaxed to the first
#'    stop and its departure and the last stop and its arrival, for the reason
#'    given there. A trip carrying no time at one of its ends is not relaxed,
#'    because it has nothing to be relaxed to; it keeps the exact test rather
#'    than matching every other untimed end.
#' 2. **The same route**, to the degree set by `match_route` and
#'    `match_operator`.
#' 3. **The same trip attributes.** Where the feed has them, `direction_id`,
#'    `wheelchair_accessible` and `bikes_allowed` must agree - and `block_id`
#'    too when `match_block = TRUE`. Trips differing in any of these carry
#'    information that removal would lose: an accessible journey is not
#'    interchangeable with one not marked accessible.
#' 4. **Redundant operating dates.** `calendar.txt` and `calendar_dates.txt`
#'    are expanded to the actual dates each service runs, and a copy is removed
#'    only when every date it runs is also run by a copy that is kept. Nothing
#'    that would leave a date with less service than it started with is
#'    touched.
#'
#' The defaults of `match_operator` and `match_block` are deliberately the
#' looser of the two settings each offers, because the stricter reading turned
#' out to key identity on fields that carry no information about the road. Both
#' were measured against published timetables on the July 2026 DfT GTFS: with
#' `match_block = TRUE` and `match_operator = "agency_id"` the feed's copy of
#' First Bristol's 21 stayed at 5,816 journeys over a four week window against
#' the 3,296 its operator prints, and with the defaults it lands on 3,296
#' exactly - as does First Bristol's A1, at 6,916 against 6,916. Nationally the
#' defaults raise the trips removed from that feed from 3.2% to 5.2%. Restore
#' either setting for a feed that fills the field meaningfully.
#'
#' The fourth test is the one that matters most. GTFS models a school-term
#' journey and its school-holiday twin as two trips with identical times and
#' complementary calendars, which is correct modelling and not duplication; a
#' test that ignored dates would remove one of them and delete real service.
#' Where two copies overlap only partly, both are kept - trimming a calendar to
#' resolve the overlap would change service the caller did not ask to change.
#'
#' Trips listed in `frequencies.txt` are never removed. There the stop times
#' are a template rather than a journey, so two identical templates with
#' different headways are not duplicates.
#'
#' Only `trips`, `stop_times` and `frequencies` are altered, because leaving
#' the rows of a removed trip behind would make the feed invalid. Routes,
#' calendars, shapes and stops are left exactly as they were, even where a
#' removal leaves one unused - that is valid GTFS, and [gtfs_clean()] will tidy
#' it if the caller wants it tidied. With the default `match_route`, a service
#' published twice under two `route_id`s loses the trips of one of them, so
#' that `route_id` is left in `routes.txt` with no trips against it.
#'
#' Expanding the calendars is the expensive step, so it is done only for the
#' services of trips that have already matched on every other test.
#'
#' @examples
#' gtfs <- list(
#'   agency = data.frame(agency_id = "A1", agency_name = "One",
#'     agency_url = "https://example.com", agency_timezone = "Europe/London",
#'     stringsAsFactors = FALSE),
#'   stops = data.frame(stop_id = c("S1", "S2"), stop_name = c("s1", "s2"),
#'     stop_lat = c(51, 51.01), stop_lon = c(-1, -1.01),
#'     stringsAsFactors = FALSE),
#'   routes = data.frame(route_id = "R1", agency_id = "A1",
#'     route_short_name = "1", route_long_name = "one", route_type = 3L,
#'     stringsAsFactors = FALSE),
#'   trips = data.frame(route_id = c("R1", "R1"), service_id = c("SV1", "SV1"),
#'     trip_id = c("T1", "T2"), stringsAsFactors = FALSE),
#'   stop_times = data.frame(trip_id = c("T1", "T1", "T2", "T2"),
#'     arrival_time = c("10:00:00", "10:10:00", "10:00:00", "10:10:00"),
#'     departure_time = c("10:01:00", "10:11:00", "10:01:00", "10:11:00"),
#'     stop_id = c("S1", "S2", "S1", "S2"), stop_sequence = c(1L, 2L, 1L, 2L),
#'     stringsAsFactors = FALSE),
#'   calendar = data.frame(service_id = "SV1", monday = 1L, tuesday = 1L,
#'     wednesday = 1L, thursday = 1L, friday = 1L, saturday = 0L, sunday = 0L,
#'     start_date = as.Date("2024-01-01"), end_date = as.Date("2024-01-31"),
#'     stringsAsFactors = FALSE),
#'   calendar_dates = data.frame(service_id = character(),
#'     date = as.Date(character()), exception_type = integer(),
#'     stringsAsFactors = FALSE)
#' )
#' gtfs <- gtfs_deduplicate(gtfs, quiet = TRUE)
#' nrow(gtfs$trips)
#' @export
gtfs_deduplicate <- function(gtfs,
                             match_route = c("short_name", "route_id", "none"),
                             match_operator = c("name", "agency_id", "noc"),
                             match_block = FALSE,
                             fixed_track = c(0L, 1L, 2L),
                             noc = NULL,
                             quiet = FALSE) {
  match_route <- match.arg(match_route)
  match_operator <- match.arg(match_operator)
  if (identical(match_operator, "noc") && (is.null(noc) || nrow(noc) == 0)) {
    stop("match_operator = \"noc\" needs the NOC database: pass noc = get_noc()")
  }
  fixed_track <- suppressWarnings(as.integer(fixed_track))
  fixed_track <- fixed_track[!is.na(fixed_track)]

  if (is.null(gtfs$trips) || nrow(gtfs$trips) == 0 ||
      is.null(gtfs$stop_times) || nrow(gtfs$stop_times) == 0) {
    return(gtfs)
  }

  trip_id_all <- as.character(gtfs$trips$trip_id)
  if (anyDuplicated(trip_id_all) > 0) {
    warning("trips$trip_id is not unique, cannot deduplicate safely")
    return(gtfs)
  }

  st_names <- names(gtfs$stop_times)
  time_cols <- intersect(c("arrival_time", "departure_time"), st_names)
  if (length(time_cols) == 0) {
    warning("stop_times has no arrival_time or departure_time, cannot deduplicate safely")
    return(gtfs)
  }

  # Trips whose route runs on fixed track, and which therefore get the relaxed
  # journey signature. A feed with no routes table, or one that does not say
  # what mode a route is, gets no relaxation, which leaves it exactly as it was.
  ft_trips <- character(0)
  if (length(fixed_track) > 0 && !is.null(gtfs$routes) &&
      nrow(gtfs$routes) > 0 &&
      all(c("route_id", "route_type") %in% names(gtfs$routes))) {
    routes_rt <- as.data.frame(gtfs$routes)
    pos <- match(as.character(gtfs$trips$route_id),
                 as.character(routes_rt$route_id))
    trip_rt <- suppressWarnings(
      as.integer(as.character(routes_rt$route_type))[pos])
    ft_trips <- trip_id_all[!is.na(trip_rt) & trip_rt %in% fixed_track]
  }

  # ---- journey signatures ------------------------------------------------
  # Pull only the columns needed; stop_times can run to tens of millions of
  # rows and copying the rest of it is pure cost.
  st <- data.table::data.table(
    trip_id = as.character(gtfs$stop_times$trip_id),
    stop_id = as.character(gtfs$stop_times$stop_id))

  # Two granularities of the same station.
  #
  # NaPTAN gives a metro station a station-level code and a code per platform
  # - 9400ZZGLBUC, 9400ZZGLBUC1, 9400ZZGLBUC2 - and TNDS carries some systems
  # twice over, once against each. The copies are the same trains at the same
  # minutes: trips 740135 and 740136 of tnds_20231101 both leave Ibrox at
  # 06:27 and call at the same fifteen stations, and differ only in whether
  # the ids carry the platform suffix. Nothing else separates them, so the
  # itinerary test below reads them as different journeys and keeps both.
  #
  # In that snapshot it doubled the Glasgow Subway - 748 weekday trips for a
  # timetable of 374, and 720 tph at a Glasgow zone against a true 360 - and
  # did the same to the Docklands Light Railway and Sheffield Supertram. It is
  # invisible to a duplicate test keyed on stop_id, and invisible to a check
  # that counts trips, because the trips really are distinct rows.
  #
  # Only the signature is canonicalised, never the feed: a platform code
  # stands in as its station code where the feed holds both AND the two carry
  # the same name. Requiring the name keeps a stop whose id merely happens to
  # be a prefix of another's from being folded into it. 17 stations qualified
  # in tnds_20231101; Leytonstone, whose platforms have no station-level code
  # of their own, is untouched.
  if (!is.null(gtfs$stops) &&
        all(c("stop_id", "stop_name") %in% names(gtfs$stops))) {
    sid <- as.character(gtfs$stops$stop_id)
    snm <- as.character(gtfs$stops$stop_name)
    parent <- substr(sid, 1L, nchar(sid) - 1L)
    pos <- match(parent, sid)
    ok <- grepl("^9400", sid) & grepl("[0-9]$", sid) & nchar(sid) > 1L & !is.na(pos)
    idx <- which(ok)
    keep <- !is.na(snm[idx]) & !is.na(snm[pos[idx]]) & snm[idx] == snm[pos[idx]]
    idx <- idx[keep]
    if (length(idx) > 0) {
      hit <- match(st$stop_id, sid[idx])
      rows <- which(!is.na(hit))
      if (length(rows) > 0) {
        data.table::set(st, i = rows, j = "stop_id",
                        value = parent[idx][hit[rows]])
      }
    }
  }

  data.table::set(st, j = "TMP_seq",
                  value = if ("stop_sequence" %in% st_names) {
                    suppressWarnings(as.numeric(gtfs$stop_times$stop_sequence))
                  } else {
                    # no stop_sequence: fall back to the order of the rows
                    seq_len(nrow(st))
                  })

  arr <- if ("arrival_time" %in% time_cols) {
    gtfs_time_secs_strict(gtfs$stop_times$arrival_time)
  } else {
    rep(NA_real_, nrow(st))
  }
  dep <- if ("departure_time" %in% time_cols) {
    gtfs_time_secs_strict(gtfs$stop_times$departure_time)
  } else {
    rep(NA_real_, nrow(st))
  }
  data.table::set(st, j = "TMP_timed", value = !is.na(arr) | !is.na(dep))

  # NA and 0 mean the same thing in pickup_type/drop_off_type, so normalise
  # rather than let a blank block a removal that is otherwise certain
  boarding <- function(nm) {
    if (!nm %in% st_names) {
      return(NULL)
    }
    v <- as.character(gtfs$stop_times[[nm]])
    v[is.na(v) | !nzchar(v)] <- "0"
    v
  }

  data.table::set(st, j = "TMP_arr", value = arr)
  data.table::set(st, j = "TMP_dep", value = dep)
  pair_cols <- c("stop_id", "TMP_arr", "TMP_dep")
  for (nm in c("pickup_type", "drop_off_type")) {
    v <- boarding(nm)
    if (!is.null(v)) {
      data.table::set(st, j = paste0("TMP_", nm), value = v)
      pair_cols <- c(pair_cols, paste0("TMP_", nm))
    }
  }
  # Number each distinct (stop, times) pair and compare the numbers rather
  # than the text: identity is all that matters here, and interning a string
  # of ATCO code and timestamps for every one of tens of millions of calls
  # costs far more memory than the answer is worth.
  st[, TMP_pid := .GRP, by = pair_cols]
  data.table::setorderv(st, c("trip_id", "TMP_seq"))

  # On fixed track a journey is identified by where and when it starts and
  # ends, not by every call in between. Two trains of one line cannot leave the
  # same terminus at the same minute of the same day and arrive at the same
  # terminus at the same minute and still be two trains. Off the rails that
  # does not hold, so the signature there stays the whole itinerary.
  ends <- NULL
  if (length(ft_trips) > 0) {
    ends <- st[trip_id %in% ft_trips,
               list(ends = paste("\rends", data.table::first(stop_id),
                                 data.table::first(TMP_dep),
                                 data.table::last(stop_id),
                                 data.table::last(TMP_arr), sep = "\r"),
                    timed_ends = !is.na(data.table::first(TMP_dep)) &
                      !is.na(data.table::last(TMP_arr))),
               by = "trip_id"]
    # A trip with no time at one of its ends has nothing to relax to, so it
    # keeps the exact test rather than matching every other untimed end
    ends <- ends[timed_ends == TRUE]
  }

  st[, (setdiff(pair_cols, "stop_id")) := NULL]
  st[, stop_id := NULL]
  rm(arr, dep)

  sig <- st[, list(sig = paste(TMP_pid, collapse = ","),
                   n_stops = .N,
                   n_timed = sum(TMP_timed)), by = "trip_id"]
  rm(st)

  # A one stop trip, or a trip with no times to compare, cannot be matched
  # with any confidence
  sig <- sig[n_stops >= 2L & n_timed >= 2L]
  if (nrow(sig) < 2L) {
    if (!quiet) message("gtfs_deduplicate: removed 0 duplicate trips")
    return(gtfs)
  }
  if (!is.null(ends) && nrow(ends) > 0) {
    # The "\rends" prefix keeps a relaxed signature from ever colliding with
    # the comma separated list of pair ids an exact one produces
    hit <- match(sig$trip_id, ends$trip_id)
    sig[!is.na(hit), sig := ends$ends[hit[!is.na(hit)]]]
    rm(ends, hit)
  }
  sig[, sig_id := match(sig, unique(sig))]

  # ---- what else has to match before two trips are the same journey ------
  trips <- as.data.frame(gtfs$trips)
  trips$trip_id <- trip_id_all
  cand <- data.table::data.table(
    trip_id = trips$trip_id,
    service_id = as.character(trips$service_id),
    route_id = as.character(trips$route_id))

  data.table::set(cand, j = "TMP_rkey", value = switch(
    match_route,
    "route_id" = cand$route_id,
    "none" = rep("", nrow(cand)),
    "short_name" = {
      routes <- as.data.frame(gtfs$routes)
      pos <- match(cand$route_id, as.character(routes$route_id))
      pick <- function(nm) {
        if (nm %in% names(routes)) as.character(routes[[nm]])[pos] else rep("", nrow(cand))
      }
      short <- pick("route_short_name")
      # an unnamed route cannot be grouped by name, so it stands alone
      short[is.na(short) | !nzchar(short)] <-
        paste0("\rroute_id\r", cand$route_id[is.na(short) | !nzchar(short)])
      paste(operator_key(gtfs, pick("agency_id"), match_operator, noc),
            pick("route_type"), short, sep = "\r")
    }))

  attr_wanted <- c("direction_id", "block_id", "wheelchair_accessible",
                   "bikes_allowed")
  if (!isTRUE(match_block)) attr_wanted <- setdiff(attr_wanted, "block_id")
  attr_cols <- intersect(attr_wanted, names(trips))
  data.table::set(cand, j = "TMP_tkey", value = if (length(attr_cols) > 0) {
    do.call(paste, c(lapply(attr_cols, function(nm) {
      v <- as.character(trips[[nm]])
      v[is.na(v)] <- ""
      v
    }), list(sep = "\r")))
  } else {
    ""
  })

  cand <- merge(cand, sig[, list(trip_id, sig_id)], by = "trip_id")
  rm(sig)

  # frequency based trips describe a pattern, not a journey, so two identical
  # ones are not two of the same bus
  if (!is.null(gtfs$frequencies) && nrow(gtfs$frequencies) > 0) {
    cand <- cand[!trip_id %in% as.character(gtfs$frequencies$trip_id)]
  }
  if (nrow(cand) < 2L) {
    if (!quiet) message("gtfs_deduplicate: removed 0 duplicate trips")
    return(gtfs)
  }

  grp_key <- paste(cand$TMP_rkey, cand$TMP_tkey, cand$sig_id, sep = "\r")
  cand[, grp := match(grp_key, unique(grp_key))]
  cand[, n_grp := .N, by = "grp"]
  cand <- cand[n_grp > 1L]
  if (nrow(cand) == 0L) {
    if (!quiet) message("gtfs_deduplicate: removed 0 duplicate trips")
    return(gtfs)
  }

  # ---- do the copies run on the same days? -------------------------------
  sdates <- service_operating_dates(gtfs, unique(cand$service_id))
  n_dates <- sdates[, list(n_dates = .N), by = "service_id"]

  # a service with no operating dates at all is unknown rather than duplicated
  cand <- merge(cand, n_dates, by = "service_id")
  cand[, n_grp := .N, by = "grp"]
  cand <- cand[n_grp > 1L]
  if (nrow(cand) == 0L) {
    if (!quiet) message("gtfs_deduplicate: removed 0 duplicate trips")
    return(gtfs)
  }

  # Rank the copies of a journey, the most used calendar first. A copy can be
  # removed only if every date it runs is also run by a lower ranked copy;
  # rank 1 is therefore never removed, and any date it does not cover keeps
  # whichever copy first supplied it.
  data.table::setorderv(cand, c("grp", "n_dates", "trip_id"), c(1L, -1L, 1L))
  cand[, rnk := seq_len(.N), by = "grp"]

  # The join below multiplies the candidates by their operating days, so carry
  # integer keys through it rather than service and trip ids
  svc <- unique(cand$service_id)
  cand[, TMP_svc := match(service_id, svc)]
  runs <- merge(cand[, list(TMP_svc, TMP_trip = .I, grp, rnk)],
                sdates[, list(TMP_svc = match(service_id, svc), date)],
                by = "TMP_svc", allow.cartesian = TRUE)
  rm(sdates)
  runs[, min_rnk := min(rnk), by = c("grp", "date")]
  covered <- runs[, list(redundant = all(min_rnk < rnk)), by = "TMP_trip"]
  drop_ids <- cand$trip_id[covered$TMP_trip[covered$redundant]]

  if (!quiet) {
    message("gtfs_deduplicate: removed ", length(drop_ids),
            " duplicate trips of ", length(trip_id_all),
            " (", round(100 * length(drop_ids) / length(trip_id_all), 2), "%)")
  }
  gtfs <- conversion_report_step(gtfs, "gtfs_deduplicate",
                                 "identical trips removed", length(drop_ids))
  if (length(drop_ids) == 0L) {
    return(gtfs)
  }

  # ---- remove them, and nothing else -------------------------------------
  gtfs$trips <- gtfs$trips[!as.character(gtfs$trips$trip_id) %in% drop_ids, ]
  gtfs$stop_times <-
    gtfs$stop_times[!as.character(gtfs$stop_times$trip_id) %in% drop_ids, ]
  if (!is.null(gtfs$frequencies) && nrow(gtfs$frequencies) > 0) {
    gtfs$frequencies <-
      gtfs$frequencies[!as.character(gtfs$frequencies$trip_id) %in% drop_ids, ]
  }

  return(gtfs)
}
