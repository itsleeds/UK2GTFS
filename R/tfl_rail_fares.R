# Add Tube, DLR, London Overground and Elizabeth line fares to a GTFS object.
#
# These fares depend on the zones a journey passes through, on whether it goes
# through Zone 1, and on the time of touching in. The station pairs are in
# tfl_station_pairs, which was worked out from the timetable and checked
# against TfL's single fare finder; the prices are presets in this file.
#
#   GTFS v1                               GTFS v2
#   -------                               -------
#   stops.zone_id     <- station          areas + stop_areas
#   fare_attributes   <- zones travelled  fare_products + rider_categories
#   fare_rules        <- station pairs    fare_leg_rules
#   (no time of day)                      timeframes + two calendar services
#   transfers (blank) <- changing trains  fare_leg_join_rules


#' Tube and DLR pay as you go fares by zone
#'
#' The preset prices used by [tfl_rail_fare_settings()]. Edit the table and
#' pass it back to change them.
#'
#' @details The adult fares are from Mayoral Decision 3464 (March 2026), with
#'   the three off-peak fares corrected from 5 July 2026 by Mayoral Decision
#'   3517. They were read on 25 December 2026 and agree with
#'   <https://tfl.gov.uk/how-to-pay/check-travel-costs/tube-and-rail-fares>.
#'   The package does not check for later changes. The child fares are the Zip
#'   Oyster 11-15 fares, and the ticket prices the adult and child cash single
#'   fares, from the same decision.
#'
#' @return a data frame with one row for each range of zones: `inner_zone` and
#'   `outer_zone`, the lowest and highest zone travelled in, and the prices in
#'   GBP `adult_peak`, `adult_offpeak`, `child_peak`, `child_offpeak`, and for
#'   paper tickets `adult_ticket` and `child_ticket`. The row for zone 0 is
#'   free travel between the Heathrow stations.
#' @family TfL fares
#' @export
#' @examples
#' fares <- tfl_zone_fares()
#' # a 5% rise in adult fares, to the nearest 10p
#' fares$adult_peak <- round(fares$adult_peak * 1.05, 1)
#' fares$adult_offpeak <- round(fares$adult_offpeak * 1.05, 1)
#' tfl_rail_fare_settings(zone_fares = fares)
#' @md
tfl_zone_fares <- function() {
  # inner zone, outer zone, adult peak, adult off-peak
  x <- c(0, 0, 0.00, 0.00,
         1, 1, 3.10, 3.00,
         1, 2, 3.60, 3.10,
         1, 3, 3.90, 3.30,
         1, 4, 4.80, 3.60,
         1, 5, 5.30, 3.80,
         1, 6, 5.90, 4.00,
         1, 7, 7.10, 5.20,
         1, 8, 8.70, 5.20,
         1, 9, 8.80, 5.30,
         2, 2, 2.30, 2.20,
         2, 3, 2.50, 2.30,
         2, 4, 3.20, 2.40,
         2, 5, 3.40, 2.50,
         2, 6, 3.80, 2.60,
         2, 7, 5.20, 3.70,
         2, 8, 5.90, 3.80,
         2, 9, 5.90, 3.80,
         3, 3, 2.30, 2.20,
         3, 4, 2.50, 2.30,
         3, 5, 3.20, 2.40,
         3, 6, 3.40, 2.50,
         3, 7, 4.20, 2.50,
         3, 8, 5.10, 2.50,
         3, 9, 5.30, 2.50,
         4, 4, 2.30, 2.20,
         4, 5, 2.50, 2.30,
         4, 6, 3.20, 2.40,
         4, 7, 3.40, 2.40,
         4, 8, 4.20, 2.40,
         4, 9, 4.30, 2.40,
         5, 5, 2.30, 2.20,
         5, 6, 2.50, 2.30,
         5, 7, 3.10, 2.40,
         5, 8, 3.40, 2.40,
         5, 9, 3.70, 2.40,
         6, 6, 2.30, 2.20,
         6, 7, 2.30, 2.10,
         6, 8, 3.10, 2.30,
         6, 9, 3.20, 2.40,
         7, 7, 2.10, 2.00,
         7, 8, 2.30, 2.10,
         7, 9, 2.40, 2.20,
         8, 8, 2.10, 2.00,
         8, 9, 2.30, 2.10,
         9, 9, 2.10, 2.00)
  x <- matrix(x, ncol = 4, byrow = TRUE)
  out <- data.frame(inner_zone = as.integer(x[, 1]),
                    outer_zone = as.integer(x[, 2]),
                    adult_peak = x[, 3], adult_offpeak = x[, 4],
                    child_peak = 1.05, child_offpeak = 0.95)
  # children pay one flat fare, except on the longest journeys
  key <- paste(out$inner_zone, out$outer_zone)
  long <- key %in% c("1 7", "1 8", "1 9", "2 8", "2 9")
  out$child_peak[long] <- 1.45
  out$child_offpeak[long] <- 1.45
  out$child_peak[key %in% c("1 8", "1 9")] <- 2.00
  # paper tickets are one price, except on some of the longest journeys
  out$adult_ticket <- 7
  out$child_ticket <- 3.5
  ticket <- match(key, c("1 7", "1 8", "1 9", "2 8", "2 9"))
  out$adult_ticket[long] <- c(8.7, 9.9, 10.3, 8.6, 8.6)[ticket[long]]
  out$child_ticket[long] <- c(4.3, 4.9, 5.1, 4.3, 4.3)[ticket[long]]
  out[out$inner_zone == 0, c("child_peak", "child_offpeak", "adult_ticket",
                             "child_ticket")] <- 0
  out
}


#' Elizabeth line fares to and from Heathrow
#'
#' These cost more than the Tube from Heathrow and do not follow the usual
#' zones. The preset prices used by [tfl_rail_fare_settings()].
#'
#' @details The pay as you go fares were read from TfL's single fare finder,
#'   and the ticket prices from the National Rail fares feed, on 25 December
#'   2026. Child fares are assumed to be half the adult fare, and the ticket
#'   price for Zone 2 to be the same as for Zone 3. A few journeys cost up to
#'   GBP 2.90 more than this: those through Zone 1 to stations in Zones 7 to 9
#'   and to some in south London. Heathrow Express fares are not included.
#'
#' @return a data frame with one row for each kind of journey: `journey`, which
#'   is `"paddington"` (between Heathrow and Paddington) or the lowest zone
#'   travelled in, from `"zone1"` (any other journey to, from or through Zone 1)
#'   to `"zone5"`, and the same price columns as [tfl_zone_fares()].
#' @family TfL fares
#' @export
#' @examples
#' tfl_heathrow_fares()
#' @md
tfl_heathrow_fares <- function() {
  adult <- data.frame(adult_peak = c(14.6, 15.5, 10.3, 9.9, 9.7, 9),
                      adult_offpeak = c(14.6, 15.5, 9.1, 9, 8.9, 8.8),
                      adult_ticket = c(14.7, 19.8, 10.4, 10.4, 9.6, 8.8))
  child <- adult / 2
  names(child) <- sub("adult", "child", names(child))
  cbind(data.frame(journey = c("paddington", paste0("zone", 1:5))), adult,
        child)
}


#' Tube and DLR fare settings
#'
#' Preset prices and rules for London Underground and Docklands Light Railway
#' fares, for use with [gtfs_add_tfl_rail_fares()]. Every value can be changed.
#'
#' @details Daily and weekly caps and Travelcards are not settings, because
#'   GTFS cannot express them.
#'
#' @param zone_fares data frame of prices, see [tfl_zone_fares()].
#' @param heathrow_fares data frame of Elizabeth line prices to and from
#'   Heathrow, see [tfl_heathrow_fares()].
#' @param half_fare numeric, the share of the adult fare paid with a 50%
#'   discount photocard, such as 16+ Zip Oyster, Jobcentre Plus Travel Discount
#'   or 18-25 Care Leaver. Default 0.5. `NULL` leaves this category out.
#' @param railcard numeric, the share of the adult off-peak fare paid with a
#'   16-25, 26-30, Senior, HM Forces or Veterans Railcard loaded on an Oyster
#'   card, and of any adult fare paid with a Disabled Persons Railcard. Default
#'   2/3, worked out to the penny; TfL's own rounding may differ slightly.
#'   `NULL` leaves these categories out.
#' @param child,free logical, whether Fares v2 includes children aged 11-15,
#'   who pay the child prices in `zone_fares`, and people who travel free, such
#'   as children aged 5-10. Default `TRUE`.
#' @param peak_morning,peak_evening character, the start and end of the peak
#'   on Mondays to Fridays that are not bank holidays, as `"HH:MM:SS"`. The
#'   start is included and the end is not.
#' @param evening_to_zone1_offpeak logical, whether a journey that starts
#'   outside Zone 1 in the evening peak and ends in Zone 1 is off-peak.
#'   Default `TRUE`, TfL's rule.
#' @param heathrow_always_peak logical, whether journeys between Heathrow and
#'   anywhere in or through Zone 1 are charged the peak fare at all times.
#'   Default `TRUE`, TfL's rule.
#' @param interchange_metres numeric, how far apart two stations can be for
#'   walking between them to count as changing trains, not as a new journey.
#'   Default 350. Fares v2 only. See [gtfs_add_tfl_rail_fares()].
#' @return a list of class `tfl_rail_fare_settings`
#' @family TfL fares
#' @export
#' @examples
#' tfl_rail_fare_settings()
#' # a longer morning peak
#' tfl_rail_fare_settings(peak_morning = c("06:30:00", "10:00:00"))
#' @md
tfl_rail_fare_settings <- function(
    zone_fares = tfl_zone_fares(),
    half_fare = 0.5,
    railcard = 2 / 3,
    child = TRUE,
    free = TRUE,
    peak_morning = c("06:30:00", "09:30:00"),
    peak_evening = c("16:00:00", "19:00:00"),
    evening_to_zone1_offpeak = TRUE,
    heathrow_always_peak = TRUE,
    interchange_metres = 350,
    heathrow_fares = tfl_heathrow_fares()) {
  checkmate::assert_data_frame(zone_fares, min.rows = 1)
  prices <- c("adult_peak", "adult_offpeak", "child_peak", "child_offpeak",
              "adult_ticket", "child_ticket")
  checkmate::assert_names(names(zone_fares), must.include = c(
    "inner_zone", "outer_zone", prices))
  for (p in prices) {
    checkmate::assert_numeric(zone_fares[[p]], lower = 0, finite = TRUE,
                              any.missing = FALSE, .var.name = p)
  }
  checkmate::assert_data_frame(heathrow_fares)
  checkmate::assert_names(names(heathrow_fares),
                          must.include = c("journey", prices))
  checkmate::assert_set_equal(as.character(heathrow_fares$journey),
                              tfl_heathrow_fares()$journey)
  for (p in prices) {
    checkmate::assert_numeric(heathrow_fares[[p]], lower = 0, finite = TRUE,
                              any.missing = FALSE, .var.name = p)
  }
  if (anyDuplicated(zone_fares[, c("inner_zone", "outer_zone")]) > 0) {
    stop("zone_fares has more than one row for the same zones")
  }
  checkmate::assert_number(half_fare, lower = 0, upper = 1, null.ok = TRUE)
  checkmate::assert_number(railcard, lower = 0, upper = 1, null.ok = TRUE)
  checkmate::assert_flag(child)
  checkmate::assert_flag(free)
  checkmate::assert_flag(evening_to_zone1_offpeak)
  checkmate::assert_flag(heathrow_always_peak)
  checkmate::assert_number(interchange_metres, lower = 0, finite = TRUE)
  times <- c(peak_morning, peak_evening)
  checkmate::assert_character(times, len = 4, any.missing = FALSE,
                              pattern = "^([01][0-9]|2[0-3])(:[0-5][0-9]){2}$")
  # HH:MM:SS sorts as text
  if (is.unsorted(times, strictly = TRUE)) {
    stop("peak_morning must end after it starts and before peak_evening, ",
         "which must end after it starts")
  }
  structure(list(zone_fares = as.data.frame(zone_fares),
                 half_fare = half_fare, railcard = railcard, child = child,
                 free = free, peak_morning = peak_morning,
                 peak_evening = peak_evening,
                 evening_to_zone1_offpeak = evening_to_zone1_offpeak,
                 heathrow_always_peak = heathrow_always_peak,
                 interchange_metres = interchange_metres,
                 heathrow_fares = as.data.frame(heathrow_fares)),
            class = "tfl_rail_fare_settings")
}


#' Add London Underground, DLR, Overground and Elizabeth line fares
#'
#' Prices Tube, Docklands Light Railway, London Overground and Elizabeth line
#' journeys by zone in a GTFS object, as original GTFS fares (v1), GTFS Fares
#' v2 or both. Use it on the output of
#' [transxchange2gtfs()] for the London file (`L.zip`) of the Traveline
#' National Dataset, and together with [gtfs_add_tfl_fares()] for buses and
#' trams.
#'
#' @details
#' **What is priced**
#'
#' Every route whose stops are all Tube or DLR stations in `stations`, and the
#' routes run by `rail_agencies`. The river buses, cable car and Woolwich Ferry
#' have a function of their own, [gtfs_add_tfl_river_fares()].
#'
#' **London Overground and Elizabeth line**
#'
#' These are not in the TNDS London file, but in the National Rail timetable
#' converted by [atoc2gtfs()]. Merge the two and then use this function, and a
#' journey that changes between them has one fare. In order:
#'
#' 1. Add National Rail fares to the rail GTFS with [gtfs_add_railfares()], if
#'    they are wanted. Use the same `payment`, `travel_date` and `travel_time`
#'    as here.
#' 2. Merge it with the TNDS one using [gtfs_merge()].
#' 3. Use this function on the result.
#'
#' Only journeys between stations in the London fare zones are priced. Journeys
#' to places like Reading or Watford Junction keep their National Rail fare,
#' and changing from the Tube to go there is not joined. Nor is changing to
#' other National Rail trains, where TfL charges a dearer combined fare. In
#' Fares v2 these routes move from the National Rail network to TfL's, because
#' a route can only be in one. GTFS v1 has no way to say which trains a fare
#' between two stations is for, so there it also applies to other operators'
#' trains, and a journey planner may find a National Rail fare for the same
#' journey as well.
#'
#' **Choosing a fare type**
#'
#' GTFS cannot hold every fare at once, so some choices are made here, when the
#' fares are added:
#'
#' * `payment`: pay as you go, or the dearer paper ticket.
#' * `travel_date` and `travel_time`: the fares for one moment, the same kind
#'   of snapshot as in [gtfs_add_railfares()]. It works out whether that is
#'   peak or off-peak, and for which journeys. In Fares v2 it also leaves out
#'   the timeframes, for journey planners that do not support them.
#' * `rider` and `time`: in GTFS v1, which has room for one price.
#'
#' [tfl_fare_types()] lists the choices.
#'
#' **Assumptions**
#'
#' * *One fare for each pair of stations.* TfL charges for the route it expects
#'   people to take, not the one they took, unless they touch a pink card
#'   reader on the way. [tfl_station_pairs] holds the zones charged for each
#'   pair, mostly calculated from the timetable. It is less reliable for the
#'   Overground and Elizabeth line than for the Tube. See its help page for how
#'   often it agrees with TfL, and edit it to correct a pair.
#' * *The clock is the timetable.* The fare depends on when someone touches in,
#'   which is taken to be when their first train leaves. Someone entering at
#'   09:28 for a 09:31 train pays the peak fare but is given the off-peak one.
#' * *Changing between nearby stations.* Leaving one station and entering
#'   another is one journey at the places TfL allows it. TfL's list is not
#'   published as data, so any two stations within `interchange_metres` of each
#'   other are assumed to be on it.
#' * *Zone 1 boundary.* Stations in both Zone 1 and Zone 2 count as Zone 1 for
#'   the rule that evening journeys into Zone 1 are off-peak.
#' * *Using a bus as well* costs the bus fare in addition, as TfL charges.
#' * *Some Overground journeys cost more.* TfL charges its higher National Rail
#'   prices if it expects part of the journey to be on another operator's
#'   train. They are priced here as TfL journeys. See [tfl_station_pairs].
#' * *Elizabeth line to Heathrow* has its own prices, [tfl_heathrow_fares()].
#'   The Tube station and the Elizabeth line station at the airport therefore
#'   have different fares, as in reality.
#' * *Railcards* are assumed to give nothing off the journeys to and from
#'   Heathrow that cost the peak fare all day.
#' * *Caps and Travelcards are not modelled.*
#'
#' **Differences between the versions**
#'
#' Fares v2 has the peak and off-peak fares, by time and day, and every
#' passenger type. The times need calendar services, so `tfl_weekday` and
#' `tfl_weekend`, which no trip uses, are added to `calendar`. Changing trains
#' uses `fare_leg_join_rules`, a recent addition to GTFS; a journey planner
#' without support for it would charge for each train. It has one row for each
#' pair of platforms.
#'
#' GTFS v1 has no time of day or passenger type, so it carries the one price
#' chosen by `rider` and `time`. It needs `stops.zone_id`, which is set to the
#' station. Changing trains is an unlimited transfer.
#'
#' There is a rule for every pair of stations, so the whole network has about
#' 100,000 rules in v1 and 200,000 in v2.
#'
#' Calling the function again replaces the Tube and DLR fares it added before.
#'
#' @param gtfs a GTFS object (named list).
#' @param fares_version numeric, `1`, `2` or `c(1, 2)`, as in
#'   [gtfs_add_tfl_fares()]. Default `1`.
#' @param fares fare settings from [tfl_rail_fare_settings()].
#' @param rider character, whose fare to use in GTFS v1: `"adult"` (default),
#'   `"child"` (11-15), `"half_fare"`, `"railcard"` or `"disabled_railcard"`.
#'   Only adults and children have ticket prices.
#' @param time character, which fare to use in GTFS v1: `"offpeak"` (default)
#'   or `"peak"`. Ignored if there is a `travel_date`.
#' @param payment character, `"payg"` (default) for Oyster and contactless pay
#'   as you go, or `"ticket"` for a paper single ticket.
#' @param travel_date,travel_time optional date, and time as `"HH:MM"`, to give
#'   only the fares that apply then. Use both or neither.
#' @param bank_holidays dates that are off-peak all day, as a Date vector or a
#'   data frame from [get_bank_holidays()]. The default downloads them. `NULL`
#'   treats bank holidays as ordinary days. Used in Fares v2 and with a
#'   `travel_date`.
#' @param stations,pairs data frames to use in place of [tfl_station_zones]
#'   and [tfl_station_pairs].
#' @param fare_agency character, the `agency_id` that owns the GTFS v1 fares,
#'   as in [gtfs_add_tfl_fares()].
#' @param silent logical, if `FALSE` (default) a message says what was priced.
#' @param rail_agencies character, the `agency_id` of the London Overground and
#'   Elizabeth line in the National Rail timetable. `NULL` leaves them out.
#' @return the GTFS object with fare tables added
#' @family TfL fares
#' @export
#' @examples
#' \dontrun{
#' gtfs <- transxchange2gtfs("L.zip", ncores = 2)
#' gtfs <- gtfs_add_tfl_fares(gtfs, fares_version = 2)
#' gtfs <- gtfs_add_tfl_rail_fares(gtfs, fares_version = 2)
#'
#' # GTFS v1 has one price per journey, here the morning peak
#' gtfs_v1 <- gtfs_add_tfl_rail_fares(gtfs, fares_version = 1, time = "peak")
#'
#' # the fares at one date and time
#' gtfs_v1 <- gtfs_add_tfl_rail_fares(gtfs, travel_date = "2026-11-03",
#'                                    travel_time = "17:30")
#'
#' # with the Overground and Elizabeth line, `rail` being from atoc2gtfs()
#' both <- gtfs_merge(list(rail, transxchange2gtfs("L.zip")))
#' both <- gtfs_add_tfl_rail_fares(both, fares_version = 2)
#' }
#' @md
gtfs_add_tfl_rail_fares <- function(gtfs,
                                    fares_version = 1,
                                    fares = tfl_rail_fare_settings(),
                                    rider = c("adult", "child", "half_fare",
                                              "railcard", "disabled_railcard"),
                                    time = c("offpeak", "peak"),
                                    bank_holidays = get_bank_holidays(),
                                    stations = NULL,
                                    pairs = NULL,
                                    fare_agency = "TFL",
                                    silent = FALSE,
                                    payment = c("payg", "ticket"),
                                    travel_date = NULL,
                                    travel_time = NULL,
                                    rail_agencies = c("LO", "XR")) {
  checkmate::assert_subset(fares_version, c(1, 2), empty.ok = FALSE)
  checkmate::assert_class(fares, "tfl_rail_fare_settings")
  checkmate::assert_string(fare_agency, na.ok = TRUE, min.chars = 1)
  rider <- match.arg(rider)
  time <- match.arg(time)
  payment <- match.arg(payment)
  checkmate::assert_character(rail_agencies, any.missing = FALSE,
                              null.ok = TRUE)
  scenario <- tfl_check_scenario(gtfs, travel_date, travel_time)
  if (is.null(stations)) stations <- UK2GTFS::tfl_station_zones
  if (is.null(pairs)) pairs <- UK2GTFS::tfl_station_pairs
  checkmate::assert_data_frame(stations)
  checkmate::assert_names(names(stations), must.include = c(
    "station_id", "zone_min", "zone_max"))
  checkmate::assert_data_frame(pairs)
  checkmate::assert_names(names(pairs), must.include = c(
    "station_a", "station_b", "inner_zone", "outer_zone"))

  found <- tfl_rail_routes(gtfs, stations, rail_agencies)
  if (length(found$route_id) == 0) {
    warning("No Tube, DLR, Overground or Elizabeth line routes found; ",
            "GTFS unchanged.")
    return(gtfs)
  }
  od <- tfl_rail_od(unique(found$stops$station_id), stations, pairs, fares)

  # the price period of each journey, NULL if it depends on the time
  period <- NULL
  if (payment == "ticket") {
    period <- rep("ticket", nrow(od))
  } else if (!is.null(scenario)) {
    now <- tfl_period_at(scenario, fares, bank_holidays)
    period <- ifelse(od$always_peak | now == "peak" |
                       (now == "evening" & !od$to_zone1), "peak", "offpeak")
  }

  if (1 %in% fares_version) {
    v1_period <- if (is.null(period)) ifelse(od$always_peak, "peak", time) else
      period
    gtfs <- gtfs_add_tfl_rail_fares_v1(gtfs, found, od, stations, fares,
                                       rider, v1_period, fare_agency)
  }
  if (2 %in% fares_version) {
    gtfs <- gtfs_add_tfl_rail_fares_v2(gtfs, found, od, stations, fares,
                                       bank_holidays, period)
  }
  if (!silent) {
    message("Added Tube and rail zone fares to ", length(found$route_id),
            " routes serving ", length(unique(found$stops$station_id)),
            " stations")
  }
  gtfs
}


#' Check the date and time of a TfL fares snapshot
#' @return NULL, or a list of travel_date and travel_time ("HH:MM:SS")
#' @noRd
tfl_check_scenario <- function(gtfs, travel_date, travel_time) {
  if (is.null(travel_date) != is.null(travel_time)) {
    stop("Give both travel_date and travel_time, or neither", call. = FALSE)
  }
  if (is.null(travel_date)) return(NULL)
  x <- railfares_check_scenario(travel_date, travel_time, NULL)
  fares_check_travel_date(gtfs, x$travel_date)
  list(travel_date = x$travel_date,
       travel_time = sprintf("%02d:%02d:00", x$travel_time %/% 60L,
                             x$travel_time %% 60L))
}


#' Bank holidays as a Date vector
#' @param bank_holidays Date vector, data frame from get_bank_holidays() or NULL
#' @noRd
tfl_holidays <- function(bank_holidays) {
  if (is.data.frame(bank_holidays)) {
    if ("EnglandWales" %in% names(bank_holidays)) {
      bank_holidays <- bank_holidays[bank_holidays$EnglandWales %in% TRUE, ]
    }
    bank_holidays <- bank_holidays$date
  }
  if (is.null(bank_holidays)) {
    warning("No bank holidays given, so they are treated as ordinary days",
            call. = FALSE)
  }
  sort(unique(tfl_as_date(bank_holidays)))
}


#' Dates from Date, "YYYYMMDD", "YYYY-MM-DD" or 20261225
#' @noRd
tfl_as_date <- function(x) {
  if (inherits(x, "Date")) as.Date(x) else {
    as.Date(gsub("-", "", as.character(x)), format = "%Y%m%d")
  }
}


#' Is a day a Monday to Friday that is not a bank holiday?
#' @noRd
tfl_working_day <- function(date, bank_holidays) {
  !as.POSIXlt(date)$wday %in% c(0, 6) && !date %in% tfl_holidays(bank_holidays)
}


#' Is a date and time in the Tube's peak?
#' @return "peak" (in the morning), "evening" (peak) or "offpeak"
#' @noRd
tfl_period_at <- function(scenario, fares, bank_holidays) {
  at <- scenario$travel_time
  inside <- function(x) at >= x[1] && at < x[2]
  period <- if (inside(fares$peak_morning)) "peak" else
    if (inside(fares$peak_evening)) "evening" else "offpeak"
  if (period != "offpeak" &&
        !tfl_working_day(scenario$travel_date, bank_holidays)) {
    period <- "offpeak"
  }
  period
}


#' Match stops to Tube and DLR stations
#'
#' TNDS gives each platform the station's code with 9400 for 940G and usually
#' a platform number on the end, e.g. 9400ZZLUKSX1 for 940GZZLUKSX. The National
#' Rail timetable does the same with 9100 and 910G. Heathrow
#' Terminals 4 and 5 have codes ending in a number themselves.
#' @param stop_id character
#' @param station_id character, known stations
#' @return character, NA where there is no match
#' @noRd
tfl_match_station <- function(stop_id, station_id) {
  id <- sub("^(9[14]0)0", "\\1G", as.character(stop_id))
  out <- station_id[match(id, station_id)]
  for (i in 1:2) {
    todo <- is.na(out) & grepl("[0-9]$", id)
    id[todo] <- substr(id[todo], 1, nchar(id[todo]) - 1)
    out[todo] <- station_id[match(id[todo], station_id)]
  }
  out
}


#' Find Tube, DLR, Overground and Elizabeth line routes and their stops
#' @param gtfs GTFS object
#' @param stations data frame like tfl_station_zones
#' @param rail_agencies agency_ids of the Overground and Elizabeth line
#' @return list of route_id, rail_route_id (those of them that are Overground
#'   or Elizabeth line) and stops (stop_id, station_id)
#' @noRd
tfl_rail_routes <- function(gtfs, stations, rail_agencies = NULL) {
  stops <- data.table::data.table(stop_id = as.character(gtfs$stops$stop_id))
  stops$station_id <- tfl_match_station(stops$stop_id,
                                        as.character(stations$station_id))
  # National Rail platforms do not all have the code of their station
  parent <- as.character(gtfs$stops[["parent_station"]])
  if (length(parent) > 0) {
    use <- startsWith(parent, "910G") & parent %in% stations$station_id
    stops$station_id[use] <- parent[use]
  }
  known <- stops[!is.na(stops$station_id), ]
  # other trains use the same National Rail stations, so those routes are found
  # by operator. They also go to places outside the zones
  agency <- sub("^=", "", as.character(gtfs$routes$agency_id))
  rail <- as.character(gtfs$routes$route_id)[agency %in% rail_agencies]
  rail_known <- known[startsWith(known$station_id, "910G"), ]
  known <- known[!startsWith(known$station_id, "910G"), ]
  # stops that look like Tube or DLR ones, to catch stations not in the table
  like <- union(known$stop_id,
                stops$stop_id[grepl("^940[0G]ZZ(LU|DL)", stops$stop_id)])

  sel <- as.character(gtfs$stop_times$stop_id) %in% like
  route <- as.character(gtfs$trips$route_id)
  trip_route <- route[match(gtfs$stop_times$trip_id, gtfs$trips$trip_id)]
  calls <- unique(data.table::data.table(
    route_id = trip_route[sel],
    stop_id = as.character(gtfs$stop_times$stop_id)[sel]))
  rail_calls <- unique(as.character(gtfs$stop_times$stop_id)[
    trip_route %in% rail])
  rail_known <- rail_known[rail_known$stop_id %in% rail_calls, ]
  if (nrow(rail_known) == 0) rail <- character()
  # a route that also calls elsewhere is not a Tube or DLR route
  mixed <- unique(trip_route[!sel])
  calls <- calls[!calls$route_id %in% mixed, ]

  unknown <- calls[!calls$stop_id %in% known$stop_id, ]
  if (nrow(unknown) > 0) {
    warning(length(unique(unknown$route_id)), " Tube or DLR route(s) not ",
            "priced, because these stops are not in `stations`: ",
            paste(utils::head(unique(unknown$stop_id), 5), collapse = ", "),
            call. = FALSE)
    calls <- calls[!calls$route_id %in% unknown$route_id, ]
  }
  rail <- intersect(trip_route, rail)
  list(route_id = c(unique(calls$route_id), rail),
       rail_route_id = rail,
       stops = rbind(known[known$stop_id %in% calls$stop_id, ], rail_known))
}


#' Zones and fare rules for every ordered pair of stations
#' @param ids station_ids in the feed
#' @param stations,pairs data frames
#' @param fares tfl_rail_fare_settings
#' @return data.table of from, to, inner_zone, outer_zone, always_peak and
#'   to_zone1
#' @noRd
tfl_rail_od <- function(ids, stations, pairs, fares) {
  a <- as.character(pairs$station_a)
  b <- as.character(pairs$station_b)
  od <- data.table::data.table(
    from = c(a, b), to = c(b, a),
    inner_zone = rep(as.integer(pairs$inner_zone), 2),
    outer_zone = rep(as.integer(pairs$outer_zone), 2))
  od <- od[od$from %in% ids & od$to %in% ids & od$from != od$to, ]
  od <- od[!duplicated(od, by = c("from", "to")), ]
  missing <- length(ids) * (length(ids) - 1) - nrow(od)
  if (missing > 0) {
    warning(missing, " journeys between stations have no fare, because they ",
            "are not in `pairs`", call. = FALSE)
  }

  zf <- fares$zone_fares
  no_price <- !paste(od$inner_zone, od$outer_zone) %in%
    paste(zf$inner_zone, zf$outer_zone)
  if (any(no_price)) {
    stop("No price in zone_fares for zones ",
         paste(unique(paste0(od$inner_zone, "-", od$outer_zone)[no_price]),
               collapse = ", "), call. = FALSE)
  }

  # which row of tfl_rail_prices() applies
  od$price_id <- paste(od$inner_zone, od$outer_zone, sep = "_")
  elizabeth <- c("910GHTRWAPT", "910GHTRWTM4", "910GHTRWTM5")
  paddington <- c("910GPADTON", "910GPADTLL", "940GZZLUPAC", "940GZZLUPAH")
  airport <- xor(od$from %in% elizabeth, od$to %in% elizabeth) &
    od$inner_zone > 0
  od$price_id[airport] <- paste0("heathrow_zone",
                                 pmin(od$inner_zone[airport], 5))
  od$price_id[airport & (od$from %in% paddington | od$to %in% paddington)] <-
    "heathrow_paddington"

  zone1 <- as.character(stations$station_id)[stations$zone_min == 1]
  heathrow <- c("940GZZLUHRC", "940GZZLUHR4", "940GZZLUHR5", elizabeth)
  od$always_peak <- fares$heathrow_always_peak & od$inner_zone == 1 &
    (od$from %in% heathrow | od$to %in% heathrow)
  od$to_zone1 <- fares$evening_to_zone1_offpeak &
    !od$from %in% zone1 & od$to %in% zone1
  data.table::setorderv(od, c("from", "to"))
  od[]
}


#' All prices in one table: the zone fares, and the Elizabeth line to Heathrow
#' @param fares tfl_rail_fare_settings
#' @return data frame of price_id, name and the price columns
#' @noRd
tfl_rail_prices <- function(fares) {
  zf <- fares$zone_fares
  hf <- fares$heathrow_fares
  columns <- grep("^(adult|child)_", names(tfl_heathrow_fares()), value = TRUE)
  out <- rbind(zf[, columns], hf[, columns])
  zones <- ifelse(zf$inner_zone == zf$outer_zone,
                  paste("Zone", zf$inner_zone),
                  paste0("Zones ", zf$inner_zone, "-", zf$outer_zone))
  out$price_id <- c(paste(zf$inner_zone, zf$outer_zone, sep = "_"),
                    paste0("heathrow_", hf$journey))
  out$name <- c(ifelse(zf$inner_zone == 0, "Travel within Heathrow",
                       paste("single,", zones)),
                paste0("single, Elizabeth line Heathrow (", hf$journey, ")"))
  out
}


#' Price of each row of tfl_rail_prices() for one passenger type
#' @param fares tfl_rail_fare_settings
#' @param rider see tfl_riders()
#' @param time peak, offpeak or ticket
#' @return numeric, one per row
#' @noRd
tfl_rail_price <- function(fares, rider, time) {
  zf <- tfl_rail_prices(fares)
  adult <- zf[[paste0("adult_", time)]]
  switch(rider,
         adult = adult,
         child = zf[[paste0("child_", time)]],
         half_fare = adult * fares$half_fare,
         free = rep(0, nrow(zf)),
         railcard = if (time == "peak") adult else adult * fares$railcard,
         disabled_railcard = adult * fares$railcard)
}


#' Add Tube and DLR fares as GTFS v1 tables
#' @noRd
gtfs_add_tfl_rail_fares_v1 <- function(gtfs, found, od, stations, fares, rider,
                                       period, fare_agency) {
  needs <- c(half_fare = "half_fare", railcard = "railcard",
             disabled_railcard = "railcard")
  if (rider %in% names(needs) &&
        (is.null(fares[[needs[[rider]]]]) || "ticket" %in% period)) {
    stop("The fare settings have no price for rider \"", rider, "\"",
         if ("ticket" %in% period) " with a ticket", call. = FALSE)
  }
  for (tb in c("fare_attributes", "fare_rules")) {
    ids <- as.character(gtfs[[tb]]$fare_id)
    gtfs[[tb]] <- tfl_drop_rows(gtfs[[tb]], "fare_id",
                                unique(ids[startsWith(ids, "tfl_rail_")]))
  }
  tfl_check_unpriced(gtfs$fare_rules$route_id, found$route_id)

  # zone_id can only hold one value. National Rail fares have their own, which
  # is used as it is; no other can be shared
  gtfs$stops <- data.table::as.data.table(gtfs$stops)
  zone <- as.character(gtfs$stops[["zone_id"]])
  if (length(zone) == 0) zone <- rep(NA_character_, nrow(gtfs$stops))
  at <- match(found$stops$stop_id, as.character(gtfs$stops$stop_id))
  has <- !is.na(zone[at]) & zone[at] != ""
  rail <- startsWith(found$stops$station_id, "910G")
  # a stop that is a zone of its own has no fares
  has[!rail & zone[at] == found$stops$stop_id] <- FALSE
  if (any(has & !rail &
            !zone[at] %in% as.character(stations$station_id))) {
    stop("Tube or DLR stops already have a zone_id from another source",
         call. = FALSE)
  }
  zone[at] <- ifelse(has, zone[at], found$stops$station_id)
  gtfs$stops$zone_id <- zone

  gtfs <- tfl_add_agency(gtfs, fare_agency)
  ids <- tfl_rail_prices(fares)$price_id
  rules <- data.table::data.table(
    fare_id = paste("tfl_rail", od$price_id, period, sep = "_"),
    origin_id = od$from, destination_id = od$to)
  attributes <- data.table::rbindlist(lapply(unique(period), function(p) {
    data.table::data.table(
      fare_id = paste("tfl_rail", ids, p, sep = "_"),
      # to the penny, for discounts
      price = round(tfl_rail_price(fares, rider, p), 2),
      currency_type = "GBP",
      payment_method = 1L,  # touched in before boarding
      transfers = NA_integer_,  # unlimited
      agency_id = fare_agency)
  }))
  rules <- tfl_rules_by_zone(rules, unique(data.table::data.table(
    station_id = found$stops$station_id, zone_id = zone[at])),
    attributes)
  attributes <- attributes[attributes$fare_id %in% rules$fare_id, ]
  gtfs$fare_attributes <- rbind_fares(gtfs$fare_attributes, attributes)
  gtfs$fare_rules <- rbind_fares(gtfs$fare_rules, rules)
  gtfs
}


#' Change fare rules from stations to the zone_ids of their stops
#'
#' Two stations can have one zone_id in the National Rail data, such as the two
#' at Liverpool Street. The cheapest fare is kept for each pair of zones, as a
#' journey planner would.
#' @param rules data.table of fare_id, origin_id and destination_id
#' @param zones data.table of station_id and zone_id
#' @param attributes data.table of fare_id and price
#' @noRd
tfl_rules_by_zone <- function(rules, zones, attributes) {
  if (all(zones$station_id == zones$zone_id)) return(rules)
  for (col in c("origin_id", "destination_id")) {
    names(zones) <- c(col, "zone")
    rules <- merge(rules, zones, by = col, allow.cartesian = TRUE)
    rules[[col]] <- rules$zone
    rules$zone <- NULL
  }
  price <- attributes$price[match(rules$fare_id, attributes$fare_id)]
  rules <- rules[order(price), ]
  rules <- rules[rules$origin_id != rules$destination_id, ]
  rules <- rules[!duplicated(rules, by = c("origin_id", "destination_id")), ]
  data.table::setcolorder(rules, c("fare_id", "origin_id", "destination_id"))
  data.table::setorderv(rules, c("origin_id", "destination_id"))
  rules[]
}


#' Add Tube and DLR fares as GTFS Fares v2 tables
#' @noRd
gtfs_add_tfl_rail_fares_v2 <- function(gtfs, found, od, stations, fares,
                                       bank_holidays, period) {
  network <- "tfl_rail"
  gtfs <- tfl_drop_route_network_id(gtfs)

  # remove what an earlier call added
  for (tb in c("route_networks", "fare_leg_rules")) {
    gtfs[[tb]] <- tfl_drop_rows(gtfs[[tb]], "network_id", network)
  }
  gtfs[["fare_leg_join_rules"]] <- tfl_drop_rows(
    gtfs$fare_leg_join_rules, "from_network_id", network)
  products <- as.character(gtfs$fare_products$fare_product_id)
  gtfs[["fare_products"]] <- tfl_drop_rows(
    gtfs$fare_products, "fare_product_id",
    products[startsWith(products, "tfl_rail_")])
  groups <- c("tfl_peak", "tfl_offpeak", "tfl_peak_morning",
              "tfl_offpeak_morning")
  gtfs[["timeframes"]] <- tfl_drop_rows(gtfs$timeframes, "timeframe_group_id",
                                        groups)
  gtfs <- tfl_take_rail_routes(gtfs, found, network)
  tfl_check_unpriced(gtfs$route_networks$route_id, found$route_id)

  gtfs$networks <- tfl_add_new(gtfs$networks, data.table::data.table(
    network_id = network, network_name = "Transport for London rail"),
    "network_id")
  gtfs$route_networks <- rbind_fares(
    gtfs$route_networks,
    data.table::data.table(network_id = network, route_id = found$route_id))

  # each station is an area
  ids <- unique(found$stops$station_id)
  label <- if ("station_name" %in% names(stations)) "station_name" else
    "station_id"
  gtfs$areas <- tfl_add_new(gtfs$areas, data.table::data.table(
    area_id = ids,
    area_name = as.character(stations[[label]])[
      match(ids, as.character(stations$station_id))]), "area_id")
  gtfs$stop_areas <- rbind_fares(
    gtfs$stop_areas,
    data.table::data.table(area_id = found$stops$station_id,
                           stop_id = found$stops$stop_id))

  rule <- function(period) data.table::data.table(
    leg_group_id = network,
    network_id = network,
    from_area_id = od$from,
    to_area_id = od$to,
    fare_product_id = paste("tfl_rail", od$price_id, period, sep = "_"))
  if (is.null(period)) {
    gtfs <- tfl_add_rail_timeframes(gtfs, fares, bank_holidays)
    # Peak and off-peak rows for every pair. A pair with one price all day gets
    # both rows too, because blank and filled timeframes in one table do not
    # mean "any time" to every reader
    periods <- c("peak", "offpeak")
    rules <- data.table::rbindlist(lapply(periods, function(p) {
      data.table::data.table(
        rule(ifelse(od$always_peak, "peak", p)),
        from_timeframe_group_id = paste0(
          "tfl_", p, ifelse(od$to_zone1, "_morning", "")))
    }))
  } else {
    periods <- unique(period)
    rules <- rule(period)
  }
  gtfs$fare_leg_rules <- rbind_fares(gtfs$fare_leg_rules, rules)

  ticket <- identical(periods, "ticket")
  riders <- c("adult", if (fares$child) "child",
              if (!is.null(fares$half_fare) && !ticket) "half_fare",
              if (fares$free) "free",
              if (!is.null(fares$railcard) && !ticket) {
                c("railcard", "disabled_railcard")
              })
  all <- tfl_rail_prices(fares)
  prices <- data.table::rbindlist(lapply(riders, function(r) {
    data.table::rbindlist(lapply(periods, function(p) {
      data.table::data.table(
        fare_product_id = paste("tfl_rail", all$price_id, p, sep = "_"),
        fare_product_name = ifelse(
          all$price_id == "0_0", all$name,
          paste(switch(p, peak = "Peak", offpeak = "Off-peak", "Ticket,"),
                all$name)),
        rider = r,
        amount = tfl_rail_price(fares, r, p))
    }))
  }))
  prices <- prices[prices$fare_product_id %in% rules$fare_product_id, ]
  gtfs <- tfl_add_products(gtfs, prices, if (ticket) "ticket" else "payg")
  tfl_add_join_rules(gtfs, found, fares$interchange_metres, network)
}


#' Move Overground and Elizabeth line routes from National Rail to TfL fares
#'
#' A route can only be in one network. National Rail fares are kept for
#' journeys on these routes that TfL's zones do not cover, such as to Reading.
#' @param gtfs GTFS object
#' @param found from tfl_rail_routes()
#' @param network the network_id to move them to
#' @noRd
tfl_take_rail_routes <- function(gtfs, found, network) {
  rn <- gtfs$route_networks
  if (is.null(rn) || length(found$rail_route_id) == 0) return(gtfs)
  moved <- rn$network_id == "rail" & rn$route_id %in% found$rail_route_id
  gtfs$route_networks <- rn[!moved, ]
  rules <- gtfs$fare_leg_rules
  rules <- rules[rules$network_id %in% "rail", ]
  if (nrow(rules) == 0) return(gtfs)

  # areas the routes call at, and those of them that are wholly TfL's
  trips <- gtfs$trips$trip_id[gtfs$trips$route_id %in% found$rail_route_id]
  calls <- unique(as.character(gtfs$stop_times$stop_id)[
    gtfs$stop_times$trip_id %in% trips])
  sa <- gtfs$stop_areas
  sa <- sa[sa$stop_id %in% calls, ]
  outside <- unique(sa$area_id[!sa$stop_id %in% found$stops$stop_id])
  rules <- rules[rules$from_area_id %in% sa$area_id &
                   rules$to_area_id %in% sa$area_id &
                   (rules$from_area_id %in% outside |
                      rules$to_area_id %in% outside), ]
  if (nrow(rules) > 0) {
    rules$network_id <- network
    gtfs$fare_leg_rules <- rbind_fares(gtfs$fare_leg_rules, rules)
  }
  gtfs
}


#' Add the Tube's peak and off-peak timeframes
#' @noRd
tfl_add_rail_timeframes <- function(gtfs, fares, bank_holidays) {
  am <- fares$peak_morning
  pm <- fares$peak_evening
  frames <- rbind(
    c("tfl_peak", am),
    c("tfl_peak", pm),
    c("tfl_offpeak", "00:00:00", am[1]),
    c("tfl_offpeak", am[2], pm[1]),
    c("tfl_offpeak", pm[2], "24:00:00"),
    # for evening journeys into Zone 1
    c("tfl_peak_morning", am),
    c("tfl_offpeak_morning", "00:00:00", am[1]),
    c("tfl_offpeak_morning", am[2], "24:00:00"))
  tfl_add_timeframes(gtfs, frames, c("tfl_offpeak", "tfl_offpeak_morning"),
                     bank_holidays)
}


#' Add timeframes, and the calendar services they need
#' @param gtfs GTFS object
#' @param frames character matrix of group, start and end, on working days
#' @param weekend groups that last all day at weekends and on bank holidays
#' @param bank_holidays see tfl_holidays()
#' @noRd
tfl_add_timeframes <- function(gtfs, frames, weekend, bank_holidays) {
  used <- c(tfl_as_date(gtfs$calendar$start_date),
            tfl_as_date(gtfs$calendar$end_date),
            tfl_as_date(gtfs$calendar_dates$date))
  first <- min(used, na.rm = TRUE)
  last <- max(used, na.rm = TRUE)
  holidays <- tfl_holidays(bank_holidays)
  holidays <- holidays[holidays >= first & holidays <= last]
  # only Mondays to Fridays need moving to the weekend service
  holidays <- holidays[!as.POSIXlt(holidays)$wday %in% c(0, 6)]

  # keep each table's own way of storing dates, usually "YYYYMMDD"
  like <- function(x, old) {
    if (inherits(old, "Date")) data.table::as.IDate(x) else format(x, "%Y%m%d")
  }
  services <- c("tfl_weekday", "tfl_weekend")
  for (tb in c("trips", "calendar", "calendar_dates")) {
    if (is.null(gtfs[[tb]])) next
    gtfs[[tb]] <- data.table::as.data.table(gtfs[[tb]])
    gtfs[[tb]]$service_id <- as.character(gtfs[[tb]]$service_id)
    if (tb != "trips") {
      gtfs[[tb]] <- gtfs[[tb]][!gtfs[[tb]]$service_id %in% services, ]
    }
  }
  week <- c(1L, 0L)
  gtfs$calendar <- data.table::rbindlist(list(
    gtfs$calendar,
    data.table::data.table(
      service_id = services, monday = week, tuesday = week, wednesday = week,
      thursday = week, friday = week, saturday = 1L - week, sunday = 1L - week,
      start_date = like(first, gtfs$calendar$start_date),
      end_date = like(last, gtfs$calendar$end_date))), fill = TRUE)
  if (length(holidays) > 0) {
    gtfs$calendar_dates <- data.table::rbindlist(list(
      gtfs$calendar_dates,
      data.table::data.table(
        service_id = rep(services, each = length(holidays)),
        date = rep(like(holidays, gtfs$calendar_dates$date), 2),
        exception_type = rep(2:1, each = length(holidays)))), fill = TRUE)
  }

  # a window can be empty if the peak starts at midnight
  frames <- frames[frames[, 2] < frames[, 3], , drop = FALSE]
  gtfs$timeframes <- rbind_fares(gtfs$timeframes, data.table::data.table(
    timeframe_group_id = c(frames[, 1], weekend),
    start_time = c(frames[, 2], rep("00:00:00", length(weekend))),
    end_time = c(frames[, 3], rep("24:00:00", length(weekend))),
    service_id = c(rep("tfl_weekday", nrow(frames)),
                   rep("tfl_weekend", length(weekend)))))
  gtfs
}


#' Make changing trains one fare
#'
#' TNDS has no parent stations, and without them GTFS only joins two legs that
#' use the same stop, so each pair of platforms is listed.
#' @noRd
tfl_add_join_rules <- function(gtfs, found, metres, network) {
  at <- match(found$stops$stop_id, as.character(gtfs$stops$stop_id))
  lat <- as.numeric(gtfs$stops$stop_lat[at])
  lon <- as.numeric(gtfs$stops$stop_lon[at])
  station <- found$stops$station_id
  ids <- unique(station)
  lat <- as.numeric(tapply(lat, station, mean, na.rm = TRUE)[ids])
  lon <- as.numeric(tapply(lon, station, mean, na.rm = TRUE)[ids])

  rad <- pi / 180
  h <- outer(lat, lat, function(a, b) sin((b - a) * rad / 2)^2) +
    outer(cos(lat * rad), cos(lat * rad)) *
    outer(lon, lon, function(a, b) sin((b - a) * rad / 2)^2)
  near <- 12742000 * asin(sqrt(h)) <= metres
  near[is.na(near)] <- FALSE
  diag(near) <- TRUE

  linked <- which(near, arr.ind = TRUE)
  platforms <- split(found$stops$stop_id, factor(station, levels = ids))
  rules <- data.table::rbindlist(lapply(seq_len(nrow(linked)), function(i) {
    expand.grid(from_stop_id = platforms[[linked[i, 1]]],
                to_stop_id = platforms[[linked[i, 2]]],
                stringsAsFactors = FALSE)
  }))
  gtfs$fare_leg_join_rules <- rbind_fares(
    gtfs$fare_leg_join_rules,
    data.table::data.table(from_network_id = network, to_network_id = network,
                           rules))
  gtfs
}
