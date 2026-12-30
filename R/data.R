#' Activity Codes
#'
#' ATOC activity codes matched to GTFS pickup_type and drop_off_type values.
#'
#' Within the CIF files an Activity code identifies what happens at each
#' location. A full set of activity codes is listed at
#' https://wiki.openraildata.com/index.php?title=Activity_codes. It is possible
#' to have multiple activities happening at the same location. This file
#' contains a look up table to match groups of activity code with their
#' corresponding form in the GTFS file.
#'
#'
#' @format A data frame code 3 columns
"activity_codes"

#' Example School term and holiday dates
#'
#' Term dates change around the UK and from year to year. This are simply the
#' Leeds 2022/23 dates repeated for each year. Therefore some inaccuracy will
#' occur when used historically
#'
#'
#' @format A data frame with 4 columns
"school_terms"


#' Historic Bank Holidays
#'
#' Bank holidays from 2001 to 2018 in the UK. Note Wales has the same holidays
#' as England.
#'
#'
#' @format A data frame with 4 columns
"historic_bank_holidays"

#' Transport for London bus and tram routes
#'
#' The numbers of the bus and tram routes run for Transport for London, taken
#' from the TfL Unified API (<https://api.tfl.gov.uk/Line/Mode/bus,tram>) on
#' 25 December 2026. Used by [tfl_fare_routes()] to tell the TfL routes of an
#' operator from its other routes. Powered by TfL Open Data.
#'
#' @format A data frame with 674 rows and one column, `route`
#' @family TfL fares
#' @md
"tfl_bus_routes"

#' Fare zones of Tube, DLR, Overground and Elizabeth line stations
#'
#' The Transport for London fare zones of every London Underground and
#' Docklands Light Railway station, taken from the TfL Unified API
#' (<https://api.tfl.gov.uk/StopPoint/Mode/tube,dlr>) on 25 December 2026, and
#' the same for the London Overground and Elizabeth line stations that are in a
#' numbered zone. Used by [gtfs_add_tfl_rail_fares()]. Powered by TfL Open Data.
#'
#' @format A data frame with 456 rows and 5 columns:
#' \describe{
#'   \item{station_id}{NaPTAN code of the station, e.g. `940GZZLUKSX`. The
#'     Tube, DLR and National Rail parts of a station have separate codes, and
#'     the National Rail ones start with `910G`.}
#'   \item{station_name}{name in the TNDS or National Rail timetable}
#'   \item{zone}{fare zone, e.g. `2`, or `2/3` for a station on the boundary,
#'     which counts as whichever zone makes the journey cheaper}
#'   \item{zone_min,zone_max}{the lowest and highest zone the station is in}
#' }
#' @family TfL fares
#' @md
"tfl_station_zones"

#' Zones charged between each pair of stations
#'
#' The lowest and highest fare zone that Transport for London charges for,
#' for every pair of London Underground, Docklands Light Railway, London
#' Overground and Elizabeth line stations. Used by
#' [gtfs_add_tfl_rail_fares()]. Edit it and pass it as `pairs` to correct a
#' fare.
#'
#' @details TfL does not publish this table. It was worked out on 25 December
#'   2026 from the October 2026 TNDS timetable and the National Rail timetable.
#'   The question it answers is mostly whether TfL expects a journey to go
#'   through Zone 1, which costs more. That is hard to tell where going through
#'   Zone 1 takes about as long as going round it. So about 2,700 pairs, mostly
#'   of that kind, were looked up in TfL's single fare finder, and similar
#'   pairs nearby were given the same answer.
#'
#'   The prices this gives were compared with the fare finder for pairs picked
#'   at random, before correcting those pairs as well:
#'
#'   * Tube and DLR stations, neither in Zone 1: 142 of 144 agreed (99%).
#'   * Pairs with an Overground or Elizabeth line station, not counting the
#'     Elizabeth line at Heathrow: 162 of 191 agreed (85%). The average error,
#'     counting the right ones as zero, was 21p in the peak. In 11 of the 29
#'     that were wrong TfL charges its higher National Rail prices, which this
#'     table cannot hold. That is most common at the stations between Clapham
#'     High Street and Queens Road Peckham.
#'
#' @format A data frame with 103,740 rows and 4 columns:
#' \describe{
#'   \item{station_a,station_b}{codes from [tfl_station_zones]. Each pair is
#'     listed once and applies in both directions.}
#'   \item{inner_zone,outer_zone}{lowest and highest zone charged for. Both are
#'     0 for the free journeys between Heathrow and Hatton Cross stations.}
#' }
#' @family TfL fares
#' @md
"tfl_station_pairs"
