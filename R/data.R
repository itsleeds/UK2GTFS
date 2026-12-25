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

#' Fare zones of Tube and DLR stations
#'
#' The Transport for London fare zones of every London Underground and
#' Docklands Light Railway station, taken from the TfL Unified API
#' (<https://api.tfl.gov.uk/StopPoint/Mode/tube,dlr>) on 25 December 2026. Used
#' by [gtfs_add_tfl_rail_fares()]. Powered by TfL Open Data.
#'
#' @format A data frame with 317 rows and 5 columns:
#' \describe{
#'   \item{station_id}{NaPTAN code of the station, e.g. `940GZZLUKSX`. The
#'     Tube and DLR parts of a station have separate codes.}
#'   \item{station_name}{name in the TNDS timetable}
#'   \item{zone}{fare zone, e.g. `2`, or `2/3` for a station on the boundary,
#'     which counts as whichever zone makes the journey cheaper}
#'   \item{zone_min,zone_max}{the lowest and highest zone the station is in}
#' }
#' @family TfL fares
#' @md
"tfl_station_zones"

#' Zones charged between each pair of Tube and DLR stations
#'
#' The lowest and highest fare zone that Transport for London charges for,
#' for every pair of London Underground and Docklands Light Railway stations.
#' Used by [gtfs_add_tfl_rail_fares()]. Edit it and pass it as `pairs` to
#' correct a fare.
#'
#' @details TfL does not publish this table. It was calculated on 25 December
#'   2026 from the October 2026 TNDS timetable. The question it answers is
#'   mostly whether TfL expects a journey to go through Zone 1, which costs
#'   more. A journey was taken to avoid the inner zones if that adds no more
#'   than 5 minutes to the quickest one, allowing 6 minutes for each change.
#'
#'   The prices this gives were compared with TfL's single fare finder. For 266
#'   pairs of stations picked at random, 260 (98%) agreed. Among the 227 of
#'   those with neither station in Zone 1, where a mistake is possible, 221
#'   (97%) did. The same sample was used to choose the 5 minutes, but any value
#'   from 0 to 10 does about as well. Every pair found to differ, including 25
#'   more from a separate check of stations on the London Overground, was
#'   corrected to TfL's fare. So expect about 3% of the pairs outside Zone 1 to
#'   have a fare that is too high or too low. They are mostly journeys TfL
#'   expects to be made by Overground, or around west London.
#'
#' @format A data frame with 50,086 rows and 4 columns:
#' \describe{
#'   \item{station_a,station_b}{codes from [tfl_station_zones]. Each pair is
#'     listed once and applies in both directions.}
#'   \item{inner_zone,outer_zone}{lowest and highest zone charged for. Both are
#'     0 for the free journeys between Heathrow and Hatton Cross stations.}
#' }
#' @family TfL fares
#' @md
"tfl_station_pairs"
