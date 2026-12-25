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
