#' transxchange2gtfs
#'
#' @param obj transxchange object
#' @param run_debug logical, should debugs be done?
#' @param cal calendar
#' @param naptan naptan, or NULL to leave the stop columns to be joined on
#'   later by transxchange2gtfs()
#' @param quiet logical should messages be displayed
#' @param scotland logical should Scottish bank holidays be used?
#'
#' @noRd
#'
transxchange_export <- function(obj,
                                run_debug = TRUE,
                                cal = get_bank_holidays(),
                                naptan = NULL,
                                quiet = TRUE,
                                scotland = FALSE) {
  if (is.null(obj) || length(obj) == 0) {
    return(NULL)
  }
  JourneyPatternSections <- obj[["JourneyPatternSections"]]
  Operators <- obj[["Operators"]]
  Routes <- obj[["Routes"]]
  # RouteSections           <-  obj[["RouteSections"]]
  Services_main <- obj[["Services_main"]]
  StandardService <- obj[["StandardService"]]
  # Services_NonOperation   <-  obj[["Services_NonOperation"]]
  StopPoints <- obj[["StopPoints"]]
  VehicleJourneys <- obj[["VehicleJourneys"]]
  VehicleJourneys_exclude <- obj[["DaysOfNonOperation"]]
  VehicleJourneys_include <- obj[["DaysOfOperation"]]
  SpecialDaysOperation <- obj[["SpecialDaysOperation"]]
  VehicleJourneys_notes <- obj[["VehicleJourneys_notes"]]
  # Journeys with times of their own get a copy of their pattern with those in
  timed <- apply_vehiclejourney_links(obj[["VehicleJourneysTimingLinks"]],
                                      VehicleJourneys, JourneyPatternSections,
                                      StandardService)
  VehicleJourneys <- timed$VehicleJourneys
  JourneyPatternSections <- timed$JourneyPatternSections
  StandardService <- timed$StandardService
  ServicedOrganisations <- obj[["ServicedOrganisations"]]

  if (!is.data.frame(JourneyPatternSections) || nrow(JourneyPatternSections) == 0 ||
      !is.data.frame(Services_main) || nrow(Services_main) == 0 ||
      !is.data.frame(StandardService) || nrow(StandardService) == 0 ||
      !is.data.frame(VehicleJourneys) || nrow(VehicleJourneys) == 0) {
    return(NULL)
  }

  # select holidays to use
  if (scotland) {
    cal <- cal[cal$Scotland, ]
  } else {
    cal <- cal[cal$EnglandWales, ]
  }

  # Switch NA to NULL
  if (length(VehicleJourneys_exclude) == 1) {
    if (is.na(VehicleJourneys_exclude)) {
      VehicleJourneys_exclude <- NULL
    }
  }

  if (length(VehicleJourneys_include) == 1) {
    if (is.na(VehicleJourneys_include)) {
      VehicleJourneys_include <- NULL
    }
  }

  if(inherits(ServicedOrganisations, "data.frame")){
    if(nrow(ServicedOrganisations) == 0){
      ServicedOrganisations <- NULL
    }
  }

  # Early Subsets - move to import code
  VehicleJourneys <- VehicleJourneys[, c(
    "VehicleJourneyCode", "ServiceRef", "LineRef", "JourneyPatternRef", "DepartureTime",
    "DaysOfWeek","BankHolidaysOperate", "BankHolidaysNoOperate",
    "ServicedDaysOfOperation", "ServicedDaysOfOperationType",
    "ServicedDaysOfNonOperation", "ServicedDaysOfNonOperationType",
    "BHDaysOfOperation", "BHDaysOfNonOperation"
  )]
  if (anyNA(VehicleJourneys$JourneyPatternRef)) {
    warning(paste0("missing JourneyPatternRefs are guessed in ", Services_main$ServiceCode))

    if(is.na(VehicleJourneys$JourneyPatternRef[1])){
      vjna = VehicleJourneys$JourneyPatternRef[!is.na(VehicleJourneys$JourneyPatternRef)]
      VehicleJourneys$JourneyPatternRef[1] = vjna[1]
    }

    if (length(VehicleJourneys$JourneyPatternRef) >= 2) {
      for (jpri in seq.int(2L, length(VehicleJourneys$JourneyPatternRef))) {
        if (is.na(VehicleJourneys$JourneyPatternRef[jpri])) {
          VehicleJourneys$JourneyPatternRef[jpri] <- VehicleJourneys$JourneyPatternRef[jpri - 1]
        }
      }
    }

  }
  VehicleJourneys <- VehicleJourneys[!is.na(VehicleJourneys$JourneyPatternRef), ]
  if (nrow(VehicleJourneys) == 0) {
    return(NULL)
  }
  Services_main$StartDate <- as.Date(Services_main$StartDate)
  Services_main$EndDate <- as.Date(Services_main$EndDate)
  if (is.na(Services_main$StartDate[1]) || is.na(Services_main$EndDate[1])) {
    return(NULL)
  }

  # Remove Bookeable Services
  if (inherits(VehicleJourneys_notes, "data.frame")) {
    VehicleJourneys_notes <- VehicleJourneys_notes[
      bookable_note(VehicleJourneys_notes$NoteText), ]
    vjc_remove <- unique(VehicleJourneys_notes$VehicleJourneyCode)
    VehicleJourneys <- VehicleJourneys[!VehicleJourneys$VehicleJourneyCode %in% vjc_remove, ]
    if (nrow(VehicleJourneys) == 0) {
      return(NULL)
    }
  }

  # Split Service Organisations
  if (inherits(ServicedOrganisations,"data.frame")) {
    vj_so <- VehicleJourneys[, c("VehicleJourneyCode",
                                 "ServicedDaysOfOperation",
                                 "ServicedDaysOfOperationType",
                                 "ServicedDaysOfNonOperation",
                                 "ServicedDaysOfNonOperationType")]

    # CHeck for servide day of operation or non-operation
    vj_so_do <- vj_so[, c("VehicleJourneyCode", "ServicedDaysOfOperation","ServicedDaysOfOperationType")]
    vj_so_do <- vj_so_do[!is.na(vj_so_do$ServicedDaysOfOperation), ]
    vj_so_no <- vj_so[, c("VehicleJourneyCode", "ServicedDaysOfNonOperation","ServicedDaysOfNonOperationType")]
    vj_so_no <- vj_so_no[!is.na(vj_so_no$ServicedDaysOfNonOperation), ]

    # Check that orgnisations don't have both holidays and wordays in the same row
    ServicedOrganisations_work <- ServicedOrganisations[,c("OrganisationCode",
                                                           "WorkingDays.StartDate",
                                                           "WorkingDays.EndDate")]
    names(ServicedOrganisations_work) <- c("OrganisationCode","StartDate","EndDate")
    ServicedOrganisations_work$Type <- "WorkingDays"
    ServicedOrganisations_hol <- ServicedOrganisations[,c("OrganisationCode",
                                                           "Holidays.StartDate",
                                                           "Holidays.EndDate")]
    names(ServicedOrganisations_hol) <- c("OrganisationCode","StartDate","EndDate")
    ServicedOrganisations_hol$Type <- "Holidays"

    ServicedOrganisations <- rbind(ServicedOrganisations_work, ServicedOrganisations_hol)
    ServicedOrganisations <- ServicedOrganisations[!is.na(ServicedOrganisations$StartDate),]

    if(nrow(vj_so_do) > 0){
      vj_so_do <- dplyr::left_join(vj_so_do, ServicedOrganisations,
                                   by = c("ServicedDaysOfOperation" = "OrganisationCode",
                                          "ServicedDaysOfOperationType" = "Type"),
                                   relationship = "many-to-many")
      vj_so_do <- vj_so_do[,c("VehicleJourneyCode", "StartDate", "EndDate")]
      vj_so_do <- vj_so_do[!is.na(vj_so_do$StartDate),]
    } else {
      vj_so_do <- NULL
    }

    if(nrow(vj_so_no) > 0){
      vj_so_no <- dplyr::left_join(vj_so_no, ServicedOrganisations,
                                   by = c("ServicedDaysOfNonOperation" = "OrganisationCode",
                                          "ServicedDaysOfNonOperationType" = "Type"))
      vj_so_no <- vj_so_no[,c("VehicleJourneyCode", "StartDate", "EndDate")]
      vj_so_no <- vj_so_no[!is.na(vj_so_no$StartDate),]
    } else {
      vj_so_no <- NULL
    }




  #   # Get holidays and workdays
  #   ServicedOrganisations_workdays <- ServicedOrganisations[, c("OrganisationCode", "WorkingDays.StartDate", "WorkingDays.EndDate")]
  #   ServicedOrganisations_holidays <- ServicedOrganisations[, c("OrganisationCode", "Holidays.StartDate", "Holidays.EndDate", "Holidays.Description")]
  #   ServicedOrganisations_workdays <- ServicedOrganisations_workdays[!is.na(ServicedOrganisations_workdays$WorkingDays.StartDate), ]
  #   ServicedOrganisations_holidays <- ServicedOrganisations_holidays[!is.na(ServicedOrganisations_holidays$Holidays.StartDate), ]
  #
  #
  #   if (nrow(ServicedOrganisations_workdays) == 0) {
  #     ServicedOrganisations_workdays <- NULL
  #   } else {
  #
  #     if (nrow(vj_so_do) > 0) {
  #       ServicedOrganisations_workdays <- dplyr::left_join(ServicedOrganisations_workdays,
  #         vj_so_do,
  #         by = c("OrganisationCode" = "ServicedDaysOfOperation")
  #       )
  #       ServicedOrganisations_workdays <- ServicedOrganisations_workdays[, c("VehicleJourneyCode", "WorkingDays.StartDate", "WorkingDays.EndDate")]
  #       names(ServicedOrganisations_workdays) <- c("VehicleJourneyCode", "StartDate", "EndDate")
  #     } else {
  #       ServicedOrganisations_workdays <- NULL
  #       # stop("check this, service that runs only during holidays?")
  #     }
  #   }
  #
  #
  #   if (nrow(ServicedOrganisations_holidays) == 0) {
  #     ServicedOrganisations_holidays <- NULL
  #   } else {
  #
  #     if (nrow(vj_so_no) > 0) {
  #       ServicedOrganisations_holidays <- dplyr::left_join(ServicedOrganisations_holidays,
  #         vj_so_no,
  #         by = c("OrganisationCode" = "ServicedDaysOfNonOperation")
  #       )
  #       ServicedOrganisations_holidays <- ServicedOrganisations_holidays[, c("VehicleJourneyCode", "Holidays.StartDate", "Holidays.EndDate")]
  #       names(ServicedOrganisations_holidays) <- c("VehicleJourneyCode", "StartDate", "EndDate")
  #       if (all(is.na(ServicedOrganisations_holidays$VehicleJourneyCode))) {
  #         ServicedOrganisations_holidays <- NULL
  #       }
  #     } else {
  #       ServicedOrganisations_holidays <- NULL
  #       # stop("check this, service that runs only during holidays?")
  #     }
  #   }
    } else {
     # ServicedOrganisations_workdays <- NULL
     # ServicedOrganisations_holidays <- NULL
      vj_so_no <- NULL
      vj_so_do <- NULL
   }

  # A journey that references several ServicedOrganisations is imported as
  # several rows (one per organisation). The organisation dates were captured
  # in vj_so_do / vj_so_no above, so collapse back to one row per journey to
  # avoid duplicated trip_ids downstream.
  VehicleJourneys <- VehicleJourneys[!duplicated(VehicleJourneys$VehicleJourneyCode), ]



  # Append ServicedOrganisations Dates to inclusions and exclusions
  # If VehicleJourneys_exclude or _include have ServicedOrganisationRef rather than Start and End Dates
  if (!is.null(VehicleJourneys_exclude)) {
    if (!all(names(VehicleJourneys_exclude) %in% c("VehicleJourneyCode", "StartDate", "EndDate"))) {
      stop("need to rebuild this case for new ServicedOrganisations")
    }
  }

  if (!is.null(VehicleJourneys_include)) {
    if (!all(names(VehicleJourneys_include) %in% c("VehicleJourneyCode", "StartDate", "EndDate"))) {
      stop("need to rebuild this case for new ServicedOrganisations")
    }
  }


  # Import ServicedOrganisations in to VehicleJourneys
  #
  # Non-operation is restrictive whichever section it came from, so the
  # ServicedOrganisation dates join the SpecialDaysOperation ones.
  #
  # Operation is NOT: SpecialDaysOperation/DaysOfOperation means "also run on
  # these extra dates" (Christmas specials and the like) and stays additive,
  # while ServicedOrganisationDayType/DaysOfOperation means "run ONLY on this
  # organisation's dates" and restricts the journey's calendar. They are kept
  # apart here and handled separately in Steps 1b and 1c.
  VehicleJourneys_exclude <- rbind(VehicleJourneys_exclude, vj_so_no)
  VehicleJourneys_so_include <- vj_so_do

  if (!is.null(VehicleJourneys_exclude)) {
    if (nrow(VehicleJourneys_exclude) == 0) {
      VehicleJourneys_exclude <- NULL
    }
  }

  if (!is.null(VehicleJourneys_include)) {
    if (nrow(VehicleJourneys_include) == 0) {
      VehicleJourneys_include <- NULL
    }
  }

  if (!is.null(VehicleJourneys_so_include)) {
    if (nrow(VehicleJourneys_so_include) == 0) {
      VehicleJourneys_so_include <- NULL
    }
  }



  # Journey Pattern Sections ------------------------------------------------

  # Remove occasional -
  JourneyPatternSections$RunTime <- gsub("-","",JourneyPatternSections$RunTime)
  JourneyPatternSections$To.WaitTime <- gsub("-","",JourneyPatternSections$To.WaitTime)
  JourneyPatternSections$From.WaitTime <- gsub("-","",JourneyPatternSections$From.WaitTime)


  if (run_debug) {
    chk <- gsub("[0-9]", "", JourneyPatternSections$RunTime)
    chk <- unique(chk)
    chk_valid <- c("PTM", "PTS", "PTMS", "PTHM", "PTH", "PTHMS","PTHS")
    if (!all(chk %in% chk_valid)) {
      stop(paste0("Unknown time formats: ", chk[!chk %in% chk_valid]))
    }
    rm(chk, chk_valid)
  }

  JourneyPatternSections$RunTime <- clean_times(JourneyPatternSections$RunTime)
  JourneyPatternSections$To.WaitTime <- clean_times(JourneyPatternSections$To.WaitTime)
  JourneyPatternSections$From.WaitTime <- clean_times(JourneyPatternSections$From.WaitTime)

  # stops are built from stop_times at the end of this function, once the
  # journey patterns have been expanded - see there for why

  # routes ------------------------------------------------------------------
  # route_id, agency_id, route_short_name, route_long_name, route_desc, route_type

  # One GTFS route per Line in the service (e.g. lines "26" and "26a" become
  # separate routes). Journeys are matched to their line via LineRef further
  # down; single-line services keep the ServiceCode as their route_id.
  Lines <- obj[["Lines"]]
  if (is.null(Lines) || nrow(Lines) == 0) {
    Lines <- data.frame(LineID = NA_character_,
                        LineName = Services_main$LineName[1],
                        stringsAsFactors = FALSE)
  }
  route_lines <- unique(Lines[, "LineName", drop = FALSE])
  if (nrow(route_lines) > 1) {
    route_lines$route_id <- paste0(Services_main$ServiceCode[1], "L", seq_len(nrow(route_lines)))
  } else {
    route_lines$route_id <- Services_main$ServiceCode[1]
  }
  Lines <- dplyr::left_join(Lines, route_lines, by = "LineName")

  routes <- data.frame(
    route_id = route_lines$route_id,
    agency_id = Services_main$RegisteredOperatorRef[1],
    route_short_name = route_lines$LineName,
    route_long_name = paste0(Services_main$Origin[1], " - ", Services_main$Destination[1]),
    route_desc = Services_main$Description[1],
    route_type = Services_main$Mode[1],
    stringsAsFactors = FALSE
  )
  routes$agency_id <- gsub("OId_", "", routes$agency_id)
  routes$route_type <- sapply(routes$route_type, clean_route_type)

  # Tidy route_short_name. Long names are kept, not blanked; see
  # clean_route_short_name() for why that matters to deduplication.
  routes$route_short_name <- clean_route_short_name(routes$route_short_name)

  # Remove Duplicated descriptions
  routes$route_desc <- ifelse(routes$route_desc == routes$route_long_name, "", routes$route_desc)

  # Carry the ServiceCode through into the feed. It is the only thing that says
  # which registration a route came from, and without it two files describing
  # one line - which is how Transport for London publishes a re-registration,
  # under a new code each time - are indistinguishable once converted. Written
  # as a bracketed suffix, so it can be read back or stripped with a
  # regexp without touching the publisher's own text.
  service_code <- Services_main$ServiceCode[1]
  if (!is.na(service_code) && nzchar(service_code)) {
    tag <- paste0("[ServiceCode: ", service_code, "]")
    routes$route_desc <- ifelse(nzchar(routes$route_desc),
                                paste(routes$route_desc, tag),
                                tag)
  }


  # agency ------------------------------------------------------------------
  # agency_id, agency_name, agency_url, agency_timezone

  # Check which code is used
  if (is.null(Operators) || !is.data.frame(Operators) || nrow(Operators) == 0) {
    routes$agency_id[is.na(routes$agency_id) | !nzchar(routes$agency_id)] <- "Unknown"
    agency_id <- unique(routes$agency_id)
    agency_name <- rep("Unknown Operator", length(agency_id))
  } else {
    # RegisteredOperatorRef is an IDREF to Operator/@id (often a local value
    # like "O1", "2", or a UUID); resolve it to the NationalOperatorCode so
    # agency_ids are meaningful and consistent across files
    noc_map <- ifelse(is.na(Operators$NationalOperatorCode) | !nzchar(Operators$NationalOperatorCode),
                      Operators$OperatorCode, Operators$NationalOperatorCode)
    if (all(is.na(routes$agency_id) | !nzchar(routes$agency_id)) && nrow(Operators) == 1) {
      fallback_id <- noc_map[1]
      if (is.na(fallback_id) || !nzchar(fallback_id)) fallback_id <- Operators$OperatorID[1]
      if (is.na(fallback_id) || !nzchar(fallback_id)) fallback_id <- "Unknown"
      routes$agency_id <- fallback_id
    } else if (!is.null(Operators$OperatorID) &&
               !all(routes$agency_id %in% Operators$NationalOperatorCode) &&
               all(routes$agency_id %in% Operators$OperatorID)) {
      routes$agency_id <- noc_map[match(routes$agency_id, Operators$OperatorID)]
    }
    if (all(routes$agency_id %in% Operators$NationalOperatorCode) &&
        !anyNA(Operators$NationalOperatorCode) && all(nzchar(Operators$NationalOperatorCode))) {
      agency_id <- Operators$NationalOperatorCode
    } else if (all(routes$agency_id %in% Operators$OperatorCode) &&
               !anyNA(Operators$OperatorCode) && all(nzchar(Operators$OperatorCode))) {
      agency_id <- Operators$OperatorCode
    } else {
      if (length(unique(routes$agency_id)) == 1 && length(unique(Operators$NationalOperatorCode)) == 1) {
        agency_id <- unique(routes$agency_id)
      } else {
        stop("Unable to match OperatorCode between Services_main and Operators")
      }
    }
    agency_id[is.na(agency_id) | !nzchar(agency_id)] <- "Unknown"
    routes$agency_id[is.na(routes$agency_id) | !nzchar(routes$agency_id)] <- "Unknown"

    if (is.null(Operators$TradingName)) {
      agency_name <- Operators$OperatorShortName
    } else {
      agency_name <- ifelse(is.na(Operators$TradingName) | !nzchar(Operators$TradingName),
                            Operators$OperatorShortName,
                            Operators$TradingName)
    }
    if (!is.null(Operators$OperatorNameOnLicence)) {
      agency_name <- ifelse(is.na(agency_name) | !nzchar(agency_name),
                            Operators$OperatorNameOnLicence,
                            agency_name)
    }
    agency_name <- ifelse(is.na(agency_name) | !nzchar(agency_name),
                          ifelse(is.na(agency_id) | !nzchar(agency_id),
                                 "Unknown Operator", agency_id),
                          agency_name)
  }

  # Correct operators known to declare the wrong Mode. This has to come after
  # the block above, because that is where agency_id is resolved to a National
  # Operator Code and the lookup is keyed on the NOC. See
  # operator_mode_overrides() for what is in the table and why.
  routes$route_type <- apply_mode_overrides(routes$route_type,
                                            routes$agency_id,
                                            routes$route_short_name)





  agency <- data.frame(
    agency_id = agency_id,
    agency_name = agency_name,
    agency_url = "http://www.URL-IS-MISSING.com",
    agency_timezone = "Europe/London",
    agency_lang = "en",
    stringsAsFactors = FALSE
  )

  name2id <- function(nm){
    aid <- strsplit(as.character(nm), " ")[[1]]
    aid <- lapply(aid, function(x){
      xchar <- nchar(x)
      if(xchar >= 4){
        x <- paste0(substr(x,1,3), substr(x,xchar,xchar))
      }
      return(x)
    })
    aid <- unlist(aid)
    aid <- paste0(aid, collapse = "")
    return(aid)
  }

  for (j in seq_len(nrow(agency))) {
    if (!is.na(agency$agency_id[j]) && agency$agency_id[j] == "O1") {
      aid <- name2id(agency$agency_name[j])
      agency$agency_id[j] <- aid
      routes$agency_id[routes$agency_id == "O1"] <- aid
      message(paste0("Agency ID is O1 changing to ", aid))
    }
  }

  # trips calendar calendar_dates -------------------------------------------------
  ###### Redo: Again
  trips <- VehicleJourneys[, c("ServiceRef", "LineRef", "VehicleJourneyCode", "DepartureTime", "JourneyPatternRef", "DaysOfWeek")]
  names(trips) <- c("route_id", "LineRef", "trip_id", "DepartureTime", "JourneyPatternRef", "DaysOfWeek")
  trips[] <- lapply(trips, as.character)

  # assign each journey to its line's route via LineRef; fall back to the
  # first route when the LineRef is missing or unmatched
  trips$route_id <- Lines$route_id[match(trips$LineRef, Lines$LineID)]
  trips$route_id[is.na(trips$route_id)] <- route_lines$route_id[1]
  trips$LineRef <- NULL


  trips$StartDate <- unique(Services_main$StartDate) # unique is bodge to add in support for mulitple services
  trips$EndDate <- unique(Services_main$EndDate)
  # trips$service_id_temp <- seq(1,nrow(trips))
  trips$trip_id <- as.character(trips$trip_id)

  # If DaysOfWeek unspecidied for vehicle jounrey inherit from Services_main
  trips$DaysOfWeek[is.na(trips$DaysOfWeek)] <- Services_main$DaysOfWeek


  # Step 1: Do we Have any exclusions
  if (inherits(VehicleJourneys_exclude,"data.frame")) {
    # Yes - Build Exclusions

    VehicleJourneys_exclude <- VehicleJourneys_exclude[VehicleJourneys_exclude$StartDate <= VehicleJourneys_exclude$EndDate,]
    # Split Exclusions by Vehicle Jounrey
    trip_exc <- split(VehicleJourneys_exclude, VehicleJourneys_exclude$VehicleJourneyCode)
    trip_split <- split(trips, trips$trip_id)
    trip_split <- lapply(trip_split, exclude_trips, trip_exc = trip_exc)
    trip_split <- trip_split[vapply(trip_split,
                                    function(x){nrow(x) > 0},
                                    FUN.VALUE = TRUE, USE.NAMES = FALSE)]
    trips <- dplyr::bind_rows(trip_split)
    if(nrow(trips) == 0){
      # Total Exclusion
      return(NULL)
    }
  }

  # Step 1b: ServicedOrganisation days of operation
  # A ServicedOrganisationDayType/DaysOfOperation reference means the journey
  # runs ONLY on that organisation's dates, so it restricts the journey's
  # calendar rather than adding to it - see include_trips().
  if (inherits(VehicleJourneys_so_include,"data.frame")) {
    VehicleJourneys_so_include <- VehicleJourneys_so_include[
      VehicleJourneys_so_include$StartDate <= VehicleJourneys_so_include$EndDate,]
    if (nrow(VehicleJourneys_so_include) > 0) {
      if (!"exclude_days" %in% names(trips)) {
        trips$exclude_days <- NA
      }
      trip_inc <- split(VehicleJourneys_so_include,
                        VehicleJourneys_so_include$VehicleJourneyCode)
      trip_split <- split(trips, trips$trip_id)
      trip_split <- lapply(trip_split, include_trips, trip_inc = trip_inc)
      trip_split <- trip_split[vapply(trip_split,
                                      function(x){nrow(x) > 0},
                                      FUN.VALUE = TRUE, USE.NAMES = FALSE)]
      trips <- dplyr::bind_rows(trip_split)
      if(nrow(trips) == 0){
        # Every journey is outside its serviced organisation's dates
        return(NULL)
      }
    }
  }

  # Step 1c: SpecialDaysOperation days of operation, which are additive
  if (inherits(VehicleJourneys_include,"data.frame")) {
    trips_include <- split(VehicleJourneys_include, VehicleJourneys_include$VehicleJourneyCode)
    trips_include <- lapply(trips_include, list_include_days)
    trips_include <- data.frame(
      trip_id = rep(names(trips_include), times = lengths(trips_include)),
      date = as.Date(unlist(trips_include), origin = "1970-01-01"),
      stringsAsFactors = FALSE
    )
    trips_include$exception_type <- 1
  }

  # Step 1d: Turn whatever exclusions Steps 1 and 1b left into calendar_dates
  if ("exclude_days" %in% names(trips)) {
    trips_exclude <- trips[, c("trip_id", "exclude_days")]
    trips_exclude <- trips_exclude[lengths(trips_exclude$exclude_days) > 0, ] # For lists
    trips_exclude <- trips_exclude[!is.na(trips_exclude$exclude_days), ] # For NAs
    if (nrow(trips_exclude) > 0) {
      trips_exclude <- data.frame(
        trip_id = rep(trips_exclude$trip_id, times = lengths(trips_exclude$exclude_days)),
        date = as.Date(unlist(trips_exclude$exclude_days), origin = "1970-01-01"),
        stringsAsFactors = FALSE
      )
      trips_exclude$exception_type <- 2
      # An explicit SpecialDaysOperation inclusion wins over an exclusion
      # implied by a serviced organisation's date ranges, so that no date ends
      # up both added and cancelled for the same service
      if (exists("trips_include")) {
        trips_exclude <- trips_exclude[
          !paste(trips_exclude$trip_id, trips_exclude$date) %in%
            paste(trips_include$trip_id, trips_include$date), ]
      }
      if (nrow(trips_exclude) == 0) {
        rm(trips_exclude)
      }
    } else {
      rm(trips_exclude)
    }
  }


  # Step 2: Prep the Bank Holidays
  cal <- cal[cal$date >= Services_main$StartDate & cal$date <= Services_main$EndDate, ]
  if(nrow(cal) > 0){
    bank_holidays <- VehicleJourneys[, c("VehicleJourneyCode", "BankHolidaysOperate", "BankHolidaysNoOperate","BHDaysOfOperation","BHDaysOfNonOperation")]
    bank_holidays[] <- lapply(bank_holidays, as.character)
    bank_holidays <- unique(bank_holidays)

    if(run_debug){
      # Check for duplication
      if(any(dplyr::if_else(!is.na(bank_holidays$BankHolidaysOperate) & !is.na(bank_holidays$BHDaysOfOperation),
                            TRUE, FALSE))){
        stop("Bank holidays operation specified in both BankHolidaysOperate and BHDaysOfOperation")
      }

      if(any(dplyr::if_else(!is.na(bank_holidays$BankHolidaysNoOperate) & !is.na(bank_holidays$BHDaysOfOperation),
                            TRUE, FALSE))){
        stop("Bank holidays operation specified in both BankHolidaysNoOperate and BHDaysOfNonOperation")
      }

    }

    # Merge Duplicated columns
    bank_holidays$BHDaysOfOperation  <- dplyr::if_else(bank_holidays$BHDaysOfOperation  == "NA",
                                                       NA_character_, bank_holidays$BHDaysOfOperation)
    bank_holidays$BHDaysOfNonOperation  <- dplyr::if_else(bank_holidays$BHDaysOfNonOperation  == "NA",
                                                          NA_character_, bank_holidays$BHDaysOfNonOperation)
    bank_holidays$BankHolidaysOperate <- dplyr::if_else(is.na(bank_holidays$BankHolidaysOperate),
                                                        bank_holidays$BHDaysOfOperation,
                                                        bank_holidays$BankHolidaysOperate)
    bank_holidays$BankHolidaysNoOperate <- dplyr::if_else(is.na(bank_holidays$BankHolidaysNoOperate),
                                                          bank_holidays$BHDaysOfNonOperation,
                                                          bank_holidays$BankHolidaysNoOperate)
    bank_holidays$BHDaysOfOperation <- NULL
    bank_holidays$BHDaysOfNonOperation <- NULL
    names(bank_holidays) <- c("trip_id", "BankHolidaysOperate", "BankHolidaysNoOperate")

    bank_holidays$BankHolidaysOperate[bank_holidays$BankHolidaysOperate == "AllBankHolidays"] <- paste(cal$name, collapse = ", ")
    bank_holidays$BankHolidaysNoOperate[bank_holidays$BankHolidaysNoOperate == "AllBankHolidays"] <- paste(cal$name, collapse = ", ")

    bank_holidays$BankHolidaysOperate[bank_holidays$BankHolidaysOperate == "HolidayMondays"] <- paste(cal$name[lubridate::wday(cal$date, week_start = 1) == 1], collapse = ", ")
    bank_holidays$BankHolidaysNoOperate[bank_holidays$BankHolidaysNoOperate == "HolidayMondays"] <- paste(cal$name[lubridate::wday(cal$date, week_start = 1) == 1], collapse = ", ")

    bank_holidays_inc <- break_up_holidays2(bank_holidays, "BankHolidaysOperate", cal = cal)
    bank_holidays_exc <- break_up_holidays2(bank_holidays, "BankHolidaysNoOperate", cal = cal)
    if (!is.null(bank_holidays_inc)) {
      bank_holidays_inc <- dplyr::left_join(bank_holidays_inc, cal, by = c("hols" = "name"), relationship = "many-to-many")
    }
    if (!is.null(bank_holidays_exc)) {
      bank_holidays_exc <- dplyr::left_join(bank_holidays_exc, cal, by = c("hols" = "name"), relationship = "many-to-many")
    }
    bank_holidays <- rbind(bank_holidays_inc, bank_holidays_exc)
    bank_holidays <- bank_holidays[, c("trip_id", "date", "exception_type")]

    bank_holidays <- bank_holidays[!is.na(bank_holidays$date), ]
  } else {
    bank_holidays <- cal
  }



  # Step 3: Merge Exclusions and bank_holidays, then summarise the exclusions
  if (exists("trips_exclude")) {
    calendar_dates <- trips_exclude
    if(!is.null(bank_holidays)){
      if (nrow(bank_holidays) > 0) {
        calendar_dates <- rbind(calendar_dates, bank_holidays)
      }
    }
  } else {
    calendar_dates <- bank_holidays
  }

  if (exists("trips_include")) {
    calendar_dates <- rbind(calendar_dates, trips_include)
  }

  if(!is.null(calendar_dates)){
    if (nrow(calendar_dates) == 0) {
      calendar_dates <- NULL
    }
  }


  # Step 4: Make the calendar
  calendar <- trips[, c("trip_id", "StartDate", "EndDate", "DaysOfWeek")]
  names(calendar) <- c("trip_id", "start_date", "end_date", "DaysOfWeek")
  calendar$start_date <- gsub("-", "", calendar$start_date)
  calendar$end_date <- gsub("-", "", calendar$end_date)

  # Step 5: Make the unique service_id
  if (is.null(calendar_dates)) {
    calendar_dates <- data.frame(
      trip_id = character(),
      date = character(),
      exception_type = character(),
      stringsAsFactors = FALSE
    )
    calendar_summary <- dplyr::group_by(calendar, start_date, end_date, DaysOfWeek)
  } else {
    # remove calendar_dates for trips that have been competly removed
    calendar_dates <- calendar_dates[calendar_dates$trip_id %in% calendar$trip_id, ]

    calendar_summary <- dplyr::group_by(calendar, start_date, end_date, DaysOfWeek)
    calendar_dates_summary <- dplyr::group_by(calendar_dates, trip_id)
    calendar_dates_summary <- dplyr::summarise(calendar_dates_summary,
      pattern = paste(c(as.character(date), exception_type), collapse = "")
    )
    calendar_summary$trip_id <- as.character(calendar_summary$trip_id)
    calendar_summary <- dplyr::left_join(calendar, calendar_dates_summary, by = "trip_id")
    calendar_summary <- dplyr::group_by(calendar_summary, start_date, end_date, DaysOfWeek, pattern)
  }

  calendar_summary$service_id <- dplyr::group_indices(calendar_summary)
  calendar_summary <- calendar_summary[, c("trip_id", "service_id")]
  calendar <- dplyr::left_join(calendar, calendar_summary, by = "trip_id")
  calendar_dates <- dplyr::left_join(calendar_dates, calendar_summary, by = "trip_id")
  trips <- dplyr::left_join(trips, calendar_summary, by = "trip_id")

  calendar <- calendar[, c("service_id", "start_date", "end_date", "DaysOfWeek")]
  calendar <- unique(calendar)

  calendar_dates <- calendar_dates[, c("service_id", "date", "exception_type")]

  # Check SpecialDaysOperation
  if (!is.null(SpecialDaysOperation)) {
    # stop("check against new method ")
    SpecialDaysOperation$exception_type <- ifelse(SpecialDaysOperation$type == "DaysOperation", 1, 2)
    # service_ids <- unique(calendar_dates$service_id)
    service_ids <- unique(calendar$service_id)
    SpecialDaysOperation <- data.frame(
      service_id = rep(service_ids, nrow(SpecialDaysOperation)),
      date = rep(SpecialDaysOperation$StartDate, length(service_ids)),
      exception_type = rep(SpecialDaysOperation$exception_type, length(service_ids)),
      stringsAsFactors = FALSE
    )
    calendar_dates <- rbind(calendar_dates, SpecialDaysOperation)
  }

  calendar_dates <- unique(calendar_dates)
  calendar_dates$date <- gsub("-", "", calendar_dates$date)

  # A service can end up both added and cancelled on the same date. TNDS has
  # vehicle journeys naming the same holiday in BankHolidayOperation's
  # DaysOfOperation and DaysOfNonOperation (e.g. TfL's night buses on the late
  # summer bank holiday), and the SpecialDaysOperation block above is applied
  # to every service, so it can land on a date a bank holiday already removed.
  # TransXChange gives non-operation precedence and GTFS allows only one row
  # per service_id + date, so keep the cancellation and drop the addition.
  if (nrow(calendar_dates) > 0) {
    dup_key <- paste(calendar_dates$service_id, calendar_dates$date)
    cancelled <- dup_key %in% dup_key[calendar_dates$exception_type == 2]
    calendar_dates <- calendar_dates[
      !(cancelled & calendar_dates$exception_type == 1), ]
  }

  if (run_debug) {
    if (any(is.na(calendar_dates))) {
      stop("NA values in calendar_dates")
    }
  }

  trips <- trips[, c("route_id", "service_id", "trip_id", "DepartureTime", "JourneyPatternRef")]

  if (nrow(trips) == 0) {
    # In some cases there are no trips e.g. a total exclusion of all dates
    # so return nothing
    return(NULL)
  }

  # Step 6: Make calendar DaysOfWeek of the week
  calendar_days <- as.data.frame(t(sapply(as.character(calendar$DaysOfWeek), clean_days, USE.NAMES = FALSE)))
  names(calendar_days) <- c("monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday")

  calendar <- cbind(calendar, calendar_days)
  calendar <- calendar[, c("service_id", "monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday", "start_date", "end_date")]
  rm(calendar_days)

  # Step 7: Make stop_times

  stop_times <- make_stop_times(jps = JourneyPatternSections, trips = trips, ss = StandardService)
  if (is.null(stop_times) || nrow(stop_times) == 0) {
    return(NULL)
  }
  # stop_times <- check_stop_times(stop_times)

  # rebuild ids
  # trips$service_id <- gsub("[[:punct:]]","",trips$service_id)
  trips$trip_id <- gsub("[[:punct:]]", "", trips$trip_id)
  trips$route_id <- gsub("[[:punct:]]", "", trips$route_id)
  trips <- trips[, c("route_id", "service_id", "trip_id")]

  routes$route_id <- gsub("[[:punct:]]", "", routes$route_id)
  stop_times$trip_id <- gsub("[[:punct:]]", "", stop_times$trip_id)

  # Clean Up any flaws

  # Every stop the timetable actually references, and only those. This used to
  # be built by joining StopPoints to NAPTAN and then adding back any stop that
  # stop_times referenced but StopPoints had missed - which comes to the same
  # set, because a stop_id reaches stop_times only by way of a journey pattern.
  # The declared stops keep their file order and the strays follow, as before.
  #
  # The NAPTAN columns are added once, to the merged feed, by
  # transxchange2gtfs(). NAPTAN has around 476,000 rows, so joining it inside
  # every file's conversion re-hashed the whole table once per file and was the
  # most expensive single operation in the export. A caller using this function
  # on its own can still pass `naptan` and get the columns here.
  used <- unique(stop_times$stop_id)
  declared <- as.character(StopPoints$StopPointRef)
  stops <- data.frame(
    stop_id = c(declared[declared %in% used], setdiff(used, declared)),
    stringsAsFactors = FALSE)
  if (!is.null(naptan)) {
    stops <- txc_join_naptan(stops, naptan)
  }

  res_final <- list(agency, stops, routes, trips, stop_times, calendar, calendar_dates)
  names(res_final) <- c("agency", "stops", "routes", "trips", "stop_times", "calendar", "calendar_dates")

  # Validating a feed whose stops have no coordinates yet would report every
  # stop as broken, so when the NAPTAN join is deferred transxchange2gtfs()
  # validates the merged feed instead - once, on what it is actually going to
  # return.
  if (!is.null(naptan)) {
    gtfs_validate_internal(res_final)
  }

  return(res_final)
}


#' Attach the NAPTAN stop columns to a table of stop_ids
#'
#' Kept in one place because transxchange_export() uses it when a caller hands
#' it a NAPTAN table directly, and transxchange2gtfs() uses it once on the
#' merged feed.
#'
#' @param stops data frame with a stop_id column
#' @param naptan stop locations from get_naptan()
#' @noRd
txc_join_naptan <- function(stops, naptan) {
  stops$stop_id <- as.character(stops$stop_id)
  if (is.null(naptan)) {
    stops$stop_code <- NA_character_
    stops$stop_name <- NA_character_
    stops$stop_lon <- NA_real_
    stops$stop_lat <- NA_real_
    return(stops)
  }
  dplyr::left_join(stops, naptan, by = "stop_id")
}
