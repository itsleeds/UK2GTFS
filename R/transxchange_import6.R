#' Import a TransXchange XML file
#'
#' @param file character, path to an XML file e.g. "C:/data/file.xml"
#' @param run_debug logical, if TRUE extra checks are performed, default TRUE
#' @param full_import logical, if false data no needed for GTFS is excluded
#'
#' @details This function imports the raw transXchange XML files and converts
#' them to a R readable format.
#'
#' A single TransXchange file may declare several `<Service>` elements (a
#' registration covering, say, the CB2 to CB6 school services as one document).
#' The export path is written around one service per object - it reads
#' `Services_main$...[1]` for the route id, name, agency and mode - so such a
#' file is split into one import result per service and the result carries
#' class `txc_multi`. [transxchange2gtfs()] flattens those back into the list
#' of objects it converts, so each service becomes its own GTFS route.
#'
#' @return For a single-service file, a named list of data frames, one per
#'   TransXchange section, or NULL if the file contains nothing to convert.
#'   For a multi-service file, a `txc_multi` list of such objects.
#' @export

transxchange_import <- function(file, run_debug = TRUE, full_import = FALSE) {
  xml <- xml2::read_xml(file)

  # Several services in one file cannot be represented by one import object,
  # so recurse over per-service copies of the document instead of failing.
  if (xml2::xml_length(xml2::xml_child(xml, "d1:Services")) > 1) {
    return(txc_import_multiservice(file, xml,
                                   run_debug = run_debug,
                                   full_import = full_import))
  }

  txc_import_single(xml, file, run_debug = run_debug,
                    full_import = full_import)
}


#' Import one service from a multi-service TransXchange file
#'
#' Parses shared sections (`StopPoints`, `JourneyPatternSections`, `Operators`,
#' `ServicedOrganisations`, `VehicleJourneys`) once, then splits by `<Service>`
#' and subsets each service's sections to what it references.
#'
#' @param file character, path to the XML file (recorded as `filename`)
#' @param xml the already-parsed document
#' @param run_debug,full_import passed to the importer
#' @noRd
txc_import_multiservice <- function(file, xml, run_debug = TRUE,
                                    full_import = FALSE) {
  ns <- xml2::xml_ns(xml)
  services <- xml2::xml_children(xml2::xml_child(xml, "d1:Services"))
  codes <- xml2::xml_text(xml2::xml_find_first(services, "d1:ServiceCode", ns = ns))

  # Splitting is only safe if every journey says which service it belongs to.
  # Without that the journeys cannot be divided up, and guessing would credit
  # one service with another's trips - so fail loudly, as this function's
  # predecessor did for every multi-service file.
  vj_container <- xml2::xml_child(xml, "d1:VehicleJourneys")
  vjs <- xml2::xml_children(vj_container)
  refs <- xml2::xml_text(xml2::xml_find_first(vjs, "d1:ServiceRef", ns = ns))
  if (length(vjs) > 0 && (anyNA(refs) || !all(refs %in% codes))) {
    stop("More than one service, and VehicleJourneys cannot be attributed to ",
         "them: ", sum(is.na(refs)), " with no ServiceRef, ",
         sum(!is.na(refs) & !refs %in% codes), " referencing an absent service")
  }
  if (anyDuplicated(codes) > 0) {
    stop("More than one service, and ServiceCodes are not unique: ",
         paste(codes[duplicated(codes)], collapse = ", "))
  }
  if (length(vjs) == 0) {
    warning("No VehicleJourneys in ", file)
    return(NULL)
  }

  # Inherit operating profiles once across the whole document, scoping each
  # journey's fallback to its own Service and JourneyPattern.
  txc_inherit_profiles(xml)

  StopPoints_node <- xml2::xml_child(xml, "d1:StopPoints")
  StopLocations_all <- import_stop_locations(StopPoints_node)
  StopPoints_all <- import_stoppoints(StopPoints_node, full_import = full_import)

  RouteSections_all <- NULL
  if (full_import) {
    RouteSections <- xml2::xml_child(xml, "d1:RouteSections")
    RouteSections <- xml2::as_list(RouteSections)
    rs_clean <- function(rs) {
      rs_attr <- attributes(rs)$id
      rs <- rs[names(rs) == "RouteLink"]
      rs <- lapply(rs, function(x) {
        tmp <- x$Distance
        ids <- attributes(x)$id
        if (is.null(tmp)) {
          tmp <- NA
        }
        x$LinkID <- ids
        x$Distance <- tmp
        x <- x[c("From", "To", "Distance", "Direction", "LinkID")]
        return(x)
      })
      rs <- data.frame(matrix(unlist(rs), nrow = length(rs), byrow = TRUE), stringsAsFactors = FALSE)
      names(rs) <- c("From", "To", "Distance", "Direction", "LinkID")
      rs$SectionID <- rs_attr
      return(rs)
    }
    RouteSections_all <- lapply(RouteSections, rs_clean)
    RouteSections_all <- dplyr::bind_rows(RouteSections_all)
    RouteSections_all[] <- lapply(RouteSections_all, factor)
  }

  JPS_node <- xml2::xml_child(xml, "d1:JourneyPatternSections")
  JPS_all <- if (length(JPS_node) > 0) {
    import_journeypatternsections(journeypatternsections = JPS_node)
  } else {
    NULL
  }

  Operators_node <- xml2::xml_child(xml, "d1:Operators")
  Operators_all <- if (length(Operators_node) == 0) {
    NULL
  } else {
    import_operators(operators = Operators_node)
  }

  SO_node <- xml2::xml_child(xml, "d1:ServicedOrganisations")
  ServicedOrganisations <- if (xml2::xml_length(SO_node) > 0) {
    import_ServicedOrganisations(SO_node)
  } else {
    NULL
  }

  open_days <- getOption("UK2GTFS_opt_openEndedDays", default = 3650)
  CreationDate <- as.Date(lubridate::ymd_hms(xml2::xml_attr(xml, "CreationDateTime")))
  ModifiedDate <- as.Date(lubridate::ymd_hms(xml2::xml_attr(xml, "ModificationDateTime")))

  vj_res <- import_vehiclejourneys2(vj_container)
  vj_by_svc <- split(vj_res$VehicleJourneys, vj_res$VehicleJourneys$ServiceRef)
  doo_all <- vj_res$DaysOfOperation
  dno_all <- vj_res$DaysOfNonOperation
  vjn_all <- vj_res$VJ_Notes
  doo_by_vjc <- if (!is.null(doo_all) && nrow(doo_all) > 0) split(doo_all, doo_all$VehicleJourneyCode) else NULL
  dno_by_vjc <- if (!is.null(dno_all) && nrow(dno_all) > 0) split(dno_all, dno_all$VehicleJourneyCode) else NULL
  vjn_by_vjc <- if (inherits(vjn_all, "data.frame") && nrow(vjn_all) > 0) split(vjn_all, vjn_all$VehicleJourneyCode) else NULL

  jps_idx_by_id <- if (!is.null(JPS_all) && nrow(JPS_all) > 0) {
    split(seq_len(nrow(JPS_all)), JPS_all$JPS_id)
  } else NULL

  fname <- basename(file)
  res <- lapply(seq_along(codes), function(i) {
    code <- codes[i]
    vj_i <- vj_by_svc[[code]]
    if (is.null(vj_i) || nrow(vj_i) == 0) {
      warning("No VehicleJourneys in ", file)
      return(NULL)
    }
    rownames(vj_i) <- NULL
    vjc_i <- unique(vj_i$VehicleJourneyCode)

    svc_parsed <- import_service_node(services[[i]], full_import = full_import, ns = ns)
    StandardService <- svc_parsed$StandardService
    Services_main <- svc_parsed$Services_main
    Lines <- svc_parsed$Lines

    Services_main$EndDate <- dplyr::if_else(
      is.na(Services_main$EndDate),
      as.character(
        max(lubridate::ymd(Services_main$StartDate), CreationDate, ModifiedDate, na.rm = TRUE) +
          lubridate::days(open_days)),
      as.character(Services_main$EndDate)
    )

    Operators <- Operators_all
    if (!is.null(Operators) && nrow(Operators) != 1) {
      Operators <- Operators[Operators$OperatorCode %in% Services_main$RegisteredOperatorRef |
                               Operators$OperatorID %in% Services_main$RegisteredOperatorRef, ]
      if (nrow(Operators) != 1) {
        message("Can't match operators to services, forcing link")
        if (nrow(Operators) == 0) {
          Operators <- Operators_all[1, ]
          Services_main$RegisteredOperatorRef <- Operators$OperatorCode
        } else {
          stop("Can't force realtionship between Operators and Services")
        }
      }
    }

    jps_refs <- unique(as.character(StandardService$JourneyPatternSectionRefs))
    jps_i <- if (!is.null(jps_idx_by_id) && length(jps_refs) > 0) {
      idx <- unlist(jps_idx_by_id[jps_refs[jps_refs %in% names(jps_idx_by_id)]], use.names = FALSE)
      if (length(idx) > 0) {
        JPS_all[idx, , drop = FALSE]
      } else {
        JPS_all[0, , drop = FALSE]
      }
    } else {
      JPS_all
    }

    used_stops <- if (!is.null(jps_i) && nrow(jps_i) > 0) {
      unique(c(as.character(jps_i$From.StopPointRef),
               as.character(jps_i$To.StopPointRef)))
    } else {
      character(0)
    }
    sp_i <- StopPoints_all[StopPoints_all$StopPointRef %in% used_stops, , drop = FALSE]
    sl_i <- StopLocations_all[StopLocations_all$stop_id %in% used_stops, , drop = FALSE]

    doo_i <- if (!is.null(doo_by_vjc)) {
      hits <- doo_by_vjc[vjc_i[vjc_i %in% names(doo_by_vjc)]]
      if (length(hits) > 0) as.data.frame(data.table::rbindlist(hits)) else NULL
    } else NULL
    dno_i <- if (!is.null(dno_by_vjc)) {
      hits <- dno_by_vjc[vjc_i[vjc_i %in% names(dno_by_vjc)]]
      if (length(hits) > 0) as.data.frame(data.table::rbindlist(hits)) else NULL
    } else NULL
    vjn_i <- if (!is.null(vjn_by_vjc)) {
      hits <- vjn_by_vjc[vjc_i[vjc_i %in% names(vjn_by_vjc)]]
      if (length(hits) > 0) as.data.frame(data.table::rbindlist(hits)) else NA
    } else vjn_all

    finalres <- list(
      jps_i, Operators, NULL,
      RouteSections_all, Services_main, StandardService,
      NULL, sp_i, vj_i,
      doo_i, dno_i,
      NULL, vjn_i,
      ServicedOrganisations, Lines, sl_i,
      fname
    )
    names(finalres) <- c(
      "JourneyPatternSections", "Operators", "Routes",
      "RouteSections", "Services_main", "StandardService",
      "SpecialDaysOperation", "StopPoints", "VehicleJourneys",
      "DaysOfOperation", "DaysOfNonOperation",
      "VehicleJourneysTimingLinks", "VehicleJourneys_notes",
      "ServicedOrganisations", "Lines", "StopLocations",
      "filename"
    )
    finalres
  })

  # A service with no journeys of its own imports as NULL, exactly as a
  # single-service file with an empty <VehicleJourneys/> would.
  res <- res[!vapply(res, is.null, logical(1))]
  if (length(res) == 0) {
    return(NULL)
  }
  structure(res, class = "txc_multi")
}


#' Prune a TransXchange document to a single service, in place
#'
#' Drops every `<Service>` but the `i`th, and every `<VehicleJourney>` that
#' does not reference it. Journey patterns live inside `<Service>` and so go
#' with their service; the shared `<JourneyPatternSections>` and `<StopPoints>`
#' are left alone, as sections no journey pattern references are dropped when
#' stop times are built and unreferenced stops are removed on cleaning.
#'
#' @param xml a parsed TransXchange document, modified in place
#' @param i integer, index of the service to keep
#' @noRd
txc_prune_to_service <- function(xml, i) {
  services <- xml2::xml_children(xml2::xml_child(xml, "d1:Services"))
  keep <- xml2::xml_text(xml2::xml_find_first(services[[i]], "d1:ServiceCode"))
  xml2::xml_remove(services[-i])

  vjs <- xml2::xml_children(xml2::xml_child(xml, "d1:VehicleJourneys"))
  if (length(vjs) > 0) {
    refs <- xml2::xml_text(xml2::xml_find_first(vjs, "d1:ServiceRef"))
    drop <- is.na(refs) | refs != keep
    if (any(drop)) {
      xml2::xml_remove(vjs[drop])
    }
  }
  invisible(xml)
}


#' Import a single-service TransXchange document
#'
#' The body of [transxchange_import()] for the one-service case.
#'
#' @param xml a parsed TransXchange document declaring at most one service
#' @param file character, path the document was read from, recorded as
#'   `filename` in the result
#' @param run_debug,full_import as [transxchange_import()]
#' @noRd
txc_import_single <- function(xml, file, run_debug = TRUE,
                             full_import = FALSE) {

  # Journeys without a profile of their own take their journey pattern's or
  # their service's, whole; written into each journey so that everything
  # below reads exactly one profile per journey. See txc_inherit_profiles().
  txc_inherit_profiles(xml)

  ## StopPoints ##########################################
  StopPoints <- xml2::xml_child(xml, "d1:StopPoints")
  # The locations the file itself gives, kept apart from the stops table:
  # transxchange2gtfs() decides after merging whether to use them (see its
  # stop_locations argument).
  StopLocations <- import_stop_locations(StopPoints)
  StopPoints <- import_stoppoints(StopPoints, full_import = full_import)

  ## RouteSections ##########################################
  if (full_import) {
    RouteSections <- xml2::xml_child(xml, "d1:RouteSections")
    RouteSections <- xml2::as_list(RouteSections)

    rs_clean <- function(rs) {
      rs_attr <- attributes(rs)$id
      rs <- rs[names(rs) == "RouteLink"]
      rs <- lapply(rs, function(x) {
        tmp <- x$Distance
        ids <- attributes(x)$id
        if (is.null(tmp)) {
          tmp <- NA
        }
        x$LinkID <- ids
        x$Distance <- tmp
        x <- x[c("From", "To", "Distance", "Direction", "LinkID")]
        return(x)
      })
      rs <- data.frame(matrix(unlist(rs), nrow = length(rs), byrow = TRUE), stringsAsFactors = FALSE)
      names(rs) <- c("From", "To", "Distance", "Direction", "LinkID")
      rs$SectionID <- rs_attr
      return(rs)
    }
    RouteSections <- lapply(RouteSections, rs_clean)
    RouteSections <- dplyr::bind_rows(RouteSections)
    RouteSections[] <- lapply(RouteSections, factor)
  } else {
    RouteSections <- NULL
  }


  ## Routes ##########################################
  # Routes <- xml2::xml_child(xml, "d1:Routes")
  # Routes <- import_routes(Routes)
  Routes <- NULL

  ## JourneyPatternSections ##########################################
  JourneyPatternSections <- xml2::xml_child(xml, "d1:JourneyPatternSections")
  if(length(JourneyPatternSections) > 0){
    JourneyPatternSections <- import_journeypatternsections(journeypatternsections = JourneyPatternSections)
  } else {
    JourneyPatternSections <- NULL
  }

  ## VehicleJourneysTimingLinks #############################

  VehicleJourneysTimingLinks <- NULL

  ## Services ##########################################
  Services <- xml2::xml_child(xml, "d1:Services")
  if (run_debug) {
    # transxchange_import() splits multi-service documents before calling this,
    # so more than one service here means the split did not happen and the
    # export would silently collapse them into a single route.
    if (xml2::xml_length(Services) > 1) {
      stop("More than one service")
    }
  }
  if(length(Services) > 0){
    Services <- import_services(Services, full_import = full_import)
    StandardService <- Services$StandardService
    Services_main <- Services$Services_main
    # The service's (and journey patterns') special days now reach the
    # journeys through txc_inherit_profiles(), date ranges intact. Applying
    # them again here would add them to journeys with profiles of their own,
    # which TransXChange says replace the service's, and this import kept
    # only the first day of each range.
    SpecialDaysOperation <- NULL
    Lines <- Services$Lines
    rm(Services)
  } else {
    warning("No Services in ",file)
    return(NULL)
  }




  # An OperatingPeriod with no EndDate runs "until further notice" (UK PTI
  # profile). GTFS needs a date, so one is set this many days after the
  # latest of the start, creation and modification dates. It used to be 365,
  # which ended timetables that had simply not been re-published for a year:
  # 283 open-ended files in the November 2026 BODS archive that are the only
  # version of their line, and that TNDS also runs, stopped before the
  # window (Travel Express 1 and 11, Weardale 725, ...). Set the option
  # UK2GTFS_opt_openEndedDays to 365 for the old behaviour.
  open_days <- getOption("UK2GTFS_opt_openEndedDays", default = 3650)

  CreationDate <- as.Date(lubridate::ymd_hms(xml2::xml_attr(xml, "CreationDateTime")))
  ModifiedDate <- as.Date(lubridate::ymd_hms(xml2::xml_attr(xml, "ModificationDateTime")))

  Services_main$EndDate <- dplyr::if_else(
    is.na(Services_main$EndDate),
    as.character(
      max(lubridate::ymd(Services_main$StartDate), CreationDate, ModifiedDate, na.rm=TRUE) +
       lubridate::days(open_days)),
    as.character(Services_main$EndDate)
  )



  ## Operators ##########################################
  Operators <- xml2::xml_child(xml, "d1:Operators")
  if(length(Operators) == 0){
    # Operators missing
    Operators <- NULL
  } else {
    Operators <- import_operators(operators = Operators)
    if (nrow(Operators) != 1) {
      Operators <- Operators[Operators$OperatorCode %in% Services_main$RegisteredOperatorRef |
                               Operators$OperatorID %in% Services_main$RegisteredOperatorRef, ]
      if (nrow(Operators) != 1) {
        message("Can't match operators to services, forcing link")
        if (nrow(Operators) == 0) {
          Operators <- xml2::xml_child(xml, "d1:Operators")
          Operators <- import_operators(Operators)
          Operators <- Operators[1, ]
          Services_main$RegisteredOperatorRef <- Operators$OperatorCode
        } else {
          stop("Can't force realtionship between Operators and Services")
        }
      }
    }
  }




  ## ServicedOrganisations ############################
  ServicedOrganisations <- xml2::xml_child(xml, "d1:ServicedOrganisations")
  if (xml2::xml_length(ServicedOrganisations) > 0) {
    ServicedOrganisations <- import_ServicedOrganisations(ServicedOrganisations)
  } else {
    ServicedOrganisations <- NULL
  }


  ## VehicleJourneys ##########################################
  VehicleJourneys <- xml2::xml_child(xml, "d1:VehicleJourneys")
  if (xml2::xml_length(VehicleJourneys) == 0) {
    # An empty <VehicleJourneys/> means there are no trips to convert
    warning("No VehicleJourneys in ", file)
    return(NULL)
  }
  VehicleJourneys <- import_vehiclejourneys2(VehicleJourneys)

  DaysOfOperation <- VehicleJourneys$DaysOfOperation
  DaysOfNonOperation <- VehicleJourneys$DaysOfNonOperation
  VehicleJourneys_notes <- VehicleJourneys$VJ_Notes
  VehicleJourneys <- VehicleJourneys$VehicleJourneys





  ## Final Steps #########################################
  finalres <- list(
    JourneyPatternSections, Operators, Routes,
    RouteSections, Services_main, StandardService,
    SpecialDaysOperation, StopPoints, VehicleJourneys,
    DaysOfOperation, DaysOfNonOperation,
    VehicleJourneysTimingLinks, VehicleJourneys_notes,
    ServicedOrganisations, Lines, StopLocations,
    basename(file)
  )
  names(finalres) <- c(
    "JourneyPatternSections", "Operators", "Routes",
    "RouteSections", "Services_main", "StandardService",
    "SpecialDaysOperation", "StopPoints", "VehicleJourneys",
    "DaysOfOperation", "DaysOfNonOperation",
    "VehicleJourneysTimingLinks", "VehicleJourneys_notes",
    "ServicedOrganisations", "Lines", "StopLocations",
    "filename"
  )

  return(finalres)
}


#' Give every vehicle journey the operating profile it inherits, in place
#'
#' In TransXChange a vehicle journey without an OperatingProfile of its own
#' runs to its journey pattern's profile, else its service's, and a profile
#' replaces the less specific one entirely rather than merging with it (UK
#' PTI profile 5.3.3.1). The import reads profiles per journey only, so a
#' journey with none used to take just the service's days of the week: its
#' bank holiday, school-term (ServicedOrganisation) and special-days rules
#' were lost, and a journey pattern's profile was ignored altogether. A copy
#' of the inherited profile is added to each such journey instead, so every
#' rule reaches it through the one code path.
#'
#' @param xml a parsed single-service TransXchange document, modified in place
#' @return number of journeys given a profile, invisibly
#' @noRd
txc_inherit_profiles <- function(xml) {
  ns <- xml2::xml_ns(xml)
  vjs <- xml2::xml_find_all(xml, "d1:VehicleJourneys/d1:VehicleJourney", ns = ns)
  if (!length(vjs)) return(invisible(0L))
  own <- xml2::xml_find_num(vjs, "count(d1:OperatingProfile)", ns = ns) > 0
  if (all(own)) return(invisible(0L))

  svc_nodes <- xml2::xml_children(xml2::xml_child(xml, "d1:Services"))
  svc_profs <- xml2::xml_find_first(svc_nodes, "d1:OperatingProfile", ns = ns)
  has_svc <- !is.na(xml2::xml_name(svc_profs))

  miss <- which(!own)
  vjs_miss <- vjs[miss]
  jpref <- xml2::xml_text(xml2::xml_find_first(vjs_miss, "d1:JourneyPatternRef", ns = ns))

  if (length(svc_nodes) <= 1L) {
    svc <- if (length(svc_profs)) svc_profs[[1]] else NULL
    has_one_svc <- length(has_svc) > 0 && has_svc[1]
    jps <- xml2::xml_find_all(xml, "d1:Services/d1:Service//d1:JourneyPattern", ns = ns)
    jp_prof <- xml2::xml_find_first(jps, "d1:OperatingProfile", ns = ns)
    has_jp <- !is.na(xml2::xml_name(jp_prof))
    jp_ids <- xml2::xml_attr(jps, "id")
    n <- 0L
    for (idx in seq_along(miss)) {
      m <- match(jpref[idx], jp_ids)
      prof <- if (!is.na(m) && has_jp[m]) jp_prof[[m]] else if (has_one_svc) svc else NULL
      if (is.null(prof)) next
      xml2::xml_add_child(vjs_miss[[idx]], prof)
      n <- n + 1L
    }
    return(invisible(n))
  }

  svc_codes <- xml2::xml_text(xml2::xml_find_first(svc_nodes, "d1:ServiceCode", ns = ns))
  sref <- xml2::xml_text(xml2::xml_find_first(vjs_miss, "d1:ServiceRef", ns = ns))

  jps <- xml2::xml_find_all(xml, "d1:Services/d1:Service//d1:JourneyPattern", ns = ns)
  jp_prof <- xml2::xml_find_first(jps, "d1:OperatingProfile", ns = ns)
  has_jp <- !is.na(xml2::xml_name(jp_prof))
  jp_ids <- xml2::xml_attr(jps, "id")
  jp_counts <- as.integer(xml2::xml_find_num(svc_nodes, "count(.//d1:JourneyPattern)", ns = ns))
  jp_svc <- rep(svc_codes, times = jp_counts)
  jp_key <- paste0(jp_svc, "\r", jp_ids)

  n <- 0L
  for (idx in seq_along(miss)) {
    si <- match(sref[idx], svc_codes)
    m <- match(paste0(sref[idx], "\r", jpref[idx]), jp_key)
    prof <- if (!is.na(m) && has_jp[m]) {
      jp_prof[[m]]
    } else if (!is.na(si) && has_svc[si]) {
      svc_profs[[si]]
    } else {
      NULL
    }
    if (is.null(prof)) next
    xml2::xml_add_child(vjs_miss[[idx]], prof)
    n <- n + 1L
  }
  invisible(n)
}
