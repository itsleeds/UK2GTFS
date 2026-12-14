
#' Clean NA from sequence
#' @param x sequency of numbers
#' @param y sequence of ids showing when to start a new sequency
#' @param displace if TRUE start at 2 rather than 2
#' @noRd

clean_sequence2 <- function(x, y, displace = FALSE) {
  if (anyNA(x)) {
    if (length(unique(y)) == 1) {
      # Only one Jounrey pattern
      res <- seq(1, length(y))
    } else {
      # Not changes in JPSid
      ly <- length(y)
      new_route <- y[seq(1, ly - 1)] != y[seq(2, ly)]
      new_route <- c(TRUE, new_route)
      start <- seq(1, ly)[new_route]
      end <- start - 1
      end <- end[seq(2, length(end))]
      end <- c(end, ly)
      diff <- end - start + 1
      res <- lapply(diff, function(z) {
        seq_len(z)
      })
      res <- unlist(res)
    }
    if (displace) {
      res <- res + 1
    }
    return(res)
  }
  return(x)
}


#' Import stoppoints
#' ????
#' @param StopPoints stoppoints
#' @param full_import logical
#' @noRd
import_stoppoints <- function(StopPoints, full_import = TRUE) {
  if (full_import) {
    StopPointRef <- import_simple(StopPoints, ".//d1:StopPointRef")
  } else {
    # One id per declared stop, whichever form declares it: a reference to a
    # NaPTAN stop (<AnnotatedStopPointRef><StopPointRef>) or a full definition
    # (<StopPoint><AtcoCode>, as Transport for London publishes). Looking only
    # for StopPointRef read nothing from a file of full definitions.
    StopPointRef <- import_simple(
      StopPoints,
      "d1:AnnotatedStopPointRef/d1:StopPointRef | d1:StopPoint/d1:AtcoCode")
  }

  if (full_import) {
    CommonName <- import_simple(StopPoints, ".//d1:CommonName")
    LocalityName <- import_simple(StopPoints, ".//d1:LocalityName")
    LocalityQualifier <- import_simple(StopPoints, ".//d1:LocalityQualifier")
    Indicator <- import_withmissing(StopPoints, ".//d1:Indicator", 5)

    StopPoints <- data.frame(
      StopPointRef = StopPointRef,
      CommonName = CommonName,
      Indicator = Indicator,
      LocalityName = LocalityName,
      LocalityQualifier = LocalityQualifier
    )
  } else {
    StopPoints <- data.frame(StopPointRef = StopPointRef)
  }
  return(StopPoints)
}


#' Import the stop locations a TransXchange file declares
#'
#' A file lists its stops under `<StopPoints>`, either as references to NaPTAN
#' (`<AnnotatedStopPointRef>`, usually just an id and a name) or as full
#' definitions (`<StopPoint>`, with an `<AtcoCode>` and a `<Place><Location>`).
#' Transport for London's files, for example, define every stop in full.
#' The location may be an OS grid reference (`<Easting>`/`<Northing>`), a
#' WGS84 position (`<Longitude>`/`<Latitude>`) or both, directly under
#' `<Location>` or inside a `<Translation>`.
#'
#' Each stop is read on its own, so a stop with no location, or no name, gives
#' NA in that column rather than shifting the columns of the stops after it.
#'
#' @param StopPoints the `<StopPoints>` node of a TransXchange document
#' @return data.frame with one row per declared stop: stop_id, stop_name,
#'   easting, northing (OSGB36 / British National Grid), lon, lat (WGS84) and
#'   form ("StopPoint" or "AnnotatedStopPointRef"). Coordinates are NA where
#'   the file gives none; nothing is converted here.
#' @noRd
import_stop_locations <- function(StopPoints) {
  empty <- data.frame(stop_id = character(0), stop_name = character(0),
                      easting = numeric(0), northing = numeric(0),
                      lon = numeric(0), lat = numeric(0),
                      grid_type = character(0), form = character(0),
                      stringsAsFactors = FALSE)
  if (inherits(StopPoints, "xml_missing")) {
    return(empty)
  }
  kids <- xml2::xml_find_all(StopPoints,
                             "d1:StopPoint | d1:AnnotatedStopPointRef")
  if (length(kids) == 0) {
    return(empty)
  }
  # xml_find_first() over a node set gives one result per node, a missing
  # node where there is no match, which xml_text() turns into NA.
  ns <- xml2::xml_ns(StopPoints)
  first_text <- function(path) {
    xml2::xml_text(xml2::xml_find_first(kids, path, ns))
  }
  first_num <- function(path) suppressWarnings(as.numeric(first_text(path)))
  loc <- "(d1:Place/d1:Location | d1:Location)"
  res <- data.frame(
    stop_id = first_text("d1:AtcoCode | d1:StopPointRef"),
    stop_name = first_text("d1:Descriptor/d1:CommonName | d1:CommonName"),
    easting = first_num(paste0(loc, "//d1:Easting")),
    northing = first_num(paste0(loc, "//d1:Northing")),
    lon = first_num(paste0(loc, "//d1:Longitude")),
    lat = first_num(paste0(loc, "//d1:Latitude")),
    grid_type = first_text(paste0(loc, "//d1:GridType")),
    form = xml2::xml_name(kids),
    stringsAsFactors = FALSE
  )
  # Only keep easting/northing for British National Grid (UKOS), Irish Grid
  # (IrishOS), or unspecified GridType (resolved in txc_resolve_stop_locations()).
  other_grid <- !is.na(res$grid_type) & !res$grid_type %in% c("UKOS", "IrishOS")
  res$easting[other_grid] <- NA
  res$northing[other_grid] <- NA
  res[!is.na(res$stop_id), ]
}



#' Import journeypatternsections
#'
#' Every column is pulled with one XPath evaluation against the containing
#' `<JourneyPatternSections>` element and then segmented with kid_cols(), in
#' place of the per-node `xml_find_all()` / `xml_find_first()` calls this used
#' to make against an 11,000 element nodeset - see kid_cols() for why that
#' matters. This is the single most expensive function in the importer.
#'
#' @param journeypatternsections journeypattern sections
#' @noRd
import_journeypatternsections <- function(journeypatternsections) {
  link_path <- ".//d1:JourneyPatternTimingLink"
  JourneyPatternTimingLink <- xml2::xml_find_all(journeypatternsections,
                                                 link_path)
  JPTL_ID <- xml2::xml_attr(JourneyPatternTimingLink, "id")

  link <- kid_cols(JourneyPatternTimingLink, c("RunTime", "RouteLinkRef"))
  RunTime <- link$RunTime
  RouteLinkRef <- link$RouteLinkRef

  From <- xml2::xml_find_all(journeypatternsections,
                             paste0(link_path, "/d1:From"))
  To <- xml2::xml_find_all(journeypatternsections,
                           paste0(link_path, "/d1:To"))

  # TimingStatus is optional in the TXC schema, unlike StopPointRef, so an
  # omitted one has to come back as NA and keep the column the same length as
  # the others - kid_cols() pads them all.
  fields <- c("StopPointRef", "WaitTime", "Activity", "TimingStatus")
  from_cols <- kid_cols(From, fields)
  to_cols <- kid_cols(To, fields)

  From.SequenceNumber <- xml2::xml_attr(From, "SequenceNumber")
  To.SequenceNumber <- xml2::xml_attr(To, "SequenceNumber")

  JPS <- xml2::xml_children(journeypatternsections)
  JPS_id <- xml2::xml_attr(JPS, "id")
  # Count only the timing links, matching how JourneyPatternTimingLink was
  # selected above. only_elements = FALSE counted XML comments too, so a
  # commented section inflated JPS_id past the other columns.
  JPS_id <- rep(JPS_id, times = xml2::xml_find_num(
    JPS, "count(.//d1:JourneyPatternTimingLink)"))

  From.SequenceNumber <- clean_sequence2(From.SequenceNumber, JPS_id, FALSE)
  To.SequenceNumber <- clean_sequence2(To.SequenceNumber, JPS_id, TRUE)

  journeypatternsections <- data.frame(
    JPTL_ID = JPTL_ID,
    From.Activity = from_cols$Activity,
    From.StopPointRef = from_cols$StopPointRef,
    From.WaitTime = from_cols$WaitTime,
    From.TimingStatus = from_cols$TimingStatus,
    To.WaitTime = to_cols$WaitTime,
    To.Activity = to_cols$Activity,
    To.StopPointRef = to_cols$StopPointRef,
    To.TimingStatus = to_cols$TimingStatus,
    RouteLinkRef = RouteLinkRef,
    RunTime = RunTime,
    From.SequenceNumber = From.SequenceNumber,
    To.SequenceNumber = To.SequenceNumber,
    JPS_id = JPS_id
  )
  return(journeypatternsections)
}

#' import operators
#' slower so not used
#' @param operators operators object
#' @noRd
import_operators <- function(operators) {

  # Test for Issue 23
  operators_check <- xml2::xml_find_all(operators, "./d1:Operator")
  if(length(operators_check) == 0){
    # Don't do the find all
  } else {
    operators <- operators_check
  }

  NationalOperatorCode <- import_simple_xml(operators, ".//d1:NationalOperatorCode")
  OperatorCode <- import_simple_xml(operators, ".//d1:OperatorCode")
  OperatorShortName <- import_simple_xml(operators, ".//d1:OperatorShortName")
  OperatorNameOnLicence <- import_simple_xml(operators, ".//d1:OperatorNameOnLicence")
  TradingName <- import_simple_xml(operators, ".//d1:TradingName")
  # RegisteredOperatorRef in Services is an IDREF to this attribute
  OperatorID <- xml2::xml_attr(operators, "id")

  if (length(NationalOperatorCode) == 0) {
    NationalOperatorCode <- OperatorCode
  }

  if (length(OperatorNameOnLicence) == 0) {
    OperatorNameOnLicence <- rep(NA, length(NationalOperatorCode))
  }
  if (length(TradingName) == 0) {
    TradingName <- rep(NA, length(NationalOperatorCode))
  }
  if (length(OperatorID) == 0) {
    OperatorID <- rep(NA, length(NationalOperatorCode))
  }

  operators <- data.frame(
    NationalOperatorCode = NationalOperatorCode,
    OperatorCode = OperatorCode,
    OperatorShortName = OperatorShortName,
    OperatorNameOnLicence = OperatorNameOnLicence,
    TradingName = TradingName,
    OperatorID = OperatorID
  )
  return(operators)
}

#' Import a single `<Service>` node
#'
#' Extracts one service's metadata, lines, journey patterns and special-days
#' sections without running document-wide XPath queries.
#'
#' @param svc an `xml_node` for a `<Service>` element
#' @param full_import logical
#' @noRd
import_service_node <- function(svc, full_import = TRUE, ns = xml2::xml_ns(svc)) {
  ServiceCode <- xml2::xml_text(xml2::xml_find_first(svc, "d1:ServiceCode", ns = ns))
  Mode <- xml2::xml_text(xml2::xml_find_first(svc, "d1:Mode", ns = ns))
  Description <- xml2::xml_text(xml2::xml_find_first(svc, "d1:Description", ns = ns))
  RegisteredOperatorRef <- xml2::xml_text(xml2::xml_find_first(svc, "d1:RegisteredOperatorRef", ns = ns))
  StartDate <- xml2::xml_text(xml2::xml_find_first(svc, "d1:OperatingPeriod/d1:StartDate", ns = ns))
  EndDate <- xml2::xml_text(xml2::xml_find_first(svc, "d1:OperatingPeriod/d1:EndDate", ns = ns))

  svc_op <- xml2::xml_find_first(svc, "./d1:OperatingProfile", ns = ns)
  if (!inherits(svc_op, "xml_missing")) {
    rdt <- xml2::xml_find_first(svc_op, "./d1:RegularDayType", ns = ns)
    if (inherits(rdt, "xml_missing") ||
        !inherits(xml2::xml_find_first(rdt, "./d1:HolidaysOnly", ns = ns), "xml_missing")) {
      DaysOfWeek <- "HolidaysOnly"
    } else {
      DaysOfWeek <- paste(xml2::xml_name(xml2::xml_children(
        xml2::xml_find_first(rdt, "./d1:DaysOfWeek", ns = ns))), collapse = " ")
    }
  } else {
    DaysOfWeek <- paste(xml2::xml_name(xml2::xml_children(
      xml2::xml_find_first(svc, ".//d1:DaysOfWeek", ns = ns))), collapse = " ")
  }

  sr_node <- xml2::xml_find_first(svc, "d1:StopRequirements", ns = ns)
  StopRequirements <- if (inherits(sr_node, "xml_missing")) NA else xml2::xml_text(sr_node)
  Origin <- xml2::xml_text(xml2::xml_find_first(svc, ".//d1:Origin", ns = ns))
  Destination <- xml2::xml_text(xml2::xml_find_first(svc, ".//d1:Destination", ns = ns))

  LineNodes <- xml2::xml_find_all(svc, "d1:Lines/d1:Line", ns = ns)
  if (length(LineNodes) == 0) {
    LineNodes <- xml2::xml_find_all(svc, ".//d1:Line", ns = ns)
  }
  if (length(LineNodes) > 0) {
    Lines <- data.frame(
      LineID = xml2::xml_attr(LineNodes, "id"),
      LineName = xml2::xml_text(xml2::xml_find_first(LineNodes, "d1:LineName", ns = ns)),
      stringsAsFactors = FALSE
    )
  } else {
    LineName <- xml2::xml_text(xml2::xml_find_first(svc, ".//d1:LineName", ns = ns))
    Lines <- data.frame(LineID = NA_character_, LineName = LineName,
                        stringsAsFactors = FALSE)
  }
  LineName <- Lines$LineName[1]

  BankHolidayNonOperation <- if (xml2::xml_find_num(svc, "count(.//d1:BankHolidayNonOperation)", ns = ns) > 0) {
    xml2::xml_text(xml2::xml_find_all(svc, ".//d1:BankHolidayNonOperation", ns = ns))
  } else {
    rep(NA, length(ServiceCode))
  }
  BankHolidayOperation <- if (xml2::xml_find_num(svc, "count(.//d1:BankHolidayOperation)", ns = ns) > 0) {
    xml2::xml_text(xml2::xml_find_all(svc, ".//d1:BankHolidayOperation", ns = ns))
  } else {
    rep(NA, length(ServiceCode))
  }

  if (full_import) {
    PrivateCode <- xml2::xml_text(xml2::xml_find_first(svc, "d1:PrivateCode", ns = ns))
  }

  ss <- xml2::xml_find_all(svc, "d1:StandardService/d1:JourneyPattern", ns = ns)
  if (length(ss) == 0) {
    ss <- xml2::xml_find_all(svc, ".//d1:JourneyPattern", ns = ns)
  }
  if (length(ss) > 0) {
    jp_cols <- kid_cols(ss, c("Direction", "RouteRef"))
    Direction <- jp_cols$Direction
    RouteRef <- jp_cols$RouteRef
    vt_cnt <- xml2::xml_find_num(ss, "count(.//d1:Description)", ns = ns)
    if (any(vt_cnt > 0)) {
      VehicleType <- xml2::xml_text(xml2::xml_find_first(ss, ".//d1:Description", ns = ns))
    } else {
      VehicleType <- rep(NA, length(ss))
    }
    jpsr_counts <- as.integer(xml2::xml_find_num(ss, "count(.//d1:JourneyPatternSectionRefs)", ns = ns))
    JourneyPatternSectionRefs <- xml2::xml_text(
      xml2::xml_find_all(svc, "d1:StandardService/d1:JourneyPattern//d1:JourneyPatternSectionRefs", ns = ns))
    if (length(JourneyPatternSectionRefs) == 0 && sum(jpsr_counts) > 0) {
      JourneyPatternSectionRefs <- xml2::xml_text(xml2::xml_find_all(ss, ".//d1:JourneyPatternSectionRefs", ns = ns))
    }
    JourneyPatternID <- xml2::xml_attr(ss, "id")
    if (length(JourneyPatternSectionRefs) != length(JourneyPatternID)) {
      Direction <- rep(Direction, times = jpsr_counts)
      VehicleType <- rep(VehicleType, times = jpsr_counts)
      RouteRef <- rep(RouteRef, times = jpsr_counts)
      JourneyPatternID <- rep(JourneyPatternID, times = jpsr_counts)
    }
  } else {
    Direction <- character(0)
    VehicleType <- character(0)
    RouteRef <- character(0)
    JourneyPatternSectionRefs <- character(0)
    JourneyPatternID <- character(0)
  }

  if (xml2::xml_find_num(svc, "count(.//d1:SpecialDaysOperation)", ns = ns) > 0) {
    SpecialDaysOperation <- xml2::xml_find_all(svc, ".//d1:SpecialDaysOperation", ns = ns)
    DaysOperation <- xml2::xml_children(xml2::xml_find_all(SpecialDaysOperation, ".//d1:DaysOfOperation", ns = ns))
    DaysNonOperation <- xml2::xml_children(xml2::xml_find_all(SpecialDaysOperation, ".//d1:DaysOfNonOperation", ns = ns))

    if (any(xml2::xml_length(DaysOperation) > 0)) {
      DaysOperation <- data.frame(
        type = "DaysOperation",
        StartDate = xml2::xml_text(xml2::xml_find_all(DaysOperation, ".//d1:StartDate", ns = ns)),
        EndDate = xml2::xml_text(xml2::xml_find_all(DaysOperation, ".//d1:EndDate", ns = ns)),
        Note = xml2::xml_text(xml2::xml_find_first(DaysOperation, ".//d1:Note", ns = ns)),
        stringsAsFactors = FALSE
      )
    } else {
      DaysOperation <- NULL
    }

    if (any(xml2::xml_length(DaysNonOperation) > 0)) {
      DaysNonOperation_StartDate <- xml2::xml_text(xml2::xml_find_all(DaysNonOperation, ".//d1:StartDate", ns = ns))
      DaysNonOperation_EndDate <- xml2::xml_text(xml2::xml_find_all(DaysNonOperation, ".//d1:EndDate", ns = ns))
      DaysNonOperation_Note <- xml2::xml_text(xml2::xml_find_first(DaysNonOperation, ".//d1:Note", ns = ns))
      if (length(DaysNonOperation_Note) == 0) {
        DaysNonOperation_Note <- rep(NA, length(DaysNonOperation_StartDate))
      }
      DaysNonOperation <- data.frame(
        type = "DaysNonOperation",
        StartDate = DaysNonOperation_StartDate,
        EndDate = DaysNonOperation_EndDate,
        Note = DaysNonOperation_Note,
        stringsAsFactors = FALSE
      )
    } else {
      DaysNonOperation <- NULL
    }

    if (!is.null(DaysOperation) & !is.null(DaysNonOperation)) {
      SpecialDaysOperation <- rbind(DaysOperation, DaysNonOperation)
    } else if (!is.null(DaysOperation)) {
      SpecialDaysOperation <- DaysOperation
    } else {
      SpecialDaysOperation <- DaysNonOperation
    }
  } else {
    SpecialDaysOperation <- NULL
  }

  StandardService <- data.frame(
    Direction = Direction,
    VehicleType = VehicleType,
    RouteRef = RouteRef,
    JourneyPatternSectionRefs = JourneyPatternSectionRefs,
    JourneyPatternID = JourneyPatternID
  )

  Services_main <- data.frame(
    ServiceCode = ServiceCode,
    Mode = Mode,
    Description = Description,
    RegisteredOperatorRef = RegisteredOperatorRef,
    StartDate = as.Date(StartDate),
    EndDate = as.Date(EndDate),
    DaysOfWeek = DaysOfWeek,
    StopRequirements = StopRequirements,
    Origin = Origin,
    Destination = Destination,
    LineName = LineName,
    BankHolidayNonOperation = BankHolidayNonOperation,
    BankHolidayOperation = BankHolidayOperation,
    stringsAsFactors = FALSE
  )

  if (full_import) {
    Services_main$PrivateCode <- PrivateCode
  }

  results <- list(StandardService, Services_main, SpecialDaysOperation, Lines)
  names(results) <- c("StandardService", "Services_main", "SpecialDaysOperation", "Lines")
  results
}

#' import services
#' ????
#' @param service desc
#' @param full_import desc
#' @noRd

import_services <- function(service, full_import = TRUE) {
  ServiceCode <- import_simple(service, ".//d1:ServiceCode")
  Mode <- import_simple(service, ".//d1:Mode")
  if (length(Mode) == 0) {
    Mode <- NA
  }
  Description <- xml2::xml_text(xml2::xml_find_first(service, ".//d1:Description"))
  RegisteredOperatorRef <- import_simple(service, ".//d1:RegisteredOperatorRef")
  if (length(RegisteredOperatorRef) == 0) {
    RegisteredOperatorRef <- rep(NA, length(ServiceCode))
  }
  # the Service's own OperatingPeriod: ".//" also finds the date ranges of
  # special days and journey-pattern profiles, and an open-ended service then
  # ended on the first of those (a Christmas range ended it on 2 January)
  StartDate <- xml2::xml_text(xml2::xml_find_first(service, "./d1:Service/d1:OperatingPeriod/d1:StartDate"))
  EndDate <- xml2::xml_text(xml2::xml_find_first(service, "./d1:Service/d1:OperatingPeriod/d1:EndDate"))
  # The service's own operating profile decides. Searching ".//d1:DaysOfWeek"
  # alone found nothing for a service whose profile is <HolidaysOnly/> and
  # returned "", which the export reads as "no profile, every day": Arriva
  # North East's holidays-only file for route 43 (BODS, November 2026) then
  # ran on every day of the week. A profile with HolidaysOnly, or with no
  # RegularDayType at all (special days only), has no regular days. A
  # service with no profile of its own keeps the old search, which can find
  # a journey pattern's days, and is "" (every day) only when that finds
  # nothing either.
  DaysOfWeek <- paste(xml2::xml_name(xml2::xml_children(xml2::xml_find_first(service, ".//d1:DaysOfWeek"))), collapse = " ")
  # `service` is the <Services> container; its first <Service> is the one
  # whose other fields are read here
  svc_op <- xml2::xml_find_first(service, "./d1:Service/d1:OperatingProfile")
  if (!inherits(svc_op, "xml_missing")) {
    rdt <- xml2::xml_find_first(svc_op, "./d1:RegularDayType")
    if (inherits(rdt, "xml_missing") ||
        !inherits(xml2::xml_find_first(rdt, "./d1:HolidaysOnly"), "xml_missing")) {
      DaysOfWeek <- "HolidaysOnly"
    } else {
      DaysOfWeek <- paste(xml2::xml_name(xml2::xml_children(
        xml2::xml_find_first(rdt, "./d1:DaysOfWeek"))), collapse = " ")
    }
  }
  StopRequirements <- import_simple(service, ".//d1:StopRequirements")
  if (length(StopRequirements) == 0) {
    StopRequirements <- rep(NA, length(ServiceCode))
  }
  Origin <- import_simple_xml(service, ".//d1:Origin")
  Destination <- import_simple_xml(service, ".//d1:Destination")

  # A service may contain several Lines (e.g. "26" and "26a"); capture them
  # all so the export can build one GTFS route per line
  LineNodes <- xml2::xml_find_all(service, ".//d1:Line")
  Lines <- data.frame(
    LineID = xml2::xml_attr(LineNodes, "id"),
    LineName = xml2::xml_text(xml2::xml_find_first(LineNodes, "d1:LineName")),
    stringsAsFactors = FALSE
  )
  if (nrow(Lines) == 0) {
    LineName <- import_simple(service, ".//d1:LineName")
    if (length(LineName) == 0) LineName <- NA_character_
    Lines <- data.frame(LineID = NA_character_, LineName = LineName[1],
                        stringsAsFactors = FALSE)
  }
  LineName <- Lines$LineName[1]
  BankHolidayNonOperation <- import_simple(service, ".//d1:BankHolidayNonOperation")
  if (length(BankHolidayNonOperation) == 0) {
    BankHolidayNonOperation <- rep(NA, length(ServiceCode))
  }
  BankHolidayOperation <- import_simple(service, ".//d1:BankHolidayOperation")
  if (length(BankHolidayOperation) == 0) {
    BankHolidayOperation <- rep(NA, length(ServiceCode))
  }

  if (full_import) {
    PrivateCode <- import_simple(service, ".//d1:PrivateCode")
    if (length(PrivateCode) == 0) {
      PrivateCode <- rep(NA, length(ServiceCode))
    }
  }

  ss <- xml2::xml_find_all(service, ".//d1:JourneyPattern")
  Direction <- import_simple_xml(ss, ".//d1:Direction") # changeed from import_simple, to fix bug in Bus Archive
  VehicleType <- import_withmissing2(ss, ".//d1:Description", 3, "@id")
  # RouteRef <- import_simple(ss, ".//d1:RouteRef")
  RouteRef <- import_simple_xml(ss, ".//d1:RouteRef")

  if (length(RouteRef) == 0) {
    RouteRef <- rep(NA, length(Direction))
  }
  JourneyPatternSectionRefs <- import_simple(ss, ".//d1:JourneyPatternSectionRefs")
  JourneyPatternID <- import_simple(ss, "@id")

  if (length(JourneyPatternSectionRefs) != length(JourneyPatternID)) {
    # Some cases have muliple JourneyPatternSectionRefs
    lths <- list()
    for (i in seq(1, length(xml2::xml_length(ss)))) {
      lths[[i]] <- length(xml2::xml_find_all(ss[i], "d1:JourneyPatternSectionRefs"))
    }
    lths <- unlist(lths)
    Direction <- rep(Direction, times = lths)
    VehicleType <- rep(VehicleType, times = lths)
    RouteRef <- rep(RouteRef, times = lths)
    JourneyPatternID <- rep(JourneyPatternID, times = lths)
  }


  SpecialDaysOperation <- xml2::xml_find_all(service, ".//d1:SpecialDaysOperation")
  DaysOperation <- xml2::xml_find_all(SpecialDaysOperation, ".//d1:DaysOfOperation")
  DaysNonOperation <- xml2::xml_find_all(SpecialDaysOperation, ".//d1:DaysOfNonOperation")
  # test fix ######
  DaysOperation <- xml2::xml_children(DaysOperation)
  DaysNonOperation <- xml2::xml_children(DaysNonOperation)
  # Seems to work now the if statements use any() on the length check.

  if (any(xml2::xml_length(DaysOperation) > 0)) {
    DaysOperation_StartDate <- import_simple(DaysOperation, ".//d1:StartDate")
    DaysOperation_EndDate <- import_simple(DaysOperation, ".//d1:EndDate")
    DaysOperation_Note <- import_simple_xml(DaysOperation, ".//d1:Note")
    DaysOperation <- data.frame(
      type = "DaysOperation",
      StartDate = DaysOperation_StartDate,
      EndDate = DaysOperation_EndDate,
      Note = DaysOperation_Note,
      stringsAsFactors = FALSE
    )
  } else {
    DaysOperation <- NULL
  }

  if (any(xml2::xml_length(DaysNonOperation) > 0)) {
    DaysNonOperation_StartDate <- import_simple(DaysNonOperation, ".//d1:StartDate")
    DaysNonOperation_EndDate <- import_simple(DaysNonOperation, ".//d1:EndDate")
    DaysNonOperation_Note <- import_simple_xml(DaysNonOperation, ".//d1:Note")
    if (length(DaysNonOperation_Note) == 0) {
      DaysNonOperation_Note <- rep(NA, length(DaysNonOperation_StartDate))
    }
    DaysNonOperation <- data.frame(
      type = "DaysNonOperation",
      StartDate = DaysNonOperation_StartDate,
      EndDate = DaysNonOperation_EndDate,
      Note = DaysNonOperation_Note,
      stringsAsFactors = FALSE
    )
  } else {
    DaysNonOperation <- NULL
  }

  if (!is.null(DaysOperation) & !is.null(DaysNonOperation)) {
    SpecialDaysOperation <- rbind(DaysOperation, DaysNonOperation)
  } else if (!is.null(DaysOperation)) {
    SpecialDaysOperation <- DaysOperation
  } else {
    SpecialDaysOperation <- DaysNonOperation
  }



  StandardService <- data.frame(
    Direction = Direction,
    VehicleType = VehicleType,
    RouteRef = RouteRef,
    JourneyPatternSectionRefs = JourneyPatternSectionRefs,
    JourneyPatternID = JourneyPatternID
  )

  Services_main <- data.frame(
    ServiceCode = ServiceCode,
    # PrivateCode = PrivateCode,
    Mode = Mode,
    Description = Description,
    RegisteredOperatorRef = RegisteredOperatorRef,
    StartDate = as.Date(StartDate),
    EndDate = as.Date(EndDate),
    DaysOfWeek = DaysOfWeek,
    StopRequirements = StopRequirements,
    Origin = Origin,
    Destination = Destination,
    LineName = LineName,
    BankHolidayNonOperation = BankHolidayNonOperation,
    BankHolidayOperation = BankHolidayOperation,
    stringsAsFactors = FALSE
  )

  if (full_import) {
    Services_main$PrivateCode <- PrivateCode
  }


  results <- list(StandardService, Services_main, SpecialDaysOperation, Lines)
  names(results) <- c("StandardService", "Services_main", "SpecialDaysOperation", "Lines")

  return(results)
}



#' Imports when Multiple Values
#' Returns a dataframe with appopiate lookup id
#'
#' One pass over the notes rather than a loop that ran two XPath searches and
#' built a one row data frame for every vehicle journey in the file.
#'
#' @param vehiclejourneys desc
#' @noRd
import_notes2 <- function(vehiclejourneys) {
  journeys <- xml2::xml_children(vehiclejourneys)
  VehicleJourneyCode <- kid_cols(journeys, "VehicleJourneyCode")[[1]]

  notes <- xml2::xml_find_all(vehiclejourneys, ".//d1:Note")
  per_journey <- as.integer(xml2::xml_find_num(journeys, "count(.//d1:Note)"))
  note_cols <- kid_cols(notes, c("NoteCode", "NoteText"))

  result <- data.frame(
    VehicleJourneyCode = rep(VehicleJourneyCode, times = per_journey),
    NoteCode = note_cols$NoteCode,
    NoteText = note_cols$NoteText,
    stringsAsFactors = FALSE
  )
  result <- result[!is.na(result$NoteCode), ]

  return(result)
}
