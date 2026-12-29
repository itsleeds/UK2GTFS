#' Import the timing links vehicle journeys carry themselves
#'
#' A TransXChange `<VehicleJourney>` may hold `<VehicleJourneyTimingLink>`s.
#' Each replaces, for that journey only, whichever of the running time, wait
#' times and activities it gives of the `<JourneyPatternTimingLink>` it names.
#' Many files on the Bus Open Data Service give a zero `RunTime` on every link
#' of the pattern and the real times here only.
#'
#' @param vehiclejourneys the `<VehicleJourneys>` element
#' @return a data frame with a row per link, in file order, NA where the link
#'   does not give a value; NULL if there are none
#' @noRd
import_vehiclejourney_links <- function(vehiclejourneys) {
  path <- "./d1:VehicleJourney/d1:VehicleJourneyTimingLink"
  links <- xml2::xml_find_all(vehiclejourneys, path)
  if (length(links) == 0) {
    return(NULL)
  }
  # Everything below is one XPath evaluation or a vectorised call for the whole
  # file: there is a link per stop per journey, so tens of thousands of them.
  vj <- xml2::xml_find_all(vehiclejourneys, "./d1:VehicleJourney")
  code <- kid_cols(vj, "VehicleJourneyCode")$VehicleJourneyCode
  kids <- xml2::xml_children(vj)
  owner <- rep(seq_along(vj), times = xml2::xml_length(vj))
  owner <- owner[xml2::xml_name(kids) == "VehicleJourneyTimingLink"]

  own <- kid_cols(links, c("JourneyPatternTimingLinkRef", "RunTime"))
  link_kids <- xml2::xml_name(xml2::xml_children(links))
  link_of <- rep(seq_along(links), times = xml2::xml_length(links))
  end <- function(nm) {
    x <- kid_cols(xml2::xml_find_all(vehiclejourneys, paste0(path, "/d1:", nm)),
                  c("WaitTime", "Activity"))
    lapply(x, function(v) {
      out <- rep(NA_character_, length(links))
      out[link_of[link_kids == nm]] <- v
      out
    })
  }
  from <- end("From")
  to <- end("To")
  data.frame(
    VehicleJourneyCode = code[owner],
    JPTL_ID = own$JourneyPatternTimingLinkRef,
    RunTime = own$RunTime,
    From.WaitTime = from$WaitTime,
    From.Activity = from$Activity,
    To.WaitTime = to$WaitTime,
    To.Activity = to$Activity,
    stringsAsFactors = FALSE
  )
}


#' Apply vehicle journeys' own timing links
#'
#' Stop times are built once per journey pattern and repeated for each of its
#' journeys. So journeys with times of their own are given a copy of their
#' pattern with those times written in, one copy for each distinct set of
#' times, and everything after this works as it does for any other pattern.
#' Journeys whose links change nothing keep the pattern they had.
#'
#' A journey with no links that refers to another by `VehicleJourneyRef` takes
#' that journey's links, and its pattern if it names none.
#'
#' @param links from import_vehiclejourney_links()
#' @param VehicleJourneys,JourneyPatternSections,StandardService as imported,
#'   JourneyPatternSections before its times are converted to seconds
#' @return list of the three tables
#' @noRd
apply_vehiclejourney_links <- function(links, VehicleJourneys,
                                       JourneyPatternSections,
                                       StandardService) {
  res <- list(VehicleJourneys = VehicleJourneys,
              JourneyPatternSections = JourneyPatternSections,
              StandardService = StandardService)
  if (is.null(links) || is.null(JourneyPatternSections)) {
    return(res)
  }
  vj <- VehicleJourneys
  vj$VehicleJourneyCode <- as.character(vj$VehicleJourneyCode)
  vj$JourneyPatternRef <- as.character(vj$JourneyPatternRef)
  jps <- JourneyPatternSections
  jps[] <- lapply(jps, as.character)

  # Whose links each journey uses: its own, or those of the journey it refers
  # to, which may itself refer to another
  source <- vj$VehicleJourneyCode
  if (!is.null(vj$VehicleJourneyRef)) {
    ref <- as.character(vj$VehicleJourneyRef)
    for (step in 1:10) {
      at <- match(source, vj$VehicleJourneyCode)
      go <- which(!source %in% links$VehicleJourneyCode & !is.na(ref[at]) &
                    ref[at] %in% vj$VehicleJourneyCode)
      if (length(go) == 0) break
      source[go] <- ref[at][go]
    }
    none <- which(is.na(vj$JourneyPatternRef) & source != vj$VehicleJourneyCode)
    vj$JourneyPatternRef[none] <-
      vj$JourneyPatternRef[match(source[none], vj$VehicleJourneyCode)]
  }
  has <- which(source %in% links$VehicleJourneyCode & !is.na(vj$JourneyPatternRef))

  ss <- data.frame(section = as.character(StandardService$JourneyPatternSectionRefs),
                   pattern = as.character(StandardService$JourneyPatternID),
                   stringsAsFactors = FALSE)
  section_rows <- split(seq_len(nrow(jps)), jps$JPS_id)
  sections <- split(ss$section, ss$pattern)
  by_journey <- split(seq_len(nrow(links)), links$VehicleJourneyCode)
  # A pattern can use one section twice, so a link is known by its id and by
  # which use of that id it is
  use <- function(id) paste(id, stats::ave(seq_along(id), id, FUN = seq_along))
  fields <- c("RunTime", "From.WaitTime", "From.Activity", "To.WaitTime", "To.Activity")
  values <- as.matrix(links[, fields])

  new_jps <- list()
  new_ss <- list()
  unknown <- 0L
  for (p in unique(vj$JourneyPatternRef[has])) {
    rows <- unlist(section_rows[sections[[p]]], use.names = FALSE)
    if (length(rows) == 0) next
    base <- as.matrix(jps[rows, fields])
    id <- use(jps$JPTL_ID[rows])
    who <- has[vj$JourneyPatternRef[has] == p]
    variant <- list()
    done <- character(0)
    for (s in unique(source[who])) {
      k <- by_journey[[s]]
      at <- match(use(links$JPTL_ID[k]), id)
      unknown <- unknown + sum(is.na(at))
      k <- k[!is.na(at)]
      at <- at[!is.na(at)]
      own <- base
      v <- values[k, , drop = FALSE]
      cell <- which(!is.na(v), arr.ind = TRUE)
      own[cbind(at[cell[, 1]], cell[, 2])] <- v[cell]
      if (identical(own, base)) next
      key <- paste(own, collapse = "|")
      name <- done[key]
      if (is.na(name)) {
        name <- paste0(p, "_times", length(done) + 1L)
        done[key] <- name
        copy <- jps[rows, ]
        copy[, fields] <- own
        copy$JPS_id <- name
        new_jps[[length(new_jps) + 1L]] <- copy
        row <- StandardService[match(p, ss$pattern), ]
        row$JourneyPatternSectionRefs <- name
        row$JourneyPatternID <- name
        new_ss[[length(new_ss) + 1L]] <- row
      }
      vj$JourneyPatternRef[who[source[who] == s]] <- unname(name)
    }
  }
  if (unknown > 0) {
    warning(unknown, " VehicleJourneyTimingLinks name no link of their journey's pattern, so were not used")
  }
  res$VehicleJourneys <- vj
  if (length(new_jps) > 0) {
    res$JourneyPatternSections <- rbind(jps, dplyr::bind_rows(new_jps))
    res$StandardService <- rbind(StandardService, dplyr::bind_rows(new_ss))
  }
  res
}


#' Warn of trips that take no time at all
#'
#' @param stop_times GTFS stop_times
#' @return the number of trips of two or more stops whose stops all have the
#'   same time, invisibly
#' @noRd
warn_instant_trips <- function(stop_times) {
  # Times are lubridate Periods here. They must be made plain numbers before
  # grouping: data.table would split a Period by its seconds alone
  number <- function(x) {
    if (lubridate::is.period(x)) lubridate::period_to_seconds(x) else x
  }
  times <- c(number(stop_times$arrival_time), number(stop_times$departure_time))
  times <- match(times, unique(times))
  n <- nrow(stop_times)
  st <- data.table::data.table(trip_id = stop_times$trip_id,
                               arrival = times[seq_len(n)],
                               departure = times[n + seq_len(n)])
  arrival <- departure <- NULL # for R CMD check
  x <- st[, list(n = .N, first = min(arrival, departure),
                 last = max(arrival, departure)), by = "trip_id"]
  none <- sum(x$n > 1 & x$first == x$last)
  if (none > 0) {
    warning(none, " of ", nrow(x), " trips (", round(100 * none / nrow(x), 1),
            "%) have the same time at every stop, so no running time. ",
            "The source files may not give one")
  }
  invisible(none)
}
