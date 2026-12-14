#' merge a list of gtfs files
#'
#' !WARNING! only the tables:
#' agency, stops, routes, trips, stop_times, calendar, calendar_dates, shapes, frequencies
#' are processed, any other tables in the input timetables are passed through
#'
#' if duplicate IDs are detected then completely new IDs for all rows will be generated in the output.
#'
#' @details
#' Feeds converted independently normally reuse the same ids - each regional
#' TNDS conversion numbers its services from 1 - so the renumbering above is
#' the usual path, not the exception. The renumbering keys on the input feed a
#' row came from, tracked internally as `file_id`, which is therefore assigned
#' from a feed's position in `gtfs_list` and means the same thing in every
#' table.
#'
#' It is not assigned per table. Doing that numbers each table over only the
#' feeds that contain it, so one feed missing one optional table shifts the
#' numbering of every later feed in that table alone, and rows are then
#' renumbered against another feed's ids. A TNDS snapshot is the case that
#' bites: its NCSD coach archive has no `calendar_dates`, and eight of the
#' twelve regions had their cancellations applied to the preceding region's
#' services.
#'
#' @param gtfs_list a list of gtfs objects to be merged
#' @param force logical, if TRUE duplicated values are merged taking the fist
#'   instance to be the correct instance, in most cases this is ok, but may
#'   cause some errors
#' @param quiet logical, if TRUE less messages
#' @param condenseServicePatterns logical, if TRUE service patterns across all routes are condensed into a unique set of patterns
#' @return a single merged gtfs object
#' @export
gtfs_merge <- function(gtfs_list, force = FALSE, quiet = TRUE, condenseServicePatterns = TRUE) {

  # remove any empty input GTFS objects
  gtfs_list <- gtfs_list[lengths(gtfs_list) != 0]
  # the inputs' conversion reports, combined (see conversion_report())
  merged_report <- conversion_report_combine(gtfs_list)

  # Normalise GTFS time-of-day columns to numeric seconds before binding.
  # gtfs_read() returns these as lubridate Periods (S4), which
  # data.table::rbindlist() silently corrupts (the bound column keeps only
  # one input's data, so any later operation aborts with a size mismatch).
  # Numeric seconds bind safely and also reconcile inputs with mixed classes
  # (Period / ITime / character); they are converted back to Period at the
  # end so the merged object matches what gtfs_read() produces.
  time_cols <- list(stop_times = c("arrival_time", "departure_time"),
                    frequencies = c("start_time", "end_time"))
  gtfs_list <- lapply(gtfs_list, function(gtfs) {
    for (tb in names(time_cols)) {
      if (!is.null(gtfs[[tb]])) {
        for (cl in intersect(time_cols[[tb]], names(gtfs[[tb]]))) {
          gtfs[[tb]][[cl]] <- gtfs_time_to_seconds(gtfs[[tb]][[cl]])
        }
      }
    }
    gtfs
  })

  # Which input feed each table came from. This has to be worked out before
  # flattening, because `file_id` must mean "the feed this row came from" and
  # must mean the same thing in every table.
  #
  # It previously did not. Each table was numbered 1..n over only the feeds
  # that contained THAT table, so a feed missing one table shifted the
  # numbering of every feed after it, for that table alone. A TNDS snapshot
  # is the case that bites: the NCSD coach archive has no calendar_dates, so
  # calendar_dates was numbered over eleven feeds where calendar and trips
  # were numbered over twelve, and the join on c("file_id", "service_id")
  # then attached eight of the twelve regions' exceptions to the PREVIOUS
  # region's services - cancelling journeys that should have run, and
  # sparing journeys that should not have.
  #
  # Dropping the NULL entries first keeps `feed_of` aligned with `flattened`,
  # which unlist() also drops them from.
  gtfs_list <- lapply(gtfs_list, function(gtfs) {
    gtfs[!vapply(gtfs, is.null, logical(1))]
  })
  feed_of <- rep(seq_along(gtfs_list),
                 times = vapply(gtfs_list, length, integer(1)))
  flattened <- unlist(gtfs_list, recursive = FALSE)
  rm(gtfs_list)

  #The Atoc code has moved from data.frame to data.table for performance reasons, but the transXchange code hasn't migrated yet.
  #this is a breaking change for some items because the behaviour for data.table isn't the same as data.frame, despite extending data.frame. nice.
  #least painful way to fix this for now is to convert to data.table if supplied data.frame

  flattened <- lapply( flattened, function(item)
    {
      if ( inherits(item, "data.table" ) ) return (item)
      return (data.table::data.table(item))
    } )

  #get unique input table names
  tableNames <- unique(names(flattened))

  grouped_list <- list()

  # Loop through table names names and group data frames
  for (tableName in tableNames) {

    idx <- which(names(flattened) == tableName)
    matched <- flattened[idx]

    #remove empty instances of this table, keeping track of which feed each
    #surviving instance came from
    keep <- lengths(matched) != 0
    matched <- matched[keep]
    source_feed <- feed_of[idx][keep]

    #number each instance by the FEED it came from, not by its position among
    #the feeds that happen to contain this table - see the note above
    names(matched) <- as.character(source_feed)

    #bind the instances of this table from every input GTFS together,
    #with a column identifying the feed
    matched <- data.table::rbindlist(matched, fill = TRUE, idcol = "file_id")
    # coerce whenever the column exists, including on a zero-row table: the
    # idcol arrives as character (it comes from the names), and leaving one
    # table's file_id character while another's is integer makes the later
    # dplyr::union() of the two reject them as incompatible
    if ("file_id" %in% names(matched)) {
      matched[, file_id := as.integer(file_id)]
    }


    #if("calendar_dates"==tableName)
    #{
    #  #don't understand what this complex line is doing ? comment would be nice.
    #  calendar_dates <- calendar_dates[sapply(calendar_dates, function(x){ifelse(is.null(nrow(x)),0,nrow(x))}) > 0]
    #  #matched <- matched[sapply(matched, function(x){ifelse(is.null(nrow(x)),0,nrow(x))}) > 0]
    #}

    #add to map
    grouped_list[[tableName]] <-  matched
  }

  rm(flattened)

  # Split out lists
  agency <- grouped_list$agency
  stops <- grouped_list$stops
  routes <- grouped_list$routes
  trips <- grouped_list$trips
  stop_times <- grouped_list$stop_times
  calendar <- grouped_list$calendar
  calendar_dates <- grouped_list$calendar_dates
  shapes <- grouped_list$shapes
  frequencies <- grouped_list$frequencies

  #remove items from map.
  grouped_list <- grouped_list[setdiff(names(grouped_list),
          c("agency", "stops", "routes", "trips", "stop_times", "calendar", "calendar_dates", "shapes", "frequencies" ))]


  # fix typo
  agency$agency_name <- as.character(agency$agency_name)
  agency$agency_name[agency$agency_name == "Dockland Light Railway"] <- "Docklands Light Railway"
  agency$agency_name[agency$agency_name == "Edward Bros"] <- "Edwards Bros"
  agency$agency_name[agency$agency_name == "John`s Coaches"] <- "John's Coaches"
  agency$agency_name[agency$agency_name == "Stagecoach in Lancaster."] <- "Stagecoach in Lancashire"
  agency$agency_name[agency$agency_name == "Stagecoach in South Wales"] <- "Stagecoach South Wales"

  # fix duplicated agency_ids - special cases
  #agency$agency_id[agency$agency_name == "Tanat Valley Coaches"] <- "TanVaCo"

  # if agency names are same as IDs but not always
  if (any(agency$agency_name == agency$agency_id)) {
    agency_sub <- agency
    agency_sub$file_id <- NULL
    agency_sub <- unique(agency)
    id_dups <- agency_sub$agency_id[duplicated(agency_sub$agency_id)]
    if (length(id_dups) > 0) {
      agency_sub <- agency_sub[agency_sub$agency_id %in% id_dups, ]
      agency_sub <- agency_sub[agency_sub$agency_id != agency_sub$agency_name, ]
      for (i in seq(1, nrow(agency_sub))) {
        agency$agency_name[agency$agency_name == agency_sub$agency_id[i]] <- agency_sub$agency_name[i]
      }
    } else {
      rm(agency_sub, id_dups)
    }
  }


  # agency
  agency$file_id <- NULL
  agency <- unique(agency)
  if (any(duplicated(agency$agency_id))) {
    # Check for upppercase problems
    # Sometime same agency with a capital letter in the name
    agency.check <- agency
    agency.check$agency_name <- tolower(agency.check$agency_name)
    agency.check <- unique(agency.check)
    if (any(duplicated(agency.check$agency_id))) {
      if(force){
        warning(paste0("Duplicated Agency IDs ",
                       paste(unique(agency.check$agency_id[duplicated(agency.check$agency_id)]), collapse = " "),
                       " will be merged"))
        # Keep the first row per agency_id, preserving optional agency columns
        agency <- agency[!duplicated(agency$agency_id), ]
      } else {
        stop("Duplicated Agency IDs: ",
                    paste(unique(agency.check$agency_id[duplicated(agency.check$agency_id)]), collapse = " "))
      }
    } else {
      agency <- agency[!duplicated(agency$agency_id), ]
    }
  }

  # Disambiguate level_id before dropping stops$file_id if two feeds define
  # different levels under the same level_id
  if (!is.null(grouped_list$levels) && "level_id" %in% names(grouped_list$levels)) {
    lv <- grouped_list$levels
    lv_check <- unique(lv[, setdiff(names(lv), "file_id"), with = FALSE])
    if (anyDuplicated(lv_check$level_id)) {
      lv_map <- unique(lv[, c("file_id", "level_id"), with = FALSE])
      lv_map$level_id_new <- make.unique(as.character(lv_map$level_id), sep = "_")
      lk <- paste(lv_map$file_id, as.character(lv_map$level_id), sep = "\r")
      lv_key <- paste(lv$file_id, as.character(lv$level_id), sep = "\r")
      lv$level_id <- lv_map$level_id_new[match(lv_key, lk)]
      grouped_list$levels <- lv
      if ("level_id" %in% names(stops)) {
        non_blank <- !is.na(stops$level_id) & nzchar(stops$level_id)
        sk <- paste(stops$file_id[non_blank], as.character(stops$level_id[non_blank]), sep = "\r")
        idx <- match(sk, lk)
        stops$level_id[non_blank][!is.na(idx)] <- lv_map$level_id_new[idx[!is.na(idx)]]
      }
      if (!is.null(grouped_list$translations) &&
          all(c("table_name", "record_id") %in% names(grouped_list$translations))) {
        tr <- grouped_list$translations
        sel <- tr$table_name == "levels" & !is.na(tr$record_id) & nzchar(tr$record_id)
        if (any(sel)) {
          tk <- paste(tr$file_id[sel], as.character(tr$record_id[sel]), sep = "\r")
          idx <- match(tk, lk)
          tr$record_id[sel][!is.na(idx)] <- lv_map$level_id_new[idx[!is.na(idx)]]
          grouped_list$translations <- tr
        }
      }
    }
  }

  # stops
  stops$file_id <- NULL
  stops <- unique(stops)
  if (any(duplicated(stops$stop_id))) {
    if(force){
      stops <- stops[!duplicated(stops$stop_id),]
    } else {
      stop("Duplicated Stop IDS: ", paste( unique(stops$stop_id[duplicated(stops$stop_id)]), collapse = " "))
    }
  }

  # routes
  if (any(duplicated(routes$route_id))) {
    if(!quiet){message("De-duplicating route_id")}

    retainedColumnNames <- colnames(routes)[!(colnames(routes) %in% c("route_id", "file_id"))]

    new_route_id <- routes[, c("file_id", "route_id")]
    if (any(duplicated(new_route_id))) {
      if(force){
        routes <- routes[!duplicated(new_route_id), ]
        new_route_id <- routes[, c("file_id", "route_id")]
      } else {
        stop("Duplicated route_id within the same GTFS file, try using force = TRUE :",
             paste( unique(new_route_id$route_id[duplicated(new_route_id)]), collapse = " "))
      }
    }

    new_route_id$route_id_new <- seq(1, nrow(new_route_id))
    routes <- dplyr::left_join(routes, new_route_id, by = c("file_id", "route_id"))

    routes <- routes[, c("route_id_new", retainedColumnNames), with=FALSE]
    routes <- dplyr::rename(routes, route_id = route_id_new)
  }


  # calendar
  calendar_dates_key <- paste(calendar_dates$service_id, calendar_dates$date, calendar_dates$exception_type, sep="#")

  if (any(duplicated(calendar$service_id)) || any(duplicated(calendar_dates_key))) {
    if(!quiet){message("De-duplicating service_id")}

    new_service_id <- calendar[, c("file_id", "service_id")]
    if (any(duplicated(new_service_id))) {
      stop("Duplicated service_id within the same GTFS file: ",
           paste( unique(new_service_id$service_id[duplicated(new_service_id)]), collapse = " "))
    }

    # it is valid to have calendar_dates with no associated calendar (see comments further down)
    # so create the distinct set of service_id in both calendar and calendar_dates
    new_service_id <- dplyr::union(unique(new_service_id), unique(calendar_dates[, c("file_id", "service_id")]))

    new_service_id$service_id_new <- seq(1, nrow(new_service_id))

    retainedColumnNames <- colnames(calendar)[!(colnames(calendar) %in% c("service_id", "file_id"))]
    calendar <- dplyr::left_join(calendar, new_service_id, by = c("file_id", "service_id"))
    calendar <- calendar[, c("service_id_new", retainedColumnNames), with=FALSE]
    names(calendar) <- c("service_id", retainedColumnNames)

    if (nrow(calendar_dates) > 0) {
      retainedColumnNames <- colnames(calendar_dates)[!(colnames(calendar_dates) %in% c("service_id", "file_id"))]

      calendar_dates <- dplyr::left_join(calendar_dates, new_service_id, by = c("file_id", "service_id"))
      calendar_dates <- calendar_dates[, c("service_id_new", retainedColumnNames), with=FALSE]
      calendar_dates <- dplyr::rename(calendar_dates, service_id = service_id_new)
    }
  }


  # Trips
  if (any(duplicated(trips$trip_id))) {
    if(!quiet){message("De-duplicating trip_id")}

    new_trip_id <- trips[, c("file_id", "trip_id")]
    if (any(duplicated(new_trip_id))) {
      if(force){
        trips <- unique(trips)
        stop_times <- unique(stop_times)
        new_trip_id <- trips[, c("file_id", "trip_id")]
      } else{
        stop("Duplicated trip_id within the same GTFS file :",
          paste( unique( new_trip_id$trip_id[duplicated(new_trip_id)]), collapse = " "))
      }


    }
    new_trip_id$trip_id_new <- seq(1, nrow(new_trip_id))

    retainedColumnNames <- colnames(trips)[!(colnames(trips) %in% c("trip_id"))]
    trips <- dplyr::left_join(trips, new_trip_id, by = c("file_id", "trip_id"))
    trips <- trips[, c("trip_id_new", retainedColumnNames), with=FALSE]
    trips <- dplyr::rename(trips, trip_id = trip_id_new)

    retainedColumnNames <- colnames(stop_times)[!(colnames(stop_times) %in% c("trip_id", "file_id"))]
    stop_times <- dplyr::left_join(stop_times, new_trip_id, by = c("file_id", "trip_id"))
    stop_times <- stop_times[, c("trip_id_new", retainedColumnNames), with=FALSE]
    stop_times <- dplyr::rename(stop_times, trip_id = trip_id_new)

    if ( length(frequencies) > 0 )
    {
      retainedColumnNames <- colnames(frequencies)[!(colnames(frequencies) %in% c("trip_id", "file_id"))]
      frequencies <- dplyr::left_join(frequencies, new_trip_id, by = c("file_id", "trip_id"))
      frequencies <- frequencies[, c("trip_id_new", retainedColumnNames), with=FALSE]
      frequencies <- dplyr::rename(frequencies, trip_id = trip_id_new)
    }
  }

  if (exists("new_service_id")) {
    retainedColumnNames <- colnames(trips)[!(colnames(trips) %in% c("service_id"))]
    trips <- dplyr::left_join(trips, new_service_id, by = c("file_id", "service_id"))
    trips <- trips[, c(retainedColumnNames, "service_id_new"), with=FALSE]
    trips <- dplyr::rename(trips, service_id = service_id_new)
  }

  if (exists("new_route_id")) {
    retainedColumnNames <- colnames(trips)[!(colnames(trips) %in% c("route_id"))]
    trips <- dplyr::left_join(trips, new_route_id, by = c("file_id", "route_id"))
    trips <- trips[, c("route_id_new", retainedColumnNames), with=FALSE]
    trips <- dplyr::rename(trips, route_id = route_id_new)
  }

  trips$file_id <- NULL

  # Condense Duplicate Service patterns

  # in an ideal world we should not have a trip without a service pattern, and not have calendar_dates with no associated calendar,
  # but the real world data isn't that tidy.
  # In a typical all GB BODS extract Around 0.2% of trips have a calendar ID but no row in calendar,
  # 0.2% of calendar_dates have no trips, 0.1% of calendar_dates have no corresponding calendar.
  # we need to guard against this to make sure we don't end up putting null values into any key fields
  # This documentation https://gtfs.org/schedule/reference/#calendar_datestxt specifically mentions calendar dates without calendars
  # as being a legitimate way to construct the data.
  if(!is.null(nrow(calendar_dates))){
    if (condenseServicePatterns && nrow(calendar_dates) > 0) {
      if(!quiet){message("Condensing duplicated service patterns")}

      #find every unique combination of calendar_dates and calendar values
      calendar_dates_summary <- dplyr::group_by(calendar_dates, service_id)
      if( inherits(calendar_dates_summary$date, "Date") ){
        calendar_dates_summary <- dplyr::summarise(calendar_dates_summary,
                                                   pattern = paste(c(as.character(date), exception_type), collapse = "")
        )
      } else {
        calendar_dates_summary <- dplyr::summarise(calendar_dates_summary,
                                                   pattern = paste(c(date, exception_type), collapse = "")
        )
      }

      #we want to keep all rows in calendar_dates even if they don't have a row in calendar
      calendar_summary <- dplyr::full_join(calendar, calendar_dates_summary, by = "service_id")
      calendar_summary <- dplyr::group_by(
        calendar_summary,
        start_date, end_date, monday, tuesday, wednesday,
        thursday, friday, saturday, sunday, pattern
      )

      #give every unique combination of dates / days / exceptions a new distinct service ID
      calendar_summary$service_id_new <- dplyr::group_indices(calendar_summary)
      calendar_summary <- calendar_summary[, c("service_id_new", "service_id")]

      retainedColumnNames <- colnames(trips)[!(colnames(trips) %in% c("service_id", "route_id"))]
      trips <- dplyr::left_join(trips, calendar_summary, by = c("service_id"))
      trips <- trips[, c("route_id", "service_id_new", retainedColumnNames), with=FALSE]
      trips <- dplyr::rename(trips, service_id = service_id_new)

      retainedColumnNames <- colnames(calendar)[!(colnames(calendar) %in% c("service_id", "file_id"))]
      calendar <- dplyr::left_join(calendar, calendar_summary, by = c("service_id"))
      calendar <- calendar[, c("service_id_new", retainedColumnNames), with=FALSE]
      calendar <- dplyr::rename(calendar, service_id = service_id_new)
      calendar <- calendar[!duplicated(calendar$service_id), ]

      retainedColumnNames <- colnames(calendar_dates)[!(colnames(calendar_dates) %in% c("service_id", "file_id"))]
      calendar_dates <- dplyr::left_join(calendar_dates, calendar_summary, by = c("service_id"))
      calendar_dates <- calendar_dates[, c("service_id_new", retainedColumnNames), with=FALSE]
      calendar_dates <- dplyr::rename(calendar_dates, service_id = service_id_new)
      # Services condensed into one contribute identical copies of their full
      # exception set, so de-duplicate whole rows. De-duplicating on service_id
      # alone would discard all but one exception date per service.
      calendar_dates <- calendar_dates[!duplicated(calendar_dates[, c("service_id", "date", "exception_type"), with = FALSE]), ]
    }
  } else {
    #TODO: should off this option
    message("No calendar_dates, skipping condensing service pattern")
  }

  # shapes in a BODS extract are keyed on a UUID type string, so fairly improbable that the keys collide unless it's actually the same object
  composite_key <- paste0(shapes$shape_id, shapes$shape_pt_sequence, sep = "#")
  if (any(duplicated(composite_key))) {
    if(force){
      shapes <- shapes[!duplicated(composite_key),]
    } else {
      stop("Duplicated Shapes IDS :", paste( unique( composite_key[duplicated(composite_key)]), collapse = " "))
    }
  }

  if ("file_id" %in% colnames(stop_times) ) stop_times$file_id <- NULL
  if ("file_id" %in% colnames(calendar) ) calendar$file_id <- NULL
  if ("file_id" %in% colnames(shapes) ) shapes$file_id <- NULL
  if ("file_id" %in% colnames(routes) ) routes$file_id <- NULL
  if ("file_id" %in% colnames(frequencies) ) frequencies$file_id <- NULL
  res_final <- list(agency, stops, routes, trips, stop_times, calendar, calendar_dates, shapes, frequencies)
  names(res_final) <- c("agency", "stops", "routes", "trips", "stop_times", "calendar", "calendar_dates", "shapes","frequencies")

  # Update foreign keys in optional tables (transfers, attributions,
  # translations, fare_rules, route_networks, timeframes) when route_id,
  # trip_id or service_id were renumbered, then drop the internal file_id
  remap_fk <- function(tbl, col, keys, new_vals, mask = NULL, keep_char = FALSE) {
    if (is.null(tbl) || nrow(tbl) == 0 || !col %in% names(tbl)) return(tbl)
    vals <- as.character(tbl[[col]])
    sel <- !is.na(vals) & nzchar(vals)
    if (!is.null(mask)) sel <- sel & mask
    if (!any(sel)) return(tbl)
    lookup <- paste(tbl$file_id[sel], vals[sel], sep = "\r")
    idx <- match(lookup, keys)
    hit <- !is.na(idx)
    if (any(hit)) {
      repl <- new_vals[idx[hit]]
      if (keep_char || is.character(tbl[[col]])) {
        out <- as.character(tbl[[col]])
        out[which(sel)[hit]] <- as.character(repl)
        tbl[[col]] <- out
      } else {
        tbl[[col]][which(sel)[hit]] <- repl
      }
    }
    tbl
  }

  if (exists("new_route_id")) {
    rk <- paste(new_route_id$file_id, as.character(new_route_id$route_id), sep = "\r")
    rnew <- new_route_id$route_id_new
    grouped_list$attributions <- remap_fk(grouped_list$attributions, "route_id", rk, rnew, keep_char = TRUE)
    grouped_list$transfers <- remap_fk(grouped_list$transfers, "from_route_id", rk, rnew, keep_char = TRUE)
    grouped_list$transfers <- remap_fk(grouped_list$transfers, "to_route_id", rk, rnew, keep_char = TRUE)
    grouped_list$fare_rules <- remap_fk(grouped_list$fare_rules, "route_id", rk, rnew, keep_char = TRUE)
    grouped_list$route_networks <- remap_fk(grouped_list$route_networks, "route_id", rk, rnew)
    if (!is.null(grouped_list$translations) && "table_name" %in% names(grouped_list$translations)) {
      grouped_list$translations <- remap_fk(
        grouped_list$translations, "record_id", rk, rnew,
        mask = grouped_list$translations$table_name == "routes", keep_char = TRUE)
    }
  }

  if (exists("new_trip_id")) {
    tk <- paste(new_trip_id$file_id, as.character(new_trip_id$trip_id), sep = "\r")
    tnew <- new_trip_id$trip_id_new
    grouped_list$attributions <- remap_fk(grouped_list$attributions, "trip_id", tk, tnew, keep_char = TRUE)
    grouped_list$transfers <- remap_fk(grouped_list$transfers, "from_trip_id", tk, tnew, keep_char = TRUE)
    grouped_list$transfers <- remap_fk(grouped_list$transfers, "to_trip_id", tk, tnew, keep_char = TRUE)
    if (!is.null(grouped_list$translations) && "table_name" %in% names(grouped_list$translations)) {
      grouped_list$translations <- remap_fk(
        grouped_list$translations, "record_id", tk, tnew,
        mask = grouped_list$translations$table_name %in% c("trips", "stop_times"),
        keep_char = TRUE)
    }
  }

  if (exists("new_service_id") && !is.null(grouped_list$timeframes)) {
    sk <- paste(new_service_id$file_id, as.character(new_service_id$service_id), sep = "\r")
    grouped_list$timeframes <- remap_fk(grouped_list$timeframes, "service_id", sk, new_service_id$service_id_new)
  }
  if (exists("calendar_summary") && !is.null(grouped_list$timeframes) &&
      "service_id" %in% names(grouped_list$timeframes)) {
    idx <- match(as.character(grouped_list$timeframes$service_id),
                 as.character(calendar_summary$service_id))
    hit <- !is.na(idx)
    if (any(hit)) {
      grouped_list$timeframes$service_id[hit] <- calendar_summary$service_id_new[idx[hit]]
    }
  }

  for (nm in names(grouped_list)) {
    tbl <- grouped_list[[nm]]
    if ("file_id" %in% names(tbl)) {
      tbl$file_id <- NULL
    }
    tbl <- unique(tbl)
    if (nm == "pathways" && "pathway_id" %in% names(tbl) &&
        anyDuplicated(tbl$pathway_id)) {
      tbl$pathway_id <- make.unique(as.character(tbl$pathway_id), sep = "_")
    }
    if (nm == "attributions" && "attribution_id" %in% names(tbl)) {
      non_blank <- !is.na(tbl$attribution_id) & nzchar(tbl$attribution_id)
      if (anyDuplicated(tbl$attribution_id[non_blank])) {
        tbl$attribution_id[non_blank] <- make.unique(
          as.character(tbl$attribution_id[non_blank]), sep = "_")
      }
    }
    grouped_list[[nm]] <- tbl
  }

  #remove nulls (e.g. tables that are often empty like frequencies)
  res_final <- Filter(Negate(is.null), res_final)

  res_final <- c(res_final, grouped_list)

  # Convert the time-of-day columns (numeric seconds, see top of function)
  # back to lubridate Periods, the class gtfs_read() produces. As data.frame,
  # not data.table: data.table does not support S4 vector columns, and
  # gtfs_read() also returns these tables as plain data.frames.
  for (tb in names(time_cols)) {
    if (!is.null(res_final[[tb]])) {
      res_final[[tb]] <- as.data.frame(res_final[[tb]])
      for (cl in intersect(time_cols[[tb]], names(res_final[[tb]]))) {
        res_final[[tb]][[cl]] <- seconds_to_period_hms(res_final[[tb]][[cl]])
      }
    }
  }

  if (!is.null(merged_report)) attr(res_final, "conversion_report") <- merged_report
  return (res_final)
}

#' Convert seconds since midnight to an hours/minutes/seconds Period
#'
#' Unlike lubridate::seconds_to_period(), never produces day components,
#' which gtfs_write() rejects: GTFS times past 24:00 stay as hours.
#'
#' @param secs numeric seconds since midnight
#' @return a lubridate Period vector
#' @noRd
seconds_to_period_hms <- function(secs) {
  secs <- as.numeric(secs)
  lubridate::period(hours = secs %/% 3600,
                    minutes = (secs %% 3600) %/% 60,
                    seconds = secs %% 60)
}
