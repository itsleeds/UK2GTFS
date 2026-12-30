#' Reduce file size of a GTFS object
#'
#' @param gtfs a gtfs object
#' @return a gtfs object
#' @details by default UK2GTFS tries to preserve id numbers during the conversion
#'   process to allow back comparisons to the original files, e.g.
#'   `transxchange2gtfs()` retains stop ids from the NAPTAN. However this means
#'   files sizes are increased. This function replaces ids with integers and
#'   thus reduces the size of the gtfs file.
#'
#'   All tables and columns that reference the rewritten ids are updated
#'   together:
#'   * `stop_id` in `stops` (including `parent_station`), `stop_times`,
#'     `transfers` (`from_stop_id`, `to_stop_id`), `pathways`
#'     (`from_stop_id`, `to_stop_id`), `stop_areas`, and `translations`;
#'   * `trip_id` in `trips`, `stop_times`, `frequencies`, `transfers`
#'     (`from_trip_id`, `to_trip_id`), `attributions`, and `translations`;
#'   * `route_id` in `routes`, `trips`, `transfers` (`from_route_id`,
#'     `to_route_id`), `fare_rules`, `route_networks`, `attributions`, and
#'     `translations`;
#'   * `service_id` in `calendar`, `calendar_dates`, `trips`, `timeframes`, and
#'     `translations`;
#'   * `shape_id` in `shapes`, `trips`, and `translations`.
#'
#'   Rows referencing an id that does not exist in the parent table are dropped
#'   (while blank/NA optional foreign keys, such as `stops$parent_station`,
#'   `trips$shape_id`, or `fare_rules$route_id`, are preserved). All other
#'   optional tables (such as `agency`, `feed_info`, `levels`, `areas`,
#'   `networks`, `fare_attributes`, and GTFS Fares v2 tables) are preserved.
#'
#' @export
gtfs_compress <- function(gtfs) {
  parent_levels <- function(x) {
    lv <- unique(as.character(x))
    lv[!is.na(lv) & lv != ""]
  }

  filter_rows <- function(df, keep) {
    if (all(keep)) return(df)
    if (data.table::is.data.table(df)) {
      # data.table row subsetting corrupts S4 lubridate Period columns
      has_period <- any(vapply(df, inherits, logical(1), "Period"))
      if (has_period) {
        return(as.data.frame(df)[keep, , drop = FALSE])
      }
      return(df[keep])
    }
    df[keep, , drop = FALSE]
  }

  remap_cols <- function(df, cols, levels, allow_blank = FALSE,
                         on_missing = c("drop", "clear")) {
    on_missing <- match.arg(on_missing)
    if (is.null(df)) return(NULL)
    cols <- intersect(cols, names(df))
    if (length(cols) == 0) return(df)

    keep <- rep(TRUE, nrow(df))
    for (col in cols) {
      orig <- as.character(df[[col]])
      mapped <- match(orig, levels)
      if (on_missing == "drop") {
        if (allow_blank) {
          had_val <- !is.na(orig) & orig != ""
          keep <- keep & !(had_val & is.na(mapped))
        } else {
          keep <- keep & !is.na(mapped)
        }
      }
      df[[col]] <- mapped
    }
    filter_rows(df, keep)
  }

  # 1. Simplify route_ids (before trip_ids, so trips with invalid route_id are
  #    dropped before trip_ids are indexed and cascaded)
  route_lv <- character()
  if (!is.null(gtfs[["routes"]]) && "route_id" %in% names(gtfs[["routes"]])) {
    route_lv <- parent_levels(gtfs[["routes"]][["route_id"]])
    gtfs[["routes"]][["route_id"]] <- match(as.character(gtfs[["routes"]][["route_id"]]), route_lv)

    gtfs[["trips"]] <- remap_cols(gtfs[["trips"]], "route_id", route_lv,
                                  allow_blank = FALSE, on_missing = "drop")

    if (!is.null(gtfs[["fare_rules"]]) && "route_id" %in% names(gtfs[["fare_rules"]])) {
      fare_rules_orig <- gtfs[["fare_rules"]]
      gtfs[["fare_rules"]] <- remap_cols(gtfs[["fare_rules"]], "route_id", route_lv,
                                         allow_blank = TRUE, on_missing = "drop")
      if (!is.null(gtfs[["fare_attributes"]]) &&
          "fare_id" %in% names(gtfs[["fare_rules"]]) &&
          nrow(gtfs[["fare_rules"]]) < nrow(fare_rules_orig)) {
        had_rules <- gtfs[["fare_attributes"]][["fare_id"]] %in% fare_rules_orig[["fare_id"]]
        still_used <- gtfs[["fare_attributes"]][["fare_id"]] %in% gtfs[["fare_rules"]][["fare_id"]]
        gtfs[["fare_attributes"]] <- filter_rows(gtfs[["fare_attributes"]], !had_rules | still_used)
      }
    }

    if (!is.null(gtfs[["route_networks"]])) {
      gtfs[["route_networks"]] <- remap_cols(gtfs[["route_networks"]], "route_id", route_lv,
                                             allow_blank = FALSE, on_missing = "drop")
    }
    if (!is.null(gtfs[["transfers"]])) {
      gtfs[["transfers"]] <- remap_cols(gtfs[["transfers"]], c("from_route_id", "to_route_id"),
                                        route_lv, allow_blank = TRUE, on_missing = "drop")
    }
    if (!is.null(gtfs[["attributions"]])) {
      gtfs[["attributions"]] <- remap_cols(gtfs[["attributions"]], "route_id", route_lv,
                                           allow_blank = TRUE, on_missing = "drop")
    }
  }

  # 2. Simplify service_ids (across calendar and calendar_dates, since GTFS
  #    allows services defined solely in calendar_dates)
  service_lv <- character()
  has_cal <- !is.null(gtfs[["calendar"]]) || !is.null(gtfs[["calendar_dates"]])
  if (has_cal) {
    service_lv <- parent_levels(c(
      if (!is.null(gtfs[["calendar"]])) gtfs[["calendar"]][["service_id"]],
      if (!is.null(gtfs[["calendar_dates"]])) gtfs[["calendar_dates"]][["service_id"]]
    ))
    if (length(service_lv) > 0) {
      if (!is.null(gtfs[["calendar"]]) && "service_id" %in% names(gtfs[["calendar"]])) {
        gtfs[["calendar"]][["service_id"]] <- match(as.character(gtfs[["calendar"]][["service_id"]]), service_lv)
      }
      if (!is.null(gtfs[["calendar_dates"]]) && "service_id" %in% names(gtfs[["calendar_dates"]])) {
        gtfs[["calendar_dates"]][["service_id"]] <- match(as.character(gtfs[["calendar_dates"]][["service_id"]]), service_lv)
      }
      if (!is.null(gtfs[["trips"]])) {
        gtfs[["trips"]] <- remap_cols(gtfs[["trips"]], "service_id", service_lv,
                                      allow_blank = FALSE, on_missing = "drop")
      }
      if (!is.null(gtfs[["timeframes"]])) {
        gtfs[["timeframes"]] <- remap_cols(gtfs[["timeframes"]], "service_id", service_lv,
                                           allow_blank = FALSE, on_missing = "drop")
      }
    }
  }

  # 3. Simplify trip_ids
  trip_lv <- character()
  if (!is.null(gtfs[["trips"]]) && "trip_id" %in% names(gtfs[["trips"]])) {
    trip_lv <- parent_levels(gtfs[["trips"]][["trip_id"]])
    gtfs[["trips"]][["trip_id"]] <- match(as.character(gtfs[["trips"]][["trip_id"]]), trip_lv)

    if (!is.null(gtfs[["stop_times"]])) {
      gtfs[["stop_times"]] <- remap_cols(gtfs[["stop_times"]], "trip_id", trip_lv,
                                         allow_blank = FALSE, on_missing = "drop")
    }
    if (!is.null(gtfs[["frequencies"]])) {
      gtfs[["frequencies"]] <- remap_cols(gtfs[["frequencies"]], "trip_id", trip_lv,
                                          allow_blank = FALSE, on_missing = "drop")
    }
    if (!is.null(gtfs[["transfers"]])) {
      gtfs[["transfers"]] <- remap_cols(gtfs[["transfers"]], c("from_trip_id", "to_trip_id"),
                                        trip_lv, allow_blank = TRUE, on_missing = "drop")
    }
    if (!is.null(gtfs[["attributions"]])) {
      gtfs[["attributions"]] <- remap_cols(gtfs[["attributions"]], "trip_id", trip_lv,
                                           allow_blank = TRUE, on_missing = "drop")
    }
  }

  # 4. Simplify stop_ids (including self-referential parent_station)
  stop_lv <- character()
  if (!is.null(gtfs[["stops"]]) && "stop_id" %in% names(gtfs[["stops"]])) {
    stop_lv <- parent_levels(gtfs[["stops"]][["stop_id"]])
    gtfs[["stops"]][["stop_id"]] <- match(as.character(gtfs[["stops"]][["stop_id"]]), stop_lv)
    gtfs[["stops"]] <- remap_cols(gtfs[["stops"]], "parent_station", stop_lv,
                                  allow_blank = TRUE, on_missing = "clear")

    if (!is.null(gtfs[["stop_times"]])) {
      gtfs[["stop_times"]] <- remap_cols(gtfs[["stop_times"]], "stop_id", stop_lv,
                                         allow_blank = FALSE, on_missing = "drop")
    }
    if (!is.null(gtfs[["transfers"]])) {
      gtfs[["transfers"]] <- remap_cols(gtfs[["transfers"]], c("from_stop_id", "to_stop_id"),
                                        stop_lv, allow_blank = FALSE, on_missing = "drop")
    }
    if (!is.null(gtfs[["pathways"]])) {
      gtfs[["pathways"]] <- remap_cols(gtfs[["pathways"]], c("from_stop_id", "to_stop_id"),
                                       stop_lv, allow_blank = FALSE, on_missing = "drop")
    }
    if (!is.null(gtfs[["stop_areas"]])) {
      gtfs[["stop_areas"]] <- remap_cols(gtfs[["stop_areas"]], "stop_id", stop_lv,
                                         allow_blank = FALSE, on_missing = "drop")
    }
  }

  # 5. Simplify shape_ids
  shape_lv <- character()
  if (!is.null(gtfs[["shapes"]]) && "shape_id" %in% names(gtfs[["shapes"]])) {
    shape_lv <- parent_levels(gtfs[["shapes"]][["shape_id"]])
    gtfs[["shapes"]] <- remap_cols(gtfs[["shapes"]], "shape_id", shape_lv,
                                   allow_blank = FALSE, on_missing = "drop")
    if (!is.null(gtfs[["trips"]])) {
      gtfs[["trips"]] <- remap_cols(gtfs[["trips"]], "shape_id", shape_lv,
                                    allow_blank = TRUE, on_missing = "clear")
    }
  }

  # 6. Update translations$record_id where table_name names a compressed table
  if (!is.null(gtfs[["translations"]]) &&
      all(c("table_name", "record_id") %in% names(gtfs[["translations"]]))) {
    tr <- gtfs[["translations"]]
    rid <- as.character(tr[["record_id"]])
    has_rid <- !is.na(rid) & rid != ""
    keep <- rep(TRUE, nrow(tr))

    tr_maps <- list(
      list(tables = "stops", lv = stop_lv, active = !is.null(gtfs[["stops"]])),
      list(tables = "routes", lv = route_lv, active = !is.null(gtfs[["routes"]])),
      list(tables = c("trips", "stop_times"), lv = trip_lv, active = !is.null(gtfs[["trips"]])),
      list(tables = "shapes", lv = shape_lv, active = !is.null(gtfs[["shapes"]])),
      list(tables = c("calendar", "calendar_dates"), lv = service_lv,
           active = length(service_lv) > 0)
    )
    for (m in tr_maps) {
      if (!m$active) next
      idx <- which(has_rid & tr[["table_name"]] %in% m$tables)
      if (length(idx) == 0) next
      mapped <- match(rid[idx], m$lv)
      ok <- !is.na(mapped)
      rid[idx[ok]] <- as.character(mapped[ok])
      keep[idx[!ok]] <- FALSE
    }

    tr[["record_id"]] <- rid
    gtfs[["translations"]] <- filter_rows(tr, keep)
  }

  return(gtfs)
}
