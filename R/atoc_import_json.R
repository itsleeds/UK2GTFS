# Helpers for importing Network Rail NTROD JSON timetable feeds
# (JsonTimetableV1 / TiplocV1 / JsonAssociationV1 / JsonScheduleV1).

# Detect whether non-empty lines from an input timetable file are JSON/NDJSON
# rather than fixed-width CIF records.
is_cif_json_lines <- function(lines) {
  if (length(lines) == 0L) {
    return(FALSE)
  }
  first_line <- lines[nzchar(trimws(lines))][1L]
  if (is.na(first_line)) {
    return(FALSE)
  }
  grepl("^\\s*[\\{\\[]", first_line)
}

# Map JSON transaction_type values ("Create", "Delete", "Amend") to CIF codes.
map_json_tx_type <- function(x) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  res <- x
  res[x == "Create"] <- "N"
  res[x == "Delete"] <- "D"
  res[x == "Amend"] <- "R"
  res
}

# Format JSON HHMM / HHMMH time strings into CIF HHMMSS strings.
# Unlike fixed-width CIF where "0000" denotes an absent public time, JSON uses
# null for missing values so "0000" is a valid midnight timestamp ("000000").
format_json_cif_time <- function(x) {
  if (is.null(x)) {
    return(character(0))
  }
  x <- trimws(as.character(x))
  x[is.na(x) | !nzchar(x)] <- NA_character_
  is_half <- !is.na(x) & grepl("^\\d{4}H$", x)
  is_full <- !is.na(x) & grepl("^\\d{4}$", x)
  x[is_full] <- paste0(x[is_full], "00")
  x[is_half] <- paste0(substr(x[is_half], 1L, 4L), "30")
  x
}

# Extract a character vector from a list of nested objects (e.g.
# schedule_segment or new_schedule_segment), safely handling NULL/NA entries.
extract_nested_chr <- function(objs, field) {
  vapply(objs, function(obj) {
    if (!is.list(obj)) {
      return(NA_character_)
    }
    val <- obj[[field]]
    if (is.null(val) || length(val) == 0L || is.na(val[1L])) {
      return(NA_character_)
    }
    as.character(val[1L])
  }, character(1L))
}

# Unwrap NDJSON lines of the form {"<WrapperKey>": <inner_json>} efficiently.
unwrap_json_records <- function(lines, key) {
  if (length(lines) == 0L) {
    return(character(0))
  }
  fast_prefix <- paste0('{"', key, '":')
  if (all(startsWith(lines, fast_prefix) & endsWith(lines, "}"))) {
    return(substr(lines, nchar(fast_prefix) + 1L, nchar(lines) - 1L))
  }
  pattern <- paste0('^\\s*\\{\\s*"', key, '"\\s*:\\s*(.*)\\}\\s*$')
  sub(pattern, "\\1", lines)
}

# Derive CIF-compatible Activity codes ("TB", "T", "D", "U", "R", "TF") for
# JSON schedule_location rows. Uses explicit activity if provided, otherwise
# infers passenger call activity from location_type and public_arrival /
# public_departure presence.
derive_json_activity <- function(loc_dt, public_only = TRUE) {
  n <- nrow(loc_dt)
  if (n == 0L) {
    return(character(0))
  }

  loc_type <- if ("location_type" %in% names(loc_dt)) {
    as.character(loc_dt[["location_type"]])
  } else if ("record_identity" %in% names(loc_dt)) {
    as.character(loc_dt[["record_identity"]])
  } else {
    rep(NA_character_, n)
  }

  pub_arr <- if ("public_arrival" %in% names(loc_dt)) {
    trimws(as.character(loc_dt[["public_arrival"]]))
  } else {
    rep(NA_character_, n)
  }
  pub_dep <- if ("public_departure" %in% names(loc_dt)) {
    trimws(as.character(loc_dt[["public_departure"]]))
  } else {
    rep(NA_character_, n)
  }
  has_pub_arr <- !is.na(pub_arr) & nzchar(pub_arr)
  has_pub_dep <- !is.na(pub_dep) & nzchar(pub_dep)

  inferred <- rep(NA_character_, n)
  inferred[loc_type == "LO" & has_pub_dep] <- "TB"
  inferred[loc_type == "LT" & has_pub_arr] <- "TF"
  is_li <- loc_type == "LI"
  inferred[is_li & has_pub_arr & has_pub_dep] <- "T"
  inferred[is_li & has_pub_arr & !has_pub_dep] <- "D"
  inferred[is_li & !has_pub_arr & has_pub_dep] <- "U"

  if (!"activity" %in% names(loc_dt)) {
    return(inferred)
  }

  raw_act <- as.character(loc_dt[["activity"]])
  has_act <- !is.na(raw_act) & nzchar(trimws(raw_act))
  if (!any(has_act)) {
    return(inferred)
  }

  # Support both 12-char CIF fixed-width activity strings and compact codes
  is_cif12 <- has_act & nchar(raw_act) == 12L
  parsed <- rep(NA_character_, n)
  if (any(is_cif12)) {
    tmp_dt <- data.table::data.table(Activity = raw_act[is_cif12])
    tmp_dt <- process_activity(tmp_dt, public_only = public_only)
    # process_activity drops rows with "" when public_only = TRUE; recompute
    # keeping row alignment by parsing pairs directly via public_only = FALSE
    # and then filtering if needed.
    if (public_only) {
      tmp_all <- process_activity(
        data.table::data.table(Activity = raw_act[is_cif12]),
        public_only = FALSE
      )
      parsed[is_cif12] <- filter_public_activity_tokens(tmp_all[["Activity"]])
    } else {
      parsed[is_cif12] <- tmp_dt[["Activity"]]
    }
  }

  is_short <- has_act & !is_cif12
  if (any(is_short)) {
    cleaned <- gsub("\\s+", ",", trimws(raw_act[is_short]))
    cleaned <- gsub(",+", ",", cleaned)
    cleaned <- gsub("^,|,$", "", cleaned)
    if (public_only) {
      cleaned <- filter_public_activity_tokens(cleaned)
    }
    cleaned[cleaned == ""] <- NA_character_
    parsed[is_short] <- cleaned
  }

  ifelse(has_act, parsed, inferred)
}

# Filter comma-separated activity tokens to public passenger codes.
filter_public_activity_tokens <- function(act_vec) {
  pub_codes <- c("TB", "T", "D", "U", "R", "TF")
  vapply(act_vec, function(s) {
    if (is.na(s) || !nzchar(s)) {
      return(NA_character_)
    }
    toks <- trimws(strsplit(s, ",", fixed = TRUE)[[1L]])
    toks <- toks[toks %in% pub_codes]
    if (length(toks) == 0L) NA_character_ else paste(toks, collapse = ",")
  }, character(1L), USE.NAMES = FALSE)
}

# Build empty CIF-schema data.tables for record types omitted in JSON feeds.
empty_ta_table <- function() {
  data.table::data.table(
    `TIPLOC code` = character(0), Capitals = character(0),
    NALCO = character(0), `NLC Check Character` = character(0),
    `TPS Description` = character(0), STANOX = character(0),
    `PO MCP Code` = character(0), `CRS Code` = character(0),
    Description = character(0), `New TIPLOC` = character(0),
    rowID = integer(0)
  )
}

empty_td_table <- function() {
  data.table::data.table(
    `TIPLOC code` = character(0),
    rowID = integer(0)
  )
}

empty_cr_table <- function() {
  data.table::data.table(
    Location = character(0), `Train Category` = character(0),
    `Train Identity` = character(0), Headcode = character(0),
    `Course Indicator` = character(0),
    `Profit Centre Code/ Train Service Code` = character(0),
    `Business Sector` = character(0), `Power Type` = character(0),
    `Timing Load` = character(0), Speed = character(0),
    `Operating Chars` = character(0), `Train Class` = character(0),
    Sleepers = character(0), Reservations = character(0),
    `Connect Indicator` = character(0), `Catering Code` = character(0),
    `Service Branding` = character(0), `Traction Class` = character(0),
    `UIC Code` = character(0), `Retail Train ID` = character(0),
    rowID = integer(0)
  )
}

# Parse TiplocV1 lines into CIF TI / TA / TD data.tables.
parse_json_tiplocs <- function(raw, tiploc_idx) {
  if (length(tiploc_idx) == 0L) {
    empty_ti <- data.table::data.table(
      `TIPLOC code` = character(0), Capitals = character(0),
      NALCO = character(0), `NLC Check Character` = character(0),
      `TPS Description` = character(0), STANOX = character(0),
      `PO MCP Code` = character(0), `CRS Code` = character(0),
      Description = character(0), rowID = integer(0)
    )
    return(list(TI = empty_ti, TA = empty_ta_table(), TD = empty_td_table()))
  }

  inner <- unwrap_json_records(raw[tiploc_idx], "TiplocV1")
  df <- RcppSimdJson::fparse(
    paste0("[", paste(inner, collapse = ","), "]"),
    max_simplify_lvl = "data_frame"
  )
  col_or_na <- function(nm) {
    if (nm %in% names(df)) as.character(df[[nm]]) else rep(NA_character_, nrow(df))
  }
  tx <- col_or_na("transaction_type")

  all_ti <- data.table::data.table(
    `TIPLOC code` = col_or_na("tiploc_code"),
    Capitals = col_or_na("capitals"),
    NALCO = col_or_na("nalco"),
    `NLC Check Character` = col_or_na("nlc_check_character"),
    `TPS Description` = col_or_na("tps_description"),
    STANOX = col_or_na("stanox"),
    `PO MCP Code` = col_or_na("po_mcp_code"),
    `CRS Code` = col_or_na("crs_code"),
    Description = col_or_na("description"),
    rowID = as.integer(tiploc_idx)
  )
  all_ti <- strip_whitespace(all_ti)

  is_del <- !is.na(tx) & tx == "Delete"
  is_amd <- !is.na(tx) & tx == "Amend"
  is_crt <- !is_del & !is_amd

  TI <- all_ti[is_crt, ]
  if (any(is_amd)) {
    TA <- all_ti[is_amd, ]
    data.table::set(TA, j = "New TIPLOC", value = col_or_na("new_tiploc")[is_amd])
  } else {
    TA <- empty_ta_table()
  }
  if (any(is_del)) {
    TD <- data.table::data.table(
      `TIPLOC code` = all_ti[["TIPLOC code"]][is_del],
      rowID = all_ti[["rowID"]][is_del]
    )
  } else {
    TD <- empty_td_table()
  }

  list(TI = TI, TA = TA, TD = TD)
}

# Parse JsonAssociationV1 lines into a CIF AA data.table.
parse_json_associations <- function(raw, assoc_idx) {
  if (length(assoc_idx) == 0L) {
    return(data.table::data.table(
      `Transaction Type` = factor(character(0)),
      `Base UID` = character(0), `Assoc UID` = character(0),
      `Assoc Start date` = as.Date(character(0)),
      `Assoc End date` = as.Date(character(0)),
      `Assoc Days` = character(0), `Assoc Cat` = character(0),
      `Assoc Date Ind` = factor(character(0)),
      `Assoc Location` = character(0),
      `Base Location Suffix` = character(0),
      `Assoc Location Suffix` = integer(0),
      `Diagram Type` = factor(character(0)),
      `Association Type` = factor(character(0)),
      `STP indicator` = factor(character(0)),
      rowID = integer(0)
    ))
  }

  chunk_size <- 50000L
  n_chunks <- ceiling(length(assoc_idx) / chunk_size)
  chunks <- vector("list", n_chunks)

  for (c_idx in seq_len(n_chunks)) {
    i1 <- (c_idx - 1L) * chunk_size + 1L
    i2 <- min(c_idx * chunk_size, length(assoc_idx))
    idx <- assoc_idx[i1:i2]
    inner <- unwrap_json_records(raw[idx], "JsonAssociationV1")
    df <- RcppSimdJson::fparse(
      paste0("[", paste(inner, collapse = ","), "]"),
      max_simplify_lvl = "data_frame"
    )
    col_or_na <- function(nm) {
      if (nm %in% names(df)) as.character(df[[nm]]) else rep(NA_character_, nrow(df))
    }
    dt <- data.table::data.table(
      `Transaction Type` = map_json_tx_type(col_or_na("transaction_type")),
      `Base UID` = col_or_na("main_train_uid"),
      `Assoc UID` = col_or_na("assoc_train_uid"),
      `Assoc Start date` = as.Date(substr(col_or_na("assoc_start_date"), 1L, 10L), format = "%Y-%m-%d"),
      `Assoc End date` = as.Date(substr(col_or_na("assoc_end_date"), 1L, 10L), format = "%Y-%m-%d"),
      `Assoc Days` = col_or_na("assoc_days"),
      `Assoc Cat` = col_or_na("category"),
      `Assoc Date Ind` = col_or_na("date_indicator"),
      `Assoc Location` = col_or_na("location"),
      `Base Location Suffix` = col_or_na("base_location_suffix"),
      `Assoc Location Suffix` = suppressWarnings(as.integer(col_or_na("assoc_location_suffix"))),
      `Diagram Type` = col_or_na("diagram_type"),
      `Association Type` = col_or_na("association_type"),
      `STP indicator` = col_or_na("CIF_stp_indicator"),
      rowID = as.integer(idx)
    )
    chunks[[c_idx]] <- strip_whitespace(dt)
  }

  AA <- data.table::rbindlist(chunks, use.names = TRUE)
  AA$`Transaction Type` <- as.factor(AA$`Transaction Type`)
  AA$`Assoc Date Ind` <- as.factor(AA$`Assoc Date Ind`)
  AA$`Diagram Type` <- as.factor(AA$`Diagram Type`)
  AA$`Association Type` <- as.factor(AA$`Association Type`)
  AA$`STP indicator` <- as.factor(AA$`STP indicator`)
  AA
}

# Build schedule and stop_times data.tables from a parsed JsonScheduleV1 chunk.
parse_json_schedule_chunk <- function(df, row_ids, working_timetable, public_only) {
  if (public_only) {
    status_chr <- trimws(as.character(df$train_status))
    stp_chr <- trimws(as.character(df$CIF_stp_indicator))
    keep <- (status_chr %in% PUBLIC_TRAIN_STATUS) | (!is.na(stp_chr) & stp_chr == "C")
    df <- df[keep, , drop = FALSE]
    row_ids <- row_ids[keep]
  }

  if (nrow(df) == 0L) {
    return(list(schedule = NULL, stop_times = NULL))
  }

  n <- nrow(df)
  col_or_na <- function(nm) {
    if (nm %in% names(df)) as.character(df[[nm]]) else rep(NA_character_, n)
  }

  segs <- df$schedule_segment
  if (!is.list(segs)) {
    segs <- vector("list", n)
  }

  locs <- lapply(segs, function(s) {
    if (is.list(s)) s[["schedule_location"]] else NULL
  })
  has_loc <- lengths(locs) > 0L

  stop_dt <- NULL
  if (any(has_loc)) {
    loc_dt <- data.table::rbindlist(locs[has_loc], idcol = "loc_idx", fill = TRUE)
    sched_ids <- row_ids[has_loc][loc_dt[["loc_idx"]]]
    data.table::set(loc_dt, j = "loc_idx", value = NULL)

    act_vec <- derive_json_activity(loc_dt, public_only = public_only)

    arr_wtt <- if ("arrival" %in% names(loc_dt)) loc_dt[["arrival"]] else rep(NA_character_, nrow(loc_dt))
    dep_wtt <- if ("departure" %in% names(loc_dt)) loc_dt[["departure"]] else rep(NA_character_, nrow(loc_dt))
    pass_t <- if ("pass" %in% names(loc_dt)) loc_dt[["pass"]] else rep(NA_character_, nrow(loc_dt))
    arr_pub <- if ("public_arrival" %in% names(loc_dt)) loc_dt[["public_arrival"]] else rep(NA_character_, nrow(loc_dt))
    dep_pub <- if ("public_departure" %in% names(loc_dt)) loc_dt[["public_departure"]] else rep(NA_character_, nrow(loc_dt))

    if (working_timetable) {
      arr_raw <- data.table::fifelse(!is.na(arr_wtt) & nzchar(trimws(arr_wtt)), arr_wtt, pass_t)
      dep_raw <- data.table::fifelse(!is.na(dep_wtt) & nzchar(trimws(dep_wtt)), dep_wtt, pass_t)
    } else {
      arr_fallback <- data.table::fifelse(!is.na(arr_wtt) & nzchar(trimws(arr_wtt)), arr_wtt, pass_t)
      dep_fallback <- data.table::fifelse(!is.na(dep_wtt) & nzchar(trimws(dep_wtt)), dep_wtt, pass_t)
      arr_raw <- data.table::fifelse(!is.na(arr_pub) & nzchar(trimws(arr_pub)), arr_pub, arr_fallback)
      dep_raw <- data.table::fifelse(!is.na(dep_pub) & nzchar(trimws(dep_pub)), dep_pub, dep_fallback)
    }

    tiploc_vec <- if ("tiploc_code" %in% names(loc_dt)) {
      as.character(loc_dt[["tiploc_code"]])
    } else {
      rep(NA_character_, nrow(loc_dt))
    }

    stop_dt <- data.table::data.table(
      Location = tiploc_vec,
      Activity = act_vec,
      `Arrival Time` = format_json_cif_time(arr_raw),
      `Departure Time` = format_json_cif_time(dep_raw),
      schedule = as.integer(sched_ids)
    )

    if (public_only) {
      keep_stops <- !is.na(stop_dt[["Activity"]]) & nzchar(stop_dt[["Activity"]])
      stop_dt <- stop_dt[keep_stops, ]
    }
    if (nrow(stop_dt) == 0L) {
      stop_dt <- NULL
    }
  }

  # Flatten schedule_segment scalar attributes using rbindlist in C.
  # Replace length-0 (NULL) fields with NA_character_ so rbindlist emits no warnings.
  segs_meta <- lapply(segs, function(s) {
    if (!is.list(s)) {
      return(list(signalling_id = NA_character_))
    }
    s$schedule_location <- NULL
    nulls <- lengths(s) == 0L
    if (any(nulls)) {
      s[nulls] <- NA_character_
    }
    s
  })
  seg_dt <- data.table::rbindlist(segs_meta, fill = TRUE)
  seg_col <- function(nm) {
    if (nm %in% names(seg_dt)) as.character(seg_dt[[nm]]) else rep(NA_character_, n)
  }

  new_segs <- if ("new_schedule_segment" %in% names(df) && is.list(df$new_schedule_segment)) {
    df$new_schedule_segment
  } else {
    vector("list", n)
  }

  sched_dt <- data.table::data.table(
    `Transaction Type` = map_json_tx_type(col_or_na("transaction_type")),
    `Train UID` = col_or_na("CIF_train_uid"),
    `Date Runs From` = as.Date(substr(col_or_na("schedule_start_date"), 1L, 10L), format = "%Y-%m-%d"),
    `Date Runs To` = as.Date(substr(col_or_na("schedule_end_date"), 1L, 10L), format = "%Y-%m-%d"),
    `Days Run` = col_or_na("schedule_days_runs"),
    `Bank Holiday Running` = col_or_na("CIF_bank_holiday_running"),
    `Train Status` = col_or_na("train_status"),
    `Train Category` = seg_col("CIF_train_category"),
    `Train Identity` = seg_col("signalling_id"),
    Headcode = seg_col("CIF_headcode"),
    `Course Indicator` = seg_col("CIF_course_indicator"),
    `Profit Centre Code/ Train Service Code` = seg_col("CIF_train_service_code"),
    `Business Sector` = seg_col("CIF_business_sector"),
    `Power Type` = seg_col("CIF_power_type"),
    `Timing Load` = seg_col("CIF_timing_load"),
    Speed = suppressWarnings(as.integer(seg_col("CIF_speed"))),
    `Operating Chars` = seg_col("CIF_operating_characteristics"),
    `Train Class` = seg_col("CIF_train_class"),
    Sleepers = seg_col("CIF_sleepers"),
    Reservations = seg_col("CIF_reservations"),
    `Connect Indicator` = seg_col("CIF_connection_indicator"),
    `Catering Code` = seg_col("CIF_catering_code"),
    `Service Branding` = seg_col("CIF_service_branding"),
    `STP indicator` = col_or_na("CIF_stp_indicator"),
    rowID = as.integer(row_ids),
    `Traction Class` = extract_nested_chr(new_segs, "traction_class"),
    `UIC Code` = extract_nested_chr(new_segs, "uic_code"),
    `ATOC Code` = col_or_na("atoc_code"),
    `Applicable Timetable Code` = col_or_na("applicable_timetable"),
    `Retail Train ID` = extract_nested_chr(new_segs, "retail_train_id"),
    Source = extract_nested_chr(new_segs, "source")
  )
  sched_dt <- strip_whitespace(sched_dt)

  list(schedule = sched_dt, stop_times = stop_dt)
}

# Import Network Rail JSON timetable feeds (NDJSON or JSON array) into the
# same list structure returned by CIF importMCA().
importMCA_json <- function(raw,
                           silent = TRUE,
                           ncores = 1,
                           full_import = FALSE,
                           working_timetable = FALSE,
                           public_only = TRUE) {
  if (!silent) {
    message(paste0(Sys.time(), " importing Network Rail JSON timetable"))
  }

  sched_idx <- which(grepl('^\\s*\\{\\s*"JsonScheduleV1"\\s*:', raw))
  tiploc_idx <- which(grepl('^\\s*\\{\\s*"TiplocV1"\\s*:', raw))
  assoc_idx <- which(grepl('^\\s*\\{\\s*"JsonAssociationV1"\\s*:', raw))

  sched_chunks <- list()
  stop_chunks <- list()

  if (length(sched_idx) > 0L) {
    chunk_size <- 50000L
    n_chunks <- ceiling(length(sched_idx) / chunk_size)
    sched_chunks <- vector("list", n_chunks)
    stop_chunks <- vector("list", n_chunks)

    for (c_idx in seq_len(n_chunks)) {
      i1 <- (c_idx - 1L) * chunk_size + 1L
      i2 <- min(c_idx * chunk_size, length(sched_idx))
      idx <- sched_idx[i1:i2]
      inner <- unwrap_json_records(raw[idx], "JsonScheduleV1")
      df <- RcppSimdJson::fparse(
        paste0("[", paste(inner, collapse = ","), "]"),
        max_simplify_lvl = "data_frame"
      )
      parsed <- parse_json_schedule_chunk(
        df = df,
        row_ids = idx,
        working_timetable = working_timetable,
        public_only = public_only
      )
      sched_chunks[[c_idx]] <- parsed$schedule
      stop_chunks[[c_idx]] <- parsed$stop_times
    }
  } else {
    # Fallback: direct JsonScheduleV1 objects (NDJSON without wrapper or JSON array)
    parsed_all <- try(
      RcppSimdJson::fparse(paste(raw, collapse = "\n"), max_simplify_lvl = "data_frame"),
      silent = TRUE
    )
    if (inherits(parsed_all, "try-error")) {
      # Try NDJSON of direct schedule objects
      direct_idx <- which(grepl('^\\s*\\{', raw) & grepl('"CIF_train_uid"', raw, fixed = TRUE))
      if (length(direct_idx) == 0L) {
        stop("Unrecognized JSON timetable structure: no JsonScheduleV1 records found.")
      }
      df <- RcppSimdJson::fparse(
        paste0("[", paste(raw[direct_idx], collapse = ","), "]"),
        max_simplify_lvl = "data_frame"
      )
      parsed <- parse_json_schedule_chunk(df, direct_idx, working_timetable, public_only)
      sched_chunks <- list(parsed$schedule)
      stop_chunks <- list(parsed$stop_times)
    } else if (is.data.frame(parsed_all) && "JsonScheduleV1" %in% names(parsed_all)) {
      # Array of wrapped {"JsonScheduleV1": ...} objects
      inner_list <- parsed_all$JsonScheduleV1
      inner_df <- data.table::rbindlist(lapply(inner_list, function(x) {
        x$schedule_segment <- list(x$schedule_segment)
        x$new_schedule_segment <- list(x$new_schedule_segment)
        x
      }), fill = TRUE)
      parsed <- parse_json_schedule_chunk(
        as.data.frame(inner_df), seq_len(nrow(inner_df)), working_timetable, public_only
      )
      sched_chunks <- list(parsed$schedule)
      stop_chunks <- list(parsed$stop_times)
    } else if (is.data.frame(parsed_all) && "CIF_train_uid" %in% names(parsed_all)) {
      parsed <- parse_json_schedule_chunk(
        parsed_all, seq_len(nrow(parsed_all)), working_timetable, public_only
      )
      sched_chunks <- list(parsed$schedule)
      stop_chunks <- list(parsed$stop_times)
    } else if (is.list(parsed_all) && "JsonScheduleV1" %in% names(parsed_all)) {
      df <- as.data.frame(t(as.matrix(parsed_all$JsonScheduleV1)))
      if (is.list(parsed_all$JsonScheduleV1) && "CIF_train_uid" %in% names(parsed_all$JsonScheduleV1)) {
        s <- parsed_all$JsonScheduleV1
        s$schedule_segment <- list(s$schedule_segment)
        s$new_schedule_segment <- list(s$new_schedule_segment)
        df <- as.data.frame(data.table::rbindlist(list(s), fill = TRUE))
        parsed <- parse_json_schedule_chunk(df, 1L, working_timetable, public_only)
        sched_chunks <- list(parsed$schedule)
        stop_chunks <- list(parsed$stop_times)
      }
    } else {
      stop("Unrecognized JSON timetable structure: no JsonScheduleV1 records found.")
    }
  }

  sched_chunks <- Filter(Negate(is.null), sched_chunks)
  stop_chunks <- Filter(Negate(is.null), stop_chunks)

  if (length(sched_chunks) == 0L) {
    stop("No schedule records found in JSON timetable input.")
  }

  schedule <- data.table::rbindlist(sched_chunks, use.names = TRUE, fill = TRUE)
  schedule$`Transaction Type` <- as.factor(schedule$`Transaction Type`)
  schedule$`Train Status` <- as.factor(schedule$`Train Status`)
  schedule$`Train Category` <- as.factor(schedule$`Train Category`)
  schedule$`Power Type` <- as.factor(schedule$`Power Type`)
  schedule$`STP indicator` <- as.factor(schedule$`STP indicator`)

  if (length(stop_chunks) > 0L) {
    stop_times <- data.table::rbindlist(stop_chunks, use.names = TRUE, fill = TRUE)
    stop_times <- strip_whitespace(stop_times)
    data.table::set(stop_times, j = "rowID", value = seq_len(nrow(stop_times)))
    data.table::set(stop_times, j = "stop_sequence", value = sequence(rle(stop_times[["schedule"]])$lengths))
    stop_times <- stop_times[, c("rowID", "Location", "Activity", "Arrival Time",
                                 "Departure Time", "schedule", "stop_sequence")]
  } else {
    stop_times <- data.table::data.table(
      rowID = integer(0), Location = character(0), Activity = character(0),
      `Arrival Time` = character(0), `Departure Time` = character(0),
      schedule = integer(0), stop_sequence = integer(0)
    )
  }

  if (public_only) {
    filtered <- filter_public_schedules(schedule, stop_times)
    schedule <- filtered$schedule
    stop_times <- filtered$stop_times
  }

  if (full_import) {
    tiplocs_res <- parse_json_tiplocs(raw, tiploc_idx)
    AA <- parse_json_associations(raw, assoc_idx)
    CR <- empty_cr_table()
    return(list(
      stop_times = stop_times,
      schedule = schedule,
      TI = tiplocs_res$TI,
      TA = tiplocs_res$TA,
      TD = tiplocs_res$TD,
      AA = AA,
      CR = CR
    ))
  }

  list(stop_times = stop_times, schedule = schedule)
}
