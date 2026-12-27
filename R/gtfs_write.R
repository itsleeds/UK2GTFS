#' Write GTFS
#'
#' Takes a list of data frames representing the GTFS format and saves them as GTFS
#' Zip file.
#'
#' @param gtfs named list of data.frames
#' @param folder folder to save the gtfs file to
#' @param name the name of the zip file without the .zip extension, default "gtfs"
#' @param stripComma logical, should commas be stripped from text, default = FALSE
#' @param stripTab logical, should tabs be stripped from text, default = FALSE
#' @param stripNewline logical, should newlines be stripped from text, default = FALSE
#' @param quote logical, should strings be quoted, default = TRUE, passed to data.table::fwrite
#' @return Invisibly returns NULL, called for the side effect of writing a zip file
#' @export
#'
gtfs_write <- function(gtfs,
                       folder = getwd(),
                       name = "gtfs",
                       stripComma = FALSE,
                       stripTab = FALSE,
                       stripNewline = FALSE,
                       quote = TRUE) {

  if (stripComma) {
    for (i in seq_len(length(gtfs))) {
      if (!is.null(gtfs[[i]])) {
        gtfs[[i]] <- stripCommas(gtfs[[i]])
      }
    }
  }

  if (stripTab) {
    for (i in seq_len(length(gtfs))) {
      if (!is.null(gtfs[[i]])) {
        gtfs[[i]] <- stripTabs(gtfs[[i]], stripNewline)
      }
    }
  }
 

  tmp_gtfs <- tempfile("gtfs_temp_")
  dir.create(tmp_gtfs, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(tmp_gtfs, recursive = TRUE), add = TRUE)

  for ( tableName in names(gtfs) )
  {
    table <- gtfs[[tableName]]
    if (is.null(table) || nrow(table) == 0) {
      next
    }

    # formatAttributesToGtfsSchema() uses data.table syntax, so plain
    # data.frames (e.g. tables manipulated with base R after gtfs_read)
    # must be converted first; copy existing data.tables so formatting
    # does not mutate the caller's tables in place.
    table <- if (data.table::is.data.table(table)) {
      data.table::copy(table)
    } else {
      data.table::as.data.table(table)
    }

    table <- formatAttributesToGtfsSchema( table )
    data.table::fwrite(table, file.path(tmp_gtfs, paste0(tableName, ".txt")), row.names = FALSE, quote = quote)
  }

  # Build the archive under a temporary name and move it into place, so the
  # destination is either the previous complete file or the new complete file
  # and never a half-written one. zip::zipr() writes in place, so a run killed
  # during the write used to leave a truncated archive where the next run
  # expects a readable feed. The temporary sits in the destination folder, not
  # tempdir(), because file.rename() cannot be relied on across filesystems.
  dest <- paste0(folder, "/", name, ".zip")
  part <- paste0(dest, ".part", Sys.getpid())
  unlink(part)
  on.exit(unlink(part), add = TRUE)

  zip::zipr(part, list.files(tmp_gtfs, full.names = TRUE), recurse = FALSE)

  # file.rename() does not overwrite an existing file on Windows, so clear the
  # destination first
  if (file.exists(dest) && unlink(dest) != 0) {
    stop("Could not replace the existing GTFS file: ", dest)
  }
  if (!file.rename(part, dest)) {
    stop("Could not move the new GTFS file into place: ", dest)
  }
}


#' Strip Commas
#'
#' Remove commas from data frame
#'
#' @param df data frame
#' @noRd
#'
stripCommas <- function(df) {
  df[] <- lapply(df, function(x) {
    if (inherits(x, "character")) {
      if(!all(validUTF8(x))){
        Encoding(x) <- "latin1"
        x <- enc2utf8(x)
      }
      x <- gsub(",", " ", x, fixed = TRUE)
    }
    return(x)
  })
  return(df)
}

#' Strip tabs
#'
#' Remove tabs from data frame
#'
#' @param df data frame
#' @param stripNewline logical
#' @noRd
#'
stripTabs <- function(df, stripNewline) {
  df[] <- lapply(df, function(x) {
    if (inherits(x, "character")) {
      if(!all(validUTF8(x))){
        Encoding(x) <- "latin1"
        x <- enc2utf8(x)
      }
      if(stripNewline){
        x <- gsub("[\r\n]", " ", x, fixed = FALSE)
      }
      x <- gsub("\t", " ", x, fixed = TRUE)
    }
    return(x)
  })
  return(df)
}


#' Convert Period to GTFS timestamps
#' When writing a 400mb (zipped) file, we spend nearly 4 minutes in this fn(), about 10x longer than writing the files to the filesystem.
#' profiler reports this being mostly nchar(), so we optimise down to one sprintf which reduces the time to 1 minute
#' .format() is about 7x slower than sprintf() in this situation. Performance may be different on a data.table
#'
#' @param x periods
#' @noRd
#'
period2gtfs <- function(x) {

  # Check for days
  dys <- lubridate::day(x)
  if(sum(dys, na.rm = TRUE) > 0){
    stop("Days detected in period objects, incorectly formatted period object")
  }

  # unknown times must be written as an empty field, not "NA:NA:NA"
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x)
  out[ok] <- sprintf("%02d:%02d:%02d", lubridate::hour(x[ok]), lubridate::minute(x[ok]), lubridate::second(x[ok]))
  return(out)
}


formatAttributesToGtfsSchema <- function(dt)
{

  {
    periodColumnsToFormat <- names(dt)[ sapply(dt, function(x){ inherits(x, "Period") }) ]

    if (length(periodColumnsToFormat) > 0)
    {
      dt[, (periodColumnsToFormat) := lapply(.SD, period2gtfs), .SDcols = periodColumnsToFormat]
    }
  }

  {
    diffTimeColumnsToFormat <- names(dt)[ sapply(dt, function(x){ "difftime" %in% class( x ) }) ]

    if (length(diffTimeColumnsToFormat) > 0)
    {
      dt[, (diffTimeColumnsToFormat) := lapply(.SD, format, format = "%H:%M:%S"), .SDcols = diffTimeColumnsToFormat]
    }
  }

  {
    dateColumnsToFormat <- names(dt)[ sapply(dt, function(x){ inherits(x, "Date") }) ]

    if (length(dateColumnsToFormat) > 0)
    {
      dt[, (dateColumnsToFormat) := lapply(.SD, function(d) {
        out <- rep(NA_integer_, length(d))
        ok <- !is.na(d)
        if (any(ok)) {
          out[ok] <- as.integer(sprintf("%04d%02d%02d",
                                        lubridate::year(d[ok]),
                                        lubridate::month(d[ok]),
                                        lubridate::mday(d[ok])))
        }
        out
      }), .SDcols = dateColumnsToFormat]
      #performance, sprintf runs 6x faster than as.character() (which calls format()), followed by gsub()
      #coercing back to int prevents value being quoted in output file
    }
  }

  {
    factorColumnsToFormat <- names(dt)[ sapply(dt, function(x){ is.factor( x ) }) ]

    if (length(factorColumnsToFormat) > 0)
    {
      dt[, (factorColumnsToFormat) := lapply(.SD, as.character), .SDcols = factorColumnsToFormat]
    }
  }


  {
    logicalColumnsToFormat <- names(dt)[ sapply(dt, function(x){ is.logical( x ) }) ]

    if (length(logicalColumnsToFormat) > 0)
    {
      dt[, (logicalColumnsToFormat) := lapply(.SD, as.integer), .SDcols = logicalColumnsToFormat]
    }
  }

  return (dt)
}








