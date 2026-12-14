#' Get Bank Holiday Calendar
#'
#' Downloads and formats the bank holiday calendar for use with TransXchange
#' data.
#' @param url_ew url (or local file path) to ics file for England and Wales
#' @param url_scot url (or local file path) to ics file for Scotland
#' @return data frame with columns `name`, `date`, `EnglandWales`, and
#'   `Scotland`, or `NULL` if the calendars cannot be downloaded or read
#' @details TransXchange records bank holidays by name (e.g. Christmas Day),
#'   some UK bank holidays move around, so this function downloads the official
#'   bank holiday calendar for both England and Wales and Scotland. Names are
#'   mapped to TransXchange `BankHolidayStructure` names (including Scottish
#'   holidays such as `Jan2ndScotland`, `StAndrewsDay`, and
#'   `AugustBankHolidayScotland`, and displacement `*Holiday` variants when
#'   fixed-date holidays fall on a weekend and are moved to a substitute day).
#'   The official feed only covers a short period of time so this may not be
#'   suitable for converting files from the past / future.
#' @export
#'
get_bank_holidays <- function(url_ew = "https://www.gov.uk/bank-holidays/england-and-wales.ics",
                              url_scot = "https://www.gov.uk/bank-holidays/scotland.ics") {
  tmp_dir <- tempfile("UK2GTFS_cal_")
  dir.create(tmp_dir, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  fetch_ics <- function(src, dest) {
    if (grepl("^https?://", src, ignore.case = TRUE)) {
      req <- httr2::request(src) |>
        httr2::req_timeout(30) |>
        httr2::req_error(is_error = function(resp) FALSE)
      res <- httr2::req_perform(req, path = dest)
      status <- httr2::resp_status(res)
      if (status != 200L || !file.exists(dest)) {
        stop("HTTP status ", status, " for ", src)
      }
    } else {
      local_path <- sub("^file://", "", src)
      if (!file.exists(local_path)) {
        stop("File not found: ", src)
      }
      if (!file.copy(local_path, dest, overwrite = TRUE)) {
        stop("Failed to copy ", src)
      }
    }
    invisible(dest)
  }

  ok <- tryCatch({
    fetch_ics(url_ew, file.path(tmp_dir, "bankholidays_EW.ics"))
    fetch_ics(url_scot, file.path(tmp_dir, "bankholidays_Scot.ics"))
    TRUE
  }, error = function(e) {
    message("Unable to download bank holiday calendars: ", conditionMessage(e))
    FALSE
  })
  if (!isTRUE(ok)) {
    return(NULL)
  }

  read_ics <- function(path, summer_name) {
    raw <- as.data.frame(calendar::ic_read(path))
    if (nrow(raw) == 0) {
      return(data.frame(name = character(0), date = as.Date(character(0)),
                        stringsAsFactors = FALSE))
    }
    date_col <- grep("^DTSTART", names(raw))
    name_col <- grep("^SUMMARY", names(raw))
    if (length(date_col) == 0) date_col <- 2L
    if (length(name_col) == 0) name_col <- 3L
    df <- data.frame(
      name = as.character(raw[[name_col[1]]]),
      date = as.Date(raw[[date_col[1]]]),
      stringsAsFactors = FALSE
    )

    # Normalise apostrophes (the ics file uses curly quotes, which are sometimes
    # mangled by encoding issues)
    df$name <- gsub("\U2019|\U00E2\U20AC\U2122", "'", df$name)

    # Substitute days (flagged either by "(substitute day)" in SUMMARY or by a
    # fixed-date holiday falling off its calendar date) map to TransXchange
    # displacement holidays (e.g. "ChristmasDayHoliday", "Jan2ndScotlandHoliday")
    substitute_day <- grepl("\\(substitute day\\)", df$name)
    df$name <- trimws(gsub("\\(substitute day\\)", "", df$name))

    summer <- df$name == "Summer bank holiday"
    df$name[summer] <- summer_name

    rename <- c(
      "New Year's Day" = "NewYearsDay",
      "2nd January" = "Jan2ndScotland",
      "Good Friday" = "GoodFriday",
      "Easter Monday" = "EasterMonday",
      "Early May bank holiday" = "MayDay",
      "Early May bank holiday (VE day)" = "MayDay",
      "Spring bank holiday" = "SpringBank",
      "St Andrew's Day" = "StAndrewsDay",
      "Christmas Day" = "ChristmasDay",
      "Boxing Day" = "BoxingDay"
    )
    matched <- df$name %in% names(rename)
    df$name[matched] <- rename[df$name[matched]]

    fixed_mmdd <- c(
      NewYearsDay = "01-01",
      Jan2ndScotland = "01-02",
      StAndrewsDay = "11-30",
      ChristmasDay = "12-25",
      BoxingDay = "12-26"
    )
    has_fixed <- df$name %in% names(fixed_mmdd)
    displaced <- rep(FALSE, nrow(df))
    displaced[has_fixed] <- format(df$date[has_fixed], "%m-%d") != fixed_mmdd[df$name[has_fixed]]
    is_sub <- (substitute_day & matched) | displaced
    df$name[is_sub] <- paste0(df$name[is_sub], "Holiday")

    unique(df)
  }

  cal_ew <- read_ics(file.path(tmp_dir, "bankholidays_EW.ics"),
                     summer_name = "LateSummerBankHolidayNotScotland")
  cal_scot <- read_ics(file.path(tmp_dir, "bankholidays_Scot.ics"),
                       summer_name = "AugustBankHolidayScotland")

  cal <- unique(rbind(cal_ew, cal_scot))
  ew_keys <- paste(cal_ew$date, cal_ew$name)
  scot_keys <- paste(cal_scot$date, cal_scot$name)
  cal_keys <- paste(cal$date, cal$name)
  cal$EnglandWales <- cal_keys %in% ew_keys
  cal$Scotland <- cal_keys %in% scot_keys
  cal <- cal[order(cal$date), ]
  rownames(cal) <- NULL

  return(cal)
}
