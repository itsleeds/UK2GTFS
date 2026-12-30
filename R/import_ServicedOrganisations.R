
#' Extract StartDate/EndDate (and optional Description) from WorkingDays or Holidays
#' @param node xml_node for a single ServicedOrganisation
#' @param section character, "WorkingDays" or "Holidays"
#' @param with_description logical, whether to extract Description
#' @noRd
extract_so_ranges <- function(node, section, with_description = FALSE) {
  nodes <- xml2::xml_find_all(node, paste0(".//d1:", section, "/d1:DateRange"))
  if (length(nodes) == 0) {
    secs <- xml2::xml_find_all(node, paste0(".//d1:", section))
    if (length(secs) > 0) {
      has_dates <- xml2::xml_find_num(secs, "count(d1:StartDate | d1:EndDate)") > 0
      nodes <- secs[has_dates]
    }
  }
  if (length(nodes) == 0) {
    return(list(
      start = character(0),
      end = character(0),
      desc = character(0)
    ))
  }

  s <- trimws(xml2::xml_text(xml2::xml_find_first(nodes, "d1:StartDate")))
  e <- trimws(xml2::xml_text(xml2::xml_find_first(nodes, "d1:EndDate")))
  s[!nzchar(s)] <- NA_character_
  e[!nzchar(e)] <- NA_character_
  s <- ifelse(is.na(s), e, s)
  e <- ifelse(is.na(e), s, e)

  keep <- !is.na(s)
  d <- if (with_description) {
    xml2::xml_text(xml2::xml_find_first(nodes, "d1:Description"))[keep]
  } else {
    character(0)
  }

  list(start = s[keep], end = e[keep], desc = d)
}

#' Import ServicedOrganisations
#' Imports ServicedOrganisations
#' @param ServicedOrganisations ServicedOrganisations object
#' @noRd
#'
import_ServicedOrganisations <- function(ServicedOrganisations, full_import = FALSE) {
  # Only WorkingDays and Holidays carry the dates this function extracts. The
  # schema allows plenty of descriptive siblings (PrivateCode, PostalAddress,
  # ServicedOrganisationClassification, NatureOfOrganisation, ...) that are
  # simply not needed, so rather than enumerate them, an unrecognised element
  # is tolerated unless it contains dates - which would mean operating dates
  # were being dropped silently.
  children <- xml2::xml_children(xml2::xml_children(ServicedOrganisations))
  unknown <- children[!xml2::xml_name(children) %in%
                        c("OrganisationCode", "Name", "WorkingDays", "Holidays",
                          "ParentServicedOrganisationRef")]
  if (length(unknown) > 0) {
    dates <- xml2::xml_find_num(
      unknown, "count(.//d1:DateRange | .//d1:StartDate | .//d1:EndDate)")
    if (any(dates > 0)) {
      stop("Unknown Structure in ServicedOrganisations")
    }
  }

  empty_df <- function() {
    df <- data.frame(
      OrganisationCode = character(0),
      WorkingDays.StartDate = as.Date(character(0)),
      WorkingDays.EndDate = as.Date(character(0)),
      Holidays.StartDate = as.Date(character(0)),
      Holidays.EndDate = as.Date(character(0)),
      Holidays.Description = character(0),
      stringsAsFactors = FALSE
    )
    if (full_import) {
      df$Name <- character(0)
    }
    df
  }

  n_orgs <- xml2::xml_length(ServicedOrganisations)
  if (n_orgs == 0) {
    return(empty_df())
  }

  result <- vector("list", n_orgs)
  for (i in seq_len(n_orgs)) {
    sub <- xml2::xml_child(ServicedOrganisations, i)
    OrganisationCode <- trimws(xml2::xml_text(
      xml2::xml_find_first(sub, ".//d1:OrganisationCode")))

    wd <- extract_so_ranges(sub, "WorkingDays", with_description = FALSE)
    hd <- extract_so_ranges(sub, "Holidays", with_description = TRUE)

    rep_lengths_work <- length(wd$start)
    rep_lengths_holiday <- length(hd$start)
    rep_lengths <- max(rep_lengths_work, rep_lengths_holiday)
    if (rep_lengths == 0) {
      result[[i]] <- empty_df()
      next
    }

    pad <- function(x, n) {
      if (length(x) < n) c(x, rep(NA_character_, times = n - length(x))) else x
    }

    res <- data.frame(
      OrganisationCode = rep(OrganisationCode, times = rep_lengths),
      WorkingDays.StartDate = as.Date(pad(wd$start, rep_lengths)),
      WorkingDays.EndDate = as.Date(pad(wd$end, rep_lengths)),
      Holidays.StartDate = as.Date(pad(hd$start, rep_lengths)),
      Holidays.EndDate = as.Date(pad(hd$end, rep_lengths)),
      Holidays.Description = pad(hd$desc, rep_lengths),
      stringsAsFactors = FALSE
    )

    if (full_import) {
      Name <- trimws(xml2::xml_text(xml2::xml_find_first(sub, ".//d1:Name")))
      res$Name <- rep(Name, times = rep_lengths)
    }
    result[[i]] <- res
  }

  result <- result[vapply(result, function(x) nrow(x) > 0, FUN.VALUE = TRUE)]
  if (length(result) == 0) {
    return(empty_df())
  }
  dplyr::bind_rows(result)
}
