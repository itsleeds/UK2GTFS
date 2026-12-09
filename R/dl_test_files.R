#' Download Test Files
#'
#' Download small examples of ATOC CIF and TransXchange files. These are mainly
#' meant for internal testing. But can also be used to check the package is
#' correctly installed.
#'
#' @param path path to folder
#' @param type If "atoc" then downloads ATOC CIF, else TransXchange
#' @return TRUE if the download succeeded, called for the side effect of
#'   downloading an example file
#' @export

dl_example_file <- function(path, type = "atoc"){
  urls <- c(
    atoc = "https://github.com/ITSLeeds/UK2GTFS/releases/download/0.002/atoc.zip",
    transxchange = "https://github.com/ITSLeeds/UK2GTFS/releases/download/0.002/transxchange.zip",
    nptdr = "https://github.com/itsleeds/UK2GTFS/releases/download/0.002/NPTDR-sample.zip"
  )
  files <- c(atoc = "atoc.zip", transxchange = "transxchange.zip", nptdr = "nptdr.zip")
  if (!type %in% names(urls)) {
    stop("Unknown type of data download: ", type)
  }
  dir.create(path, showWarnings = FALSE, recursive = TRUE)
  res <- tryCatch({
    suppressWarnings(
      utils::download.file(url = urls[[type]],
                           destfile = file.path(path, files[[type]]),
                           mode = "wb",
                           quiet = TRUE)
    )
    TRUE
  }, error = function(e) {
    message("Unable to download ", type, " example file: ", conditionMessage(e))
    FALSE
  })
  return(res)
}



