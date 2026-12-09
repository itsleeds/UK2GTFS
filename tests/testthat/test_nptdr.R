
context("Get the example nptdr files")
file_path <- file.path(tempdir(), "uk2gtfs_tests")
data_path <- file.path(tempdir(), "uk2gtfs_data")
dir.create(file_path, showWarnings = FALSE, recursive = TRUE)
dir.create(data_path, showWarnings = FALSE, recursive = TRUE)

nptdr_test_cache_setup <- function() {
  old_dir <- Sys.getenv("UK2GTFS_DATA_DIR", unset = NA)
  test_cache <- file.path(tempdir(), "uk2gtfs_test_cache")
  dir.create(test_cache, showWarnings = FALSE, recursive = TRUE)
  Sys.setenv(UK2GTFS_DATA_DIR = test_cache)
  old_dir
}

nptdr_test_cache_restore <- function(old_dir) {
  if (is.na(old_dir)) {
    Sys.unsetenv("UK2GTFS_DATA_DIR")
  } else {
    Sys.setenv(UK2GTFS_DATA_DIR = old_dir)
  }
}

test_that("test nptdr data is there", {
  skip_on_cran()
  skip_if_offline()
  expect_true(dl_example_file(data_path, "nptdr"))
  expect_true(file.exists(file.path(data_path, "nptdr.zip")))
})

context("Test the main nptdr function")

test_that("test nptdr2gtfs singlecore", {
  skip_on_cran()
  skip_if_offline()
  skip_if(!file.exists(file.path(data_path, "nptdr.zip")), "NPTDR example download unavailable")

  old_dir <- nptdr_test_cache_setup()
  on.exit(nptdr_test_cache_restore(old_dir), add = TRUE)

  naptan <- get_naptan()
  skip_if(is.null(naptan), "NaPTAN download unavailable")

  gtfs <- nptdr2gtfs(path = file.path(data_path,"nptdr.zip"),
                    silent = FALSE,
                    naptan = naptan)

  expect_true(class(gtfs) == "list")

  stops_sf <- gtfs_stops_sf(gtfs)
  routes_sf <- gtfs_routes_sf(gtfs)

  zones <- sf::st_as_sf(data.frame(id = 1:2,
                                   x = c(-2.59330, -2.61088),
                                   y = c(51.46374, 51.44483)
                                   ),
                        coords = c("x","y"), crs = 4326)
  zones <- sf::st_buffer(zones, 500)

  gtfs$calendar$start_date = lubridate::ymd(gtfs$calendar$start_date)
  gtfs$calendar$end_date = lubridate::ymd(gtfs$calendar$end_date)

  gtfs$stop_times$departure_time = lubridate::hms(gtfs$stop_times$departure_time)
  gtfs$stop_times$arrival_time = lubridate::hms(gtfs$stop_times$arrival_time)

  zones_stats = gtfs_trips_per_zone(gtfs, zones,
                                    startdate = lubridate::ymd("2003-01-01"),
                                    enddate = lubridate::ymd("2003-02-01"))

  expect_true(inherits(zones_stats,"data.frame"))

})




unlink(file_path, recursive = TRUE)
