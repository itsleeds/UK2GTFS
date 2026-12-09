
context("Get the example transXchange files")
file_path <- file.path(tempdir(), "uk2gtfs_tests")
dir.create(file_path, showWarnings = FALSE, recursive = TRUE)
data_path <- file.path(tempdir(), "uk2gtfs_data")
dir.create(data_path, showWarnings = FALSE, recursive = TRUE)

txc_test_cache_setup <- function() {
  old_dir <- Sys.getenv("UK2GTFS_DATA_DIR", unset = NA)
  test_cache <- file.path(tempdir(), "uk2gtfs_test_cache")
  dir.create(test_cache, showWarnings = FALSE, recursive = TRUE)
  Sys.setenv(UK2GTFS_DATA_DIR = test_cache)
  old_dir
}

txc_test_cache_restore <- function(old_dir) {
  if (is.na(old_dir)) {
    Sys.unsetenv("UK2GTFS_DATA_DIR")
  } else {
    Sys.setenv(UK2GTFS_DATA_DIR = old_dir)
  }
}

txc_state <- new.env(parent = emptyenv())

test_that("test transxchange data is there", {
  skip_on_cran()
  skip_if_offline()
  expect_true(dl_example_file(data_path, "transxchange"))
  expect_true(file.exists(file.path(data_path, "transxchange.zip")))
})

test_that("test file downloads", {
  skip_on_cran()
  skip_if_offline()
  old_dir <- txc_test_cache_setup()
  on.exit(txc_test_cache_restore(old_dir), add = TRUE)

  txc_state$cal <- get_bank_holidays()
  txc_state$naptan <- get_naptan()
  skip_if(is.null(txc_state$cal) || is.null(txc_state$naptan),
          "Online bank holiday or NaPTAN download unavailable")
  expect_true("data.frame" %in% class(txc_state$cal))
  expect_true("data.frame" %in% class(txc_state$naptan))
})

test_that("test transxchange2gtfs singlecore", {
  skip_on_cran()
  skip_if_offline()
  skip_if(is.null(txc_state$cal) || is.null(txc_state$naptan) ||
          !file.exists(file.path(data_path, "transxchange.zip")),
          "TransXChange integration inputs unavailable")
  old_dir <- txc_test_cache_setup()
  on.exit(txc_test_cache_restore(old_dir), add = TRUE)

  gtfs <- transxchange2gtfs(path_in = file.path(data_path,"transxchange.zip"),
                            cal = txc_state$cal,
                            naptan = txc_state$naptan,
                            ncores = 1,
                            try_mode = FALSE,
                            force_merge = TRUE,
                            silent = FALSE)
  gtfs_write(gtfs,folder = file_path, name = "txc_gtfs2")
  expect_true(file.exists(file.path(file_path,"txc_gtfs2.zip")))

  # Every route carries the ServiceCode it was converted from, so two files
  # describing one line can be told apart once in the feed
  expect_true(all(grepl("[ServiceCode: ", gtfs$routes$route_desc, fixed = TRUE)))
  codes <- sub("^.*[[]ServiceCode: ", "", gtfs$routes$route_desc)
  codes <- sub("[]].*$", "", codes)
  expect_true(all(nzchar(codes)))
})

# mulicore test failing on windows in GitHub Actions
if(.Platform$OS.type == "unix") {
  test_that("test transxchange2gtfs multicore", {
    skip_on_cran()
    skip_if_offline()
    skip_if(is.null(txc_state$cal) || is.null(txc_state$naptan) ||
            !file.exists(file.path(data_path, "transxchange.zip")),
            "TransXChange integration inputs unavailable")
    old_dir <- txc_test_cache_setup()
    on.exit(txc_test_cache_restore(old_dir), add = TRUE)

    gtfs <- transxchange2gtfs(path_in = file.path(data_path,"transxchange.zip"),
                              cal = txc_state$cal,
                              naptan = txc_state$naptan,
                              ncores = 2,
                              try_mode = FALSE,
                              force_merge = TRUE,
                              silent = FALSE)
    gtfs_write(gtfs,folder = file_path, name = "txc_gtfs")
    expect_true(file.exists(file.path(file_path,"txc_gtfs.zip")))

  })
}

context("Test GTFS manipulation")

test_that("Can read GTFS", {
  skip_on_cran()
  skip_if_offline()
  skip_if(!file.exists(file.path(file_path, "txc_gtfs2.zip")), "GTFS fixture not built")
  txc_state$gtfs <- gtfs_read(file.path(file_path, "txc_gtfs2.zip"))
  expect_true(class(txc_state$gtfs) == "list")
})

test_that("Can clean GTFS", {
  skip_on_cran()
  skip_if_offline()
  skip_if(is.null(txc_state$gtfs), "GTFS fixture not loaded")
  gtfs2 <- gtfs_clean(txc_state$gtfs)
  expect_true(class(gtfs2) == "list")
})

test_that("Can subset GTFS", {
  skip_on_cran()
  skip_if_offline()
  skip_if(is.null(txc_state$gtfs), "GTFS fixture not loaded")
  bounds <- sf::st_polygon(list(rbind(c(-0.148989, 52.123243),
                                  c(-0.148989,52.617931),
                                  c(0.760130, 52.617931),
                                  c(0.760130,52.123243),
                                  c(-0.148989, 52.123243))))
  bounds <- sf::st_as_sfc(list(bounds))
  bounds <- sf::st_as_sf(data.frame(id = 1,
                                    geometry = bounds),
                         crs = 4326)

  gtfs4 <- gtfs_clip(txc_state$gtfs, bounds)
  expect_true(class(gtfs4) == "list")
})


test_that("Can compress GTFS", {
  skip_on_cran()
  skip_if_offline()
  skip_if(is.null(txc_state$gtfs), "GTFS fixture not loaded")
  gtfs5 <- gtfs_compress(txc_state$gtfs)
  expect_true(class(gtfs5) == "list")
  expect_true(as.numeric(object.size(gtfs5)) < as.numeric(object.size(txc_state$gtfs)))
})


test_that("Can split GTFS", {
  skip_on_cran()
  skip_if_offline()
  skip_if(is.null(txc_state$gtfs), "GTFS fixture not loaded")
  gtfs6 <- gtfs_split(txc_state$gtfs)
  expect_true(class(gtfs6) == "list")
  expect_true(length(gtfs6) == 2)
})


# test_that("Can find fast GTFS", {
#   tripids <- gtfs_fast_trips(gtfs, maxspeed = 15)
#   expect_true(length(tripids) > 1)
#   gtfs7 <- gtfs_split_ids(gtfs, tripids)
#   expect_true(class(gtfs7) == "list")
#   expect_true(length(gtfs7) == 2)
# })
