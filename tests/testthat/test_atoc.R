
context("Get the example atoc files")
file_path <- file.path(tempdir(), "uk2gtfs_tests")
data_path <- file.path(tempdir(), "uk2gtfs_data")
dir.create(file_path, showWarnings = FALSE, recursive = TRUE)
dir.create(data_path, showWarnings = FALSE, recursive = TRUE)

atoc_test_cache_setup <- function() {
  old_dir <- Sys.getenv("UK2GTFS_DATA_DIR", unset = NA)
  test_cache <- file.path(tempdir(), "uk2gtfs_test_cache")
  dir.create(test_cache, showWarnings = FALSE, recursive = TRUE)
  Sys.setenv(UK2GTFS_DATA_DIR = test_cache)
  old_dir
}

atoc_test_cache_restore <- function(old_dir) {
  if (is.na(old_dir)) {
    Sys.unsetenv("UK2GTFS_DATA_DIR")
  } else {
    Sys.setenv(UK2GTFS_DATA_DIR = old_dir)
  }
}

test_that("test atoc data is there", {
  skip_on_cran()
  skip_if_offline()
  expect_true(dl_example_file(data_path, "atoc"))
  expect_true(file.exists(file.path(data_path, "atoc.zip")))
})

context("Test the main atoc function")

test_that("test atoc2gtfs singlecore", {
  skip_on_cran()
  skip_if_offline()
  skip_if(!file.exists(file.path(data_path, "atoc.zip")), "ATOC example download unavailable")
  old_dir <- atoc_test_cache_setup()
  on.exit(atoc_test_cache_restore(old_dir), add = TRUE)

  gtfs <- atoc2gtfs(path_in = file.path(data_path,"atoc.zip"),
                    silent = FALSE,
                    ncores = 1)

  expect_true(class(gtfs) == "list")
})


context("Test the main atoc function, with different settings")

test_that("test atoc2gtfs singlecore", {
  skip_on_cran()
  skip_if_offline()
  skip_if(!file.exists(file.path(data_path, "atoc.zip")), "ATOC example download unavailable")
  old_dir <- atoc_test_cache_setup()
  on.exit(atoc_test_cache_restore(old_dir), add = TRUE)

  gtfs <- atoc2gtfs(path_in = file.path(data_path,"atoc.zip"),
                    ncores = 1,
                    locations = "file")
  expect_true(class(gtfs) == "list")
})


context("Test import functions")

# files used
# "example.mca"  "ttisf585.alf" "ttisf585.flf" "ttisf585.msn"

# files ignored
# "ttisf585.ztr" "ttisf585.dat" "ttisf585.set" "ttisf585.tsi"


test_that("test importALF", {
  skip_on_cran()
  skip_if_offline()
  skip_if(!file.exists(file.path(data_path, "atoc.zip")), "ATOC example download unavailable")
  unzip(file.path(data_path, "atoc.zip"), exdir = file_path)
  r1 <- importALF(file.path(file_path,"ttisf585.alf"))
  expect_true(class(r1) == "data.frame")
})

test_that("test importFLF", {
  skip_on_cran()
  skip_if_offline()
  skip_if(!file.exists(file.path(file_path, "ttisf585.flf")), "ATOC example not unzipped")
  r1 <- importFLF(file.path(file_path,"ttisf585.flf"))
  expect_true(class(r1) == "data.frame")
})

test_that("test importMSN", {
  skip_on_cran()
  skip_if_offline()
  skip_if(!file.exists(file.path(file_path, "ttisf585.msn")), "ATOC example not unzipped")
  r1 <- importMSN(file.path(file_path,"ttisf585.msn"))
  expect_true(class(r1) == "list")
})

test_that("test importFLF", {
  skip_on_cran()
  skip_if_offline()
  skip_if(!file.exists(file.path(file_path, "ttisf585.flf")), "ATOC example not unzipped")
  r1 <- importFLF(file.path(file_path,"ttisf585.flf"))
  expect_true(class(r1) == "data.frame")
})


# test_that("test importMCA", {
#   r1 <- importMCA(file.path(file_path,"example.mca"),
#                   full_import = TRUE,
#                   silent = FALSE)
#   expect_true(class(r1) == "list")
# })

unlink(file_path, recursive = TRUE)
