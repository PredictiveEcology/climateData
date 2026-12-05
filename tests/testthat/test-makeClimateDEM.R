## makeClimateDEM() starts from a GTOPO30 mosaic of Canada (gtopo30Canada.zip, one GeoTIFF) in the
## bucket, checked against its MD5 (.gtopo30Canada())
test_that("the GTOPO30 mosaic is unzipped from the checked download", {
  skip_if_not_installed("withr")
  src <- withr::local_tempdir()
  r <- terra::rast(nrows = 2, ncols = 2, vals = 1:4)
  terra::writeRaster(r, file.path(src, "gtopo30Canada.tif"))
  fixture <- file.path(withr::local_tempdir(), "gtopo30Canada.zip")
  withr::with_dir(src, utils::zip(fixture, "gtopo30Canada.tif", flags = "-q"))
  testthat::local_mocked_bindings(.downloadArchive = function(url, destfile) {
    file.copy(fixture, destfile, overwrite = TRUE)
    invisible(destfile)
  })
  d <- withr::local_tempdir()
  dem <- .gtopo30Canada(
    d,
    url = "https://h/c:b/climateData/dem/gtopo30Canada.zip",
    md5 = unname(tools::md5sum(fixture))
  )
  expect_s4_class(dem, "SpatRaster")
  expect_identical(as.vector(terra::values(dem)), 1:4)
})

test_that("the GTOPO30 mosaic downloads from the bucket", {
  skip_on_cran()
  skip_on_ci() ## an 89 MB download
  skip_if_not_installed("withr")
  skip_if_offline("object-arbutus.alliancecan.ca")
  d <- withr::local_tempdir()
  dem <- .gtopo30Canada(d)
  expect_s4_class(dem, "SpatRaster")
  expect_identical(
    unname(tools::md5sum(file.path(d, "gtopo30Canada.zip"))),
    "8adc54c83fcca0301a9a2f716237d077"
  )
})

test_that("makeClimateDEM works", {
  skip_on_cran()
  skip_on_ci() ## large downloads
  skip_if_not(identical(tolower(.Platform$OS.type), "windows"))
  skip_if_not_installed("geodata")
  skip_if_not_installed("withr")

  dPath <- withr::local_tempdir("test_makeClimateDEM_")

  canProvs <- geodata::gadm(country = "CAN", level = 1, path = dPath)
  expect_s4_class(canProvs, "SpatVector")

  studyArea <- canProvs[canProvs$NAME_1 == "Alberta", ]

  climateDEM <- makeClimateDEM(
    studyArea,
    DEMdestinationPath = dPath,
    destinationPath = dPath,
    filename2 = "Alberta"
  )
  expect_s4_class(climateDEM, "SpatRaster")

  withr::deferred_run()
})
