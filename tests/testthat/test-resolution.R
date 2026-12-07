## options(climateData.resolution) picks the data release: "1arcmin" (the default) or "3arcmin".
## Each has its own shipped tile index, inst/extdata/ClimateNA_tiles_<resolution>.sqlite, and both
## use the tiles of tiles.gpkg.
test_that("the default resolution is 1 arcmin", {
  skip_if_not_installed("withr")
  withr::local_options(climateData.resolution = NULL)
  expect_match(ClimateNA_tiles_sqlite(), "ClimateNA_tiles_1arcmin[.]sqlite$")
  expect_identical(climateDataRelease()$release_id, "cna-v7.70-1arcmin")
})

test_that("climateData.resolution = '3arcmin' switches every lookup", {
  skip_if_not_installed("withr")
  withr::local_options(climateData.resolution = "3arcmin")
  expect_match(ClimateNA_tiles_sqlite(), "ClimateNA_tiles_3arcmin[.]sqlite$")
  expect_identical(climateDataRelease()$release_id, "cna-v7.70-3arcmin")
  expect_identical(climateDataRelease()$dem_resolution, "3arcmin")
  expect_match(.indexBaseUrl(), "^https://object-arbutus[.]alliancecan[.]ca/")
  u <- getClimateURLs("historical", tile = 39, years = 2020, msy = "MSY")[["39"]]$url
  expect_match(u, "/climateData/cna-v7[.]70-3arcmin/")
})

## the user-facing lookups all read the index the option names (filledCells() has 608 rows at
## 3 arcmin and 4,928 at 1 arcmin)
test_that("every lookup opens the index the option names", {
  skip_if_not_installed("withr")
  withr::local_options(climateData.resolution = "3arcmin")
  realConnect <- sqlite_connect_db
  opened <- character(0)
  testthat::local_mocked_bindings(sqlite_connect_db = function(dbfile, ...) {
    opened <<- c(opened, dbfile)
    realConnect(dbfile, ...)
  })
  climateDataRelease()
  .indexBaseUrl()
  getClimateURLs("historical", tile = 39, years = 2020, msy = "MSY")
  filledCells(tiles = 39)
  latestHistoricalYear(tile = 39)
  expect_gte(length(opened), 5)
  expect_true(all(grepl("ClimateNA_tiles_3arcmin[.]sqlite$", opened)), label = toString(opened))
})

test_that("an unknown climateData.resolution stops with the valid values", {
  skip_if_not_installed("withr")
  withr::local_options(climateData.resolution = "1 arcmin")
  expect_error(ClimateNA_tiles_sqlite(), "climateData.resolution.*1arcmin.*3arcmin")
})

## a bad value passed as the argument is reported as the argument, not only as the option
test_that("an unknown resolution argument is named as the argument", {
  expect_error(ClimateNA_tiles_sqlite("1arcsec"), "`resolution`", fixed = TRUE)
})

test_that("both shipped indexes' tiles are tiles of tiles.gpkg", {
  ids <- sf::st_read(ClimateNA_tiles_gpkg(), quiet = TRUE)$id
  for (r in c("1arcmin", "3arcmin")) {
    db <- sqlite_connect_db(ClimateNA_tiles_sqlite(r), readonly = TRUE)
    tiles <- DBI::dbGetQuery(db, "SELECT DISTINCT tileid FROM historical")$tileid
    DBI::dbDisconnect(db)
    expect_gt(length(tiles), 0)
    expect_true(all(tiles %in% ids))
  }
})
