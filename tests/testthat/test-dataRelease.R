## canClimateData caches prepClimateLayers() results; it needs an identifier that changes with
## each data release so a new release isn't served from an old cache.
test_that("climateDataRelease reads the release table", {
  skip_if_not_installed("withr")
  f <- file.path(withr::local_tempdir(), "t.sqlite")
  db <- sqlite_connect_db(f)
  .releaseCreate(db)
  .releaseWrite(
    db,
    data.frame(
      release_id = "cna-v7.70-3arcmin",
      climatena_version = "7.70",
      dem_resolution = "3arcmin",
      base_url = "https://h/c:b",
      created = 1.7e9
    )
  )
  DBI::dbDisconnect(db)
  testthat::local_mocked_bindings(ClimateNA_tiles_sqlite = function() f)
  r <- climateDataRelease()
  expect_identical(r$release_id, "cna-v7.70-3arcmin")
  expect_identical(r$climatena_version, "7.70")
  expect_identical(r$dem_resolution, "3arcmin")
})

## the release table arrived in 2.3.0 (#39); 3.0.0 is the 1 arcmin release
test_that("climateDataRelease reports an index without a release table as pre-2.3.0", {
  skip_if_not_installed("withr")
  f <- file.path(withr::local_tempdir(), "t.sqlite")
  DBI::dbDisconnect(sqlite_connect_db(f))
  testthat::local_mocked_bindings(ClimateNA_tiles_sqlite = function() f)
  expect_identical(climateDataRelease()$release_id, "pre-2.3.0")
})

## canClimateData calls it on every run, in many processes at once: it must read the shipped
## index where it is, read-only (no 40 MB copy), and leave the package folder as it was.
test_that("climateDataRelease reads the shipped index in place, read-only", {
  skip_if_not_installed("withr")
  d <- withr::local_tempdir()
  f <- file.path(d, "ClimateNA_tiles.sqlite")
  file.copy(ClimateNA_tiles_sqlite("3arcmin"), f)
  Sys.chmod(d, "0555")
  withr::defer(Sys.chmod(d, "0755"))

  realConnect <- sqlite_connect_db
  opened <- list()
  testthat::local_mocked_bindings(
    ClimateNA_tiles_sqlite = function() f,
    sqlite_connect_db = function(dbfile, readonly = FALSE) {
      opened[[length(opened) + 1]] <<- list(dbfile = dbfile, readonly = readonly)
      realConnect(dbfile, readonly = readonly)
    }
  )
  expect_identical(climateDataRelease()$release_id, "cna-v7.70-3arcmin")
  expect_identical(opened, list(list(dbfile = f, readonly = TRUE)))
  expect_identical(list.files(d), "ClimateNA_tiles.sqlite")
})

test_that(".releaseWrite keeps a single row", {
  skip_if_not_installed("withr")
  db <- sqlite_connect_db(file.path(withr::local_tempdir(), "t.sqlite"))
  withr::defer(DBI::dbDisconnect(db))
  .releaseCreate(db)
  row <- data.frame(
    release_id = "a",
    climatena_version = "7.70",
    dem_resolution = "3arcmin",
    base_url = "https://h/c:b",
    created = 1
  )
  .releaseWrite(db, row)
  row$release_id <- "b"
  .releaseWrite(db, row)
  expect_identical(DBI::dbGetQuery(db, "SELECT release_id FROM release")$release_id, "b")
})

## an archive's URL is the bucket's base URL plus its key: stored once, so a move of the bucket
## changes one value
test_that(".releaseWrite stores the bucket's base URL", {
  skip_if_not_installed("withr")
  db <- sqlite_connect_db(file.path(withr::local_tempdir(), "t.sqlite"))
  withr::defer(DBI::dbDisconnect(db))
  .releaseCreate(db)
  .releaseWrite(
    db,
    data.frame(
      release_id = "a",
      climatena_version = "7.70",
      dem_resolution = "3arcmin",
      base_url = "https://h/c:b",
      created = 1
    )
  )
  expect_identical(DBI::dbGetQuery(db, "SELECT base_url FROM release")$base_url, "https://h/c:b")
})

## A new release's zips keep the old names. In a srcdir filled from the old index, reproducible
## found 39_Y_2020.zip and its extracted files present, skipped the new download, and the old
## data (MAR, no rsds) were used (checked 2026-11-05).
## downloads, mosaics and outputs of one data release never mix with another's: with both
## resolutions installed, a dstdir used for one must not serve the other's rasters
## a mosaic that wasn't written is named, with the release's output folder it should be in (the
## check called file.exists() on a list, so it failed before it could say which)
test_that("prepClimateLayers names the mosaics it couldn't find", {
  skip_if_not_installed("withr")
  d <- withr::local_tempdir("test_missingMosaics_")
  testthat::local_mocked_bindings(
    getClimateURLs = function(...) character(0),
    getClimateTiles = function(...) NULL,
    .stopIfMissingClimateDirs = function(allDirs) invisible(allDirs),
    buildClimateMosaics = function(...) {
      list(MAT = file.path(list(...)$dstdir, "MAT_historical_2020_t_39.tif"))
    }
  )
  vars <- list(
    MAT = list(
      vars = "historical_MAT",
      fun = quote(calcAsIs),
      .dots = list(historical_years = 2020)
    )
  )
  out <- file.path(d, "out", climateDataRelease()$release_id)
  run <- function() prepClimateLayers(vars, srcdir = d, dstdir = file.path(d, "out"), tile = 39)
  expect_error(run(), "MAT_historical_2020_t_39.tif", fixed = TRUE)
  expect_error(run(), out, fixed = TRUE)
})

test_that("prepClimateLayers downloads and mosaics in a folder named for the data release", {
  skip_if_not_installed("withr")
  for (res in c("1arcmin", "3arcmin")) {
    withr::local_options(climateData.resolution = res)
    d <- withr::local_tempdir("test_releaseSrcdir_")
    got <- character(0)
    testthat::local_mocked_bindings(
      getClimateURLs = function(...) character(0),
      getClimateTiles = function(tile, climateURLs, climatePath, needVars = NULL) {
        got <<- c(got, download = climatePath)
        NULL
      },
      .stopIfMissingClimateDirs = function(allDirs) invisible(allDirs),
      buildClimateMosaics = function(...) {
        got <<- c(got, mosaic = list(...)$srcdir, out = list(...)$dstdir)
        stop("stop after mosaics")
      }
    )
    vars <- list(
      MAT = list(
        vars = "historical_MAT",
        fun = quote(calcAsIs),
        .dots = list(historical_years = 2020)
      )
    )
    expect_error(
      prepClimateLayers(vars, srcdir = d, dstdir = file.path(d, "out"), tile = 39),
      "stop after mosaics"
    )
    id <- climateDataRelease()$release_id
    expect_match(id, res, fixed = TRUE)
    want <- file.path(d, id, "historical")
    expect_identical(unname(got), c(want, want, file.path(d, "out", id)))
  }
})
