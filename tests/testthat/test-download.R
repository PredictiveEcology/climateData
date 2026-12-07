## The archives are public objects in a bucket: getClimateURLs() gives each zip's URL (the
## index's base_url and key) and MD5, and .fetchArchive() downloads it and checks it against that
## MD5 (R/download.R).

test_that("getClimateURLs gives one row per zip", {
  skip_if_not_installed("withr")
  f <- local_test_index()
  testthat::local_mocked_bindings(ClimateNA_tiles_sqlite = function() f)
  u <- getClimateURLs("historical", tile = 39, years = 2011:2020, msy = "MSY")
  expect_named(u, "39")
  expect_named(u[["39"]], c("url", "md5"))
  expect_identical(nrow(u[["39"]]), 1L)
  expect_identical(u[["39"]]$url, paste0("https://h/c:b/", testIndexKeys[["r1"]]))
  expect_identical(u[["39"]]$md5, testIndexMd5[["r1"]])
})

test_that("getClimateURLs uses the stored key, whatever release it is under", {
  skip_if_not_installed("withr")
  f <- local_test_index()
  testthat::local_mocked_bindings(ClimateNA_tiles_sqlite = function() f)
  u <- getClimateURLs("historical", tile = 39, years = 2011:2021, msy = "MSY")[["39"]]
  expect_identical(nrow(u), 2L)
  r0 <- u[u$url == "https://h/c:b/climateData/r0/historical/MSY/39_MSY_2021.zip", ]
  expect_identical(r0$md5, testIndexMd5[["r0"]])
})

test_that("an index without a base URL stops naming the file", {
  skip_if_not_installed("withr")
  ## a release table as written before climateData 2.3.0, and no release table at all
  old <- file.path(withr::local_tempdir(), "old.sqlite")
  db <- sqlite_connect_db(old)
  DBI::dbExecute(
    db,
    "CREATE TABLE release (release_id TEXT, climatena_version TEXT, dem_resolution TEXT,
      created REAL)"
  )
  DBI::dbDisconnect(db)
  none <- file.path(withr::local_tempdir(), "none.sqlite")
  DBI::dbDisconnect(sqlite_connect_db(none))
  for (f in c(old, none)) {
    expect_error(.indexBaseUrl(f), "Drive index.*2[.]3[.]0")
    expect_error(.indexBaseUrl(f), f, fixed = TRUE)
  }
})

## makeClimateDEM()'s DEMdestinationPath, like prepInputs() before it, need not exist yet
test_that("a download creates its folder", {
  skip_if_not_installed("withr")
  d <- file.path(withr::local_tempdir(), "not", "yet")
  url <- "https://h/c:b/climateData/dem/gtopo30Canada.zip"
  full <- withr::local_tempfile()
  writeLines("zip", full)
  testthat::local_mocked_bindings(.downloadArchive = function(url, destfile) {
    file.copy(full, destfile, overwrite = TRUE)
    invisible(destfile)
  })
  p <- .fetchArchive(url, unname(tools::md5sum(full)), d)
  expect_identical(p, file.path(d, basename(url)))
  expect_true(file.exists(p))
})

test_that("a local zip with the right MD5 isn't downloaded", {
  skip_if_not_installed("withr")
  d <- withr::local_tempdir()
  url <- "https://h/c:b/climateData/r1/historical/MSY/39_MSY_2011.zip"
  writeLines("zip", file.path(d, basename(url)))
  good <- unname(tools::md5sum(file.path(d, basename(url))))
  calls <- 0L
  testthat::local_mocked_bindings(.downloadArchive = function(url, destfile) {
    calls <<- calls + 1L
    invisible(destfile)
  })
  expect_identical(.fetchArchive(url, good, d), file.path(d, basename(url)))
  expect_identical(calls, 0L)
})

test_that("a local zip with the wrong MD5 is downloaded again", {
  skip_if_not_installed("withr")
  d <- withr::local_tempdir()
  url <- "https://h/c:b/climateData/r1/historical/MSY/39_MSY_2011.zip"
  full <- withr::local_tempfile()
  writeLines(c("the", "whole", "zip"), full)
  good <- unname(tools::md5sum(full))
  p <- file.path(d, basename(url))
  writeLines("the", p) ## a partial download left behind
  calls <- 0L
  testthat::local_mocked_bindings(.downloadArchive = function(url, destfile) {
    calls <<- calls + 1L
    file.copy(full, destfile, overwrite = TRUE)
    invisible(destfile)
  })
  expect_identical(.fetchArchive(url, good, d), p)
  expect_identical(calls, 1L)
  expect_identical(unname(tools::md5sum(p)), good)
})

test_that("a bad download is retried once, then stops with both MD5s", {
  skip_if_not_installed("withr")
  d <- withr::local_tempdir()
  url <- "https://h/c:b/climateData/r1/historical/MSY/39_MSY_2011.zip"
  good <- strrep("a", 32)
  badFile <- withr::local_tempfile()
  writeLines("corrupt", badFile)
  bad <- unname(tools::md5sum(badFile))
  calls <- 0L
  testthat::local_mocked_bindings(.downloadArchive = function(url, destfile) {
    calls <<- calls + 1L
    file.copy(badFile, destfile, overwrite = TRUE)
    invisible(destfile)
  })
  expect_error(.fetchArchive(url, good, d), paste0(good, ".*", bad))
  expect_identical(calls, 2L)
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), character(0))
})

## a rename that fails (a folder in the way, or a file lock on Windows) must not return a path
## that holds no zip
test_that("a download that can't be moved into place stops, naming the file", {
  skip_if_not_installed("withr")
  d <- withr::local_tempdir()
  url <- "https://h/c:b/climateData/r1/historical/MSY/39_MSY_2011.zip"
  dir.create(file.path(d, basename(url), "x"), recursive = TRUE)
  full <- withr::local_tempfile()
  writeLines("zip", full)
  testthat::local_mocked_bindings(.downloadArchive = function(url, destfile) {
    file.copy(full, destfile, overwrite = TRUE)
    invisible(destfile)
  })
  expect_error(
    suppressWarnings(.fetchArchive(url, unname(tools::md5sum(full)), d)),
    "39_MSY_2011[.]zip"
  )
})

## a session killed mid-download (on.exit never runs) leaves its .part file behind; the next fetch
## of that archive removes those unmodified for a day, never a download still running elsewhere
test_that("a fetch removes this archive's day-old partial downloads", {
  skip_if_not_installed("withr")
  d <- withr::local_tempdir()
  url <- "https://h/c:b/climateData/r1/historical/MSY/39_MSY_2011.zip"
  old <- file.path(d, "39_MSY_2011.zip.abc.part")
  new <- file.path(d, "39_MSY_2011.zip.def.part")
  other <- file.path(d, "39_MSY_2012.zip.ghi.part")
  file.create(c(old, new, other))
  Sys.setFileTime(c(old, other), Sys.time() - 2 * 86400)
  full <- withr::local_tempfile()
  writeLines("zip", full)
  testthat::local_mocked_bindings(.downloadArchive = function(url, destfile) {
    file.copy(full, destfile, overwrite = TRUE)
    invisible(destfile)
  })
  .fetchArchive(url, unname(tools::md5sum(full)), d)
  expect_false(file.exists(old))
  expect_true(file.exists(new))
  expect_true(file.exists(other))
})

## an index whose tile rows refer to an archive its archives table lacks is broken: say which
## rows, rather than fail later on an NA key or MD5
test_that("getClimateURLs stops naming the rows with no archive", {
  skip_if_not_installed("withr")
  f <- local_test_index()
  db <- sqlite_connect_db(f)
  DBI::dbExecute(db, "DELETE FROM archives WHERE key = ?", params = list(testIndexKeys[["r0"]]))
  DBI::dbDisconnect(db)
  testthat::local_mocked_bindings(ClimateNA_tiles_sqlite = function(...) f)
  expect_error(
    getClimateURLs("historical", tile = 39, years = 2011:2021, msy = "MSY"),
    "archives.*tile 39 2021 MSY"
  )
})

test_that("getClimateTiles extracts nothing when the download stays bad", {
  skip_if_not_installed("withr")
  withr::local_options(reproducible.useCache = FALSE)
  src <- withr::local_tempdir()
  dir.create(file.path(src, "2011"))
  writeLines("1", file.path(src, "2011", "MAT.asc"))
  fixture <- file.path(withr::local_tempdir(), "39_MSY_2011.zip")
  withr::with_dir(src, utils::zip(fixture, file.path("2011", "MAT.asc"), flags = "-q"))
  testthat::local_mocked_bindings(.downloadArchive = function(url, destfile) {
    writeLines("corrupt", destfile)
    invisible(destfile)
  })
  urls <- list(
    "39" = data.frame(
      url = paste0("https://h/c:b/", testIndexKeys[["r1"]]),
      md5 = unname(tools::md5sum(fixture))
    )
  )
  d <- withr::local_tempdir()
  expect_error(getClimateTiles(39, urls, d, needVars = "historical_MAT"), "doesn't match")
  expect_identical(list.files(d, recursive = TRUE, all.files = TRUE), character(0))
})

test_that("getClimateTiles extracts only the requested variables", {
  skip_if_not_installed("withr")
  withr::local_options(reproducible.useCache = FALSE)
  src <- withr::local_tempdir()
  dir.create(file.path(src, "2011"))
  for (v in c("MAT.asc", "PPT01.asc")) {
    writeLines("1", file.path(src, "2011", v))
  }
  fixture <- file.path(withr::local_tempdir(), "39_MSY_2011.zip")
  withr::with_dir(
    src,
    utils::zip(fixture, file.path("2011", c("MAT.asc", "PPT01.asc")), flags = "-q")
  )
  testthat::local_mocked_bindings(.downloadArchive = function(url, destfile) {
    file.copy(fixture, destfile, overwrite = TRUE)
    invisible(destfile)
  })
  urls <- list(
    "39" = data.frame(
      url = paste0("https://h/c:b/", testIndexKeys[["r1"]]),
      md5 = unname(tools::md5sum(fixture))
    )
  )
  d <- withr::local_tempdir()
  getClimateTiles(39, urls, d, needVars = "historical_MAT")
  expect_true(file.exists(file.path(d, "39", "2011", "MAT.asc")))
  expect_false(file.exists(file.path(d, "39", "2011", "PPT01.asc")))
})

test_that("one zip downloads from the bucket and matches the shipped index, at each resolution", {
  skip_on_cran()
  skip_if_not_installed("withr")
  skip_if_offline("object-arbutus.alliancecan.ca")
  for (res in c("1arcmin", "3arcmin")) {
    f <- ClimateNA_tiles_sqlite(res)
    db <- sqlite_connect_db(f, readonly = TRUE)
    row <- DBI::dbGetQuery(
      db,
      "SELECT key, md5 FROM archives WHERE type = 'historical_normals' ORDER BY size LIMIT 1"
    )
    DBI::dbDisconnect(db)
    p <- .fetchArchive(paste0(.indexBaseUrl(f), "/", row$key), row$md5, withr::local_tempdir())
    expect_identical(unname(tools::md5sum(p)), row$md5)
  }
})

## a DNS or connection failure (curl error, no HTTP status) is retried, not only HTTP errors
test_that("archive downloads retry network failures", {
  p <- .archiveRequest("https://h/c:b/climateData/r1/historical/MSY/39_MSY_2011.zip")$policies
  expect_true(p$retry_on_failure)
  expect_identical(p$retry_max_tries, 3)
})
