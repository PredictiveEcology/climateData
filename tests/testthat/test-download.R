## The archives are public objects in a bucket: getClimateURLs() gives each zip's URL (the
## index's base_url and key) and MD5, and .fetchArchive() downloads it through
## reproducible::preProcess() (R/download.R), which checks it against the server's MD5 ETag.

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


## the tile archives go through preProcess(): the local server stands in for the bucket
test_that(".fetchArchive downloads the zip into destinationPath, once", {
  withr::local_options(reproducible.useCache = FALSE, reproducible.destinationPathShared = NULL)
  zipDir <- local_tile_zip("39_MSY_2011.zip", list("2011/MAT.asc" = "1"))
  server <- local_archive_server(zipDir)
  url <- paste0(server$url, "/39_MSY_2011.zip")
  md5 <- unname(tools::md5sum(file.path(zipDir, "39_MSY_2011.zip")))
  d <- file.path(withr::local_tempdir(), "not", "yet") ## made when missing
  p <- .fetchArchive(url, d, md5)
  expect_identical(normalizePath(p), normalizePath(file.path(d, "39_MSY_2011.zip")))
  expect_identical(
    unname(tools::md5sum(p)),
    unname(tools::md5sum(file.path(zipDir, "39_MSY_2011.zip")))
  )
  expect_false(file.exists(file.path(d, "2011", "MAT.asc"))) ## not extracted
  n <- serverGets(server, "39_MSY_2011.zip")
  expect_gte(n, 1L)
  .fetchArchive(url, d, md5) ## the second call finds the file and its checksum
  expect_identical(serverGets(server, "39_MSY_2011.zip"), n)
})

test_that("a shared destinationPath gives two destinationPaths one download", {
  zipDir <- local_tile_zip("39_MSY_2011.zip", list("2011/MAT.asc" = "1"))
  server <- local_archive_server(zipDir)
  url <- paste0(server$url, "/39_MSY_2011.zip")
  md5 <- unname(tools::md5sum(file.path(zipDir, "39_MSY_2011.zip")))
  withr::local_options(
    reproducible.useCache = FALSE,
    reproducible.destinationPathShared = withr::local_tempdir()
  )
  d1 <- withr::local_tempdir()
  d2 <- withr::local_tempdir()
  p1 <- .fetchArchive(url, d1, md5)
  n <- serverGets(server, "39_MSY_2011.zip")
  expect_gte(n, 1L)
  p2 <- .fetchArchive(url, d2, md5)
  expect_true(file.exists(p2))
  expect_identical(unname(tools::md5sum(p2)), unname(tools::md5sum(p1)))
  expect_identical(serverGets(server, "39_MSY_2011.zip"), n) ## no second download
  expect_identical(
    list.files(getOption("reproducible.destinationPathShared"), pattern = "[.]zip$"),
    "39_MSY_2011.zip"
  )
})

test_that("getClimateTiles downloads through preProcess, once for two climatePaths", {
  withr::local_options(
    reproducible.useCache = FALSE,
    reproducible.destinationPathShared = withr::local_tempdir()
  )
  zipDir <- local_tile_zip("39_MSY_2011.zip", list("2011/MAT.asc" = "1", "2011/PPT01.asc" = "2"))
  server <- local_archive_server(zipDir)
  urls <- list(
    "39" = data.frame(
      url = paste0(server$url, "/39_MSY_2011.zip"),
      md5 = unname(tools::md5sum(file.path(zipDir, "39_MSY_2011.zip")))
    )
  )
  d <- withr::local_tempdir()
  getClimateTiles(39, urls, d, needVars = "historical_MAT")
  expect_true(file.exists(file.path(d, "39", "39_MSY_2011.zip")))
  expect_true(file.exists(file.path(d, "39", "2011", "MAT.asc")))
  expect_false(file.exists(file.path(d, "39", "2011", "PPT01.asc")))
  n <- serverGets(server, "39_MSY_2011.zip")
  expect_gte(n, 1L)
  ## another study area's folder: the shared copy is linked in, not downloaded again
  d2 <- withr::local_tempdir()
  getClimateTiles(39, urls, d2, needVars = "historical_MAT")
  expect_true(file.exists(file.path(d2, "39", "2011", "MAT.asc")))
  expect_identical(serverGets(server, "39_MSY_2011.zip"), n)
})

## the server's ETag is the file's MD5, but the tile index says otherwise: the index decides
test_that("a download that doesn't match the tile index stops, leaving no copy", {
  withr::local_options(reproducible.useCache = FALSE, reproducible.destinationPathShared = NULL)
  zipDir <- local_tile_zip("39_MSY_2011.zip", list("2011/MAT.asc" = "1"))
  server <- local_archive_server(zipDir)
  url <- paste0(server$url, "/39_MSY_2011.zip")
  good <- unname(tools::md5sum(file.path(zipDir, "39_MSY_2011.zip")))
  d <- withr::local_tempdir()
  expect_error(.fetchArchive(url, d, strrep("a", 32)), paste0("doesn't match.*", strrep("a", 32)))
  expect_error(.fetchArchive(url, d, strrep("a", 32)), good)
  expect_false(file.exists(file.path(d, "39_MSY_2011.zip")))
  ## getClimateTiles() stops too, extracting nothing
  urls <- list("39" = data.frame(url = url, md5 = strrep("a", 32)))
  expect_error(getClimateTiles(39, urls, d, needVars = "historical_MAT"), "doesn't match")
  expect_false(file.exists(file.path(d, "39", "2011")))
})

test_that("a stale copy with the wrong MD5 is replaced by a fresh download", {
  withr::local_options(
    reproducible.useCache = FALSE,
    reproducible.destinationPathShared = withr::local_tempdir()
  )
  zipDir <- local_tile_zip("39_MSY_2011.zip", list("2011/MAT.asc" = "1"))
  server <- local_archive_server(zipDir)
  url <- paste0(server$url, "/39_MSY_2011.zip")
  good <- unname(tools::md5sum(file.path(zipDir, "39_MSY_2011.zip")))
  d <- withr::local_tempdir()
  .fetchArchive(url, d, good)
  ## a copy that has since changed (and is vouched for by reproducible's records)
  writeLines("damaged", file.path(d, "39_MSY_2011.zip"))
  p <- .fetchArchive(url, d, good)
  expect_identical(unname(tools::md5sum(p)), good)
})

## a later run reads none of the tiles it already has: the file is unchanged and its .hash vouches
test_that("a second call over a vouched file does not hash it", {
  withr::local_options(reproducible.useCache = FALSE, reproducible.destinationPathShared = NULL)
  zipDir <- local_tile_zip("39_MSY_2011.zip", list("2011/MAT.asc" = "1"))
  server <- local_archive_server(zipDir)
  url <- paste0(server$url, "/39_MSY_2011.zip")
  good <- unname(tools::md5sum(file.path(zipDir, "39_MSY_2011.zip")))
  d <- withr::local_tempdir()
  hashed <- 0L
  realMd5sum <- tools::md5sum
  testthat::local_mocked_bindings(
    md5sum = function(...) {
      hashed <<- hashed + 1L
      realMd5sum(...)
    },
    .package = "tools"
  )
  .fetchArchive(url, d, good)
  expect_gte(hashed, 1L) ## a fresh download is checked against the index
  hashed <- 0L
  p <- .fetchArchive(url, d, good)
  expect_true(file.exists(p))
  expect_identical(hashed, 0L)
})

test_that("a rejected copy is removed from the shared folder only if it is the same file", {
  shared <- withr::local_tempdir()
  withr::local_options(reproducible.destinationPathShared = shared)
  d <- withr::local_tempdir()
  f <- "39_MSY_2011.zip"
  writeLines("bad", file.path(shared, f))
  writeLines("bad", file.path(d, f))
  bad <- unname(tools::md5sum(file.path(d, f)))
  .forgetArchive(f, d, bad)
  expect_false(file.exists(file.path(d, f)))
  expect_false(file.exists(file.path(shared, f)))
  ## another job has since put a good copy in the shared folder
  writeLines("good", file.path(shared, f))
  writeLines("bad", file.path(d, f))
  .forgetArchive(f, d, bad)
  expect_false(file.exists(file.path(d, f)))
  expect_true(file.exists(file.path(shared, f)))
})

## preProcess() holds a lock on a file while it fills the shared folder; so does the removal
test_that("a rejected copy is removed from the shared folder under preProcess()'s lock", {
  skip_if_not_installed("withr")
  skip_if_not_installed("callr")
  skip_if_not_installed("filelock")
  shared <- withr::local_tempdir()
  withr::local_options(reproducible.destinationPathShared = shared)
  d <- withr::local_tempdir()
  f <- "39_MSY_2011.zip"
  writeLines("bad", file.path(shared, f))
  writeLines("bad", file.path(d, f))
  bad <- unname(tools::md5sum(file.path(d, f)))
  flag <- withr::local_tempfile()
  holder <- callr::r_bg(
    function(shared, f, flag) {
      ns <- asNamespace("reproducible")
      ns$.withStashLock(list(dir = ns$.stashLockDir(shared), name = f), {
        file.create(flag)
        Sys.sleep(3)
      })
    },
    list(shared = shared, f = f, flag = flag)
  )
  withr::defer(holder$kill())
  for (i in 1:100) {
    if (file.exists(flag) || !holder$is_alive()) break
    Sys.sleep(0.1)
  }
  skip_if_not(file.exists(flag), "the lock holder did not start")
  elapsed <- system.time(.forgetArchive(f, d, bad))[["elapsed"]]
  expect_gt(elapsed, 1.5) ## it waited for the holder
  expect_false(file.exists(file.path(shared, f)))
})

test_that("one zip downloads from the bucket and matches the shipped index, at each resolution", {
  skip_on_cran()
  skip_if_not_installed("withr")
  skip_if_offline("object-arbutus.alliancecan.ca")
  withr::local_options(reproducible.destinationPathShared = NULL)
  for (res in c("1arcmin", "3arcmin")) {
    f <- ClimateNA_tiles_sqlite(res)
    db <- sqlite_connect_db(f, readonly = TRUE)
    row <- DBI::dbGetQuery(
      db,
      "SELECT key, md5 FROM archives WHERE type = 'historical_normals' ORDER BY size LIMIT 1"
    )
    DBI::dbDisconnect(db)
    p <- .fetchArchive(paste0(.indexBaseUrl(f), "/", row$key), withr::local_tempdir(), row$md5)
    expect_identical(unname(tools::md5sum(p)), row$md5)
  }
})
