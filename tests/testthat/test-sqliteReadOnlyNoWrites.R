## Reading the shipped tile index must not write anything beside it (no -wal/-shm files, no change to the
## database file), also when the folder is read-only (read-only installs, hard-linked or shared libraries).

skip_on_os("windows")

extdataCopy <- function(env = parent.frame()) {
  d <- tempfile("extdata")
  dir.create(d)
  f <- file.path(d, "ClimateNA_tiles.sqlite")
  file.copy(ClimateNA_tiles_sqlite(), f)
  withr::defer({
    Sys.chmod(d, "755")
    unlink(d, recursive = TRUE)
  }, envir = env)
  f
}

dbState <- function(f) {
  list(files = list.files(dirname(f), all.files = TRUE, no.. = TRUE),
       size = file.size(f), mtime = file.mtime(f), md5 = unname(tools::md5sum(f)))
}

lookup <- function() {
  dbdf <- ClimateNA_sql(ClimateNA_tiles_sqlite(), "historical", readonly = TRUE)
  on.exit(DBI::dbDisconnect(dbdf[["db"]]), add = TRUE)
  dplyr::collect(dplyr::arrange(dplyr::filter(dbdf[["df"]], tileid <= 20L), rowid))
}

test_that("the shipped tile index is not in WAL mode", {
  con <- DBI::dbConnect(RSQLite::SQLite(), extdataCopy(), flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con))
  expect_identical(DBI::dbGetQuery(con, "PRAGMA journal_mode")[[1]], "delete")
})

test_that("read-only lookups write nothing beside the database", {
  f <- extdataCopy()
  testthat::local_mocked_bindings(ClimateNA_tiles_sqlite = function() f)
  before <- dbState(f)
  res <- lookup()
  yr <- latestHistoricalYear()
  expect_identical(dbState(f), before)
  expect_gt(nrow(res), 0L)
  expect_true(is.numeric(yr) || is.integer(yr))
})

test_that("read-only lookups work in a read-only folder and give the same rows", {
  f <- extdataCopy()
  testthat::local_mocked_bindings(ClimateNA_tiles_sqlite = function() f)
  expected <- lookup()
  expectedYr <- latestHistoricalYear()
  Sys.chmod(dirname(f), "555")
  skip_if(file.access(dirname(f), 2) == 0, "cannot make a folder read-only here (running as root?)")
  before <- dbState(f)
  expect_identical(lookup(), expected)
  expect_identical(latestHistoricalYear(), expectedYr)
  expect_identical(dbState(f), before)
})
