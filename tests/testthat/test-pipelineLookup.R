## Adding a GCM or SSP changes specs_all, and with it the previous release's rows the lookup
## holds. The lookup's value must not change with them, or every upload branch reruns (24,518
## for release cna-v7.70-3arcmin). The pipeline code is in data-raw/, which R CMD check omits.
test_that("the previous-release lookup's value doesn't change when scenarios are added", {
  f <- test_path("..", "..", "data-raw", "pipeline", "R", "upload_s3.R")
  skip_if_not(file.exists(f), "data-raw/pipeline not available")
  skip_if_not_installed("withr")
  e <- new.env()
  sys.source(f, envir = e)
  e$pipeline_previous_archives <- function(index, baseUrl) {
    data.frame(zipfile = c("a.zip", "b.zip"), key = c("ka", "kb"), md5 = c("ma", "mb"))
  }
  e$pipeline_zip_relpaths <- function(spec) spec$zips
  out <- withr::local_tempdir()

  one <- e$pipeline_previous_lookup("idx", list(list(zips = "a.zip")), out, "https://h/p:b")
  two <- e$pipeline_previous_lookup(
    "idx",
    list(list(zips = "a.zip"), list(zips = "b.zip")),
    out,
    "https://h/p:b"
  )
  expect_identical(one, two)

  rows <- e$pipeline_previous_rows(two, list(zips = "b.zip"))
  expect_identical(rows$key, "kb")
})

## Reuse needs the earlier release's objects in the same bucket: a Drive index (no base_url) or
## another bucket's index gives nothing to reuse.
test_that("a previous index from another store or bucket gives no reuse", {
  f <- test_path("..", "..", "data-raw", "pipeline", "R", "upload_s3.R")
  skip_if_not(file.exists(f), "data-raw/pipeline not available")
  skip_if_not_installed("withr")
  e <- new.env()
  sys.source(f, envir = e)
  d <- withr::local_tempdir()
  row <- data.frame(
    key = "climateData/r0/a.zip",
    type = "historical",
    zipfile = "a.zip",
    md5 = "ma",
    n_files = 1L,
    size = 1,
    verified = 1
  )
  index <- function(name, baseUrl) {
    p <- file.path(d, name)
    db <- DBI::dbConnect(RSQLite::SQLite(), p)
    .archivesCreate(db)
    .archivesUpsert(db, row)
    .releaseCreate(db)
    .releaseWrite(
      db,
      data.frame(
        release_id = "r0",
        climatena_version = "7.70",
        dem_resolution = "3arcmin",
        base_url = baseUrl,
        created = 1
      )
    )
    DBI::dbDisconnect(db)
    p
  }

  same <- e$pipeline_previous_archives(index("same.sqlite", "https://h/p:b"), "https://h/p:b")
  expect_identical(same$key, "climateData/r0/a.zip")
  other <- e$pipeline_previous_archives(index("other.sqlite", "https://o/x:y"), "https://h/p:b")
  expect_identical(nrow(other), 0L)

  ## a Drive index: archives keyed by gid, a release table without base_url
  drive <- file.path(d, "drive.sqlite")
  db <- DBI::dbConnect(RSQLite::SQLite(), drive)
  DBI::dbExecute(db, "CREATE TABLE archives (gid TEXT, type TEXT, zipfile TEXT, md5 TEXT)")
  DBI::dbExecute(db, "INSERT INTO archives VALUES ('g', 'historical', 'a.zip', 'ma')")
  DBI::dbExecute(db, "CREATE TABLE release (release_id TEXT, created REAL)")
  DBI::dbExecute(db, "INSERT INTO release VALUES ('cna-v7.70-3arcmin', 1)")
  DBI::dbDisconnect(db)
  expect_identical(nrow(e$pipeline_previous_archives(drive, "https://h/p:b")), 0L)

  expect_identical(nrow(e$pipeline_previous_archives(file.path(d, "none.sqlite"), "x")), 0L)
})
