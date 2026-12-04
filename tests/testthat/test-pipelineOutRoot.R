## Each resolution's release needs its own out_root (data-raw/pipeline/R/out_root.R): the two
## releases' raw outputs have the same names but different DEM tiles, so a run at the other
## resolution would delete and rerun every period, overwriting the first release's outputs.
outRootEnv <- function() {
  f <- test_path("..", "..", "data-raw", "pipeline", "R", "out_root.R")
  skip_if_not(file.exists(f), "data-raw/pipeline not available")
  e <- new.env()
  sys.source(f, envir = e)
  e
}

test_that("a new out_root is stamped with the release's resolution", {
  skip_if_not_installed("withr")
  e <- outRootEnv()
  d <- file.path(withr::local_tempdir(), "out")
  e$pipeline_check_out_root(d, "1arcmin")
  expect_identical(readLines(file.path(d, "dem_resolution")), "1arcmin")
  expect_no_error(e$pipeline_check_out_root(d, "1arcmin"))
})

test_that("an out_root stamped with the other resolution stops the run, naming both", {
  skip_if_not_installed("withr")
  e <- outRootEnv()
  d <- withr::local_tempdir()
  writeLines("1arcmin", file.path(d, "dem_resolution"))
  expect_error(e$pipeline_check_out_root(d, "3arcmin"), "1arcmin.*3arcmin.*own out_root")
  expect_identical(readLines(file.path(d, "dem_resolution")), "1arcmin")
})

## the 1 and 3 arcmin out_roots predate the stamp: their indexes record the resolution
test_that("an out_root without a stamp takes the resolution from its index", {
  skip_if_not_installed("withr")
  e <- outRootEnv()
  d <- withr::local_tempdir()
  db <- DBI::dbConnect(RSQLite::SQLite(), file.path(d, "ClimateNA_tiles.sqlite"))
  DBI::dbExecute(db, "CREATE TABLE release (release_id TEXT, dem_resolution TEXT)")
  DBI::dbExecute(db, "INSERT INTO release VALUES ('cna-v7.70-3arcmin', '3arcmin')")
  DBI::dbDisconnect(db)
  expect_error(e$pipeline_check_out_root(d, "1arcmin"), "3arcmin.*1arcmin")
  expect_false(file.exists(file.path(d, "dem_resolution")))
  e$pipeline_check_out_root(d, "3arcmin")
  expect_identical(readLines(file.path(d, "dem_resolution")), "3arcmin")
})

## the check writes the stamp, so it runs only for tar_make(), not for tar_manifest() and the
## like (which the pipeline tests call)
test_that("_targets.R checks out_root only under tar_make()", {
  f <- test_path("..", "..", "data-raw", "pipeline", "_targets.R")
  skip_if_not(file.exists(f), "data-raw/pipeline not available")
  x <- paste(readLines(f), collapse = "\n")
  expect_match(
    x,
    "if \\(identical\\(targets::tar_call\\(\\), \"tar_make\"\\)\\) \\{\\s*pipeline_check_out_root\\(out_root_path, cfg\\[\\[\"dem_resolution\"\\]\\]\\)"
  )
})
