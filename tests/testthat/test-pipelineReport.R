## What report.csv adds beyond errors and missing zips (data-raw/pipeline/R/index.R, zips.R):
## - release.yml's years, periods, GCMs and SSPs against available(), the package's list of what
##   users can request (they were the old scripts' only source; 2.2.3 shipped with a mismatch);
## - files in a zip that it should not hold (the old audit reported them; a zip with them is still
##   complete). Small files aren't reported: nearly all are variables close to zero.
reportEnv <- function() {
  pipe <- test_path("..", "..", "data-raw", "pipeline", "R")
  skip_if_not(dir.exists(pipe), "data-raw/pipeline not available")
  e <- new.env()
  for (f in c("index.R", "zips.R")) {
    sys.source(file.path(pipe, f), envir = e)
  }
  e$pipeline_load <- function() invisible(TRUE) ## the tests already have the package
  e
}

test_that("release settings that differ from available() become settings rows", {
  e <- reportEnv()
  skip_if_not_installed("yaml")
  cfg <- yaml::read_yaml(test_path("..", "..", "data-raw", "pipeline", "release.yml"))
  expect_identical(nrow(e$pipeline_settings_vs_available(cfg)), 0L)

  cfg$historical_years[[2]] <- 2024
  cfg$gcms <- list("CanESM5")
  out <- e$pipeline_settings_vs_available(cfg)
  expect_identical(out$kind, rep("settings", 3))
  expect_match(out$message, "historical years", all = FALSE)
  expect_identical(sum(grepl("gcms", out$message)), 2L) ## future and future_normals
})

## zip_notes runs on a worker that may start without the package: every branch of the 1 arcmin
## release's first run failed with "could not find function '.archiveExpected'"
test_that("pipeline_zip_notes loads the package on its worker", {
  e <- reportEnv()
  loaded <- FALSE
  e$pipeline_load <- function() loaded <<- TRUE
  spec <- .batchSpecs("historical", tiles = 39L, years = 2011:2012)[[1]]
  out <- e$pipeline_zip_notes(character(0), spec)
  expect_true(loaded)
  expect_identical(nrow(out), 0L)
})

test_that("unexpected files in a zip become note rows; small files do not", {
  skip_if_not_installed("withr")
  e <- reportEnv()
  spec <- .batchSpecs("historical", tiles = 39L, years = 2011:2012)[[1]]
  folders <- .periodFolder(spec$type, spec$periods, spec$msy, spec$gcm, spec$ssp)
  src <- withr::local_tempdir()
  for (f in folders) {
    dir.create(file.path(src, f))
  }
  writeLines(strrep("1", 100), file.path(src, folders[1], "MAT.asc"))
  writeLines("1", file.path(src, folders[2], "MAT.asc")) ## under half the other's size
  writeLines("x", file.path(src, folders[1], "Thumbs.db"))
  out <- withr::local_tempdir()
  zip <- e$pipeline_zip_path(out, spec, "MSY")
  dir.create(dirname(zip), recursive = TRUE)
  members <- c(file.path(folders, "MAT.asc"), file.path(folders[1], "Thumbs.db"))
  withr::with_dir(src, utils::zip(zip, members, flags = "-q"))

  notes <- e$pipeline_zip_notes(zip, spec)
  expect_identical(notes$kind, "note")
  expect_false(any(grepl("small_file", notes$message))) ## near-zero variables (e.g. Eref04)
  expect_match(notes$message, "extra.*Thumbs[.]db", all = FALSE)
  expect_true(all(startsWith(notes$message, basename(zip))))
})
