## What report.csv adds beyond errors and missing zips (data-raw/pipeline/R/index.R): release.yml's
## years, periods, GCMs and SSPs against available(), the package's list of what users can request
## (they were the old scripts' only source; 2.2.3 shipped with a mismatch). Errors are reported
## only for targets the pipeline still has.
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

## a branch the pipeline no longer has (e.g. a tile dropped from the release) keeps its last error
## in the store until tar_prune(): the report lists only branches their pattern still has
test_that("the report leaves out branches the pipeline no longer has", {
  e <- reportEnv()
  meta <- data.frame(
    name = c("batch", "batch_a1", "batch_53", "index"),
    type = c("pattern", "branch", "branch", "stem"),
    error = c(NA, NA, "no DEM tile 53", NA)
  )
  meta$children <- list("batch_a1", NULL, NULL, NULL)
  expect_identical(e$pipeline_current_meta(meta)$name, c("batch", "batch_a1", "index"))
})

## zip_batch() stages only the allowed variables, so a published zip can't hold another file: the
## pipeline has no step that lists each zip again looking for one
test_that("the pipeline has no zip notes step", {
  pipe <- test_path("..", "..", "data-raw", "pipeline")
  skip_if_not(dir.exists(pipe), "data-raw/pipeline not available")
  code <- unlist(lapply(
    c(file.path(pipe, "_targets.R"), dir(file.path(pipe, "R"), full.names = TRUE)),
    readLines
  ))
  expect_false(any(grepl("zip_notes|notes_all", code)))
})
