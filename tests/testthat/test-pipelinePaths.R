## The pipeline passes paths from _local.R to zip, docker and rclone through the shell (system2()),
## unquoted (data-raw/pipeline/R/paths.R): a path with a space or a quote would break those calls
## part-way through a run, so it stops the run before anything starts.
pathsEnv <- function() {
  d <- test_path("..", "..", "data-raw", "pipeline", "R")
  skip_if_not(dir.exists(d), "data-raw/pipeline not available")
  e <- new.env()
  sys.source(file.path(d, "paths.R"), envir = e)
  e
}

test_that("a _local.R path with a space or quote stops the pipeline, naming the setting", {
  e <- pathsEnv()
  expect_error(e$pipeline_check_paths(list(out_root = "/data/my out", dem_dir = "/d")), "out_root")
  expect_error(e$pipeline_check_paths(list(work_dir = "/tmp/it's")), "work_dir")
  expect_no_error(e$pipeline_check_paths(list(out_root = "/data/out", climatena_dir = "/c")))
})

test_that("_targets.R checks the paths in _local.R", {
  f <- test_path("..", "..", "data-raw", "pipeline", "_targets.R")
  skip_if_not(file.exists(f), "data-raw/pipeline not available")
  expect_match(paste(readLines(f), collapse = "\n"), "\npipeline_check_paths\\(local\\)\n")
})
