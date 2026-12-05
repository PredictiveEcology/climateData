## The pipeline's target settings (data-raw/pipeline/_targets.R). Needs a checkout with a
## _local.R (gitignored), so it runs only in a pipeline checkout.
test_that("tiles re-lists the DEM folder every run, and the DEM-wide targets stop the run", {
  root <- test_path("..", "..")
  skip_if_not(file.exists(file.path(root, "data-raw", "pipeline", "_local.R")), "no _local.R")
  skip_if_not_installed("targets")
  m <- withr::with_dir(
    root,
    targets::tar_manifest(
      script = "data-raw/pipeline/_targets.R",
      fields = c("name", "cue_mode", "error")
    )
  )
  ## a DEM file added or removed changes neither dem_dir nor the tile subset
  expect_identical(m$cue_mode[m$name == "tiles"], "always")
  ## nothing downstream works without these; under error = "null" a failure would become one
  ## error per branch
  for (n in c("dem_files", "tile_masks", "fill_points")) {
    expect_identical(m$error[m$name == n], "stop", label = n)
  }
})

## the archives go to the bucket; nothing is uploaded to Drive any more
test_that("the pipeline uploads to the bucket, not to Drive", {
  root <- test_path("..", "..")
  skip_if_not(file.exists(file.path(root, "data-raw", "pipeline", "_local.R")), "no _local.R")
  skip_if_not_installed("targets")
  m <- withr::with_dir(
    root,
    targets::tar_manifest(script = "data-raw/pipeline/_targets.R", fields = c("name", "command"))
  )
  expect_contains(m$name, c("bucket", "base_url"))
  expect_false(any(c("release_folders", "drive_parent") %in% m$name))
  expect_match(m$command[m$name == "uploads_historical"], "upload_zips\\(.*bucket.*release_id")
  expect_match(m$command[m$name == "index"], "base_url")
})

## the catalogue is rewritten after the uploads, and its failure lands in that run's report
test_that("the catalogue runs after the uploads and before the report", {
  root <- test_path("..", "..")
  skip_if_not(file.exists(file.path(root, "data-raw", "pipeline", "_local.R")), "no _local.R")
  skip_if_not_installed("targets")
  edges <- withr::with_dir(
    root,
    targets::tar_network(script = "data-raw/pipeline/_targets.R", targets_only = TRUE)$edges
  )
  into <- \(to) edges$from[edges$to == to]
  expect_contains(into("catalogue"), c("index", "uploads_all", "bucket", "catalogue_settings"))
  expect_contains(into("report"), "catalogue")
})
