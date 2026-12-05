## The pipeline's DEM mode (data-raw/pipeline/R/dem.R): with no dem_dir in _local.R, a release
## builds its own DEM tiles from the GTOPO30 mosaic and proves the shipped tile grid; with one, it
## uses that folder as before.
demEnv <- function() {
  f <- test_path("..", "..", "data-raw", "pipeline", "R", "dem.R")
  skip_if_not(dir.exists(dirname(f)), "data-raw/pipeline not available")
  e <- new.env()
  sys.source(f, envir = e)
  e
}

## a boundary as pipeline_canada() stores it (a packed SpatVector in an .rds), and a tile grid file
writeBoundary <- function(dir, x) {
  f <- file.path(dir, "boundary.rds")
  saveRDS(terra::wrap(terra::vect(x)), f)
  f
}
writeGrid <- function(dir, grid) {
  f <- file.path(dir, "tiles.gpkg")
  sf::st_write(grid, f, layer = "tiles", quiet = TRUE, delete_dsn = TRUE)
  f
}
square <- function(x0, y0, x1, y1) {
  sf::st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))
}

## the release's own bucket, not the one the checkout's shipped index names
test_that("the pipeline fetches GTOPO30 from the release's bucket", {
  skip_if_not_installed("withr")
  e <- demEnv()
  sys.source(test_path("..", "..", "data-raw", "pipeline", "R", "upload_s3.R"), envir = e)
  got <- NULL
  e$.gtopo30Canada <- function(destinationPath, url, ...) {
    got <<- url
    invisible(destinationPath)
  }
  bucket <- list(endpoint = "https://e", container = "p:b", prefix = "pre")
  e$pipeline_gtopo30(withr::local_tempdir(), bucket)
  expect_identical(got, "https://e/p:b/pre/dem/gtopo30Canada.zip")
})

test_that("the DEM tiles are built when _local.R names no DEM folder", {
  e <- demEnv()
  expect_true(e$pipeline_dem_mode(list(out_root = "x")))
  expect_false(e$pipeline_dem_mode(list(dem_dir = "/data/dem")))
})

test_that("the tile grid check passes for the grid its rule gives, and stops otherwise", {
  skip_if_not_installed("withr")
  e <- demEnv()
  d <- withr::local_tempdir()
  land <- sf::st_sf(geom = sf::st_sfc(square(0, 0, 10, 10), crs = 4326))
  b <- writeBoundary(d, land)
  good <- writeGrid(withr::local_tempdir(), .tileGrid(land))
  expect_identical(e$pipeline_tile_grid_check(b, good), good)
  moved <- .tileGrid(land)
  sf::st_geometry(moved) <- sf::st_geometry(moved) + c(0.5, 0)
  sf::st_crs(moved) <- 4326
  bad <- writeGrid(withr::local_tempdir(), moved)
  expect_error(e$pipeline_tile_grid_check(b, bad), "tile grid")
})

test_that("the DEM tiles go to <out_root>/dem, replacing any earlier ones", {
  skip_if_not_installed("withr")
  e <- demEnv()
  out <- withr::local_tempdir()
  r <- terra::rast(
    nrows = 40,
    ncols = 80,
    xmin = 0,
    xmax = 2,
    ymin = 0,
    ymax = 1,
    crs = "EPSG:4326"
  )
  terra::values(r) <- seq_len(terra::ncell(r))
  tif <- file.path(withr::local_tempdir(), "gtopo30Canada.tif")
  terra::writeRaster(r, tif)
  b <- writeBoundary(
    withr::local_tempdir(),
    sf::st_sf(geom = sf::st_sfc(square(0, 0, 2, 1), crs = 4326))
  )
  grid <- writeGrid(
    withr::local_tempdir(),
    sf::st_sf(id = 1:2, geom = sf::st_sfc(square(0, 0, 1, 1), square(5, 5, 6, 6), crs = 4326))
  )
  dir.create(file.path(out, "dem"))
  writeLines("old", file.path(out, "dem", "can_dem_2.asc"))
  f <- e$pipeline_build_dem(tif, b, "6arcmin", out, grid)
  expect_identical(f, file.path(out, "dem", "can_dem_1.asc"))
  expect_false(file.exists(file.path(out, "dem", "can_dem_2.asc")))
})
