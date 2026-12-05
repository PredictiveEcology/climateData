## DEM tiles for ClimateNA (R/pipelineDem.R): lon/lat, square cells at the release's resolution,
## and Windows (CRLF) line ends, which ClimateNA needs.
writeAsc <- function(f, header, rows = "1 2", eol = "\r\n") {
  writeBin(charToRaw(paste0(paste(c(header, rows), collapse = eol), eol)), f)
  f
}

ascHeader <- function(cellsize = 0.05, x = -96.8, y = 58.25, cellLines = NULL) {
  c(
    "ncols        2",
    "nrows        1",
    sprintf("xllcorner    %.12f", x),
    sprintf("yllcorner    %.12f", y),
    cellLines %||% sprintf("cellsize     %.12f", cellsize),
    "NODATA_value  nan"
  )
}

test_that("DEM resolutions are read from the release's dem_resolution", {
  expect_equal(.demResolutionDeg("3arcmin"), 0.05)
  expect_equal(.demResolutionDeg("1arcmin"), 1 / 60)
  expect_error(.demResolutionDeg("3arcsec"), "3arcsec")
})

test_that("a lon/lat DEM tile with CRLF line ends at the release's cell size passes", {
  skip_if_not_installed("withr")
  f <- writeAsc(withr::local_tempfile(fileext = ".asc"), ascHeader())
  expect_no_error(.demCheck(f, 0.05))
})

test_that("a DEM tile with LF line ends stops, naming the file", {
  skip_if_not_installed("withr")
  f <- writeAsc(withr::local_tempfile(fileext = ".asc"), ascHeader(), eol = "\n")
  expect_error(.demCheck(f, 0.05), basename(f), fixed = TRUE)
  expect_error(.demCheck(f, 0.05), "CRLF")
})

test_that("a DEM tile at another resolution stops", {
  skip_if_not_installed("withr")
  f <- writeAsc(withr::local_tempfile(fileext = ".asc"), ascHeader(cellsize = 1 / 60))
  expect_error(.demCheck(f, 0.05), "cell size")
})

test_that("a DEM tile with cells that aren't square stops", {
  skip_if_not_installed("withr")
  f <- writeAsc(
    withr::local_tempfile(fileext = ".asc"),
    ascHeader(cellLines = c("dx           0.05", "dy           0.04"))
  )
  expect_error(.demCheck(f, 0.05), "square")
})

test_that("a DEM tile whose header lacks a line stops, naming it", {
  skip_if_not_installed("withr")
  f <- writeAsc(withr::local_tempfile(fileext = ".asc"), ascHeader()[-1], rows = c("1 2", "3 4"))
  expect_error(.demCheck(f, 0.05), "ncols")
  f <- writeAsc(withr::local_tempfile(fileext = ".asc"), ascHeader()[-3], rows = c("1 2", "3 4"))
  expect_error(.demCheck(f, 0.05), "xllcorner")
})

test_that("a projected DEM tile stops", {
  skip_if_not_installed("withr")
  f <- writeAsc(withr::local_tempfile(fileext = ".asc"), ascHeader(x = 500000, y = 6e6))
  expect_error(.demCheck(f, 0.05), "lon/lat")
})

test_that("rewrite_asc() writes CRLF line ends on every platform", {
  skip_if_not_installed("withr")
  f <- writeAsc(withr::local_tempfile(fileext = ".asc"), ascHeader(), eol = "\n")
  rewrite_asc(f)
  b <- readBin(f, "raw", file.size(f))
  lf <- which(b == as.raw(10))
  expect_length(lf, 7)
  expect_true(all(b[lf - 1] == as.raw(13)))
  expect_no_error(.demCheck(f, 0.05))
})

## The tile grid (inst/extdata/tiles.gpkg): a 10 x 10 grid over the boundary's bounding box, holes
## filled, keeping the cells that intersect it, numbered in grid order. An L-shaped "country" whose
## upper-right notch starts at 5.5 drops the 16 cells wholly inside the notch; a hole covering four
## whole cells drops none of them.
lShape <- function(hole = FALSE) {
  outer <- rbind(c(0, 0), c(10, 0), c(10, 5.5), c(5.5, 5.5), c(5.5, 10), c(0, 10), c(0, 0))
  rings <- list(outer)
  if (hole) {
    rings <- c(rings, list(rbind(c(1.5, 1.5), c(1.5, 4.5), c(4.5, 4.5), c(4.5, 1.5), c(1.5, 1.5))))
  }
  sf::st_sf(geom = sf::st_sfc(sf::st_polygon(rings), crs = 4326))
}

test_that("the tile grid keeps the cells that intersect the boundary, numbered in grid order", {
  g <- .tileGrid(lShape())
  expect_named(g, c("id", "geom"))
  expect_identical(g$id, 1:84)
  first <- sf::st_bbox(g[1, ])
  expect_equal(unname(as.vector(first)), c(0, 0, 1, 1))
  centres <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(g)))
  expect_false(any(centres[, "X"] > 6 & centres[, "Y"] > 6))
})

test_that("the tile grid fills holes, as data-raw/02 did", {
  expect_identical(nrow(.tileGrid(lShape(hole = TRUE))), 84L)
})

test_that("tile grids compare equal only with the same ids and polygons", {
  a <- .tileGrid(lShape())
  expect_true(.sameTileGrid(a, a))
  shifted <- a
  sf::st_geometry(shifted) <- sf::st_geometry(a) + c(0.01, 0)
  sf::st_crs(shifted) <- 4326
  expect_false(.sameTileGrid(a, shifted))
  renumbered <- a
  renumbered$id <- rev(a$id)
  expect_false(.sameTileGrid(a, renumbered))
})

## DEM tiles from the GTOPO30 mosaic: resampled to the release's resolution, masked to the boundary,
## cut by the tile polygons into can_dem_<id>.asc (CRLF). A tile with no DEM cell gets no file, as
## tile 53 at 3 arcmin.
demInput <- function() {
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
  r
}
twoTiles <- function() {
  sq <- function(x, y) {
    sf::st_polygon(list(rbind(c(x, y), c(x + 1, y), c(x + 1, y + 1), c(x, y + 1), c(x, y))))
  }
  sf::st_sf(id = 1:2, geom = sf::st_sfc(sq(0, 0), sq(5, 5), crs = 4326))
}
box <- function() {
  sf::st_sf(
    geom = sf::st_sfc(
      sf::st_polygon(list(rbind(c(0, 0), c(2, 0), c(2, 1), c(0, 1), c(0, 0)))),
      crs = 4326
    )
  )
}

test_that("DEM tiles are cut by tile id, at the release's resolution, with CRLF line ends", {
  skip_if_not_installed("withr")
  d <- withr::local_tempdir()
  f <- .buildDemTiles(demInput(), box(), twoTiles(), 0.1, d)
  expect_identical(basename(f), "can_dem_1.asc")
  expect_no_error(.demCheck(f, 0.1))
  r <- terra::rast(f)
  expect_equal(c(terra::nrow(r), terra::ncol(r)), c(10, 10))
  expect_identical(sum(!is.na(terra::values(r))), 100L)
  expect_false(file.exists(file.path(d, "can_dem_2.asc")))
})

## GDAL (3.8) writes .asc rows that start with "nan" and then can't read them back; the DEM tiles
## the releases use start every data row with a space, which GDAL and ClimateNA both read
test_that("DEM tiles whose rows start with a missing cell read back", {
  skip_if_not_installed("withr")
  dem <- demInput()
  v <- terra::values(dem, mat = FALSE)
  xy <- terra::xyFromCell(dem, seq_along(v))
  v[xy[, 1] < 0.1 & xy[, 2] > 0.8] <- NA ## the first data row starts with a missing cell
  terra::values(dem) <- v
  f <- .buildDemTiles(dem, box(), twoTiles(), 0.1, withr::local_tempdir())
  rows <- readLines(f)[-(1:6)]
  expect_true(all(startsWith(rows, " ")))
  expect_true(any(startsWith(rows, " nan")))
  r <- terra::values(terra::rast(f), mat = FALSE)
  expect_gt(sum(is.na(r)), 0)
  expect_gt(sum(!is.na(r)), 0)
})

test_that("DEM tiles need tile ids in row order", {
  skip_if_not_installed("withr")
  tiles <- twoTiles()
  tiles$id <- 2:1
  expect_error(.buildDemTiles(demInput(), box(), tiles, 0.1, withr::local_tempdir()), "row order")
})

## the file names come from terra::makeTiles()'s numbering: a DEM tile must lie in its tile's
## polygon, or a release's tile ids would point at another area's data
test_that("a DEM tile outside its tile's polygon stops, naming the file", {
  skip_if_not_installed("withr")
  d <- withr::local_tempdir()
  r <- terra::rast(
    nrows = 10,
    ncols = 10,
    xmin = 5,
    xmax = 6,
    ymin = 5,
    ymax = 6,
    crs = "EPSG:4326"
  )
  terra::values(r) <- 1
  f <- file.path(d, "can_dem_1.asc")
  terra::writeRaster(r, f)
  expect_error(.demTilesInPolygons(f, twoTiles()), "can_dem_1[.]asc")
  g <- file.path(d, "can_dem_2.asc")
  terra::writeRaster(r, g)
  expect_no_error(.demTilesInPolygons(g, twoTiles()))
})
