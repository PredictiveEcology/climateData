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
