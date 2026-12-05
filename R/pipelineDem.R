## DEM tiles for ClimateNA: lon/lat, square cells at the release's resolution, and Windows (CRLF)
## line ends, which ClimateNA needs (rewrite_asc()). Used by the pipeline (data-raw/pipeline/).

## The cell size, in degrees, of a release's `dem_resolution` (e.g. "3arcmin").
.demResolutionDeg <- function(x) {
  if (length(x) != 1L || !grepl("^[1-9][0-9]*arcmin$", x)) {
    stop("dem_resolution must be like \"3arcmin\", not \"", x, "\"", call. = FALSE)
  }
  as.numeric(sub("arcmin$", "", x)) / 60
}

## Stops, naming `file`, unless it is an ASCII grid ClimateNA can use at `resolutionDeg`: CRLF line
## ends, square cells of that size, and a lon/lat extent. Returns `file` invisibly.
.demCheck <- function(file, resolutionDeg) {
  fail <- function(...) stop(basename(file), ": ", ..., call. = FALSE)
  b <- readBin(file, "raw", file.size(file))
  lf <- which(b == as.raw(10L))
  if (length(lf) < 6L) {
    fail("no ASCII grid header")
  }
  if (lf[1] == 1L || any(b[lf - 1L] != as.raw(13L))) {
    fail("line ends must be CRLF (Windows), as ClimateNA needs them; see rewrite_asc()")
  }

  lines <- strsplit(rawToChar(b[seq_len(lf[6])]), "\r\n", fixed = TRUE)[[1]]
  kv <- strsplit(trimws(lines), "[ \t]+")
  h <- stats::setNames(
    suppressWarnings(as.numeric(vapply(kv, `[`, "", 2))),
    tolower(vapply(kv, `[`, "", 1))
  )
  if (!"cellsize" %in% names(h)) {
    fail("cells must be square (one cellsize, not dx and dy)")
  }
  for (k in list("ncols", "nrows", c("xllcorner", "xllcenter"), c("yllcorner", "yllcenter"))) {
    if (!any(k %in% names(h)) || is.na(h[[intersect(k, names(h))[1]]])) {
      fail("its header has no ", paste(k, collapse = " or "), " line")
    }
  }
  cs <- h[["cellsize"]]
  if (is.na(cs) || abs(cs - resolutionDeg) > 1e-9) {
    fail("cell size ", cs, " degrees, but the release's resolution is ", resolutionDeg)
  }
  corner <- function(axis) {
    k <- paste0(axis, c("llcorner", "llcenter"))
    if (k[1] %in% names(h)) h[[k[1]]] else h[[k[2]]] - cs / 2
  }
  x0 <- corner("x")
  y0 <- corner("y")
  x1 <- x0 + h[["ncols"]] * cs
  y1 <- y0 + h[["nrows"]] * cs
  if (anyNA(c(x0, y0, x1, y1)) || x0 < -180 || x1 > 180 || y0 < -90 || y1 > 90) {
    fail("its extent is not in lon/lat degrees")
  }
  invisible(file)
}

## The tile grid (inst/extdata/tiles.gpkg) from a boundary (sf, lon/lat; GADM 4.1 level 0 Canada):
## holes filled, a 10 x 10 grid over its bounding box, the cells that intersect it kept and numbered
## in grid order. This reproduces the shipped grid exactly (checked 2026-12-03, 86 tiles).
.tileGrid <- function(boundary) {
  geom <- lapply(sf::st_geometry(boundary), function(p) {
    if (inherits(p, "MULTIPOLYGON")) {
      sf::st_multipolygon(lapply(p, function(q) q[1]))
    } else {
      sf::st_polygon(p[1])
    }
  })
  filled <- sf::st_sfc(geom, crs = sf::st_crs(boundary))
  grid <- sf::st_make_grid(filled, n = c(10, 10))
  grid <- grid[lengths(sf::st_intersects(grid, filled)) > 0]
  sf::st_sf(id = seq_along(grid), geom = grid)
}

## Whether two tile grids have the same ids and the same polygons (coordinates within 1e-9).
.sameTileGrid <- function(a, b) {
  if (!identical(as.integer(a$id), as.integer(b$id))) {
    return(FALSE)
  }
  ca <- sf::st_coordinates(sf::st_geometry(a))
  cb <- sf::st_coordinates(sf::st_geometry(b))
  identical(dim(ca), dim(cb)) && max(abs(ca[, 1:2] - cb[, 1:2])) < 1e-9
}

## DEM tiles from `dem` (SpatRaster; the GTOPO30 Canada mosaic), as data-raw/02 (removed in 2.3.0)
## made them: projected to lon/lat at `resolutionDeg`, cropped and masked to `boundary` (sf; holes
## filled), trimmed, and cut by the tile polygons into `<dir>/can_dem_<id>.asc` with CRLF line
## ends. A tile with no DEM cell gets no file. terra::makeTiles() numbers its files by row, so
## `tiles$id` must be the row numbers (as in tiles.gpkg). Returns the files, by id.
.buildDemTiles <- function(dem, boundary, tiles, resolutionDeg, dir) {
  if (!identical(as.integer(tiles$id), seq_len(nrow(tiles)))) {
    stop("tile ids must be 1..n in row order, as in tiles.gpkg", call. = FALSE)
  }
  geom <- lapply(sf::st_geometry(boundary), function(p) {
    if (inherits(p, "MULTIPOLYGON")) {
      sf::st_multipolygon(lapply(p, function(q) q[1]))
    } else {
      sf::st_polygon(p[1])
    }
  })
  land <- terra::vect(sf::st_sfc(geom, crs = sf::st_crs(boundary)))
  dem <- terra::project(dem, "epsg:4326", res = resolutionDeg) |>
    terra::crop(land) |>
    terra::mask(land) |>
    terra::trim()
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f <- terra::makeTiles(
    dem,
    terra::vect(tiles),
    filename = file.path(dir, "can_dem_.asc"),
    na.rm = TRUE,
    overwrite = TRUE
  )
  f <- f[order(tileID(f))]
  for (x in f) {
    .ascSpaceRows(x)
    rewrite_asc(x)
    .demCheck(x, resolutionDeg)
  }
  .demTilesInPolygons(f, tiles)
  f
}

## Stops, naming the file, unless each DEM tile (can_dem_<id>.asc) lies within its tile polygon's
## bounding box, give or take one cell (cropping snaps outwards). The file names come from
## terra::makeTiles()'s numbering, which this checks against the tile ids.
.demTilesInPolygons <- function(files, tiles) {
  for (f in files) {
    id <- tileID(f)
    r <- terra::rast(f)
    e <- as.vector(terra::ext(r))
    b <- sf::st_bbox(tiles[tiles$id == id, ])
    cell <- max(terra::res(r))
    inside <- length(b) == 4 &&
      !anyNA(b) &&
      e[["xmin"]] >= b[["xmin"]] - cell &&
      e[["xmax"]] <= b[["xmax"]] + cell &&
      e[["ymin"]] >= b[["ymin"]] - cell &&
      e[["ymax"]] <= b[["ymax"]] + cell
    if (!inside) {
      stop(basename(f), " doesn't lie in tile ", id, "'s polygon", call. = FALSE)
    }
  }
  invisible(files)
}

## Starts every data row of an .asc file with a space, as in the DEM tiles the releases use: GDAL
## (3.8) writes rows that start with "nan", then can't read the file back.
.ascSpaceRows <- function(f) {
  x <- readLines(f, warn = FALSE)
  header <- grepl("^(ncols|nrows|xll|yll|cellsize|dx|dy|nodata_value)", x, ignore.case = TRUE)
  bare <- !header & !startsWith(x, " ")
  x[bare] <- paste0(" ", x[bare])
  writeLines(x, f)
}
