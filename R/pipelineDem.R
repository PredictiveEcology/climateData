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
