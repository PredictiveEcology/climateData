## The DEM tiles (can_dem_<tile>.asc) a release's ClimateNA runs use. With `dem_dir` in _local.R
## the pipeline uses that folder (the 3 and 1 arcmin releases do: a rebuilt tile never matches their
## files byte for byte, and any change reruns every ClimateNA period of the tile). Without it, the
## pipeline builds them under <out_root>/dem/ from the GTOPO30 Canada mosaic in the bucket, after
## checking that the tile grid rule still gives the shipped tiles.gpkg (R/pipelineDem.R).

## Whether this release builds its own DEM tiles (no `dem_dir` in _local.R).
pipeline_dem_mode <- function(local) {
  is.null(local$dem_dir)
}

## The boundary file pipeline_canada() stores (a packed SpatVector), as sf in lon/lat.
pipeline_boundary_sf <- function(canadaFile) {
  x <- readRDS(canadaFile)
  if (inherits(x, "PackedSpatVector")) {
    x <- terra::unwrap(x)
  }
  sf::st_transform(sf::st_as_sf(x), 4326)
}

## The GTOPO30 Canada mosaic, from the release's bucket (`bucket`, release.yml's) into
## <out_root>/dem-src/; returns the GeoTIFF.
pipeline_gtopo30 <- function(outRoot, bucket) {
  dir <- file.path(outRoot, "dem-src")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  url <- paste(pipeline_s3_base_url(bucket), bucket$prefix, "dem", "gtopo30Canada.zip", sep = "/")
  .gtopo30Canada(dir, url = url)
  file.path(dir, "gtopo30Canada.tif")
}

## Stops unless the tile grid rule (.tileGrid()) applied to the boundary gives the tile grid in
## `gpkg` (by default the shipped one); returns `gpkg`.
pipeline_tile_grid_check <- function(canadaFile, gpkg = ClimateNA_tiles_gpkg()) {
  shipped <- sf::st_read(gpkg, quiet = TRUE)
  if (!.sameTileGrid(.tileGrid(pipeline_boundary_sf(canadaFile)), shipped)) {
    stop(
      "the tile grid rule no longer gives ",
      gpkg,
      " (a changed boundary file?); tile ids would not match the published archives",
      call. = FALSE
    )
  }
  gpkg
}

## The DEM tiles at the release's `demResolution`, in <out_root>/dem/ (earlier tiles removed first,
## so a tile that now has no DEM cell leaves no file behind). Returns the files.
pipeline_build_dem <- function(gtopo30, canadaFile, demResolution, outRoot, gpkg) {
  dir <- file.path(outRoot, "dem")
  unlink(list.files(dir, "^can_dem_[0-9]+[.]", full.names = TRUE))
  .buildDemTiles(
    terra::rast(gtopo30),
    pipeline_boundary_sf(canadaFile),
    sf::st_read(gpkg, quiet = TRUE),
    .demResolutionDeg(demResolution),
    dir
  )
}
