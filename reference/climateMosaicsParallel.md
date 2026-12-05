# Build climate mosaic rasters from ClimateNA tiles

Internal functions run in parallel by
[`buildClimateMosaics()`](https://predictiveecology.github.io/climateData/reference/buildClimateMosaics.md)
and
[`buildClimateMosaicsNormals()`](https://predictiveecology.github.io/climateData/reference/buildClimateMosaics.md)
to create the raster mosaics. For best performance, it's arguments
should be small to minimize serialization overhead between the main R
process and the workers.

## Usage

``` r
climateMosaicsParallel(y, climVars, tile, srcdir, dstdir)

climateMosaicsNormalsParallel(
  p,
  climVars,
  tile,
  srcdir,
  dstdir,
  gcm = NULL,
  ssp = NULL
)
```

## Arguments

- y:

  integer specifying a single data year.

- climVars:

  character. CLimateNA climate variables to use. see
  <https://climatena.ca/Help2#_var> for full list of variables.

- tile:

  integer. tile id (e.g., the output of
  [`tileID()`](https://predictiveecology.github.io/climateData/reference/tileID.md)).

- srcdir, dstdir:

  character. vector of directory paths to source and destination raster
  files.

- p:

  character string specifying the period.
