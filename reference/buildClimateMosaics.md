# Build climate mosaic rasters from ClimateNA tiles

Build climate mosaic rasters from ClimateNA tiles

## Usage

``` r
buildClimateMosaics(
  type,
  tile,
  climVars,
  years,
  gcm = NULL,
  ssp = NULL,
  srcdir = NULL,
  dstdir = NULL,
  cl = NULL
)

buildClimateMosaicsNormals(
  type,
  tile,
  climVars,
  period,
  gcm = NULL,
  ssp = NULL,
  srcdir = NULL,
  dstdir = NULL,
  cl = NULL
)
```

## Arguments

- type:

  character. denotes the table in the sqlite database to access. one of
  'historical', 'future', 'historical_normals', or 'future_normals'.

- tile:

  integer. tile id (e.g., the output of
  [`tileID()`](https://predictiveecology.github.io/climateData/reference/tileID.md)).

- climVars:

  character. CLimateNA climate variables to use. see
  <https://climatena.ca/Help2#_var> for full list of variables.

- years:

  integer. consecutive data years to use (e.g., `2011:2100`).

- gcm:

  character. name of GCM available in ClimateNA.

- ssp:

  integer. one of the available SSPs in ClimateNA (e.g., `370` or `585`)

- srcdir, dstdir:

  character. vector of directory paths to source and destination raster
  files.

- cl:

  Optional cluster object. If option `climateData.parallel.backend` is
  "parallel" (default), and `cl` is NULL (default), a cluster will be
  created using up to `length(climVar)` number of CPU cores. When using
  the "parallel" backend, users can pass their own `cl` object or
  specify option `parallelly.availableCores.fallback` to control the
  number of cores used. If `climateData.parallel.backend` is "future",
  `cl` is ignored, as the user is expected to set up the future plan
  themselves (see
  [`future::plan`](https://future.futureverse.org/reference/plan.html)).
  Users may also need to specify setting up the cluster using
  'sequential', rather than the default 'parallel', via
  `parallelly.makeNodePSOCK.setup_strategy`. See `?parallelly.options`.

- period:

  character. climate normal periods to use (e.g.,
  `c("1951_1980", "1981_2010")`).

## Value

character. filepaths corresponding to the raster mosaic files for each
`climVar`. invoked for the side effect of creating these raster mosaics
on disk.
