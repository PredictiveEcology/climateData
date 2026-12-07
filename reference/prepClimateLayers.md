# Prepare rasters for derived and 'as-is' climate variables

Archives are downloaded and extracted to a subfolder of `srcdir` named
for the data release (`climateDataRelease()$release_id`, e.g.
`cna-v7.70-1arcmin`), and the rasters are written to the subfolder of
`dstdir` of the same name. A new release's archives keep the earlier
names, and the 1 and 3 arcmin releases' files have the same names, so
they would otherwise not replace files already there. Folders from
earlier releases are not used again and can be deleted.
`options(climateData.resolution)` chooses the release (see
[`ClimateNA_tiles_sqlite()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_tiles_data.md));
set it in the R process that calls `prepClimateLayers()`, as a new
process (e.g. a targets worker) starts with the default, 1 arcmin.

## Usage

``` r
prepClimateLayers(
  climateVarsList,
  srcdir,
  dstdir,
  tile = NULL,
  gcm = NULL,
  ssp = NULL,
  cl = NULL,
  studyArea = NULL,
  studyAreaName = NULL,
  rasterToMatch = NULL,
  currentModuleName = "NoModule",
  ...
)
```

## Arguments

- climateVarsList:

  Named list of lists, specifying the climate variables to extract
  and/or calculate. The name of each outer list element must be prefixed
  by either `future_` or `historical_`, and each inner list should
  consist of the following named elements:

  - `vars`: the raw variables used to derive the target variable;

  - `fun`: a quoted function used to derive the target variable, where
    `quote(calcAsIs)` denotes target variables that ARE the raw
    variable:

  - `.dots`: additional arguments passed to `fun`.

  See examples.

- srcdir, dstdir:

  character. vector of directory paths to source and destination raster
  files.

- tile:

  integer. tile id (e.g., the output of
  [`tileID()`](https://predictiveecology.github.io/climateData/reference/tileID.md)).

- gcm:

  character. name of GCM available in ClimateNA.

- ssp:

  integer. one of the available SSPs in ClimateNA (e.g., `370` or `585`)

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

- studyArea:

  an `sf` or `SpatVect` polygon delineating the boundaries of the study
  area. typically used to crop/mask rasters when `rasterToMatch` is not
  supplied. passed to
  [`reproducible::postProcessTo()`](https://reproducible.predictiveecology.org/reference/postProcessTo.html).

- studyAreaName:

  character string giving the name of the study area.

- rasterToMatch:

  a `SpatRaster` object to use as the template for GIS operations.
  passed to
  [`reproducible::postProcessTo()`](https://reproducible.predictiveecology.org/reference/postProcessTo.html).

- currentModuleName:

  character string giving the name of the current module. used to tag
  `Cache` entries.

- ...:

  additional arguments (not used)

## Examples

``` r
if (require("archive", quietly = TRUE) &&
    require("SpaDES.tools", quietly = TRUE) &&
    !isTRUE(as.logical(Sys.getenv("CI", "false")))) {
  dPath <- file.path(tempdir(), "test_prepClimateLayers")
  climateType <- "historical"
  climatePath <- file.path(dPath, "climate") |> reproducible::checkPath(create = TRUE)
  climatePathOut <- file.path(climatePath, "outputs") |> reproducible::checkPath(create = TRUE)
  historical_prd <- c("1951_1980", "1981_2010")
  historical_yrs <- c(2011:2015)
  future_yrs <- c(2021:2025)
  GCM <- "CanESM5"
  SSP <- 370
  studyArea <- SpaDES.tools::randomStudyArea(size = 1e10)
  rasterToMatch <- terra::rast(studyArea, resolution = 250) |>
    terra::rasterize(studyArea, y = _)

  ## ATA mixes seasonal and normal variables; uses custom fun
  ## CMI uses yearly variable; no fun (as is)
  ## FFP uses yearly  variable; no fun (as is); similar name to bFFP and eFFP
  ## MDC uses monthly vars; uses custom fun
  climateVariables <- list(
    historical_CMI = list(
      vars = "historical_CMI",
      fun = quote(calcAsIs),
      .dots = list(historical_years = historical_yrs)
    ),
    historical_FFP_normal = list(
      vars = "historical_FFP_normal", ## ensure FFP only; not bFFP nor eFFP
      fun = quote(calcAsIs),
      .dots = list(historical_period = historical_prd)
    ),
    future_FFP = list(
      vars = "future_FFP", ## ensure FFP only; not bFFP nor eFFP
      fun = quote(calcAsIs),
      .dots = list(future_years = future_yrs)
    ),
    historical_MDC = list(
      vars = c(sprintf("historical_PPT%02d", 4:9), sprintf("historical_Tmax%02d", 4:9)),
      fun = quote(calcMDC),
      .dots = list(historical_years = historical_yrs)
    ),
    future_CMD_sm = list(
      vars = "future_CMD_sm",
      fun = quote(calcAsIs),
      .dots = list(future_years = future_yrs)
    )
  )

  climateRasters <- prepClimateLayers(
    climateVarsList = climateVariables,
    srcdir = climatePath,    ## raw inputs, downloaded from the bucket
    dstdir = climatePathOut, ## intermediate + final outputs
    gcm = GCM,
    ssp = SSP,
    cl = NULL,
    studyArea = studyArea,
    studyAreaName = "my_study_area",
    rasterToMatch = rasterToMatch
  )
}
```
