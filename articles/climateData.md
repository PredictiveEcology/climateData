# Getting climate data for a study area

climateData gives you [ClimateNA](https://climatena.ca/) climate rasters
for a study area in Canada. It covers: - historical years from 1901 to
2025; - future years from 2011 to 2100, for several climate models
(GCMs) and emissions scenarios (SSPs); - 30-year climate normals,
historical and future.

The data are prepared in advance as tiles and stored in a public bucket
on Arbutus, the Digital Research Alliance of Canada’s object storage.
climateData downloads only the tiles that cover your study area, checks
each download against the checksum in its tile index, then gives you
rasters cropped, projected and resampled to match a raster of your own.

The `canClimateData` SpaDES module uses the same functions, so what
follows also explains the `climateVariables` it takes.

## Before you start

The archives are public and downloaded over HTTPS, so no account or
login is needed:

``` r

install.packages("climateData", repos = c("https://predictiveecology.r-universe.dev", getOption("repos")))
```

## What is available

``` r

library(climateData)

range(available("historical")$years)
#> [1] 1901 2025
available("historical_normals")$periods
#> [1] "1901_1930" "1911_1940" "1921_1950" "1931_1960" "1941_1970" "1951_1980"
#> [7] "1971_2000" "1981_2010" "1991_2020"
available("future")[c("gcms", "ssps")]
#> $gcms
#> [1] "CanESM5"     "CNRM-ESM2-1"
#> 
#> $ssps
#> [1] "245" "370" "585"
available("future_normals")$periods
#> [1] "2011_2040" "2041_2070" "2071_2100"

## the data release in use (see "Resolution" below)
climateDataRelease()$release_id
#> [1] "cna-v7.70-1arcmin"
```

## Resolution

Two data releases are available, built from the same years and scenarios
with DEM tiles of different resolution: 1 arcmin (cells about 1.85 km
north to south; the default) and 3 arcmin (about 5.6 km). Choose one
with an option, before calling climateData’s functions:

``` r

options(climateData.resolution = "3arcmin")
climateDataRelease()$release_id # "cna-v7.70-3arcmin"
```

Downloads and results go into subfolders of `srcdir` and `dstdir` named
for the release, so the two never mix. The 1 arcmin archives are about 6
times larger than the 3 arcmin ones (958 GiB against 150 GiB for the
whole release), so check your disk space and quota before downloading
many tiles or years.

The option must be set in every R process that calls climateData. A new
R process, such as a parallel worker, a `callr` process or a targets
worker, starts with the default (1 arcmin) unless the option is set
there too, for example in a project `.Rprofile`.
`climateDataRelease()$release_id`, and the name of the output folder,
show which release was used.

## Naming climate variables

Each variable is named `<historical|future>_<VAR>`, adding `_normal` for
a 30-year normal:

| You want | Example | Notes |
|----|----|----|
| an annual variable | `historical_CMD`, `future_MAT` |  |
| a seasonal variable | `historical_CMD_sm` | `_wt` winter, `_sp` spring, `_sm` summer, `_at` autumn |
| a monthly variable | `historical_PPT07`, `future_Tmax04` | months `01` to `12` |
| a normal | `historical_MAT_normal`, `future_CMI_normal` | annual variables only |

The variables are ClimateNA’s; see its [variable
list](https://climatena.ca/Help2) for definitions and units. Solar
radiation follows ClimateNA v7.60 and later: `rsds`, `rsds_sm`,
`rsds07`, and so on (formerly `MAR`, `Rad_sm`, `Rad07`). Asking for an
old name stops with a message naming the new one.

## Describing what you want

[`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
takes a named list. Each element is one output layer: - **`vars`:** the
ClimateNA variables it is computed from; - **`fun`:** a quoted function
that computes it; - **`.dots`:** which years (`historical_years`,
`future_years`) or normals periods (`historical_period`,
`future_period`) to use.

``` r

climateVariables <- list(
  ## an annual variable, as is
  historical_CMI = list(
    vars = "historical_CMI",
    fun = quote(calcAsIs),
    .dots = list(historical_years = 1991:2025)
  ),
  ## a historical normal
  historical_CMI_normal = list(
    vars = "historical_CMI_normal",
    fun = quote(calcAsIs),
    .dots = list(historical_period = "1991_2020")
  ),
  ## a derived variable: Monthly Drought Code from April-September precipitation and Tmax
  future_MDC = list(
    vars = c(sprintf("future_PPT%02d", 4:9), sprintf("future_Tmax%02d", 4:9)),
    fun = quote(calcMDC),
    .dots = list(future_years = 2011:2100)
  ),
  ## a future normal
  future_MAT_normal = list(
    vars = "future_MAT_normal",
    fun = quote(calcAsIs),
    .dots = list(future_period = c("2011_2040", "2041_2070"))
  )
)
```

The functions provided are: -
[`calcAsIs()`](https://predictiveecology.github.io/climateData/reference/calcVars.md),
the variable as it comes; -
[`calcMDC()`](https://predictiveecology.github.io/climateData/reference/calcVars.md),
a Monthly Drought Code; -
[`calcCumMDC()`](https://predictiveecology.github.io/climateData/reference/calcVars.md),
a cumulative Monthly Drought Code carried from month to month and year
to year.

[`climateLayers()`](https://predictiveecology.github.io/climateData/reference/climateLayers.md)
builds this list for common cases. For example,
`climateLayers(c("CMD_sm", "cumMDC"))` covers both historical and
projected years.

## Getting the rasters

Give a study area (an `sf` or `SpatVector` polygon) and a raster to
match. climateData works out which tiles cover the study area, using
[`whereAmI()`](https://predictiveecology.github.io/climateData/reference/whereAmI.md).

``` r

studyArea <- sf::st_read("my_study_area.gpkg")
rasterToMatch <- terra::rast("my_raster_to_match.tif")

climateRasters <- prepClimateLayers(
  climateVarsList = climateVariables,
  srcdir = "climate/inputs", # downloaded archives and extracted files
  dstdir = "climate/outputs", # mosaics and the final rasters
  gcm = "CanESM5", # for future_ variables
  ssp = 370,
  studyArea = studyArea,
  studyAreaName = "my_study_area",
  rasterToMatch = rasterToMatch
)

names(climateRasters) # one element per entry of climateVariables
climateRasters$historical_CMI # one layer per year
```

Instead of a study area and a raster to match, you can pass `tile =`
with one or more tile IDs. That gives you whole tiles, unprojected.

## Filled cells

ClimateNA writes no values at some land cells. Its future climate data
miss some coastal cells (for example along the east coast of Baffin
Island), and a few cells get no values at all. In the archives, each
such cell holds ClimateNA’s values for the nearest land cell it covers
within 50 km, computed at the empty cell’s own elevation. That point is
a median of 1.9 km away in the 1 arcmin release (91% within 10 km), and
3.5 km in the 3 arcmin release (88% within 10 km). Where both have
values, a point that close gives nearly the same climate: mean annual
temperature differs by 0.05 degrees C on average (at most 0.5) and
annual precipitation by about 1%. The cells with no covered land cell
within 50 km stay empty (`filled` is `FALSE`): 365 in the 1 arcmin
release and 48 in the 3 arcmin release.

[`filledCells()`](https://predictiveecology.github.io/climateData/reference/filledCells.md)
lists these cells as points, with where ClimateNA was run for each, so
you can map them or leave them out:

``` r

fc <- filledCells(studyArea = studyArea)
table(fc$class, fc$filled) # class: "historical" or "future" archives
```

## Downloads and caching

- **What gets downloaded:** the archives are grouped by tile and decade.
  climateData downloads only the archives it needs for your variables
  and years:
  - only monthly or only annual variables use their own archives;
  - any request with seasonal variables uses the archive with all
    variables.
- **Downloads are kept:** downloaded archives stay in a subfolder of
  `srcdir` named for the data release
  (e.g. `climate/inputs/cna-v7.70-1arcmin/`), so later calls reuse them,
  and the rasters go to the same-named subfolder of `dstdir`. A new data
  release, or the other resolution, uses new subfolders; older ones can
  be deleted.
- **Results are cached:** with the reproducible package. If you cache
  results yourself (as `canClimateData` does), add
  `climateDataRelease()$release_id` to your cache key, so a new data
  release replaces your old results.
