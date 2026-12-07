# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working
with code in this repository.

## What this package is

`climateData` is an R package that wraps access to
[ClimateNA](https://climatena.ca/) outputs for North America. The
package itself does not bundle raster data; instead, `inst/extdata/`
contains a SQLite lookup database and a GeoPackage of tile polygons, and
raw raster archives are pulled on demand over HTTPS from a public bucket
on Arbutus (S3-compatible object storage). The `data-raw/pipeline/`
targets pipeline (run by the maintainer on Linux compute nodes,
ClimateNA in Docker) regenerates those archives and the SQLite index,
and builds a new release’s DEM tiles (`R/pipelineDem.R`,
`data-raw/pipeline/R/dem.R`; the tile polygons in `tiles.gpkg` never
change). `data-raw/` is excluded from the built package via
`.Rbuildignore` and should not be treated as user-facing code.

## Common commands

Formatting is enforced by [Air](https://github.com/posit-dev/air)
(config in `air.toml`; line-width 100, 2-space indent). Do not
hand-reformat past what Air would produce. VS Code is configured to
format on save via `Posit.air-vscode`.

``` r

# build docs + NAMESPACE from roxygen (do this after editing any R/*.R)
devtools::document()

# check the package (mirrors CI in .github/workflows/R-CMD-check.yaml)
devtools::check()

# run the full test suite
devtools::test()

# run a single test file
testthat::test_file("tests/testthat/test-prepClimateLayers.R")

# load all package code into the session (used at top of data-raw/ scripts)
devtools::load_all()
```

Most tests `skip_on_ci()` and `skip_on_cran()` because they need
multi-GB downloads from the bucket. Expect the CI test run to be
effectively empty; real validation requires running `devtools::test()`
locally.

`makeClimateDEM` tests are Windows-only (ClimateNA rejects DEMs written
on non-Windows platforms due to line-ending differences — see
[`rewrite_asc()`](https://predictiveecology.github.io/climateData/reference/rewrite_asc.md)).

## Architecture

### The pipeline: `prepClimateLayers()`

[`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
in
[R/prepClimateLayers.R](https://predictiveecology.github.io/climateData/R/prepClimateLayers.R)
is the main user entry point and orchestrates the rest of the package.
Given a `climateVarsList` describing derived climate variables, it:

1.  Parses variable names via
    [`whichTypes()`](https://predictiveecology.github.io/climateData/reference/climVarTypes.md)
    /
    [`whichMSYN()`](https://predictiveecology.github.io/climateData/reference/climVarTypes.md)
    to decide which ClimateNA archives are needed. Variable-name
    convention: `<type>_<VAR>[_normal]` where
    `type ∈ {historical, future}`; suffix disambiguates temporal
    resolution — `_normal` → N (normals), `_(wt|sp|sm|at)` → S
    (seasonal), two trailing digits → M (monthly), otherwise Y (yearly).
2.  Consolidates M/S/Y requests into the combined `MSY` archive when all
    three are needed for the same type (avoids downloading three
    overlapping zips).
3.  Calls
    [`getClimateURLs()`](https://predictiveecology.github.io/climateData/reference/getClimateURLs.md)
    →
    [`getClimateTiles()`](https://predictiveecology.github.io/climateData/reference/getClimateTiles.md)
    to download archives from the bucket with httr2 (`.fetchArchive()`
    in `R/download.R`), each checked against its MD5 in the index’s
    `archives` table. URLs (`release.base_url` + `key`) are looked up in
    the bundled SQLite
    ([`ClimateNA_tiles_sqlite()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_tiles_data.md));
    the schema differs per `type` and is defined in
    [`ClimateNA_sql()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_sql.md).
4.  Calls
    [`buildClimateMosaics()`](https://predictiveecology.github.io/climateData/reference/buildClimateMosaics.md)
    /
    [`buildClimateMosaicsNormals()`](https://predictiveecology.github.io/climateData/reference/buildClimateMosaics.md)
    to build GDAL VRTs per tile and warp them to per-year/period
    GeoTIFFs — this is the CPU-heavy step and runs in parallel (see
    backend section).
5.  Wraps each GeoTIFF set into a `SpatRaster` stack via
    [`climateStacksByYear()`](https://predictiveecology.github.io/climateData/reference/climateStacksByYear.md)
    /
    [`climateStacksByPeriod()`](https://predictiveecology.github.io/climateData/reference/climateStacksByYear.md).
6.  Evaluates the user-supplied `fun` in each `climateVarsList` entry
    against those stacks. The `calc*` family in
    [R/calcVars.R](https://predictiveecology.github.io/climateData/R/calcVars.R)
    is the built-in set: `calcAsIs` (passthrough), `calcATA` (annual
    temperature anomaly from MAT and MAT_normal), `calcCMInormal` (mean
    CMI across normals periods), `calcMDC` (monthly drought code from
    Tmax + PPT, Apr–Sep only — see the hard-coded `L_f()` day-length
    table).
7.  Post-processes each resulting raster with
    [`reproducible::postProcessTo()`](https://reproducible.predictiveecology.org/reference/postProcessTo.html)
    to match `studyArea` + `rasterToMatch`, cached via
    [`reproducible::Cache()`](https://reproducible.predictiveecology.org/reference/Cache.html).

Either `tile` **or** `studyArea`+`rasterToMatch` must be supplied, not
both. When `studyArea` is supplied,
[`whereAmI()`](https://predictiveecology.github.io/climateData/reference/whereAmI.md)
intersects it with `tiles.gpkg` to pick the covering tiles.

### Parallel backends

Two backends are supported, selected via
`options(climateData.parallel.backend = ...)` (set in
[R/zzz.R](https://predictiveecology.github.io/climateData/R/zzz.R),
default `"parallel"`):

- `"parallel"` — creates a PSOCK cluster with
  [`parallelly::makeClusterPSOCK()`](https://parallelly.futureverse.org/reference/makeClusterPSOCK.html),
  bounded by `availableCores(constraints = "connections")`.
- `"future"` — uses whatever `future` plan the caller has set.

`buildClimateMosaics*()` dispatch on this option; the worker function
[`climateMosaicsParallel()`](https://predictiveecology.github.io/climateData/reference/climateMosaicsParallel.md)
is intentionally small (just tile id / year / dirs) to keep
serialization cheap. `stopForInvalidBackend()` centralizes the error
path.

### SQLite schema

Each data release has its own index:
`inst/extdata/ClimateNA_tiles_1arcmin.sqlite` and
`ClimateNA_tiles_3arcmin.sqlite`.
[`ClimateNA_tiles_sqlite()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_tiles_data.md)
returns the one `options(climateData.resolution)` names (`"1arcmin"` by
default, set in `.onLoad()`). Each holds four tile tables,
`tiles_historical`, `tiles_historical_normals`, `tiles_future`,
`tiles_future_normals`: one row per tile, subset and year or period,
referring to its zip in the `archives` table by id (`archive`). Archives
are grouped by decade, so many rows share one. A view named for each
type (`historical`, …) joins them back into the columns readers use
(`zipfile`, `archived`, `key`, `uploaded`);
[`ClimateNA_sql()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_sql.md)
reads the view, and writers append to `tiles_<type>`. `key` is the
archive’s object key in the bucket (its URL is `release.base_url` +
`/` + `key`). Storing the paths once per archive, not once per row,
keeps each index at about 20 MB, from 52 MB. `sqlite_connect_db()` opens
lookups (`readonly = TRUE`) with SQLite’s `immutable=1` (no locks,
nothing written beside the file); writing connections set a 60s busy
timeout first and switch a file to WAL only when they create it. The
shipped indexes are left in rollback-journal mode (`build_index()` in
`data-raw/pipeline/R/index.R`), so read-only lookups work from a library
folder the user cannot write to.

Indexes from before climateData 2.3.0 may hold `checksums_<type>`
tables, written by the Windows-era build scripts (removed in 2.3.0); the
pipeline’s index has none. Don’t assume they exist when querying.

**The declared schemas in
[`ClimateNA_sql()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_sql.md)
are not authoritative for older indexes.** The pipeline creates each
tile table with
[`ClimateNA_sql()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_sql.md)
(`dbCreateTable()` emits e.g. `year CHARACTER` / `created DATETIME`) and
fills it with
[`DBI::dbAppendTable()`](https://dbi.r-dbi.org/reference/dbAppendTable.html),
so its declared types are the templates’. Indexes from before 2.3.0 were
filled with `dplyr::rows_append(copy = TRUE, in_place = TRUE)`, which
maps R column types to its own SQLite types (e.g. R `integer` →
`INTEGER`, R `POSIXct` → `TIMESTAMP`). When changing a schema, inspect
the bundled file with `PRAGMA table_info(<tbl>)` before writing
migration code; it may already be in the target state.

### Allowed variables

`.allowedClimateVars_{nrm,M,S,Y,MSY}` in
[R/available.R](https://predictiveecology.github.io/climateData/R/available.R)
are hard-coded lists derived by
[`dir()`](https://rdrr.io/r/base/list.files.html)-ing a reference
ClimateNA output tree (see the comments above each vector). If ClimateNA
adds or renames variables, these lists must be updated — there is no
runtime discovery.
[`available()`](https://predictiveecology.github.io/climateData/reference/available.md)
exposes the allowed years, periods, GCMs, and SSPs.

## Dependencies worth knowing

- `reproducible` (≥ 2.0.8) — `postProcessTo()`, `Cache()`,
  `checkPath()`. Reprojection, masking and caching are delegated here;
  the archive downloads are not.
- `SpaDES.tools` comes from the `development` branch (see `Remotes:` in
  DESCRIPTION); the r-universe build picks this up automatically, but
  plain
  [`install.packages()`](https://rdrr.io/r/utils/install.packages.html)
  will not.
- `httr2` downloads the archives and
  [`makeClimateDEM()`](https://predictiveecology.github.io/climateData/reference/makeClimateDEM.md)’s
  GTOPO30 DEM (`climateData/dem/gtopo30Canada.zip` in the bucket)
  through `.downloadArchive()`. Nothing in the package uses Google
  Drive.
