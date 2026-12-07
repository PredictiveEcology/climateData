# Changelog

## climateData 3.0.0

- **The default data are now the 1 arcmin release**
  (`cna-v7.70-1arcmin`; cells about 1.85 km north to south), built from
  the same years and scenarios as the 3 arcmin release.
  `options(climateData.resolution = "3arcmin")` selects the 3 arcmin
  release; set it in every R process that calls climateData (a new
  process, such as a parallel or targets worker, starts with the
  default). Each release has its own tile index:
  [`ClimateNA_tiles_sqlite()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_tiles_data.md)
  gets a `resolution` argument, which defaults to the option. The 1
  arcmin archives are about 6 times larger than the 3 arcmin ones (958
  GiB against 150 GiB for the whole release).
- `inst/extdata/ClimateNA_tiles.sqlite` is replaced by
  `ClimateNA_tiles_1arcmin.sqlite` and `ClimateNA_tiles_3arcmin.sqlite`;
  code that used the file’s path should call
  [`ClimateNA_tiles_sqlite()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_tiles_data.md)
  instead.
- [`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
  writes its rasters to a subfolder of `dstdir` named for the data
  release (e.g. `<dstdir>/cna-v7.70-1arcmin/`), as it does for downloads
  in `srcdir`, so the two resolutions’ results never mix. Rasters
  written to `dstdir` itself by earlier versions are not used again.

## climateData 2.3.0

- The climate archives now download over HTTPS from a public bucket on
  Arbutus, the Digital Research Alliance of Canada’s object storage. No
  Google account or `googledrive::drive_auth()` is needed, so downloads
  no longer fail on Google logins or service accounts
  ([\#13](https://github.com/PredictiveEcology/climateData/issues/13)).
  Each download is checked against the MD5 in the tile index, and
  downloaded once more if it doesn’t match. A partial download left by
  an interrupted session is removed by a later one (after a day).
  climateData 2.2.3 and earlier download from Google Drive, which will
  stop serving the archives.

- [`makeClimateDEM()`](https://predictiveecology.github.io/climateData/reference/makeClimateDEM.md)
  downloads its GTOPO30 elevation data from the same bucket, checked
  against its MD5. climateData no longer depends on googledrive.

- [`getClimateURLs()`](https://predictiveecology.github.io/climateData/reference/getClimateURLs.md)
  returns, for each tile, a data frame of archive URLs and MD5s instead
  of Google Drive IDs.

- The tile index stores each archive’s object key and path once, in its
  `archives` table, rather than in every row: it is 20 MB instead of 52
  MB. `historical`, `future` and the normals tables are now views with
  the same columns, read as before through
  [`ClimateNA_sql()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_sql.md).

- The tile index names each archive by its object key in the bucket
  (`key`, replacing `gid`); the bucket’s URL is in the `release` table
  (`base_url`) and each archive’s MD5 in `archives`.

- [`rewrite_asc()`](https://predictiveecology.github.io/climateData/reference/rewrite_asc.md)
  writes Windows (CRLF) line endings on every platform. On Linux and
  macOS it wrote LF, which ClimateNA rejects.

- `ClimateNA_path()` and `checksums_sql()` are removed: only the old
  Windows build scripts used them. Those scripts (`data-raw/01` to `06`)
  are replaced by the data pipeline (`data-raw/pipeline/`), which now
  also builds a new release’s DEM tiles and reports settings that differ
  from
  [`available()`](https://predictiveecology.github.io/climateData/reference/available.md).

- Land cells where ClimateNA writes no values now hold ClimateNA’s own
  values for the nearest land cell it covers within 50 km, computed at
  the empty cell’s elevation (in the 3 arcmin release, a median of 3.5
  km away; 90% within 10 km). ClimateNA’s future data miss some coastal
  cells (e.g. every land cell of tile 63, on Baffin Island’s east
  coast), and a few cells had no values at all. Of 608 such cells, 48
  have no covered land cell within 50 km and stay empty. New
  [`filledCells()`](https://predictiveecology.github.io/climateData/reference/filledCells.md)
  lists these cells, with where ClimateNA was run for each.

- The 3 arcmin release no longer has a tile 53: at 3 arcmin it has no
  land cell, and its archives had been built from the 1 arcmin DEM tile.

- New
  [`climateDataRelease()`](https://predictiveecology.github.io/climateData/reference/climateDataRelease.md)
  identifies the climate data release behind the installed package
  (e.g. `"cna-v7.70-3arcmin"`). Code that caches
  [`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
  results can add it to the cache key, so a new data release isn’t
  served from an old cache.

- Historical data now run to 2025 (ClimateNA v7.70).

- Future climate normals (2011-2040, 2041-2070, 2071-2100) can be
  requested, e.g. `future_MAT_normal` with `future_period`.
  [`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
  used to stop with “future normals not yet implemented”.

- [`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
  downloads and extracts archives to a subfolder of `srcdir` named for
  the data release (e.g. `<srcdir>/cna-v7.70-3arcmin/historical/39/`). A
  new release’s archives keep the earlier file names: in a `srcdir` that
  already held them, the download was skipped and the old data were
  used. Folders from earlier releases are not read and can be deleted.

- Reading the bundled tile index
  ([`latestHistoricalYear()`](https://predictiveecology.github.io/climateData/reference/latestHistoricalYear.md),
  the tile lookup in `ClimateNA_useTiles()`) no longer writes
  `-wal`/`-shm` files into the installed package folder. Read-only
  [`ClimateNA_sql()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_sql.md)
  connections open the file with SQLite’s `immutable=1`, and the bundled
  index is shipped in rollback-journal mode instead of WAL.

- [`latestHistoricalYear()`](https://predictiveecology.github.io/climateData/reference/latestHistoricalYear.md)
  and the tile lookup in `ClimateNA_useTiles()` open the bundled tile
  index read-only and set the SQLite busy timeout before any other
  statement. Before, many processes opening it together (e.g. parallel
  hindcast jobs parsing fireSense modules on NFS) could fail with
  “database is locked”.
  [`ClimateNA_sql()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_sql.md)
  gets a `readonly` argument; writing connections set WAL only when they
  create the file. The bundled index is no longer in WAL mode, so these
  lookups also work from a library folder the user cannot write to, and
  leave no `-wal`/`-shm` files in it.

- Solar radiation variables now use the ClimateNA v7.60+ names: `rsds`
  (annual; was `MAR`), `rsds_wt`, `rsds_sp`, `rsds_sm`, `rsds_at`
  (seasonal; were `Rad_*`) and `rsds01`-`rsds12` (monthly; were
  `Rad01`-`Rad12`). ClimateNA v7.60 (April 2025) replaced its RAD
  variables with rsds, based on CHELSA. All archives were rebuilt with
  ClimateNA v7.70 (data release `cna-v7.70-3arcmin`), so radiation now
  has values for every historical year and future scenario. The old
  radiation layers held values only for 1948-2010.

- The
  [`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
  cache key now includes the bodies of the functions that build the
  layers
  ([`climateMosaicsParallel()`](https://predictiveecology.github.io/climateData/reference/climateMosaicsParallel.md),
  the `calc*()` functions …). Before, layers cached before a change to
  them, or before the `reproducible` 3.2.1.9060 `postProcessTo()`
  smoothing fix, kept coming back from the cache. Every existing entry
  is rebuilt once. Mosaics themselves were always rebuilt
  (`overwrite = TRUE`); only the final cached `postProcessTo()` step was
  stale.

- Cells outside Canada that have no DEM elevation are NA
  ([\#40](https://github.com/PredictiveEcology/climateData/issues/40)).
  The DEM tiles cover Canada and a 3 arcmin margin, but ClimateNA still
  wrote values beyond it, computed at the wrong elevation: next to the
  border, US cells were a median 4.5 C warmer than the Canadian cells
  beside them (tile 6, 1991-2020 normals), and tiles 6 and 7 had cells
  with no precipitation at all and Tmax up to 42.7 C, which gave absurd
  `cumMDC` and `CMD`. In data release `cna-v7.70-3arcmin` these cells
  are NA in every archive, normals included. Canadian coast and
  lakeshore cells with no DEM value keep their values. This replaces a
  check on reading (cells whose 12 monthly `PPT` were all 0), which
  found only the zero-precipitation cells, and only when the monthly
  files were downloaded. Seasonal variables requested alone now come
  from the smaller S archives.

- When a seasonal variable is needed, monthly and yearly variables now
  come from the same MSY (“all”) archive, which contains all their
  files. Before, they were also downloaded from their own M and Y
  archives unless M, S and Y were all needed. Some M archives on the
  server are incomplete (tile 46’s future 2080s has no 2085), so a run
  needing monthly variables (e.g. for
  [`calcCumMDC()`](https://predictiveecology.github.io/climateData/reference/calcVars.md))
  plus a seasonal one stopped with “Climate data folders are missing for
  tile 46 … [@2085M](https://github.com/2085M)”.

- New
  [`calcCumMDC()`](https://predictiveecology.github.io/climateData/reference/calcVars.md),
  a cumulative Monthly Drought Code. Each month’s value is the previous
  month’s value, updated by this month’s weather: drying adds to it and
  rain removes a fraction of it. For April, the previous value is last
  October’s, reduced by the winter’s precipitation
  (`cffdrs::overwinter_drought_code()`). A year’s value is the average
  over May to September.
  [`calcMDC()`](https://predictiveecology.github.io/climateData/reference/calcVars.md)
  instead starts every month from 0. `climateLayers("cumMDC")` requests
  the monthly inputs (`PPT01`-`PPT12`, `Tmax04`-`Tmax10`) with
  `spinupYears` (default 5) extra years first.

- `dbplyr` moves from Suggests to Imports.
  [`dplyr::tbl()`](https://dplyr.tidyverse.org/reference/tbl.html) on
  the tile database needs it at run time, so without it
  [`getClimateTable()`](https://predictiveecology.github.io/climateData/reference/getClimateTable.md),
  [`ClimateNA_sql()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_sql.md)
  and everything that looks up tiles failed (R CMD check without
  Suggests).

- `googledrive` and `httr2` move from Suggests to Imports.
  [`getClimateTiles()`](https://predictiveecology.github.io/climateData/reference/getClimateTiles.md),
  and so
  [`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md),
  and
  [`makeClimateDEM()`](https://predictiveecology.github.io/climateData/reference/makeClimateDEM.md)
  stopped without them. reproducible, which downloads the tiles, has
  both only in Suggests.

- [`climateMosaicsParallel()`](https://predictiveecology.github.io/climateData/reference/climateMosaicsParallel.md)
  and
  [`climateMosaicsNormalsParallel()`](https://predictiveecology.github.io/climateData/reference/climateMosaicsParallel.md)
  match the year (or period) in the directory’s own name. They matched
  it anywhere in the full path, so under a folder such as
  `.../1990-2020/...` the 1990 and 2020 mosaics were built from every
  year’s files and came out as multi-year averages.

- [`climateMosaicsParallel()`](https://predictiveecology.github.io/climateData/reference/climateMosaicsParallel.md)
  and
  [`climateMosaicsNormalsParallel()`](https://predictiveecology.github.io/climateData/reference/climateMosaicsParallel.md)
  select tile directories with the tile number anchored at the path
  separator. They matched `"<tile>$"`, so tile 6 also picked up
  directories 16, 26, 36, … left in the same climate folder by an
  earlier, larger study area. Those extra tiles went into the mosaics,
  and where they lacked a year (several tiles have no 1980s data) the
  yearly mosaics differed in extent and
  [`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
  stopped with “\[rast\] extents do not match”.

## climateData 2.2.3

- add the 2023 and 2024 historical rows to the tile index
  (`inst/extdata/ClimateNA_tiles.sqlite`). The Drive archives have held
  these years since the 2020-decade zips were re-uploaded, and
  `available("historical")` already reported `1901:2024`, but the index
  stopped at 2022, so
  [`getClimateURLs()`](https://predictiveecology.github.io/climateData/reference/getClimateURLs.md)
  returned nothing for them and
  [`latestHistoricalYear()`](https://predictiveecology.github.io/climateData/reference/latestHistoricalYear.md)
  reported 2022;
- add retry logic (via
  [`reproducible::retry()`](https://reproducible.predictiveecology.org/reference/retry.html))
  for Google Drive file assessment in
  [`getClimateTiles()`](https://predictiveecology.github.io/climateData/reference/getClimateTiles.md)
  to improve resilience against transient network failures;
- fix path tracking of downloaded file after Google Drive download in
  [`getClimateTiles()`](https://predictiveecology.github.io/climateData/reference/getClimateTiles.md);
- fix archive extraction in `extractJustAFew()` to support both
  `archive` and base R extraction functions by dynamically selecting the
  correct directory argument (`dir` vs `exdir`);
- fix handling of absolute paths returned by the `archive` package
  during extraction, converting them to relative paths using
  [`fs::path_rel()`](https://fs.r-lib.org/reference/path_math.html);
- fix
  [`climateMosaicsParallel()`](https://predictiveecology.github.io/climateData/reference/climateMosaicsParallel.md)
  to handle single-tile case using
  [`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html)
  instead of
  [`terra::sprc()`](https://rspatial.github.io/terra/reference/sprc.html),
  which does not work correctly with a single tile;
- remove `sf` from default packages loaded on parallel cluster in
  [`buildClimateMosaics()`](https://predictiveecology.github.io/climateData/reference/buildClimateMosaics.md);
- use package prefix `reproducible::` for `linkOrCopy`;
- refactor
  [`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
  to use pipe-style `postProcessTo(...) |> Cache(...)` for improved
  readability;
- fix incorrect downloading and caching in
  [`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
  when multiple parallel cores are sharing disk space;
- use [`stats::setNames()`](https://rdrr.io/r/stats/setNames.html)
  namespace prefix in
  [`climateLayers()`](https://predictiveecology.github.io/climateData/reference/climateLayers.md)
  for CRAN compliance;
- [`getClimateTiles()`](https://predictiveecology.github.io/climateData/reference/getClimateTiles.md)
  and `extractJustAFew()` now access internal `reproducible` helpers via
  [`utils::getFromNamespace()`](https://rdrr.io/r/utils/getFromNamespace.html)
  instead of `:::`, and
  [`getClimateTiles()`](https://predictiveecology.github.io/climateData/reference/getClimateTiles.md)
  imports
  [`utils::packageVersion()`](https://rdrr.io/r/utils/packageDescription.html),
  resolving R CMD check NOTEs (CRAN compliance);
- drop support for R \< 4.4 due to changes in dependency packages;
- explicitly add dependency `digest`, which was used to create datasets;
- removed `calcATA` and `calcCMI` as pre-existing functions, as the
  functions were incompatible with use cases of calcAsIS containing
  multiple normal periods
- fixed errors in `calcAsIs` where multiple climate normal periods and
  variables are retrieved
- fixed errors caused by inconsistent behaviour regarding `terra`
  `SpatRaster` on disk and in memory
- drop support for R \< 4.4 due to changes in dependency packages;
- explicitly add dependency `digest`, which was used to create datasets;
- add `httr2` to Suggests, as it is needed by `reproducible`;
- add 2023 and 2024 historical data from ClimateNA;
- store `year` as `INTEGER` (was `CHARACTER`) in the `historical`,
  `future`, `checksums_historical`, and `checksums_future` tables of the
  bundled SQLite index;
- fix typo `ISNTEGER` -\> `INTEGER` in `checksums_historical.tileid`;

## climateData 2.2.2

- remove redundant arguments `historical_years`, `future_years`,
  `historical_period`, and `future_period` from
  [`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
  ([\#12](https://github.com/PredictiveEcology/climateData/issues/12)).

## climateData 2.2.1

- add support for multiple parallel backends
  ([\#11](https://github.com/PredictiveEcology/climateData/issues/11))
  via option `climateData.parallel.backend` (default “parallel”; also
  supports “future”);

## climateData 2.2.0

- fix issue extracting tile URLs when tile ids not provided in numerical
  order, or when numerical order did not match alphabetical order (i.e.,
  `sort(c(2, 11, 12, 3)) != sort(c("2", "3", "11", "12"))`);
- fixed spurious warnings for names in `.dots` passed to
  [`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md);
- improved documentation;

## climateData 2.1.0

- add checks for climate variable names and try to catch
  misspecification of variables by the user in `prepareClimateLayers()`;
- improved documentation;

## climateData 2.0.6

- replace use of ‘historic’ with ‘historical’ for all arguments and
  function names, database tables and entries, and data paths;

## climateData 2.0.4

- fix `calcATA()` calculation;

## climateData 2.0.0

### Enhancements

- updated climate data sources generated using ClimateNA v7.4.2
  (released Aug 2023). As of ClimateNA v7.41, climate variables with
  decimals are no longer converted to integers in raster format.
- improved ClimateNA workflow to use raster tiles instead of individual
  provinces, and use GDAL VRTs for creating output rasters;
- climate variable `CMI` is now produced by ClimateNA directly and does
  not need to be derived manually;
- improved documentation;
- updated and improved tests;

### Deprecated and Defunct

- removed `makeLandRCS*` functions, as these have been replaced with
  reworked `calc*` versions (NOTE: `CMI` can now be obtained ‘as is’
  from ClimateNA);

### Dependency changes

- add `fs`, `parallel`, `parallely`, `purrr`, `sf` to Imports;
- move `tools` from Suggests to Imports;
- add `hms`, `SpaDES.tools` to Suggests;

## climateData 1.0.0

### Dependency changes

- drop support for R \< 4.2;
- use native R pipe instead of `magrittr`;
- use `terra` instead of `raster`/`sp`;

### Enhancements

- improved speed using `SpatRaster` and `SpatVector` objects throughout

### Bug fixes

- none
