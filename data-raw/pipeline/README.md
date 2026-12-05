# ClimateNA data pipeline

A [targets](https://docs.ropensci.org/targets/) pipeline that builds one data release of climateData's tile archives. It runs ClimateNA in the Docker image from `docker/climatena/`, checks every output, cuts the zips, uploads them to a public bucket on Arbutus (the Alliance's object storage, through rclone) and builds the tile index.

ClimateNA writes values even where the DEM tile has no elevation, computed at the wrong elevation. When the zips are cut, those cells are set to NODATA unless their centre lies in Canada (GADM 4.1, level 0, holes filled, downloaded once to `<out_root>/boundary/`); the raw outputs keep ClimateNA's values (#40).

ClimateNA also leaves some land cells (cells with a DEM elevation) empty: its future data miss some coastal cells, and a few cells get no values at all. Each such cell gets ClimateNA's point-mode output at the nearest land cell it covers (within `fill_max_km` in `release.yml`), run with the empty cell's own elevation. The cells and their sources are found once per release from one reference period per class (historical: the last historical year; future: the first scenario's first year); the point-mode outputs are stored beside the raw period zips (`<folder>.fill-<hash>.csv`) and written into the zips when they are cut. The index lists every filled cell (`filled_cells`).

- `release.yml`: the release (committed): ClimateNA version, years, scenarios, image, bucket.
- `_local.R`: per machine (gitignored; copy `_local.R.example`): paths, the container user, how many workers, dry run, the rclone remote for the bucket, and whether a changed zip may replace its object (`replace_changed`, off by default; never an object a released index refers to). The pipeline uses at most half of each node's cores: a larger worker count is lowered, with a message. Paths must not hold spaces or quotes.
- `_targets.R`, `R/`: the pipeline.

Uploads need an rclone remote with the bucket's S3 keys on the node that runs `tar_make()`; the maintainer vignette shows how to get them. After a run whose uploads changed, the `catalogue` target rewrites the bucket's browsable catalogue (every page outside the excluded folders) with buckethost's `generateIndexes()` and the `catalogue` settings in `release.yml`, which must match those of the bucket's other users. Its failure is reported and leaves the archives as they are.

Run from the package root on a compute node:

```r
targets::tar_make(
  script = "data-raw/pipeline/_targets.R",
  store = file.path(local$out_root, "_targets")
)
```

See the maintainer vignette, `vignette("maintaining-climate-data")`, for the full workflow.

## Bucket devtest (2026-12-03)

Tile 39 at 3 arcmin, ClimateNA v7.70, uploaded from a compute node to a scratch prefix (`climateData-devtest/`) in the real bucket. The prefix was deleted afterwards.

| Check | Result |
|---|---|
| First run | 14 zips (22 MB) uploaded, no errors or warnings. The index's keys are under the scratch prefix and its `base_url` is set. An anonymous HEAD of three objects gave 200 with ETag = MD5. |
| Rerun | No upload branches ran. |
| A changed zip (one byte appended), through `upload_zips()` (the pipeline recuts a zip changed in its store) | Without `replace_changed`: stopped, naming the zip and `replace_changed`. With it: `updated`, and the public object's MD5 changed. The original was then put back. |
| The same changed zip, with the first run's index as the released index | Stopped with "released index", with or without `replace_changed`. The public object kept its MD5. |
| A second release whose previous index is the first's | All 14 zips `reused`, keys under the first release's prefix. Nothing uploaded. |
| The largest 1 arcmin zip (294 MB) | One part (ETag = MD5), 97 s: 2.9 MiB/s for one stream. The 11.8 MiB/s measured earlier was a multipart upload. |
| Catalogue, dry run, whole bucket | Stopped after 90 min. The bucket holds 2.9 million objects in 130,358 folders, nearly all under `wbi/`. buckethost 0.3.2 checks every key once per folder: 0.12 s per folder, about 4.5 h to build the pages, then about 14 h to upload them one at a time (0.39 s each). |
| Catalogue, dry run, `wbi/` excluded (as the live catalogue is) | 16 pages in 1 s. |

## DEM devtest (2026-12-03)

A 3 arcmin release with no `dem_dir` (the pipeline builds its DEM tiles), historical 2020-2021, tiles 7, 8, 9, 39 and 68, dry run, on a compute node.

| Check | Result |
|---|---|
| Tile grid rule on the GADM boundary | The shipped `tiles.gpkg`: the same 86 tiles and coordinates. |
| DEM tiles built from GTOPO30 | 81 tiles in 19 s, with the 3 arcmin release's ids and grids. Every cell with an elevation in both has the same value. Tiles 7, 8, 9 and 68 have no elevation in 13, 2, 4 and 1 cells that the release's tiles have, all outside Canada. |
| Reading the built tiles | The DEM checks pass and terra reads them. Every data row starts with a space, as in the release's tiles: GDAL 3.8 can't read back rows that start with `nan`. |
| ClimateNA on a built tile | Tile 39, 2020-2021: all 265 output files byte-identical to the release's. Tiles 7, 8, 9 and 68 differ, as their DEM tiles do. |
| A failed GTOPO30 download (first run) | The DEM build went on with no input; the download now stops the run. |

## Prototype checks (2026-11-04, uploads to Google Drive)

One tile (39) at 3 arcmin, ClimateNA v7.70, `crew_controller_local(workers = 4)`, dry run. A ClimateNA run took about 45 s per year, so a decade batch takes about 8 minutes.

| Check | Result |
|---|---|
| Add a year: historical 2010-2024 to 2010-2025 | ClimateNA ran only 2025. The 2010s batch, zips and uploads were skipped. |
| Add a scenario: future CanESM5 2090-2100, SSP 245 to 245 + 585 | Only the 11 SSP 585 years ran. SSP 245 and historical zips and uploads were skipped. |
| Delete one `.asc` from `Year_2022MSY` | The next run found it and reran only 2022. |
| Set a 5 s run timeout | The batch failed, naming `Year_2023MSY`. Its container was removed and no zips were cut from the truncated output. The report listed the error and the four missing zips. With the timeout restored, only 2023 reran. |
| A compatible new release (v7.70 copied as "v7.71") | Both compatibility checks passed. No ClimateNA runs; no zips or uploads rebuilt. |
| A changed new release (one stored value altered) | `tar_make()` stopped before any historical batch, asking to raise `min_version`. Raising `min_version: historical` to "7.71" regenerated every historical year. |
| A real upload to a scratch release folder | 4 zips (8 MB) in 30 s, MD5s matching. |
| The same, killed 12 s into the uploads, then rerun | The zip uploaded before the kill was found and kept; the other three were uploaded. No duplicate files; MD5s and the index's Drive IDs all match. |
| A second release whose previous index is the first's | All 4 zips reused the first release's Drive files; nothing uploaded. |

The scratch release folders were then moved to Drive's trash.

Three of these checks found defects, fixed on this branch: a damaged output folder was never rerun, a failed batch still had its zips cut, and a failed compatibility check didn't stop the batches.
