# Maintaining the climate data

This vignette is for the package’s maintainers and developers. It
explains how the climate data that climateData serves are built and
published, and how to add a year or a climate scenario.

## What a data release is

A *data release* is one full set of ClimateNA outputs, built by one
ClimateNA version from DEM tiles at one resolution. It is identified by
a `release_id`, such as `cna-v7.70-3arcmin`. A release consists of:

- zip archives in a public bucket on Arbutus, the Digital Research
  Alliance of Canada’s object storage: one per tile and decade
  (historical and future years) or per tile (normals), each in four
  variable subsets: `MSY` (all), `M` (monthly), `S` (seasonal) and `Y`
  (annual);
- the tile index, `inst/extdata/ClimateNA_tiles_<resolution>.sqlite`
  (one per resolution), which maps each tile, year or period and subset
  to an object in the bucket (its `key`, and its MD5), and holds the
  bucket’s address (`base_url` in the `release` table).

Releases before climateData 2.3.0 kept their archives on Google Drive,
and their indexes hold Drive file IDs instead.

Users get a release through the indexes shipped in the package, one per
resolution; `options(climateData.resolution)` chooses which.
[`climateDataRelease()`](https://predictiveecology.github.io/climateData/reference/climateDataRelease.md)
reports which release that is; modules that cache climate layers (such
as canClimateData) should put `climateDataRelease()$release_id` in their
cache keys.

A [targets](https://docs.ropensci.org/targets/) pipeline in
`data-raw/pipeline/` builds a release:

1.  it runs ClimateNA for every tile and year or period, in a Docker
    container, and checks each output folder;
2.  it cuts the four subset zips for each tile and decade from the `MSY`
    output, and checks each zip;
3.  it uploads the zips to the bucket, public, and checks each one as a
    user’s download sees it, reusing the previous release’s object for
    any zip that hasn’t changed;
4.  it writes the tile index for the release and a report of anything
    that failed.

targets records what has been built, so a rerun does only what is
missing, failed or changed.

## What you need

- A Linux compute node with Docker, where your account can run `docker`
  without `sudo`.
- R with targets, tarchetypes, crew, yaml, devtools, httr2, jsonlite,
  digest, DBI, RSQLite and
  [buckethost](https://github.com/PredictiveEcology/buckethost) (from
  GitHub), and a checkout of this package. Run the pipeline from the
  package root: every R process loads the package from there with
  `devtools::load_all()`.
- The `zip` program, which writes the archives so that a rebuilt zip of
  unchanged outputs is byte-identical (and so keeps matching the
  previous release’s object).
- ClimateNA, unpacked onto a shared directory (see below).
- For a release that already has DEM tiles (the 3 and 1 arcmin
  releases), their folder. A new release can leave it out: the pipeline
  then builds them (see “Tiles and DEM tiles” below).
- For real uploads: [rclone](https://rclone.org/) on the main node, with
  a remote for the bucket (see “Access to the bucket” below).

## The ClimateNA image

ClimateNA is a 32-bit Windows program. The pipeline runs it under Wine
in a Docker image that GitHub Actions builds from `docker/climatena/`
and publishes as `ghcr.io/predictiveecology/climatena-wine`. Pull it on
every node that will run ClimateNA:

``` sh
docker pull ghcr.io/predictiveecology/climatena-wine:latest
```

or build it locally:

``` sh
docker build -t climatena-wine docker/climatena
```

The image’s Wine prefix belongs to uid/gid 1000, and containers must run
as that user (`uid` and `gid` in `_local.R`). If your uid differs, build
with `--build-arg UID=... --build-arg GID=...`. A container run as
another user stops with exit code 64.

ClimateNA itself is not in the image, because its download requires
registration. Each run mounts an unpacked ClimateNA directory read-only.
`docker/climatena/README.md` shows how to run a single job by hand,
which is useful for testing a new ClimateNA version.

## Unpacking ClimateNA

Download each ClimateNA release from
[climatena.ca](https://climatena.ca/) and unzip it once into its own
directory on a filesystem every node can read, for example
`/path/to/ClimateNA_v7.70/`. The directory holds the executable
(`ClimateNA_v7.70.exe`) and its data folders (`GCMdat`, `Perioddat`,
`prismdat`, …). Keep old versions: the compatibility check below
compares a new version with the outputs of the old one.

## Settings: `release.yml` and `_local.R`

The pipeline reads two files:

- `data-raw/pipeline/release.yml` (committed) defines the release:
  `release_id`, the ClimateNA executable and version, the DEM
  resolution, the archive types, the years, GCMs, SSPs and normals
  periods, the minimum ClimateNA version to keep per type
  (`min_version`), the image, and the bucket (`bucket`: its endpoint,
  its container, which is the project id and the bucket name, and the
  key prefix). It is the 3 arcmin release;
  `data-raw/pipeline/release-1arcmin.yml` is the 1 arcmin release, the
  same in all but `release_id` and `dem_resolution` (set `release_file`
  in `_local.R` to use it). The previous release’s index
  (`previous_index`) defaults to the shipped
  `inst/extdata/ClimateNA_tiles_<dem_resolution>.sqlite`.
- `data-raw/pipeline/_local.R` (gitignored; copy `_local.R.example`)
  holds what depends on the machine: paths (ClimateNA directory, DEM
  tiles, output root, and a node-local `work_dir`), the container user,
  an optional tile subset, `dry_run`, `replace_changed`, `run_timeout`,
  `previous_index`, the rclone remote for the bucket (`rclone_remote`),
  `upload_workers`, and how many ClimateNA runs go at once (`workers`,
  or `ssh_nodes` across machines). The checkout’s own path is in neither
  file and no target depends on it, so running from a different checkout
  rebuilds nothing. The paths must not hold spaces or quotes: the
  pipeline passes them to zip, docker and rclone through the shell, and
  stops before anything runs if one does.

ClimateNA writes each output into `work_dir` (by default each worker’s
temporary directory) on the node’s own disk. The pipeline checks it
there and stores it in `out_root` as a single zip per tile and year or
period. ClimateNA writes very slowly straight to an NFS share, and
copying hundreds of small files per run overloads the file server; one
zip per run avoids both.

The DEM tiles have no elevation for some cells (`nan`), and ClimateNA
writes values there anyway, computed at the wrong elevation. When the
zips are cut, those cells are set to NODATA unless their centre lies in
Canada (GADM 4.1, level 0, holes filled, downloaded once to
`<out_root>/boundary/`). The stored raw outputs keep ClimateNA’s values,
and a masked file keeps its modification time, so a zip rebuilt from the
same outputs is byte-identical. The masking code is in the package
(`R/pipelineMask.R`), which targets does not track: after changing it,
rerun the zips with
`targets::tar_invalidate(tidyselect::starts_with("zips_"))`.

ClimateNA also leaves some land cells (cells with a DEM elevation)
empty: its future data miss some coastal cells, and a few cells get no
values at all. The pipeline fills each one with ClimateNA’s point-mode
output at the nearest land cell it covers, run with the empty cell’s
elevation, if that cell is within `fill_max_km` (`release.yml`, default
50). `fill_points` finds the empty cells and their sources once per
release, from one reference period per class (historical: the last
historical year; future: the first scenario’s first year), and checks
each source with a point run; the next nearest is tried when one gives
no values. `fills_<type>` runs ClimateNA in point mode for every period
of a tile with empty cells and stores the output beside the raw period
zip (`<folder>.fill-<hash>.csv`); `zip_batch()` writes those values into
the zips, after the mask. A land cell still empty when a zip is cut is
reported as a warning (it appears in `report.csv`). The index lists
every filled cell, and any left empty, in `filled_cells`; users read it
with
[`filledCells()`](https://predictiveecology.github.io/climateData/reference/filledCells.md).

`out_root` in `_local.R` holds everything a release writes: raw
ClimateNA outputs (`raw/`, one zip and one stamp per tile and year or
period), the published zips (`zips/`), the targets store (`_targets/`),
logs, the index and the report. **Keep the same `out_root` from one
release to the next**: the next release then reuses the raw outputs and
zips that haven’t changed, and their objects in the bucket. **Give each
resolution its own `out_root`**, and never point the other resolution’s
run at it: their raw outputs have the same names but different DEM
tiles, so that run would delete and rerun every period, overwriting the
first resolution’s outputs. `tar_make()` checks this: the first run
writes the resolution to `<out_root>/dem_resolution` (an older
`out_root` takes it from its index), and a run at the other resolution
stops before anything runs.

## Tiles and DEM tiles

ClimateNA runs one tile at a time, on that tile’s DEM file. The tiles
are the 86 polygons in `inst/extdata/tiles.gpkg`: a 10 by 10 grid over
the bounding box of Canada (GADM 4.1, level 0, holes filled), keeping
the cells that intersect Canada, numbered in grid order. Tile ids are in
every archive’s name and index row, so the grid never changes.

A release whose `_local.R` names no `dem_dir` builds its own DEM tiles
in `<out_root>/dem/`:

1.  `tile_grid` applies the rule above to the boundary and stops unless
    the result equals the shipped `tiles.gpkg`.
2.  `gtopo30` downloads the GTOPO30 elevation mosaic of Canada (USGS, 30
    arc-seconds) from the bucket (`climateData/dem/gtopo30Canada.zip`),
    checked against its MD5.
3.  `dem_built` projects it to lon/lat (ClimateNA needs lon/lat) at the
    release’s `dem_resolution`, crops and masks it to Canada (holes
    filled), and cuts it by the tile polygons into `can_dem_<tile>.asc`.
    A tile with no DEM cell gets no file, and so no archives (tile 53 at
    3 arcmin).

Before any batch runs, every release’s DEM files are checked: Windows
(CRLF) line endings, which ClimateNA needs
([`rewrite_asc()`](https://predictiveecology.github.io/climateData/reference/rewrite_asc.md)
writes them on any platform), square cells at `dem_resolution`, and a
lon/lat extent.

The 3 and 1 arcmin releases keep their own DEM folders (`dem_dir`). Each
stored ClimateNA period records its DEM file’s hash, so changing a
single byte of a DEM tile reruns every period of that tile, and a
rebuilt tile never matches a used one byte for byte. Rebuilt with the
steps above, the 3 arcmin tiles have the same grid for all 81 tiles and
the same elevation in every cell both have one; tiles 7, 8, 9 and 68
lack an elevation in 20 cells just outside Canada that the release’s
tiles have. ClimateNA’s outputs on a rebuilt tile with the same
elevations (tile 39) are byte-identical to the release’s.

## Where it runs

`workers` in `_local.R` sets how many ClimateNA runs go at once on the
main node. Each run is a single-threaded container limited to 1 CPU and
1 GB. The pipeline uses at most half of each node’s cores: on the main
node, `workers` is lowered (with a message) to half the cores less the
upload workers and the main process.

``` r

workers = 60L
```

Across several machines, use
[crew.ssh](https://github.com/FOR-CAST/crew.ssh) instead; each node’s
count is lowered to half its cores. Don’t list the main node there: its
uploads and main process are not counted.

``` r
ssh_nodes = c(node1 = 60L, node2 = 90L), # host name = workers on that host
projdir = "/path/to/climateData" # the package checkout, at the same path on every node
```

The older `controller` setting is no longer read: the pipeline stops and
asks for `workers`.

With several nodes, the package checkout, ClimateNA, the DEM tiles and
`out_root` must be at the same paths on every node (a shared
filesystem), and every node needs Docker and the image.

The pipeline writes its SQLite databases (the index, and the previous
release’s lookup) in `out_root`. SQLite can fail on some network
filesystems, as the old build scripts noted; it has worked on the shared
filesystem used so far. If a build fails there with “database is locked”
or “disk I/O error”, give `out_root` a local disk.

Uploads always run on the main node, where the rclone remote is set up:
in parallel on a separate set of local workers (`upload_workers`, 8 by
default). The index is built in the main process.

## Running the pipeline

Start with a dry run (`dry_run = TRUE`, the default): it builds
everything except the uploads, reads nothing from the bucket (except,
when `_local.R` names no `dem_dir`, the GTOPO30 mosaic for the DEM
tiles), and writes an index whose object keys are missing (or are the
previous release’s, for unchanged zips). A dry run on one tile
(`tiles = 39L`) is a quick check of a new setup.

From the package root on the main node, start the run as its own systemd
unit, so it survives the end of your session and is easy to stop:

``` sh
systemd-run --user --unit=cna-release --same-dir \
  -p StandardOutput=file:/path/to/out_root/tar_make.log -p StandardError=inherit \
  Rscript -e 'targets::tar_make(script = "data-raw/pipeline/_targets.R",
    store = "/path/to/out_root/_targets", reporter = "timestamp")'
```

(Your account needs lingering enabled for the unit to outlive your
login: `loginctl show-user $USER -p Linger`.) Follow it with
`tail -f /path/to/out_root/tar_make.log`, or in R:

``` r

targets::tar_progress_summary(store = "/path/to/out_root/_targets")
```

To stop it, run `systemctl --user stop cna-release`. Containers belong
to the Docker daemon rather than the unit, so check for any left running
afterwards with `docker ps --filter name=cna-`: the pipeline names its
containers `cna-<batch>-<year>`.

ClimateNA takes about 45 seconds per tile and year at 3 arcmin, so a
decade batch takes about 8 minutes, and a full 3 arcmin release about
1,000 CPU-hours.

## Checking a run

When a run ends, read `report.csv` in `out_root`. It is empty when
everything was built and uploaded. Otherwise it lists:

- every error and warning that targets recorded, with the target that
  raised it (only for targets the pipeline still has: a branch it no
  longer makes, such as one for a tile dropped from the release, keeps
  its old error in the store until
  [`targets::tar_prune()`](https://docs.ropensci.org/targets/reference/tar_prune.html),
  but is left out);
- every zip that is missing from the release, because its batch, zip or
  upload failed;
- `settings`: years, periods, GCMs or SSPs in `release.yml` that differ
  from
  [`available()`](https://predictiveecology.github.io/climateData/reference/available.md),
  the package’s list of what users can request (update one or the other,
  or users will ask for data the release doesn’t have).

The same errors are in the targets metadata:

``` r

m <- targets::tar_meta(fields = c(error, warnings), store = "/path/to/out_root/_targets")
m[!is.na(m$error) | !is.na(m$warnings), ]
```

Common errors:

- `ClimateNA failed or wrote incomplete output for <batch>: <folders>`:
  the run crashed, timed out (`run_timeout`), or left files missing. The
  container log is in `out_root/logs/<batch>.log`. That batch’s zips are
  not cut.
- `ClimateNA <version> changes <type> outputs`: see “Adding a year”
  below.
- `<zip>: not public: ...`: the object was stored private (e.g. the
  upload lost its `public-read` setting); the index won’t point at it. A
  rerun uploads it again with `--s3-acl public-read`; if the error comes
  back, the remote or the bucket keeps objects private: check them.
- `<zip>: the public object's MD5 and size ... differ from the zip's`:
  the upload was corrupted; with `replace_changed = TRUE` a rerun
  uploads the zip again.
- `<zip>: rclone couldn't upload ...` or `couldn't list ...`: rclone’s
  own message follows (keys, network, quota).
- `<zip>: a released index refers to ...`: the zip changed, but a
  shipped index points at its object; see “Uploading”.

Fix the cause and run `tar_make()` again. Only what failed reruns. Every
run also re-checks each batch’s output folders, so a deleted or damaged
folder is found and rerun.

## Adding a year

Each new year of data comes with a new ClimateNA release. Each
resolution is a release of its own, so every change below goes into both
`release.yml` (3 arcmin) and `release-1arcmin.yml` (a test checks that
they differ only in `release_id` and `dem_resolution`), and the pipeline
runs once for each, with that resolution’s `release_file`, `dem_dir` and
`out_root` in `_local.R`.

1.  Unpack the new ClimateNA next to the old one, and point
    `climatena_dir` in `_local.R` at it.
2.  In both release files, set a new `release_id`
    (e.g. `cna-v7.80-3arcmin` and `cna-v7.80-1arcmin`), `climatena_exe`,
    `climatena_version`, and extend `historical_years`. Leave
    `min_version` alone.
3.  In `R/available.R`, extend the historical years in
    [`available()`](https://predictiveecology.github.io/climateData/reference/available.md).
4.  Run the pipeline as above (dry run first), once per resolution, and
    ship both indexes.

Before any batch runs, `compat_<type>` reruns a sample of the stored
outputs with the new ClimateNA (tiles 6, 39 and 77 when present; each
tile’s first and last year or period) and compares them with the stored
ones:

- **compatible** (the same files, at most 1 in 100,000 cells differ, and
  none by more than 1): the stored outputs are kept, only the new year
  runs, and only the zips for the decade that gained the year are cut
  and uploaded. Every other zip reuses the previous release’s object.
- **changed**: the pipeline stops with a message naming the type. If the
  differences are real, regenerate that type: set its `min_version` to
  the new version in `release.yml` and run again. Every period of that
  type is then rerun with the new ClimateNA, and all its zips are
  uploaded as new objects under the new release’s prefix.

## Adding a GCM or SSP

Add it to `gcms` or `ssps` in both release files, and to the lists in
[`available()`](https://predictiveecology.github.io/climateData/reference/available.md)
(`R/available.R`), then run the pipeline for each resolution. Only the
new scenario’s batches run; existing scenarios are untouched.

## Access to the bucket

The archives are in the `predictiveecology` bucket of a project on the
Alliance’s Arbutus cloud. Anyone can read them over HTTPS; uploading
needs membership in that project and S3 keys (EC2 credentials) for
rclone. Create the keys once, on the machine that will upload:

1.  In the Arbutus dashboard, with the project selected, create an
    application credential (*Identity*, *Application Credentials*) with
    *Unrestricted* ticked: a restricted one can’t create EC2 keys.
    Download its OpenStack RC file. Keep the application credential: EC2
    keys made through it may stop working without it.

2.  In a new shell, with no other `OS_` variables set:

    ``` sh
    pipx install python-openstackclient
    source app-cred-<name>-openrc.sh
    openstack ec2 credentials create
    ```

    Keep the access key and secret in a password manager. (The project’s
    own RC file, which asks for your password, returns HTTP 401 on the
    current Arbutus cloud.)

3.  Set up an rclone remote with them: `rclone config`, a new remote of
    type `s3`, provider `Other`, the two keys, endpoint
    `https://object-arbutus.alliancecan.ca`, `acl` `public-read`, and,
    under the advanced options, `force_path_style = true`. Name it as in
    `rclone_remote` (`arbutus` by default). `rclone lsd arbutus:` should
    list `predictiveecology`.

The keys stay in rclone’s configuration on that machine; never put them
in the repository.

## Uploading

Set `dry_run = FALSE` in `_local.R` for the real run. Each zip is, in
order of preference:

- **reused**: the previous release’s index (`previous_index`; by default
  the index shipped in the package checkout) has the identical zip (same
  path and MD5) in this bucket, and that object is still there, public,
  with that MD5;
- **found**: the zip’s key already holds it, from an interrupted run;
- **updated**: the key holds another MD5, because the zip was rebuilt.
  Only with `replace_changed = TRUE` in `_local.R`, and never for an
  object the previous release’s index refers to: installed copies of
  that release check each download against the index’s MD5, so replacing
  it would break them. A fix to released data needs a new `release_id`.
  Otherwise the upload stops with an error naming the zip;
- **uploaded** as a new object.

Every object is uploaded public (`--s3-acl public-read`: new objects are
private otherwise) and in a single part, so its ETag is its MD5. After
each upload, the pipeline fetches the object’s headers anonymously, as a
user’s download would, and stops naming the zip unless it is public with
the zip’s MD5 and size. The pipeline never deletes an object. Set
`replace_changed` for the one run that needs it, then back to `FALSE`.

## The release’s objects in the bucket

Each zip is the object

    <prefix>/<release_id>/<type>[/<gcm>_ssp<ssp>]/<subset>/<zip>

for example
`climateData/cna-v7.70-3arcmin/future/CanESM5_ssp245/MSY/39_CanESM5_245_MSY_2050.zip`,
at `<endpoint>/<container>/<key>` (`base_url` in the index, then the
key). The index’s `zipfile` column holds the path below the release;
`key` holds the whole key. A release’s prefix holds only the zips that
release uploaded; reused zips stay under the release that first uploaded
them. Don’t delete an old release’s objects while any shipped index
still points at them.

## The bucket’s catalogue

The bucket has a browsable catalogue: an `index.html` in every folder,
at `<endpoint>/<container>/index.html`. After a run whose uploads
changed, the `catalogue` target rewrites it with buckethost’s
`generateIndexes()`, through the same rclone remote. It lists the bucket
and rewrites every page outside the excluded folders, including those of
the bucket’s other data, so its heading, disclaimer, footer and excluded
folders (`catalogue` in `release.yml`) must match the settings the
bucket’s other users run it with; agree any change with them. It doesn’t
run in a dry run. Folders listed under `exclude` get no pages; the live
catalogue leaves out `wbi/`, whose 2.9 million objects would make a
refresh take about 18 hours instead of minutes. If it fails, the error
is in `report.csv` and the archives are unaffected; rerun with
`targets::tar_invalidate(catalogue)` and `tar_make()`.

## Shipping a release

1.  Verify the release (below).

2.  Copy the index into the package, named for the release’s
    `dem_resolution` (the package ships one index per resolution;
    `options(climateData.resolution)` chooses which one users read):

    ``` r

    file.copy("/path/to/out_root/ClimateNA_tiles.sqlite", "inst/extdata/ClimateNA_tiles_1arcmin.sqlite",
              overwrite = TRUE) # the 1 arcmin release's out_root; _3arcmin for the 3 arcmin one
    climateDataRelease() # after devtools::load_all(): shows the new release_id
    ```

    Do the same for the other resolution’s `out_root`.

3.  Update
    [`available()`](https://predictiveecology.github.io/climateData/reference/available.md)
    if you haven’t, add a `NEWS.md` entry, and bump the version.

4.  Run `devtools::test()` and `devtools::check()` on a compute node,
    then open a pull request into `development`.

5.  Once it is released, update the modules that depend on the data
    (e.g. canClimateData’s version requirement).

The copied index becomes the next release’s `previous_index`.

## Verifying a release

The pipeline checks each zip’s contents when it cuts it, and each
object’s MD5 when it uploads it, so a release whose objects all still
carry the index’s MD5s holds the archives the pipeline checked. Before
copying the index into the package, compare the bucket with it once, on
a compute node:

``` r

idx <- DBI::dbConnect(RSQLite::SQLite(), "/path/to/out_root/ClimateNA_tiles.sqlite")
a <- DBI::dbGetQuery(idx, "SELECT key, md5, size FROM archives")
DBI::dbDisconnect(idx)
ls <- jsonlite::fromJSON(system2(
  "rclone",
  c("lsjson", "-R", "--hash", "--files-only", "arbutus:predictiveecology/climateData"),
  stdout = TRUE
))
objs <- data.frame(key = paste0("climateData/", ls$Path), md5 = ls$Hashes$md5, size = ls$Size)
m <- merge(a, objs, by = "key", all.x = TRUE, suffixes = c("", "_bucket"))
stopifnot(!anyNA(m$md5_bucket), m$md5 == m$md5_bucket, m$size == m$size_bucket)
```

Then check a random sample of the objects anonymously
(e.g. `curl -sI <url>` gives `200` and an ETag equal to the MD5), and
run
[`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
once for each archive type on a machine with no credentials.
