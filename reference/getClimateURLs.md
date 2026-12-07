# Look up the URLs for a set of climate tiles

Reads the tile index of the data release that
`options(climateData.resolution)` selects (see
[`ClimateNA_tiles_sqlite()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_tiles_data.md)).

## Usage

``` r
getClimateURLs(
  type = NULL,
  tile = NULL,
  years = NULL,
  msy = NULL,
  gcm = NULL,
  ssp = NULL
)
```

## Arguments

- type:

  character. denotes the table in the sqlite database to access. one of
  'historical', 'future', 'historical_normals', or 'future_normals'.

- tile:

  integer. tile id (e.g., the output of
  [`tileID()`](https://predictiveecology.github.io/climateData/reference/tileID.md)).

- years:

  integer. consecutive data years to use (e.g., `2011:2100`).

- msy:

  character. one of 'MSY', 'M', or 'Y', corresponding to all, monthly,
  or yearly data.

- gcm:

  character. name of GCM available in ClimateNA.

- ssp:

  integer. one of the available SSPs in ClimateNA (e.g., `370` or `585`)

## Value

list of data frames, one per tile (named by tile id), with one row per
archive: `url`, the archive's public URL, and `md5`, its MD5 checksum as
recorded in the tile index.
