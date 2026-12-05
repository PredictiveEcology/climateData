# Download and extract multiple archives per tile (by decade)

Download and extract multiple archives per tile (by decade)

## Usage

``` r
getClimateTiles(tile, climateURLs, climatePath, needVars = NULL)
```

## Arguments

- tile:

  integer. tile id (e.g., the output of
  [`tileID()`](https://predictiveecology.github.io/climateData/reference/tileID.md)).

- climateURLs:

  list of data frames of tile archives (`url` and `md5`, as returned by
  [`getClimateURLs()`](https://predictiveecology.github.io/climateData/reference/getClimateURLs.md)),
  named by tile id.

- climatePath:

  character string specifying the directory path to put climate data.

- needVars:

  A character vector of the climate variables to extract from the zip
  files, with a prefix of either `historical_` or `future_`. e.g.,
  `c("historical_CMD_sm", "future_CMD_sp")`. If `NULL`, the default,
  then all files will be extracted.

## Value

(invisibly) a list with one element per tile, of no use:
`getClimateTiles()` is called for its side effect, the tile's archives
downloaded to and extracted in `<climatePath>/<tile>`.
