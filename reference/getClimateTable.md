# Extract a table from the ClimateNA sqlite database

Reads the tile index of the data release that
`options(climateData.resolution)` selects (see
[`ClimateNA_tiles_sqlite()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_tiles_data.md)).

## Usage

``` r
getClimateTable(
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

`data.frame`

## Examples

``` r
(getClimateTable(type = "historical", tile = 1, msy = "M", years = 2011:2020))
#> # A tibble: 10 × 10
#>       id msy    year tileid created             zipfile  archived key   uploaded
#>    <int> <chr> <int>  <int> <dttm>              <chr>       <dbl> <chr>    <dbl>
#>  1   448 M      2011      1 2026-11-06 04:20:56 histori…   1.79e9 clim…   1.80e9
#>  2   449 M      2012      1 2026-11-06 04:38:24 histori…   1.79e9 clim…   1.80e9
#>  3   450 M      2013      1 2026-11-06 04:55:10 histori…   1.79e9 clim…   1.80e9
#>  4   451 M      2014      1 2026-11-06 05:12:18 histori…   1.79e9 clim…   1.80e9
#>  5   452 M      2015      1 2026-11-06 05:29:43 histori…   1.79e9 clim…   1.80e9
#>  6   453 M      2016      1 2026-11-06 05:47:02 histori…   1.79e9 clim…   1.80e9
#>  7   454 M      2017      1 2026-11-06 06:04:18 histori…   1.79e9 clim…   1.80e9
#>  8   455 M      2018      1 2026-11-06 06:21:35 histori…   1.79e9 clim…   1.80e9
#>  9   456 M      2019      1 2026-11-06 06:39:03 histori…   1.79e9 clim…   1.80e9
#> 10   483 M      2020      1 2026-11-06 04:03:30 histori…   1.79e9 clim…   1.80e9
#> # ℹ 1 more variable: climatena_version <chr>
(getClimateTable(type = "future", tile = 1, msy = "Y", years = 2051:2060,
                 gcm = "CanESM5", ssp = 370))
#> # A tibble: 10 × 12
#>       id gcm     ssp   msy    year tileid created             zipfile   archived
#>    <int> <chr>   <chr> <chr> <int>  <int> <dttm>              <chr>        <dbl>
#>  1   538 CanESM5 370   Y      2051      1 2026-11-06 15:18:27 future/C…   1.79e9
#>  2   539 CanESM5 370   Y      2052      1 2026-11-06 15:32:18 future/C…   1.79e9
#>  3   540 CanESM5 370   Y      2053      1 2026-11-06 15:46:17 future/C…   1.79e9
#>  4   541 CanESM5 370   Y      2054      1 2026-11-06 16:01:07 future/C…   1.79e9
#>  5   542 CanESM5 370   Y      2055      1 2026-11-06 16:15:58 future/C…   1.79e9
#>  6   543 CanESM5 370   Y      2056      1 2026-11-06 16:30:01 future/C…   1.79e9
#>  7   544 CanESM5 370   Y      2057      1 2026-11-06 16:44:43 future/C…   1.79e9
#>  8   545 CanESM5 370   Y      2058      1 2026-11-06 16:58:45 future/C…   1.79e9
#>  9   546 CanESM5 370   Y      2059      1 2026-11-06 17:12:41 future/C…   1.79e9
#> 10   577 CanESM5 370   Y      2060      1 2026-11-06 15:04:47 future/C…   1.79e9
#> # ℹ 3 more variables: key <chr>, uploaded <dbl>, climatena_version <chr>
(getClimateTable(type = "historical_normals", tile = 1, msy = "Y"))
#> # A tibble: 9 × 10
#>      id msy   period  tileid created             zipfile archived key   uploaded
#>   <int> <chr> <chr>    <int> <dttm>              <chr>      <dbl> <chr>    <dbl>
#> 1     1 Y     1901_1…      1 2026-11-08 06:07:21 histor…   1.79e9 clim…   1.80e9
#> 2     2 Y     1911_1…      1 2026-11-08 06:15:54 histor…   1.79e9 clim…   1.80e9
#> 3     3 Y     1921_1…      1 2026-11-08 06:24:07 histor…   1.79e9 clim…   1.80e9
#> 4     4 Y     1931_1…      1 2026-11-08 06:32:20 histor…   1.79e9 clim…   1.80e9
#> 5     5 Y     1941_1…      1 2026-11-08 06:40:28 histor…   1.79e9 clim…   1.80e9
#> 6     6 Y     1951_1…      1 2026-11-08 06:48:36 histor…   1.79e9 clim…   1.80e9
#> 7     7 Y     1971_2…      1 2026-11-08 06:56:31 histor…   1.79e9 clim…   1.80e9
#> 8     8 Y     1981_2…      1 2026-11-08 07:04:14 histor…   1.79e9 clim…   1.80e9
#> 9     9 Y     1991_2…      1 2026-11-08 07:11:59 histor…   1.79e9 clim…   1.80e9
#> # ℹ 1 more variable: climatena_version <chr>
(getClimateTable(type = "future_normals", tile = 1, msy = "Y",
                 gcm = "CanESM5", ssp = 370)) ## none yet available
#> # A tibble: 3 × 12
#>      id gcm     ssp   msy   period   tileid created             zipfile archived
#>   <int> <chr>   <chr> <chr> <chr>     <int> <dttm>              <chr>      <dbl>
#> 1     4 CanESM5 370   Y     2011_20…      1 2026-11-06 13:53:10 future…   1.79e9
#> 2     5 CanESM5 370   Y     2041_20…      1 2026-11-06 14:01:49 future…   1.79e9
#> 3     6 CanESM5 370   Y     2071_21…      1 2026-11-06 03:23:23 future…   1.79e9
#> # ℹ 3 more variables: key <chr>, uploaded <dbl>, climatena_version <chr>
```
