# Extract a table from the ClimateNA sqlite databose

Extract a table from the ClimateNA sqlite databose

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
#>  1   448 M      2011      1 2026-11-05 12:27:23 histori…   1.79e9 clim…   1.80e9
#>  2   449 M      2012      1 2026-11-05 12:29:40 histori…   1.79e9 clim…   1.80e9
#>  3   450 M      2013      1 2026-11-05 12:32:04 histori…   1.79e9 clim…   1.80e9
#>  4   451 M      2014      1 2026-11-05 12:34:33 histori…   1.79e9 clim…   1.80e9
#>  5   452 M      2015      1 2026-11-05 12:37:02 histori…   1.79e9 clim…   1.80e9
#>  6   453 M      2016      1 2026-11-05 12:39:18 histori…   1.79e9 clim…   1.80e9
#>  7   454 M      2017      1 2026-11-05 12:41:47 histori…   1.79e9 clim…   1.80e9
#>  8   455 M      2018      1 2026-11-05 12:44:24 histori…   1.79e9 clim…   1.80e9
#>  9   456 M      2019      1 2026-11-05 12:46:59 histori…   1.79e9 clim…   1.80e9
#> 10   483 M      2020      1 2026-11-05 12:25:05 histori…   1.79e9 clim…   1.80e9
#> # ℹ 1 more variable: climatena_version <chr>
(getClimateTable(type = "future", tile = 1, msy = "Y", years = 2051:2060,
                 gcm = "CanESM5", ssp = 370))
#> # A tibble: 10 × 12
#>       id gcm     ssp   msy    year tileid created             zipfile   archived
#>    <int> <chr>   <chr> <chr> <int>  <int> <dttm>              <chr>        <dbl>
#>  1   538 CanESM5 370   Y      2051      1 2026-11-04 22:39:04 future/C…   1.79e9
#>  2   539 CanESM5 370   Y      2052      1 2026-11-04 22:40:46 future/C…   1.79e9
#>  3   540 CanESM5 370   Y      2053      1 2026-11-04 22:42:29 future/C…   1.79e9
#>  4   541 CanESM5 370   Y      2054      1 2026-11-04 22:44:11 future/C…   1.79e9
#>  5   542 CanESM5 370   Y      2055      1 2026-11-04 22:45:54 future/C…   1.79e9
#>  6   543 CanESM5 370   Y      2056      1 2026-11-04 22:47:35 future/C…   1.79e9
#>  7   544 CanESM5 370   Y      2057      1 2026-11-04 22:49:17 future/C…   1.79e9
#>  8   545 CanESM5 370   Y      2058      1 2026-11-04 22:50:59 future/C…   1.79e9
#>  9   546 CanESM5 370   Y      2059      1 2026-11-04 22:52:37 future/C…   1.79e9
#> 10   577 CanESM5 370   Y      2060      1 2026-11-04 22:36:53 future/C…   1.79e9
#> # ℹ 3 more variables: key <chr>, uploaded <dbl>, climatena_version <chr>
(getClimateTable(type = "historical_normals", tile = 1, msy = "Y"))
#> # A tibble: 9 × 10
#>      id msy   period  tileid created             zipfile archived key   uploaded
#>   <int> <chr> <chr>    <int> <dttm>              <chr>      <dbl> <chr>    <dbl>
#> 1     1 Y     1901_1…      1 2026-11-05 12:16:07 histor…   1.79e9 clim…   1.80e9
#> 2     2 Y     1911_1…      1 2026-11-05 12:17:16 histor…   1.79e9 clim…   1.80e9
#> 3     3 Y     1921_1…      1 2026-11-05 12:18:23 histor…   1.79e9 clim…   1.80e9
#> 4     4 Y     1931_1…      1 2026-11-05 12:19:35 histor…   1.79e9 clim…   1.80e9
#> 5     5 Y     1941_1…      1 2026-11-05 12:20:47 histor…   1.79e9 clim…   1.80e9
#> 6     6 Y     1951_1…      1 2026-11-05 12:21:58 histor…   1.79e9 clim…   1.80e9
#> 7     7 Y     1971_2…      1 2026-11-05 12:23:08 histor…   1.79e9 clim…   1.80e9
#> 8     8 Y     1981_2…      1 2026-11-05 12:24:18 histor…   1.79e9 clim…   1.80e9
#> 9     9 Y     1991_2…      1 2026-11-05 12:25:26 histor…   1.79e9 clim…   1.80e9
#> # ℹ 1 more variable: climatena_version <chr>
(getClimateTable(type = "future_normals", tile = 1, msy = "Y",
                 gcm = "CanESM5", ssp = 370)) ## none yet available
#> # A tibble: 3 × 12
#>      id gcm     ssp   msy   period   tileid created             zipfile archived
#>   <int> <chr>   <chr> <chr> <chr>     <int> <dttm>              <chr>      <dbl>
#> 1     4 CanESM5 370   Y     2011_20…      1 2026-11-05 16:16:19 future…   1.79e9
#> 2     5 CanESM5 370   Y     2041_20…      1 2026-11-05 16:17:29 future…   1.79e9
#> 3     6 CanESM5 370   Y     2071_21…      1 2026-11-05 16:18:35 future…   1.79e9
#> # ℹ 3 more variables: key <chr>, uploaded <dbl>, climatena_version <chr>
```
