# Identify the climate data release in use

climateData ships one tile index per data release of the ClimateNA
archives in the Arbutus bucket, one per resolution;
`options(climateData.resolution)` chooses which is used (see
[`ClimateNA_tiles_sqlite()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_tiles_data.md)).
Use this to tell releases apart, e.g. in the cache key of code that
caches
[`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
results, so a new data release, or the other resolution, isn't served
from an old cache.

## Usage

``` r
climateDataRelease()
```

## Value

a list with `release_id` (e.g. `"cna-v7.70-1arcmin"`),
`climatena_version` (the ClimateNA release that produced the data) and
`dem_resolution` (e.g. `"1arcmin"`). Indexes made before releases were
recorded (before climateData 2.3.0) give `release_id = "pre-2.3.0"`.

## Examples

``` r
climateDataRelease()$release_id
#> [1] "cna-v7.70-1arcmin"
```
