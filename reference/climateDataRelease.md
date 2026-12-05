# Identify the climate data release behind the installed package

Each climateData release ships a tile index pointing at one release of
the ClimateNA archives in the Arbutus bucket. Use this to tell releases
apart, e.g. in the cache key of code that caches
[`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
results, so a new data release isn't served from an old cache.

## Usage

``` r
climateDataRelease()
```

## Value

a list with `release_id` (e.g. `"cna-v7.70-3arcmin"`),
`climatena_version` (the ClimateNA release that produced the data) and
`dem_resolution` (e.g. `"3arcmin"`). Indexes made before releases were
recorded (before climateData 2.3.0) give `release_id = "pre-2.3.0"`.

## Examples

``` r
climateDataRelease()$release_id
#> [1] "cna-v7.70-3arcmin"
```
