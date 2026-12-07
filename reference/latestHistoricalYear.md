# Latest historical year available as climate tiles

The last year for which the tile index of the data release in use (see
[`ClimateNA_tiles_sqlite()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_tiles_data.md))
lists historical climate data for every requested tile. ClimateNA's
annual releases are processed into tiles separately, so this is the
latest year that
[`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
can fetch, which can be earlier than the latest year ClimateNA itself
has published. It needs no network access.

## Usage

``` r
latestHistoricalYear(tile = NULL, msy = "MSY")
```

## Arguments

- tile:

  integer. tile ids (e.g., the output of
  [`tileID()`](https://predictiveecology.github.io/climateData/reference/tileID.md));
  `NULL` (the default) means all tiles.

- msy:

  character. one of 'MSY', 'M', or 'Y', corresponding to all, monthly,
  or yearly data.

## Value

integer

## Examples

``` r
latestHistoricalYear()
#> [1] 2025
```
