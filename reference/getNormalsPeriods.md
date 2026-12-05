# Get historical or future climate normals periods

Get historical or future climate normals periods

## Usage

``` r
getNormalsPeriods(type = NULL, tile = NULL, msy = "Y", gcm = NULL, ssp = NULL)
```

## Arguments

- type:

  character. denotes the table in the sqlite database to access. one of
  'historical', 'future', 'historical_normals', or 'future_normals'.

- tile:

  integer. tile id (e.g., the output of
  [`tileID()`](https://predictiveecology.github.io/climateData/reference/tileID.md)).

- msy:

  character. one of 'MSY', 'M', or 'Y', corresponding to all, monthly,
  or yearly data.

- gcm:

  character. name of GCM available in ClimateNA.

- ssp:

  integer. one of the available SSPs in ClimateNA (e.g., `370` or `585`)

## Value

character.
