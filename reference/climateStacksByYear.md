# Climate Stacks by Year

Climate Stacks by Year

## Usage

``` r
climateStacksByYear(tifs, climVars, type, years)

climateStacksByPeriod(tifs, climVars, type, period)
```

## Arguments

- tifs:

  character specifying the filepaths to the climate rasters

- climVars:

  character. CLimateNA climate variables to use. see
  <https://climatena.ca/Help2#_var> for full list of variables.

- type:

  character. denotes the table in the sqlite database to access. one of
  'historical', 'future', 'historical_normals', or 'future_normals'.

- years:

  integer. consecutive data years to use (e.g., `2011:2100`).

- period:

  character. climate normal periods to use (e.g.,
  `c("1951_1980", "1981_2010")`).

## Value

list of `SpatRaster`s
