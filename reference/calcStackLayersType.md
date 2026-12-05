# Determine the type of climate variables

Determine the type of climate variables

## Usage

``` r
calcStackLayersType(stacks, layers)
```

## Arguments

- stacks:

  named list of `SpatRaster` objects. names should correspond to
  `<type>_<year>` or `<type>_<period>`, where `type` is one of
  "historical" or "future"; and `year` or `period` correspond to a
  climate year or climate period, respectively.

- layers:

  layer names (matching ClimateNA variable names) to check for in each
  element of `stacks`.

## Value

character string indicating the type (one of "historical" or "future")
