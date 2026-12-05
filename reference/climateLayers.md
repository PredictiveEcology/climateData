# Helper to set up the required layers for canClimateData

A constructor of the list to pass to `canClimateData` SpaDES module, and
`prepClimateLayers` function.

## Usage

``` r
climateLayers(
  .climVars = "CMD_sm",
  historical = TRUE,
  projected = TRUE,
  fun = quote(calcAsIs),
  historicalYears = 1991:2022,
  projectedYears = 2011:2100,
  spinupYears = 5L
)
```

## Arguments

- .climVars:

  Character vector. This should be a vector naming the climate layers of
  interest, as specified in the Climate NA web page documentation. See:
  <https://climatena.ca/Help2#_var>

- historical:

  Logical. If `TRUE`, then include historical data in the download.

- projected:

  Logical. If `TRUE`, then include projected data in the download.

- fun:

  A quoted function name, e.g., `quote(calcAsIs)`, which is the default.
  No other examples have been used and may not work.

- historicalYears:

  Integer vector of the historical years to request. The latest year
  available as tiles is given by
  [`latestHistoricalYear()`](https://predictiveecology.github.io/climateData/reference/latestHistoricalYear.md).

- projectedYears:

  Integer vector of the projected years to request.

- spinupYears:

  Integer. For `"cumMDC"` only: how many years before the first
  requested year to also request, so the year-to-year recursion in
  [`calcCumMDC()`](https://predictiveecology.github.io/climateData/reference/calcVars.md)
  has settled by then. Limited to the first year available.

## Value

A named list of named lists that can be passed to the `sim` object named
`climateLayers`, which is an input requirement for `canClimateData`
SpaDES module.

## Details

The canClimateData module requires a particular format to specify which
climater layers to download. For example:

    climateVariables = list(
      historical_CMDsm = list(
        vars = "historical_CMD_sm",
        fun = quote(calcAsIs),
        .dots = list(historical_years = 1991:2022)
      ),
      projected_CMDsm = list(
        vars = "future_CMD_sm",
        fun = quote(calcAsIs),
        .dots = list(future_years = 2011:2100)
      )
    )

`"cumMDC"` in `.climVars` is not a ClimateNA variable: it is derived by
[`calcCumMDC()`](https://predictiveecology.github.io/climateData/reference/calcVars.md)
from monthly `PPT01`-`PPT12` and `Tmax04`-`Tmax10`, with `spinupYears`
extra years before the first one.

The above shows that it must be a list of lists, where the names of the
list elements must have one underscore, but the variables of the same
climate layers may need two underscores. Similarly, the default function
to pass to `prepClimateLayers` is `calcAsIs`, but this is not set by
default, so the list must specify this. Finally, the hidden list
element, `.dots` ("dot dots") must be present and must be a list of
named years for data, and it must use the prefix `future` when it is
about climate projections.
