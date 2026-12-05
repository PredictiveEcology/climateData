# Create raster stacks of climate variables

Produce a `SpatRaster` object corresponding to a single climate
variable, with layers corresponding to climate years or periods.

Each month's value (April to October) is the previous month's value,
updated by this month's weather: drying adds to it and rain removes a
fraction of it. For April, the previous value is last October's, reduced
by the winter's precipitation (November to March) as in
`cffdrs::overwinter_drought_code()`. So earlier months, and last year,
carry through, fading with each rain. `calcMDC()` instead starts every
month from 0, so it measures each month's weather alone. A year's value
is the average of the May to September mid-month values (a month's
mid-month value is the mean of its start and end values).

## Usage

``` r
calcAsIs(stacks, layers, .dots = NULL)

calcMDC(stacks, layers, .dots = NULL)

calcCumMDC(stacks, layers, .dots = NULL)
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

- .dots:

  named list of additioonal arguments to pass to `fun`

## Value

A `SpatRaster` object for a single climate variable, with layers
corresponding to year or period.

## Details

- `calcAsIs()` returns the climate variable without modification;

- `calcMDC()` calculates Monthly Drought Code (MDC) from `Tmax` and
  `PPT` for April-September;

Years must be consecutive, because each year starts from the previous
one. The first year starts at 15 (a fully wet spring), so the first few
years are approximate: supply spin-up years before those you need.
[`climateLayers()`](https://predictiveecology.github.io/climateData/reference/climateLayers.md)
does this for `"cumMDC"`. Layers are returned for every supplied year.

Needs monthly `PPT01`-`PPT12` and `Tmax04`-`Tmax10`.

## Author

Alex Chubaty, Ian Eddy, Tati Micheletti
