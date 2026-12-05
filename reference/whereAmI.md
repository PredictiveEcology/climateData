# Identify ClimateNA tiles overlapping a study area

Identify ClimateNA tiles overlapping a study area

## Usage

``` r
whereAmI(studyArea)
```

## Arguments

- studyArea:

  an `sf` or `SpatVect` polygon delineating the boundaries of the study
  area. typically used to crop/mask rasters when `rasterToMatch` is not
  supplied. passed to
  [`reproducible::postProcessTo()`](https://reproducible.predictiveecology.org/reference/postProcessTo.html).

## Value

integer. vector of tile IDs.
