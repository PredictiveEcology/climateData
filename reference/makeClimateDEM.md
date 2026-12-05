# Create a DEM for use with `ClimateNA`

**Windows only** due to limitations using `ClimateNA` with non-Windows
created DEMs.

## Usage

``` r
makeClimateDEM(
  studyArea,
  arcSecRes = c(180, 180),
  bufferArcSec = 180,
  DEMdestinationPath,
  destinationPath,
  filename2
)
```

## Arguments

- studyArea:

  an `sf` or `SpatVect` polygon delineating the boundaries of the study
  area. typically used to crop/mask rasters when `rasterToMatch` is not
  supplied. passed to
  [`reproducible::postProcessTo()`](https://reproducible.predictiveecology.org/reference/postProcessTo.html).

- arcSecRes:

  the resolution of the output DEM in arcseconds

- bufferArcSec:

  numeric, arcseconds by which to buffer the `studyArea` to ensure
  seamless coverage. Recommended to be at least the same as `res`.

- DEMdestinationPath:

  the directory to save the downloaded DEM raster

- destinationPath:

  the directory to save the output `.asc` raster

- filename2:

  the name of the output DEM without the `.asc` suffix

## Value

a DEM in ASCII format

## Author

Ian Eddy
