# Package index

## Getting climate data

- [`prepClimateLayers()`](https://predictiveecology.github.io/climateData/reference/prepClimateLayers.md)
  : Prepare rasters for derived and 'as-is' climate variables
- [`climateLayers()`](https://predictiveecology.github.io/climateData/reference/climateLayers.md)
  : Helper to set up the required layers for canClimateData
- [`available()`](https://predictiveecology.github.io/climateData/reference/available.md)
  : Identify ClimateNA data available via this package
- [`climateDataRelease()`](https://predictiveecology.github.io/climateData/reference/climateDataRelease.md)
  : Identify the climate data release behind the installed package
- [`filledCells()`](https://predictiveecology.github.io/climateData/reference/filledCells.md)
  : Land cells filled from a nearby point
- [`latestHistoricalYear()`](https://predictiveecology.github.io/climateData/reference/latestHistoricalYear.md)
  : Latest historical year available as climate tiles
- [`whereAmI()`](https://predictiveecology.github.io/climateData/reference/whereAmI.md)
  : Identify ClimateNA tiles overlapping a study area

## Derived variables

- [`calcAsIs()`](https://predictiveecology.github.io/climateData/reference/calcVars.md)
  [`calcMDC()`](https://predictiveecology.github.io/climateData/reference/calcVars.md)
  [`calcCumMDC()`](https://predictiveecology.github.io/climateData/reference/calcVars.md)
  : Create raster stacks of climate variables
- [`calcStackLayersType()`](https://predictiveecology.github.io/climateData/reference/calcStackLayersType.md)
  : Determine the type of climate variables
- [`checkCalcStackLayers()`](https://predictiveecology.github.io/climateData/reference/checkCalcStackLayers.md)
  : Check layer names within a list of raster stacks
- [`whichMSYN()`](https://predictiveecology.github.io/climateData/reference/climVarTypes.md)
  [`whichTypes()`](https://predictiveecology.github.io/climateData/reference/climVarTypes.md)
  : Determine MSYN type of a climate variable
- [`extractTimes()`](https://predictiveecology.github.io/climateData/reference/extractTimes.md)
  : Extract historical or future years (or periods) from a climate
  variables list

## Archives and the tile index

- [`getClimateURLs()`](https://predictiveecology.github.io/climateData/reference/getClimateURLs.md)
  : Look up the URLs for a set of climate tiles
- [`getClimateTiles()`](https://predictiveecology.github.io/climateData/reference/getClimateTiles.md)
  : Download and extract multiple archives per tile (by decade)
- [`getClimateTable()`](https://predictiveecology.github.io/climateData/reference/getClimateTable.md)
  : Extract a table from the ClimateNA sqlite databose
- [`getNormalsPeriods()`](https://predictiveecology.github.io/climateData/reference/getNormalsPeriods.md)
  : Get historical or future climate normals periods
- [`ClimateNA_tiles_sqlite()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_tiles_data.md)
  [`ClimateNA_tiles_gpkg()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_tiles_data.md)
  : Paths to ClimateNA tile data

## Mosaics and stacks

- [`buildClimateMosaics()`](https://predictiveecology.github.io/climateData/reference/buildClimateMosaics.md)
  [`buildClimateMosaicsNormals()`](https://predictiveecology.github.io/climateData/reference/buildClimateMosaics.md)
  : Build climate mosaic rasters from ClimateNA tiles
- [`climateStacksByYear()`](https://predictiveecology.github.io/climateData/reference/climateStacksByYear.md)
  [`climateStacksByPeriod()`](https://predictiveecology.github.io/climateData/reference/climateStacksByYear.md)
  : Climate Stacks by Year

## Maintainer tools

For building the climate archives and the tile index.

- [`ClimateNA_sql()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_sql.md)
  : Connect to a table of the ClimateNA tile index

- [`makeClimateDEM()`](https://predictiveecology.github.io/climateData/reference/makeClimateDEM.md)
  :

  Create a DEM for use with `ClimateNA`

- [`rewrite_asc()`](https://predictiveecology.github.io/climateData/reference/rewrite_asc.md)
  :

  Rewrite a `.asc` raster file to use Windows (CRLF) line-endings

- [`tileID()`](https://predictiveecology.github.io/climateData/reference/tileID.md)
  : Get the tile ID of a DEM raster based on its filename
