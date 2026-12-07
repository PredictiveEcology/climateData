# Paths to ClimateNA tile data

- `ClimateNA_tiles_sqlite()`: path to the SQLite database (the tile
  index) used to look up e.g. urls to climate data for each tile. Each
  data release has its own: one per resolution.

- `ClimateNA_tiles_gpkg()`: path to a GeoPackage file defining the tile
  locations and extents.

## Usage

``` r
ClimateNA_tiles_sqlite(
  resolution = getOption("climateData.resolution", "1arcmin")
)

ClimateNA_tiles_gpkg()
```

## Arguments

- resolution:

  character. The resolution of the data release: `"1arcmin"` or
  `"3arcmin"`. Defaults to `options(climateData.resolution)`, which is
  `"1arcmin"` unless set. Set the option in every R process that uses
  climateData: a new process (e.g. a parallel or targets worker) starts
  with the default.

## Value

character. file path.
