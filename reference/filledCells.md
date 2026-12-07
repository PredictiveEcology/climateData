# Land cells filled from a nearby point

ClimateNA writes no values at some land cells: its future climate data
miss some coastal cells, and a few cells get no values at all. In the
archives, each such cell holds ClimateNA's values for the nearest land
cell it covers (a median of about 2 km away at 1 arcmin, 3.5 km at 3
arcmin), computed at the empty cell's own elevation. `filledCells()`
lists those cells in the data release in use (see
[`ClimateNA_tiles_sqlite()`](https://predictiveecology.github.io/climateData/reference/ClimateNA_tiles_data.md)),
so they can be mapped, or masked out of an analysis.

## Usage

``` r
filledCells(studyArea = NULL, tiles = NULL)
```

## Arguments

- studyArea:

  optional `sf`, `sfc` or `SpatVector` polygon(s), in any CRS: only
  cells inside are returned.

- tiles:

  optional integer tile IDs.

## Value

an `sf` of points (the cells' centres, EPSG:4326) with columns `class`,
`tile`, `cell` (the cell number in the tile's grid, row by row from the
top left), `elev` (the cell's elevation, m), `filled`, `src_lon` and
`src_lat` (where ClimateNA was run) and `km` (the distance to it). No
rows for a data release without filled cells.

## Details

`class` says which archives a cell was filled in: `"historical"`
(historical years and normals) or `"future"` (future years and normals).
A cell with `filled = FALSE` had no covered land cell within reach, and
has no values.

## Examples

``` r
# \donttest{
fc <- filledCells()
table(fc$class, fc$filled)
#>             
#>              FALSE TRUE
#>   future       138 2890
#>   historical   227 1673
# }
```
