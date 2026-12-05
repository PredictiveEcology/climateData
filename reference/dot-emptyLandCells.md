# Land cells still empty in a period folder

A ClimateNA output is empty in all its variables at once, so `MAT.asc`
tells.

## Usage

``` r
.emptyLandCells(dir, land, grid)
```

## Arguments

- dir:

  character. One period's folder, extracted.

- land:

  integer. The tile's land cells (as from
  [`.maskCells()`](https://predictiveecology.github.io/climateData/reference/dot-maskCells.md)).

- grid:

  the tile's grid.

## Value

integer: the land cells whose `MAT.asc` value is NODATA.
