# Cells to blank in a tile's ClimateNA output

The DEM tiles mark cells with no elevation as NA, and ClimateNA writes
values for those cells anyway, computed at the wrong elevation. They are
blanked when the zips are cut, except where the cell centre lies inside
`boundary` (Canadian coast and lakeshore cells, which are kept).

## Usage

``` r
.maskCells(dem, boundary)
```

## Arguments

- dem:

  single-layer `SpatRaster`: the DEM tile, in longitude/latitude.

- boundary:

  `SpatVector` in the same coordinates: the area whose no-DEM cells are
  kept (Canada). Holes are filled first.

## Value

list: `grid`, the tile's ASCII-grid header values (named `ncols`,
`nrows`, `xllcorner`, `yllcorner`, `cellsize`); `cells`, the cell
numbers to blank (row by row from the top left, ascending); and `land`,
the cells with a DEM elevation, which the zips must have values for
(ascending).
