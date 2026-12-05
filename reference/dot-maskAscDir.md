# Blank cells in every ClimateNA ASCII grid below a folder, in place

Blank cells in every ClimateNA ASCII grid below a folder, in place

## Usage

``` r
.maskAscDir(dir, mask)
```

## Arguments

- dir:

  character. A folder, e.g. a batch's extracted period folders.

- mask:

  list from
  [`.maskCells()`](https://predictiveecology.github.io/climateData/reference/dot-maskCells.md)
  for the folder's tile.

## Value

integer: how many files changed.
