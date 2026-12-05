# Write values into empty cells of a ClimateNA ASCII grid, in place

Replaces the text of each listed cell, which must be the file's
`NODATA_value`, with the given value, as ClimateNA's point mode wrote
it. Every other byte is left as ClimateNA wrote it, and the file keeps
its modification time (see
[`.maskAsc()`](https://predictiveecology.github.io/climateData/reference/dot-maskAsc.md)).
Stops, leaving the file unchanged, if a listed cell has a value
(ClimateNA's own values are never overwritten) or a given value is
missing (`-9999` or the file's `NODATA_value`).

## Usage

``` r
.fillAsc(file, fill)
```

## Arguments

- file:

  character. A ClimateNA `.asc` file.

- fill:

  list: `grid` (as from
  [`.maskCells()`](https://predictiveecology.github.io/climateData/reference/dot-maskCells.md))
  for the file's tile; `cells`, the cell numbers to fill; `values`,
  character, one per cell.

## Value

`TRUE` if the file changed, else `FALSE`, invisibly.
