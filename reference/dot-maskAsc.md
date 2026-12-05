# Blank cells in a ClimateNA ASCII grid, in place

Sets the cells listed in `mask` to the file's `NODATA_value`. Only those
values' text changes: every other byte (other values, spacing, line
endings) is left as ClimateNA wrote it. A file with nothing to blank is
not rewritten. A rewritten file keeps its modification time, so zips cut
from it are byte-identical each time they are rebuilt.

## Usage

``` r
.maskAsc(file, mask)
```

## Arguments

- file:

  character. A ClimateNA `.asc` file.

- mask:

  list from
  [`.maskCells()`](https://predictiveecology.github.io/climateData/reference/dot-maskCells.md)
  for the file's tile.

## Value

`TRUE` if the file changed, else `FALSE`, invisibly.

## Details

Cells are counted in the order the values appear after the header, as
GDAL reads them, not by line: ClimateNA wraps some files' rows across
lines (e.g. 100 values, then 77) and sometimes writes a run of spaces
between two values.
