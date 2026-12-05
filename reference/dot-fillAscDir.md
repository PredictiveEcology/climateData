# Fill a period folder's empty land cells from ClimateNA's point-mode output

Writes each variable's values from `fillCsv`
([`.pointValues()`](https://predictiveecology.github.io/climateData/reference/dot-pointValues.md))
into `<dir>/<var>.asc`
([`.fillAsc()`](https://predictiveecology.github.io/climateData/reference/dot-fillAsc.md)),
for every `.asc` file in `dir`.

## Usage

``` r
.fillAscDir(dir, fillCsv, grid)
```

## Arguments

- dir:

  character. One period's folder (e.g. `Year_2020MSY`), extracted.

- fillCsv:

  character. That period's point-mode output for the folder's tile.

- grid:

  the tile's grid (as from
  [`.maskCells()`](https://predictiveecology.github.io/climateData/reference/dot-maskCells.md)).

## Value

integer: how many files changed.
