# Read the values ClimateNA's point mode wrote

Rows are identified by their `id1` (tile) and `id2` (cell), never by
position. A row with `-9999` in any of `vars` gave no values and is
dropped, with a warning naming its cells.

## Usage

``` r
.pointValues(file, vars)
```

## Arguments

- file:

  character. The CSV ClimateNA wrote.

- vars:

  character. The variables (columns) wanted.

## Value

list: `tile` and `cells` (integer, one per kept row) and `values`, a
character matrix (rows as `cells`, columns `vars`) holding the values as
ClimateNA wrote them.
