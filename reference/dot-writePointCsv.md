# Write a ClimateNA point-mode input file

One row per point: `id1` the tile, `id2` the cell, `lat`/`long` the
source location and `elev` the target cell's elevation, written as given
(the DEM's text, unrounded). Lines end in CRLF, as ClimateNA's own
examples do.

## Usage

``` r
.writePointCsv(file, df)
```

## Arguments

- file:

  character. The CSV to write.

- df:

  data.frame with `tile`, `cell`, `src_lat`, `src_lon` and `elev`
  (character).

## Value

`file`, invisibly.
