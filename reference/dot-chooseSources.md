# Choose each target's source: the nearest candidate ClimateNA gives values at

Tries every target's nearest candidate in one `check`, then the next
candidate for the targets whose check gave no values, and so on until
each has a source or has no candidates left.

## Usage

``` r
.chooseSources(candidates, check, ids = unique(candidates$id))
```

## Arguments

- candidates:

  data.frame from
  [`.fillCandidates()`](https://predictiveecology.github.io/climateData/reference/dot-fillCandidates.md).

- check:

  function taking rows of `candidates` (one per target) and returning
  the `id`s whose source gave values (a ClimateNA point-mode run, in the
  pipeline).

- ids:

  character. All targets, including any without candidates.

## Value

data.frame with `id`, `src_lon`, `src_lat` and `km`, one row per id;
`NA` source and `km` for a target left without one.
