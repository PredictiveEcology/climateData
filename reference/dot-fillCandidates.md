# Candidate sources for land cells ClimateNA leaves empty

For each target (a land cell with no ClimateNA values), the nearest land
cells that have values, within `maxKm` (geodesic distance), nearest
first.

## Usage

``` r
.fillCandidates(targets, sources, maxKm, maxCandidates = 10L)
```

## Arguments

- targets, sources:

  data.frames with `id`, `lon` and `lat` (cell centres, degrees).

- maxKm:

  numeric. Farthest a source may be, in km.

- maxCandidates:

  integer. Most candidates kept per target.

## Value

data.frame with `id` (the target's), `rank` (1 = nearest), `src_lon`,
`src_lat` and `km`; a target with no source within `maxKm` has no rows.
