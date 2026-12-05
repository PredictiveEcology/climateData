# Identify ClimateNA data available via this package

Identify ClimateNA data available via this package

## Usage

``` r
available(type)
```

## Arguments

- type:

  character. denotes the table in the sqlite database to access. one of
  'historical', 'future', 'historical_normals', or 'future_normals'.

## Examples

``` r
historical_years <- available("historical")[["years"]]
hist_nrm_prds <- available("historical_normals")[["periods"]]

future_gcms <- available("future")[["gcms"]]
future_ssps <- available("future")[["ssps"]]
future_years <- available("future")[["years"]]
future_nrm_prds <- available("future_normals")[["periods"]]
```
