# Rewrite a `.asc` raster file to use Windows (CRLF) line-endings

ClimateNA reads DEM files only with Windows line endings. The file is
rewritten with CRLF line endings on every platform.

## Usage

``` r
rewrite_asc(f)
```

## Arguments

- f:

  character. path to a `.asc` raster file
