# Connect to a table of the ClimateNA tile index

A type's rows are in the table `tiles_<type>`, each referring to its
archive (the `archives` table) by id. The view named for the type gives
each row with its archive's `zipfile`, `archived`, `key` and `uploaded`
(the archive's `verified`), and is what `df` reads. With
`readonly = FALSE`, the tables and the view are created when missing;
rows are written to `tiles_<type>`.

## Usage

``` r
ClimateNA_sql(dbfile, type, readonly = FALSE)
```

## Arguments

- dbfile:

  path to `.sqlite` database file

- type:

  character. denotes the table in the sqlite database to access. one of
  'historical', 'future', 'historical_normals', or 'future_normals'.

- readonly:

  logical. If `TRUE`, open the database read-only (it is never written
  to, and a missing table is not created). Use for lookups, so that many
  processes can read one database at once.

## Value

named list containing: - `db`, the database connection; - `df`, a lazy
`tbl_dbi` object of the type's view (see `dbplyr`).
