## A small tile index in the current schema, for tests that mock ClimateNA_tiles_sqlite():
## historical MSY for tile 39, 2011-2020 in one zip of release r1 and 2021 in a zip that r1 reuses
## from release r0, both under the bucket URL https://h/c:b. Removed when `env` ends.
testIndexKeys <- c(
  r1 = "climateData/r1/historical/MSY/39_MSY_2011.zip",
  r0 = "climateData/r0/historical/MSY/39_MSY_2021.zip"
)
testIndexMd5 <- c(r1 = strrep("1", 32), r0 = strrep("0", 32))

local_test_index <- function(env = parent.frame()) {
  f <- file.path(withr::local_tempdir(.local_envir = env), "ClimateNA_tiles.sqlite")
  x <- ClimateNA_sql(f, "historical") # the tile table, the archives table and the view
  db <- x$db
  .archivesUpsert(
    db,
    data.frame(
      key = unname(testIndexKeys),
      type = "historical",
      zipfile = sub("^climateData/r[01]/", "", testIndexKeys),
      md5 = unname(testIndexMd5),
      n_files = 1L,
      size = 1,
      verified = NA_real_
    )
  )
  ids <- DBI::dbGetQuery(db, "SELECT id, key FROM archives")
  DBI::dbAppendTable(
    db,
    "tiles_historical",
    data.frame(
      msy = "MSY",
      year = 2011:2021,
      tileid = 39L,
      archive = ids$id[match(rep(testIndexKeys, c(10, 1)), ids$key)]
    )
  )
  .releaseCreate(db)
  .releaseWrite(
    db,
    data.frame(
      release_id = "r1",
      climatena_version = "7.70",
      dem_resolution = "3arcmin",
      base_url = "https://h/c:b",
      created = 0
    )
  )
  DBI::dbDisconnect(db)
  f
}
