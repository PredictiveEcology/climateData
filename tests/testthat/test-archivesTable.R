test_that("archives table has the declared column types", {
  skip_if_not_installed("withr")
  db <- sqlite_connect_db(file.path(withr::local_tempdir(), "t.sqlite"))
  withr::defer(DBI::dbDisconnect(db))
  .archivesCreate(db)
  info <- DBI::dbGetQuery(db, "PRAGMA table_info(archives)")
  expect_equal(
    info$name,
    c("id", "key", "type", "zipfile", "md5", "n_files", "size", "archived", "verified")
  )
  expect_equal(
    info$type,
    c("INTEGER", "TEXT", "TEXT", "TEXT", "TEXT", "INTEGER", "REAL", "REAL", "REAL")
  )
  expect_equal(info$pk, c(1L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L))
})

test_that(".archivesUpsert replaces rows by key", {
  skip_if_not_installed("withr")
  db <- sqlite_connect_db(file.path(withr::local_tempdir(), "t.sqlite"))
  withr::defer(DBI::dbDisconnect(db))
  .archivesCreate(db)
  df <- data.frame(
    key = c("a", "b"),
    type = "future",
    zipfile = c("x/a.zip", "x/b.zip"),
    md5 = c("m1", "m2"),
    n_files = 265L,
    size = 3e9,
    verified = c(1.7e9, NA)
  )
  expect_equal(.archivesUpsert(db, df), 2L)
  ids <- DBI::dbGetQuery(db, "SELECT id FROM archives ORDER BY key")$id
  df$md5[1] <- "m9"
  .archivesUpsert(db, df[1, ])
  out <- DBI::dbGetQuery(db, "SELECT id, key, md5, size, verified FROM archives ORDER BY key")
  expect_identical(out$id, ids) ## the tile tables refer to it
  expect_equal(out$md5, c("m9", "m2"))
  expect_equal(out$size, c(3e9, 3e9))
  expect_equal(is.na(out$verified), c(FALSE, TRUE))
})

test_that("shipped index: one archives row per published zip", {
  skip_if_not_installed("withr")
  f <- withr::local_tempfile(fileext = ".sqlite")
  file.copy(ClimateNA_tiles_sqlite(), f)
  con <- DBI::dbConnect(RSQLite::SQLite(), f, flags = RSQLite::SQLITE_RO)
  withr::defer(DBI::dbDisconnect(con))
  skip_if_not("archives" %in% DBI::dbListTables(con), "archives table not yet filled")
  types <- intersect(.allowedClimateTypes, DBI::dbListTables(con))
  keys <- DBI::dbGetQuery(con, paste("SELECT key FROM", types, collapse = " UNION "))$key
  a <- DBI::dbGetQuery(con, "SELECT key, md5, verified FROM archives")
  ## NA on both sides would still be set-equal
  expect_false(anyNA(keys))
  expect_false(anyNA(a$key))
  expect_setequal(a$key, keys)
  expect_match(a$md5, "^[0-9a-f]{32}$")
  expect_false(anyNA(a$verified))
  expect_match(.indexBaseUrl(f), "^https://object-arbutus[.]alliancecan[.]ca/")
  ## the normalized index: rows refer to archives by id (it was 52 MB with paths in every row)
  expect_true(DBI::dbExistsTable(con, "tiles_historical"))
  expect_lt(file.size(f), 25e6)
})

## Each tile table row refers to its archive by id (tiles_<type>.archive); a view with the type's
## name gives readers the archive's object key (see release.base_url), path and times, as the tile
## tables themselves held them before the index was normalized (a third of the size).
test_that("tile tables hold an archive id; views give readers the archive's columns", {
  skip_if_not_installed("withr")
  f <- file.path(withr::local_tempdir(), "t.sqlite")
  archive <- c("zipfile", "archived", "key", "uploaded")
  for (type in c("historical", "historical_normals", "future", "future_normals")) {
    x <- ClimateNA_sql(f, type)
    when <- if (endsWith(type, "_normals")) "period" else "year"
    scenario <- if (startsWith(type, "future")) c("gcm", "ssp")
    expect_identical(
      DBI::dbListFields(x$db, type),
      c("id", scenario, "msy", when, "tileid", "created", archive, "climatena_version")
    )
    base <- DBI::dbListFields(x$db, paste0("tiles_", type))
    expect_contains(base, "archive")
    expect_false(any(c(archive, "gid") %in% base))
    DBI::dbDisconnect(x$db)
  }
})

test_that("index tables declare a climatena_version column", {
  skip_if_not_installed("withr")
  f <- file.path(withr::local_tempdir(), "t.sqlite")
  for (type in c("historical", "historical_normals", "future", "future_normals")) {
    x <- ClimateNA_sql(f, type)
    expect_contains(DBI::dbListFields(x$db, type), "climatena_version")
    DBI::dbDisconnect(x$db)
  }
})
