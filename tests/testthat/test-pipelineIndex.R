## build_index() (data-raw/pipeline/R/index.R): the release's tile index, from the uploads. Each
## row names its archive by object key; the release table holds the bucket's base URL.

## A one-batch release (tile 39, 2011-2012) with real zips for every subset and a manifest; the
## index built from `uploads`. Returns the index path.
indexFixture <- function(uploads, env = parent.frame()) {
  pipe <- test_path("..", "..", "data-raw", "pipeline", "R")
  skip_if_not(dir.exists(pipe), "data-raw/pipeline not available")
  skip_if_not_installed("withr")
  e <- new.env()
  for (f in c("index.R", "zips.R")) {
    sys.source(file.path(pipe, f), envir = e)
  }
  outRoot <- withr::local_tempdir(.local_envir = env)
  spec <- .batchSpecs("historical", tiles = 39L, years = 2011:2012)[[1]]
  folders <- .periodFolder(spec$type, spec$periods, spec$msy, spec$gcm, spec$ssp)

  ## a zip per subset, each holding one file per year
  src <- withr::local_tempdir(.local_envir = env)
  for (f in folders) {
    dir.create(file.path(src, f))
    writeLines("1", file.path(src, f, "MAT.asc"))
  }
  for (subset in e$pipeline_subsets(spec$type)) {
    zip <- e$pipeline_zip_path(outRoot, spec, subset)
    dir.create(dirname(zip), recursive = TRUE, showWarnings = FALSE)
    withr::with_dir(src, utils::zip(zip, file.path(folders, "MAT.asc"), flags = "-q"))
  }

  dir.create(file.path(outRoot, "raw"))
  manifest <- file.path(outRoot, "raw", paste0(spec$id, ".tsv"))
  utils::write.table(
    data.frame(
      folder = folders,
      n_files = 1L,
      climatena_version = "7.70",
      dem_hash = "h",
      time = "1700000000"
    ),
    manifest,
    sep = "\t",
    quote = FALSE,
    row.names = FALSE
  )
  fill <- as.data.frame(stats::setNames(
    replicate(length(.filledCellsColumns), character(0), simplify = FALSE),
    .filledCellsColumns
  ))
  e$build_index(
    uploads,
    list(spec),
    manifest,
    outRoot,
    "r1",
    "7.70",
    "3arcmin",
    fill,
    "https://h/c:b"
  )
}

## one upload, for the MSY zip
indexUploads <- data.frame(
  subset = "MSY",
  key = "climateData/r1/historical/MSY/39_MSY_2010.zip",
  md5 = "0123456789abcdef0123456789abcdef",
  zipfile = "historical/MSY/39_MSY_2010.zip",
  uploaded = 1.7e9,
  source = "uploaded"
)

test_that("build_index writes object keys and the bucket's base URL", {
  path <- indexFixture(indexUploads)
  db <- DBI::dbConnect(RSQLite::SQLite(), path)
  withr::defer(DBI::dbDisconnect(db))
  expect_identical(DBI::dbGetQuery(db, "SELECT base_url FROM release")$base_url, "https://h/c:b")
  hist <- DBI::dbGetQuery(db, "SELECT key, year FROM historical ORDER BY year")
  expect_identical(unique(hist$key), indexUploads$key)
  expect_identical(hist$year, 2011:2012)
  a <- DBI::dbGetQuery(db, "SELECT key, md5, n_files FROM archives")
  expect_identical(a$key, indexUploads$key)
  expect_identical(a$md5, indexUploads$md5)
  expect_identical(a$n_files, 2L)
})

## each row refers to its archive by id; the zip's time and upload time are the archive's, and the
## view gives them per row as the tile tables did
test_that("build_index refers each row to its archive by id", {
  path <- indexFixture(indexUploads)
  db <- DBI::dbConnect(RSQLite::SQLite(), path)
  withr::defer(DBI::dbDisconnect(db))
  a <- DBI::dbGetQuery(db, "SELECT id, zipfile, archived, verified FROM archives")
  base <- DBI::dbGetQuery(db, "SELECT archive FROM tiles_historical")
  expect_identical(unique(base$archive), a$id)
  zip <- file.path(dirname(path), "zips", a$zipfile)
  expect_equal(a$archived, as.numeric(file.mtime(zip)))
  v <- DBI::dbGetQuery(db, "SELECT zipfile, archived, uploaded FROM historical")
  expect_identical(unique(v$zipfile), indexUploads$zipfile)
  expect_equal(unique(v$archived), a$archived)
  expect_equal(unique(v$uploaded), indexUploads$uploaded)
})

test_that("an upload missing from the uploads leaves its zip out of the index", {
  path <- indexFixture(indexUploads)
  db <- DBI::dbConnect(RSQLite::SQLite(), path)
  withr::defer(DBI::dbDisconnect(db))
  ## the M, Y and S zips were cut but not uploaded
  expect_identical(DBI::dbGetQuery(db, "SELECT DISTINCT msy FROM historical")$msy, "MSY")
  expect_identical(nrow(DBI::dbGetQuery(db, "SELECT * FROM archives")), 1L)
})
