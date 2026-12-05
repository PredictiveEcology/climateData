## What upload_zips() does with a zip, given what its key in the bucket already holds: reuse an
## object with the same MD5; else, when asked (replace_changed in _local.R), replace a differing
## one in place; else upload a new object. An object a released index refers to is never
## replaced: installed copies check downloads against its MD5.
noFiles <- data.frame(id = character(0), md5 = character(0))

test_that(".uploadAction reuses a same-named file with the same MD5", {
  there <- data.frame(id = c("a", "b"), md5 = c("x", "y"))
  expect_identical(.uploadAction(there, "y"), list(action = "found", id = "b"))
})

test_that(".uploadAction uploads a new file when none has the name", {
  expect_identical(.uploadAction(noFiles, "y"), list(action = "upload", id = NA_character_))
})

## a shipped release's files change only when the maintainer asks: an accidental recut stops
test_that(".uploadAction stops on a differing same-named file unless asked to replace it", {
  expect_error(.uploadAction(data.frame(id = "a", md5 = "x"), "y"), "replace_changed")
  expect_error(
    .uploadAction(data.frame(id = c("a", "b"), md5 = c("x", "z")), "y", key = "b"),
    "replace_changed"
  )
})

test_that(".uploadAction updates the one same-named file in place", {
  there <- data.frame(id = "a", md5 = "x")
  expect_identical(.uploadAction(there, "y", replace = TRUE), list(action = "update", id = "a"))
  expect_identical(
    .uploadAction(data.frame(id = "a", md5 = NA_character_), "y", replace = TRUE),
    list(action = "update", id = "a")
  )
})

test_that(".uploadAction updates the file the index points to when there are several", {
  there <- data.frame(id = c("a", "b"), md5 = c("x", "z"))
  expect_identical(
    .uploadAction(there, "y", key = "b", replace = TRUE),
    list(action = "update", id = "b")
  )
})

test_that(".uploadAction stops when several same-named files differ and none is the index's", {
  there <- data.frame(id = c("a", "b"), md5 = c("x", "z"))
  expect_error(.uploadAction(there, "y"), "a, b")
  expect_error(.uploadAction(there, "y", key = "c"), "a, b")
})

test_that(".uploadAction never replaces an object a released index refers to", {
  there <- data.frame(id = "k", md5 = "old")
  expect_error(
    .uploadAction(there, "new", key = "k", replace = TRUE, released = TRUE),
    "released index.*new release_id"
  )
  ## the same object is still found
  expect_identical(
    .uploadAction(there, "old", key = "k", released = TRUE),
    list(action = "found", id = "k")
  )
})

## upload_zips() (data-raw/pipeline/R/upload_s3.R) with its bucket calls replaced: `state` is
## what the zip's key holds (0 or 1 row), `head(url)` what an anonymous HEAD returns, `previous`
## the previous release's rows. Each put and HEAD is recorded in `log`.
s3Bucket <- list(endpoint = "https://h", container = "p:b", prefix = "climateData")
s3Key <- "climateData/r1/historical/MSY/6_MSY_2020.zip"

s3Env <- function(state = NULL, head = NULL, previous = NULL, log = new.env()) {
  f <- test_path("..", "..", "data-raw", "pipeline", "R", "upload_s3.R")
  skip_if_not(file.exists(f), "data-raw/pipeline not available")
  e <- new.env()
  sys.source(f, envir = e)
  log$puts <- character(0)
  log$heads <- character(0)
  e$pipeline_load <- function() invisible(TRUE)
  e$pipeline_zip_relpath <- function(spec, subset) "historical/MSY/6_MSY_2020.zip"
  e$pipeline_previous_rows <- function(lookup, spec) {
    previous %||% data.frame(key = character(0), zipfile = character(0), md5 = character(0))
  }
  e$pipeline_s3_state <- function(remote, bucket, key) state %||% noFiles
  e$pipeline_s3_put <- function(remote, bucket, key, zip) {
    log$puts <- c(log$puts, key)
    invisible(key)
  }
  e$pipeline_s3_head <- function(url) {
    log$heads <- c(log$heads, url)
    head(url)
  }
  e
}

s3Zip <- function(content = "new", env = parent.frame()) {
  zip <- file.path(withr::local_tempdir(.local_envir = env), "MSY", "6_MSY_2020.zip")
  dir.create(dirname(zip))
  writeLines(content, zip)
  zip
}

md5Of <- function(zip) unname(tools::md5sum(zip))

## what a public object holding `zip` answers to an anonymous HEAD
okHead <- function(zip) {
  function(url) list(status = 200L, size = file.size(zip), md5 = md5Of(zip), modified = 1.7e9)
}

## upload_zips() runs on the "uploads" workers, which start without the package, and it calls
## .uploadAction(): it must load the package first, as zip_batch() does. Without it, every
## changed zip's upload failed with "could not find function '.uploadAction'".
test_that("upload_zips loads the package on its worker", {
  e <- s3Env()
  loaded <- FALSE
  e$pipeline_load <- function() loaded <<- TRUE
  out <- e$upload_zips(character(0), list(), s3Bucket, "r1", dryRun = FALSE, lookup = NULL)
  expect_true(loaded)
  expect_identical(nrow(out), 0L)
})

test_that("upload_zips uploads a missing object and records its key", {
  zip <- s3Zip()
  log <- new.env()
  e <- s3Env(head = okHead(zip), log = log)
  out <- e$upload_zips(zip, list(), s3Bucket, "r1", FALSE, NULL)
  expect_identical(out$source, "uploaded")
  expect_identical(out$key, s3Key)
  expect_identical(out$md5, md5Of(zip))
  expect_identical(out$zipfile, "historical/MSY/6_MSY_2020.zip")
  expect_identical(out$uploaded, 1.7e9)
  expect_identical(log$puts, s3Key)
  expect_identical(log$heads, paste0("https://h/p:b/", s3Key))
})

test_that("upload_zips sends nothing when the object already has the zip's MD5", {
  zip <- s3Zip()
  log <- new.env()
  e <- s3Env(state = data.frame(id = s3Key, md5 = md5Of(zip)), head = okHead(zip), log = log)
  out <- e$upload_zips(zip, list(), s3Bucket, "r1", FALSE, NULL)
  expect_identical(out$source, "found")
  expect_length(log$puts, 0)
  ## still checked as a user would see it
  expect_identical(log$heads, paste0("https://h/p:b/", s3Key))
})

test_that("upload_zips replaces a changed object only when asked", {
  zip <- s3Zip()
  log <- new.env()
  e <- s3Env(state = data.frame(id = s3Key, md5 = "old"), head = okHead(zip), log = log)
  expect_error(
    e$upload_zips(zip, list(), s3Bucket, "r1", FALSE, NULL),
    "6_MSY_2020.zip.*replace_changed"
  )
  expect_length(log$puts, 0)
  out <- e$upload_zips(zip, list(), s3Bucket, "r1", FALSE, NULL, replaceChanged = TRUE)
  expect_identical(out$source, "updated")
  expect_identical(log$puts, s3Key)
})

## installed copies of a released index check downloads against its MD5: replacing the object
## would make every one of them fail on that zip
test_that("upload_zips never replaces an object the previous release's index refers to", {
  zip <- s3Zip()
  log <- new.env()
  e <- s3Env(
    state = data.frame(id = s3Key, md5 = "old"),
    head = okHead(zip),
    previous = data.frame(key = s3Key, zipfile = "historical/MSY/6_MSY_2020.zip", md5 = "old"),
    log = log
  )
  expect_error(
    e$upload_zips(zip, list(), s3Bucket, "r1", FALSE, NULL, replaceChanged = TRUE),
    "6_MSY_2020.zip.*released index"
  )
  expect_length(log$puts, 0)
})

test_that("upload_zips reuses an earlier release's identical object", {
  zip <- s3Zip()
  log <- new.env()
  old <- "climateData/r0/historical/MSY/6_MSY_2020.zip"
  e <- s3Env(
    head = okHead(zip),
    previous = data.frame(key = old, zipfile = "historical/MSY/6_MSY_2020.zip", md5 = md5Of(zip)),
    log = log
  )
  out <- e$upload_zips(zip, list(), s3Bucket, "r1", FALSE, NULL)
  expect_identical(out$source, "reused")
  expect_identical(out$key, old)
  expect_length(log$puts, 0)
  expect_identical(log$heads, paste0("https://h/p:b/", old))
})

## an object with the zip's MD5 that isn't public (an upload without the ACL) would otherwise be
## "found" on every rerun and fail the same check: the same bytes go up again, public
test_that("upload_zips uploads a found object again when it isn't public", {
  zip <- s3Zip()
  log <- new.env()
  heads <- 0L
  e <- s3Env(
    state = data.frame(id = s3Key, md5 = md5Of(zip)),
    head = function(url) {
      heads <<- heads + 1L
      if (heads == 1L) list(status = 403L, size = NA, md5 = NA, modified = NA) else okHead(zip)(url)
    },
    log = log
  )
  out <- e$upload_zips(zip, list(), s3Bucket, "r1", FALSE, NULL)
  expect_identical(log$puts, s3Key)
  expect_identical(heads, 2L)
  expect_identical(out$source, "uploaded")
})

test_that("upload_zips stops when the uploaded object isn't public", {
  zip <- s3Zip()
  e <- s3Env(head = function(url) list(status = 403L, size = NA, md5 = NA, modified = NA))
  expect_error(
    e$upload_zips(zip, list(), s3Bucket, "r1", FALSE, NULL),
    "6_MSY_2020.zip.*not public"
  )
})

test_that("upload_zips stops when the public object's MD5 or size differs", {
  zip <- s3Zip()
  e <- s3Env(head = function(url) {
    list(status = 200L, size = file.size(zip), md5 = "zzz", modified = 1)
  })
  expect_error(e$upload_zips(zip, list(), s3Bucket, "r1", FALSE, NULL), "6_MSY_2020.zip.*MD5")
})

test_that("upload_zips in a dry run touches nothing in the bucket", {
  zip <- s3Zip()
  e <- s3Env()
  e$pipeline_s3_state <- function(...) stop("bucket read")
  e$pipeline_s3_put <- function(...) stop("bucket write")
  e$pipeline_s3_head <- function(...) stop("bucket read")
  out <- e$upload_zips(zip, list(), s3Bucket, "r1", TRUE, NULL)
  expect_identical(out$source, "dry run")
  expect_true(is.na(out$key))
  expect_identical(out$md5, md5Of(zip))
})

test_that("pipeline_s3_key and pipeline_s3_base_url follow the bucket layout", {
  e <- s3Env()
  b <- list(
    endpoint = "https://object-arbutus.alliancecan.ca",
    container = "529feda02d404836b0e91b1d360b4df0:predictiveecology",
    prefix = "climateData"
  )
  expect_identical(
    e$pipeline_s3_key(b, "cna-v7.70-3arcmin", "historical/MSY/6_MSY_2020.zip"),
    "climateData/cna-v7.70-3arcmin/historical/MSY/6_MSY_2020.zip"
  )
  expect_identical(
    e$pipeline_s3_base_url(b),
    "https://object-arbutus.alliancecan.ca/529feda02d404836b0e91b1d360b4df0:predictiveecology"
  )
})

## one DNS timeout failed four upload branches of the 3 arcmin release at once: the anonymous HEAD
## that checks each upload retries network failures, not only HTTP errors
test_that("the anonymous HEAD retries network failures", {
  e <- s3Env()
  p <- e$pipeline_s3_head_request("https://h/p:b/climateData/r1/x.zip")$policies
  expect_true(p$retry_on_failure)
  expect_identical(p$retry_max_tries, 3)
})
