## latestHistoricalYear() and the tile lookup run in many processes at once (every parse of a
## fireSense module calls it). They must only read the index, so concurrent opens must not fail with
## "database is locked".

skip_on_os("windows") ## uses forked workers

test_that("parallel latestHistoricalYear() calls on one database do not fail", {
  f <- dbCopy()
  on.exit(unlink(paste0(f, c("", "-wal", "-shm"))), add = TRUE)
  testthat::local_mocked_bindings(ClimateNA_tiles_sqlite = function() f)
  expected <- latestHistoricalYear()

  ## R CMD check caps forked workers at 2 (_R_CHECK_LIMIT_CORES_)
  nWorkers <- if (nzchar(Sys.getenv("_R_CHECK_LIMIT_CORES_"))) 2L else 8L
  res <- parallel::mclapply(
    seq_len(nWorkers),
    function(i) {
      t0 <- Sys.time()
      out <- character()
      while (difftime(Sys.time(), t0, units = "secs") < 10) {
        r <- tryCatch(identical(latestHistoricalYear(), expected), error = function(e) {
          conditionMessage(e)
        })
        if (!isTRUE(r)) out <- c(out, as.character(r))
      }
      out
    },
    mc.cores = nWorkers
  )

  errs <- unlist(res)
  expect_identical(unique(errs), character(0), info = paste(head(errs, 3), collapse = "; "))
})

test_that("a read-only lookup neither writes nor creates tables", {
  f <- dbCopy()
  on.exit(unlink(paste0(f, c("", "-wal", "-shm"))), add = TRUE)

  dbdf <- ClimateNA_sql(f, "historical", readonly = TRUE)
  expect_error(DBI::dbExecute(dbdf[["db"]], "DELETE FROM tiles_historical"), "readonly")
  DBI::dbDisconnect(dbdf[["db"]])

  ## a view that does not exist is not created on a read path
  con <- DBI::dbConnect(RSQLite::SQLite(), f)
  DBI::dbExecute(con, "DROP VIEW IF EXISTS future_normals")
  DBI::dbDisconnect(con)
  expect_error(ClimateNA_sql(f, "future_normals", readonly = TRUE))
  con <- DBI::dbConnect(RSQLite::SQLite(), f)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_false(DBI::dbExistsTable(con, "future_normals"))
})

test_that("a lookup that fails closes its connection", {
  f <- dbCopy()
  on.exit(unlink(paste0(f, c("", "-wal", "-shm"))), add = TRUE)
  con <- DBI::dbConnect(RSQLite::SQLite(), f)
  DBI::dbExecute(con, "DROP VIEW future_normals")
  DBI::dbDisconnect(con)

  realConnect <- sqlite_connect_db
  opened <- NULL
  testthat::local_mocked_bindings(sqlite_connect_db = function(...) {
    opened <<- realConnect(...)
    opened
  })
  on.exit(if (!is.null(opened) && DBI::dbIsValid(opened)) DBI::dbDisconnect(opened), add = TRUE)
  expect_error(ClimateNA_sql(f, "future_normals", readonly = TRUE))
  expect_false(DBI::dbIsValid(opened))
})

test_that("writing connections wait for each other's lock; an immutable read does not", {
  f <- dbCopy()
  on.exit(unlink(paste0(f, c("", "-wal", "-shm"))), add = TRUE)
  ## rollback-journal mode, as shipped, where a writer's lock blocks other connections
  con <- DBI::dbConnect(RSQLite::SQLite(), f)
  DBI::dbExecute(con, "PRAGMA journal_mode = DELETE")
  DBI::dbDisconnect(con)
  testthat::local_mocked_bindings(ClimateNA_tiles_sqlite = function() f)
  nRows <- function() {
    d <- ClimateNA_sql(f, "historical", readonly = TRUE)
    on.exit(DBI::dbDisconnect(d[["db"]]))
    nrow(dplyr::collect(d[["df"]]))
  }
  nBefore <- nRows()

  holder <- parallel::mcparallel({
    con <- DBI::dbConnect(RSQLite::SQLite(), f)
    DBI::dbExecute(con, "BEGIN EXCLUSIVE")
    Sys.sleep(3)
    DBI::dbExecute(con, "COMMIT")
    DBI::dbDisconnect(con)
  })
  Sys.sleep(0.5) ## let the holder take its lock

  ## the immutable read ignores the lock: it neither waits nor fails
  t0 <- Sys.time()
  expect_no_error(yr <- latestHistoricalYear())
  expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2)

  ## a second writing connection waits for the lock (busy_timeout) instead of failing, then writes
  t0 <- Sys.time()
  w <- ClimateNA_sql(f, "historical")
  expect_no_error(DBI::dbExecute(w[["db"]], "DELETE FROM tiles_historical WHERE id = (SELECT max(id) FROM tiles_historical)"))
  DBI::dbDisconnect(w[["db"]])
  expect_gt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
  parallel::mccollect(holder)

  expect_identical(nRows(), nBefore - 1L)
})
