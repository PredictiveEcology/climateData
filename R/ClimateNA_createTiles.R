#' Paths to ClimateNA tile data
#'
#' - `ClimateNA_tiles_sqlite()`: path to a SQLite database used to look up e.g. urls to climate data
#'   for each tile.
#' - `ClimateNA_tiles_gpkg()`: path to a GeoPackage file defining the tile locations and extents.
#'
#' @return character. file path.
#'
#' @export
#' @rdname ClimateNA_tiles_data
ClimateNA_tiles_sqlite <- function() {
  system.file("extdata/ClimateNA_tiles.sqlite", package = "climateData")
}

#' @export
#' @rdname ClimateNA_tiles_data
ClimateNA_tiles_gpkg <- function() {
  system.file("extdata/tiles.gpkg", package = "climateData")
}

#' Rewrite a `.asc` raster file to use Windows (CR) line-endings
#'
#' @param f character. path to a `.asc` raster file
#'
#' @export
#' @importFrom utils write.table
rewrite_asc <- function(f) {
  readLines(f, warn = FALSE) |>
    utils::write.table(f, row.names = FALSE, col.names = FALSE, quote = FALSE, append = FALSE)

  return(invisible(NULL))
}

#' Get the tile ID of a DEM raster based on its filename
#'
#' @param file character. path to a DEM raster tile file.
#'
#' @export
tileID <- function(file) {
  basename(file) |> sub("^can_dem_", "", x = _) |> sub("[.]asc$", "", x = _) |> as.integer()
}

#' Construct target output paths for ClimateNA data
#'
#' @param dataPath character. path to ClimateNA data directory.
#'
#' @template ClimateNA_tile
#'
#' @template ClimateNA_type
#'
#' @template ClimateNA_msy
#'
#' @template ClimateNA_gcmssp
#'
#' @return character string representing the path to the target output directory
#'
#' @export
ClimateNA_path <- function(dataPath, tile = NULL, type = NULL, msy = NULL, gcm = NULL, ssp = NULL) {
  stopifnot(type %in% .allowedClimateTypes)

  MSY <- switch(msy, MSY = "all", M = "monthly", S = "seasonal", Y = "yearly")
  switch(
    type,
    historical = file.path(dataPath, "historical", MSY, tile),
    historical_normals = file.path(dataPath, "historical", "normals", MSY, tile),
    future = file.path(dataPath, "future", paste0(gcm, "_ssp", ssp), MSY, tile),
    future_normals = file.path(dataPath, "future", paste0(gcm, "_ssp", ssp), "normals", MSY, tile)
  ) |>
    normalizePath(mustWork = FALSE) |>
    (function(x) {
      if (!dir.exists(x)) {
        dir.create(x, recursive = TRUE)
      }
      x
    })()
}

#' SQLite `file:` URI that opens `dbfile` immutably
#'
#' POSIX paths give `file:///home/...`; Windows paths give `file:///C:/...` (backslashes become `/`, the
#' drive colon stays). The rest of the path is percent-encoded.
#'
#' @keywords internal
sqlite_immutable_uri <- function(dbfile) {
  path <- gsub("\\", "/", normalizePath(dbfile, winslash = "/", mustWork = FALSE), fixed = TRUE)
  drive <- if (grepl("^[A-Za-z]:", path)) substr(path, 1L, 2L) else ""
  rest <- substring(path, nchar(drive) + 1L)
  rest <- gsub("%2F", "/", utils::URLencode(rest, reserved = TRUE), fixed = TRUE)
  paste0("file://", if (nzchar(drive)) "/", drive, rest, "?immutable=1")
}

#' @keywords internal
#' @importFrom DBI dbExecute
#' @importFrom RSQLite dbConnect SQLite
sqlite_connect_db <- function(dbfile, readonly = FALSE) {
  newDb <- !file.exists(dbfile)

  ## `extended_types = TRUE` makes RSQLite return DATETIME columns as hms /
  ## POSIXct, which requires the `hms` package AT RUNTIME. RSQLite declares hms
  ## only in its Suggests, not Imports, so nothing in the dependency graph
  ## guarantees it is installed -- `RSQLite::dbConnect(extended_types = TRUE)`
  ## then fails with `check_suggested("hms", "dbConnect")`.
  ##
  ## That is invisible in a normal check, where Suggests are present anyway, but
  ## fails under _R_CHECK_DEPENDS_ONLY_=true (the no-suggests CI leg), which
  ## builds a library containing only this package's Depends/Imports/LinkingTo.
  ## climateData therefore declares hms in its own Imports: the requirement is
  ## real and RSQLite does not state it correctly.
  ## A read-only connection opens the file with SQLite's `immutable=1` URI parameter: SQLite then takes no
  ## locks and creates no `-wal`/`-shm` files, so reading never writes beside the database (e.g. into the
  ## installed package folder, which may be read-only or shared). Use it only for a file nobody is changing.
  ## RSQLite hands a `file:` URI straight to SQLite, so no extra flag is needed beyond `SQLITE_RO`.
  dbname <- if (isTRUE(readonly)) sqlite_immutable_uri(dbfile) else dbfile

  db <- RSQLite::dbConnect(
    drv = RSQLite::SQLite(),
    dbname = dbname,
    ## `synchronous = NULL`: dbConnect would otherwise run `PRAGMA synchronous` before any busy timeout
    ## is set, which fails at once with "database is locked" when other processes have the file open.
    synchronous = NULL,
    flags = if (isTRUE(readonly)) RSQLite::SQLITE_RO else RSQLite::SQLITE_RWC,
    extended_types = TRUE ## for DATETIME -- see note above re: hms
  )

  if (!isTRUE(readonly)) {
    ## must come first: every statement below waits (ms) for a lock instead of failing at once
    DBI::dbExecute(db, "PRAGMA busy_timeout = 60000")
    DBI::dbExecute(db, "PRAGMA synchronous = normal")
    if (isTRUE(newDb)) {
      ## WAL allows concurrent writers while building. Switch back to `journal_mode = DELETE` before the
      ## file is shipped in inst/extdata (see data-raw/06-archive_fingerprints.R): a WAL file creates
      ## `-wal`/`-shm` files beside it even when only read.
      DBI::dbExecute(db, "PRAGMA journal_mode = WAL")
    }
  }

  return(db)
}

#' Connect to ClimateNA tile and checksums database
#'
#' @template ClimateNA_dbfile
#'
#' @template ClimateNA_type
#'
#' @param readonly logical. If `TRUE`, open the database read-only (it is never written to, and a missing
#'        table is not created). Use for lookups, so that many processes can read one database at once.
#'
#' @return named list containing:
#'        - `db`, the database connection;
#'        - `df`, a lazy `tbl_dbi` object (see `dbplyr`).
#'
#' @export
#' @importFrom DBI dbCreateTable dbExecute dbExistsTable
#' @importFrom dbplyr dbplyr_edition
#' @importFrom dplyr tbl
#' @importFrom RSQLite dbConnect SQLite
#' @rdname ClimateNA_sql
## dplyr::tbl() on a DBI connection needs dbplyr at run time (dplyr's check_dbplyr() stops without it), so
## dbplyr is an Import: without it every tile lookup fails, as R CMD check without Suggests showed.
ClimateNA_sql <- function(dbfile, type, readonly = FALSE) {
  db <- sqlite_connect_db(dbfile, readonly = readonly)

  df_template <- switch(
    type,
    historical_normals = c(
      id = "INTEGER PRIMARY KEY AUTOINCREMENT UNIQUE",
      msy = "CHARACTER", ## one of: 'M', 'S', 'Y', 'MSY'
      period = "CHARACTER", ## climate period
      tileid = "INTEGER", ## tile ID
      created = "DATETIME", ## timestamp of when tile set was created using ClimateNA
      zipfile = "CHARACTER", ## relative file path
      archived = "DATETIME", ## timestamp of when tile set archive was created (zipped)
      gid = "CHARACTER", ## google drive file id; archives built by decade, so there will be dupe gids
      uploaded = "DATETIME" ## timestamp of when archive uploaded to google drive
    ),
    future_normals = c(
      id = "INTEGER PRIMARY KEY AUTOINCREMENT UNIQUE",
      gcm = "CHARACTER", ## climate scenario GCM
      ssp = "CHARACTER", ## climate scenario SSP
      msy = "CHARACTER", ## one of: 'M', 'S', 'Y', 'MSY'
      period = "CHARACTER", ## climate period
      tileid = "INTEGER", ## tile ID
      created = "DATETIME", ## timestamp of when tile set was created using ClimateNA
      zipfile = "CHARACTER", ## relative file path
      archived = "DATETIME", ## timestamp of when tile set archive was created (zipped)
      gid = "CHARACTER", ## google drive file id; archives built by decade, so there will be dupe gids
      uploaded = "DATETIME" ## timestamp of when archive uploaded to google drive
    ),
    historical = c(
      id = "INTEGER PRIMARY KEY AUTOINCREMENT UNIQUE",
      msy = "CHARACTER", ## one of: 'M', 'S', 'Y', 'MSY'
      year = "INTEGER", ## climate year
      tileid = "INTEGER", ## tile ID
      created = "DATETIME", ## timestamp of when tile set was created using ClimateNA
      zipfile = "CHARACTER", ## relative file path
      archived = "DATETIME", ## timestamp of when tile set archive was created (zipped)
      gid = "CHARACTER", ## google drive file id; archives built by decade, so there will be dupe gids
      uploaded = "DATETIME" ## timestamp of when archive uploaded to google drive
    ),
    future = c(
      id = "INTEGER PRIMARY KEY AUTOINCREMENT UNIQUE",
      gcm = "CHARACTER", ## climate scenario GCM
      ssp = "CHARACTER", ## climate scenario SSP
      msy = "CHARACTER", ## one of: 'M', 'S', 'Y', 'MSY'
      year = "INTEGER", ## climate year
      tileid = "INTEGER", ## tile ID
      created = "DATETIME", ## timestamp of when tile set was created using ClimateNA
      zipfile = "CHARACTER", ## relative file path
      archived = "DATETIME", ## timestamp of when tile set archive was created (zipped)
      gid = "CHARACTER", ## google drive file id; archives built by decade, so there will be dupe gids
      uploaded = "DATETIME" ## timestamp of when archive uploaded to google drive
    )
  )

  tbl <- type

  if (!isTRUE(readonly) && !DBI::dbExistsTable(db, tbl)) {
    DBI::dbCreateTable(db, tbl, df_template)
  }

  df <- dplyr::tbl(db, tbl)

  return(list(db = db, df = df))
}

#' @export
#' @rdname ClimateNA_sql
checksums_sql <- function(dbfile, type) {
  db <- sqlite_connect_db(dbfile)

  df_template <- switch(
    type,
    historical_normals = c(
      id = "INTEGER PRIMARY KEY AUTOINCREMENT UNIQUE",
      msy = "CHARACTER", ## one of: 'M', 'S', 'Y', 'MSY'
      period = "CHARACTER", ## climate period
      tileid = "INTEGER", ## tile ID
      filename = "CHARACTER", ## file name
      filehash = "CHARACTER" ## file hash (checksum)
    ),
    future_normals = c(
      id = "INTEGER PRIMARY KEY AUTOINCREMENT UNIQUE",
      gcm = "CHARACTER", ## climate scenario GCM
      ssp = "CHARACTER", ## climate scenario SSP
      msy = "CHARACTER", ## one of: 'M', 'S', 'Y', 'MSY'
      period = "CHARACTER", ## climate period
      tileid = "INTEGER", ## tile ID
      filename = "CHARACTER", ## file name
      filehash = "CHARACTER" ## file hash (checksum)
    ),
    historical = c(
      id = "INTEGER PRIMARY KEY AUTOINCREMENT UNIQUE",
      msy = "CHARACTER", ## one of: 'M', 'S', 'Y', 'MSY'
      year = "INTEGER", ## climate year
      tileid = "INTEGER", ## tile ID
      filename = "CHARACTER", ## file name
      filehash = "CHARACTER" ## file hash (checksum)
    ),
    future = c(
      id = "INTEGER PRIMARY KEY AUTOINCREMENT UNIQUE",
      gcm = "CHARACTER", ## climate scenario GCM
      ssp = "CHARACTER", ## climate scenario SSP
      msy = "CHARACTER", ## one of: 'M', 'S', 'Y', 'MSY'
      year = "INTEGER", ## climate year
      tileid = "INTEGER", ## tile ID
      filename = "CHARACTER", ## file name
      filehash = "CHARACTER" ## file hash (checksum)
    )
  )

  tbl <- paste0("checksums_", type)

  if (!DBI::dbExistsTable(db, tbl)) {
    DBI::dbCreateTable(db, tbl, df_template)
  }

  df <- dplyr::tbl(db, tbl)

  return(list(db = db, df = df))
}

## One fingerprint per published zip (see data-raw/06-archive_fingerprints.R).
## Written with explicit SQL types: dplyr::rows_*() would remap them.
.archivesColumns <- c("gid", "type", "zipfile", "md5", "n_files", "size", "verified")

.archivesCreate <- function(db) {
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS archives (
      gid      TEXT PRIMARY KEY,  -- Google Drive file ID
      type     TEXT NOT NULL,     -- historical | historical_normals | future
      zipfile  TEXT NOT NULL,     -- path relative to the ClimateNA data root
      md5      TEXT NOT NULL,     -- Drive md5Checksum of the published file
      n_files  INTEGER NOT NULL,  -- members in the zip (directory entries excluded)
      size     REAL NOT NULL,     -- bytes
      verified REAL               -- epoch seconds when it last passed the check; NULL if never
    )"
  )
  invisible(db)
}

.archivesUpsert <- function(db, df) {
  sql <- paste0(
    "INSERT OR REPLACE INTO archives (",
    paste(.archivesColumns, collapse = ", "),
    ") VALUES (",
    paste(rep("?", length(.archivesColumns)), collapse = ", "),
    ")"
  )
  DBI::dbExecute(db, sql, params = unname(as.list(df[.archivesColumns]))) |> as.integer()
}
