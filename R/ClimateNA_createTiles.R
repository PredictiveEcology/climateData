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

#' Rewrite a `.asc` raster file to use Windows (CRLF) line-endings
#'
#' ClimateNA reads DEM files only with Windows line endings. The file is rewritten with CRLF line
#' endings on every platform.
#'
#' @param f character. path to a `.asc` raster file
#'
#' @export
#' @importFrom utils write.table
rewrite_asc <- function(f) {
  readLines(f, warn = FALSE) |>
    utils::write.table(
      f,
      row.names = FALSE,
      col.names = FALSE,
      quote = FALSE,
      append = FALSE,
      eol = "\r\n"
    )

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
      ## file is shipped in inst/extdata (the pipeline's build_index() does): a WAL file creates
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
  ## the caller owns the connection once it is returned; close it if anything below fails
  ## (e.g. a read-only lookup of a table the file lacks)
  returned <- FALSE
  on.exit(if (!returned) DBI::dbDisconnect(db), add = TRUE)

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
      key = "CHARACTER", ## object key (see release.base_url); archives are per decade: keys repeat
      uploaded = "DATETIME", ## timestamp of when the archive was uploaded to the bucket
      climatena_version = "CHARACTER" ## ClimateNA version that produced this year/period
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
      key = "CHARACTER", ## object key (see release.base_url); archives are per decade: keys repeat
      uploaded = "DATETIME", ## timestamp of when the archive was uploaded to the bucket
      climatena_version = "CHARACTER" ## ClimateNA version that produced this year/period
    ),
    historical = c(
      id = "INTEGER PRIMARY KEY AUTOINCREMENT UNIQUE",
      msy = "CHARACTER", ## one of: 'M', 'S', 'Y', 'MSY'
      year = "INTEGER", ## climate year
      tileid = "INTEGER", ## tile ID
      created = "DATETIME", ## timestamp of when tile set was created using ClimateNA
      zipfile = "CHARACTER", ## relative file path
      archived = "DATETIME", ## timestamp of when tile set archive was created (zipped)
      key = "CHARACTER", ## object key (see release.base_url); archives are per decade: keys repeat
      uploaded = "DATETIME", ## timestamp of when the archive was uploaded to the bucket
      climatena_version = "CHARACTER" ## ClimateNA version that produced this year/period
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
      key = "CHARACTER", ## object key (see release.base_url); archives are per decade: keys repeat
      uploaded = "DATETIME", ## timestamp of when the archive was uploaded to the bucket
      climatena_version = "CHARACTER" ## ClimateNA version that produced this year/period
    )
  )

  tbl <- type

  if (!isTRUE(readonly) && !DBI::dbExistsTable(db, tbl)) {
    DBI::dbCreateTable(db, tbl, df_template)
  }

  df <- dplyr::tbl(db, tbl)

  returned <- TRUE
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

## The data release behind an index: one row, written by the pipeline (data-raw/pipeline/) and
## read by climateDataRelease(). Written with explicit SQL types.
.releaseCreate <- function(db) {
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS release (
      release_id        TEXT NOT NULL,  -- e.g. cna-v7.70-3arcmin
      climatena_version TEXT NOT NULL,  -- ClimateNA release that produced the data
      dem_resolution    TEXT NOT NULL,  -- e.g. 3arcmin, 1arcmin
      base_url          TEXT NOT NULL,  -- the bucket's URL; an archive's URL is base_url/key
      created           REAL NOT NULL   -- epoch seconds
    )"
  )
  invisible(db)
}

.releaseWrite <- function(db, df) {
  cols <- c("release_id", "climatena_version", "dem_resolution", "base_url", "created")
  DBI::dbExecute(db, "DELETE FROM release")
  DBI::dbExecute(
    db,
    paste0(
      "INSERT INTO release (",
      paste(cols, collapse = ", "),
      ") VALUES (",
      paste(rep("?", length(cols)), collapse = ", "),
      ")"
    ),
    params = unname(as.list(df[1, cols]))
  )
  invisible(db)
}

## Land cells ClimateNA left empty, filled from its point-mode output at the nearest land cell it
## covers (data-raw/pipeline/R/fill.R): one row per cell and class (historical: historical years
## and normals; future: future years and normals). A cell left empty (no source within reach)
## has NULL src_lon, src_lat and km. Written by the pipeline, read by filledCells().
.filledCellsColumns <- c(
  "class",
  "tileid",
  "cell",
  "lon",
  "lat",
  "elev",
  "src_lon",
  "src_lat",
  "km"
)

.filledCellsCreate <- function(db) {
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS filled_cells (
      class   TEXT NOT NULL,     -- historical | future
      tileid  INTEGER NOT NULL,
      cell    INTEGER NOT NULL,  -- cell in the tile's DEM grid, row by row from the top left
      lon     REAL NOT NULL,     -- cell centre
      lat     REAL NOT NULL,
      elev    REAL NOT NULL,     -- the cell's DEM elevation (m), which ClimateNA was run with
      src_lon REAL,              -- where ClimateNA was run; NULL if the cell is left empty
      src_lat REAL,
      km      REAL,              -- distance from the cell's centre to the source
      PRIMARY KEY (class, tileid, cell)
    )"
  )
  invisible(db)
}

## Replace the table's rows with `df` (as pipeline_fill_points() gives it: `tile` for tileid, and
## the elevation as text).
.filledCellsWrite <- function(db, df) {
  if (!"tileid" %in% names(df)) {
    df$tileid <- df$tile
  }
  df$tileid <- as.integer(df$tileid)
  df$cell <- as.integer(df$cell)
  df$elev <- as.numeric(df$elev)
  DBI::dbExecute(db, "DELETE FROM filled_cells")
  if (nrow(df) > 0) {
    sql <- paste0(
      "INSERT INTO filled_cells (",
      paste(.filledCellsColumns, collapse = ", "),
      ") VALUES (",
      paste(rep("?", length(.filledCellsColumns)), collapse = ", "),
      ")"
    )
    DBI::dbExecute(db, sql, params = unname(as.list(df[.filledCellsColumns])))
  }
  invisible(db)
}

## One fingerprint per published zip, written by the pipeline (build_index() in
## data-raw/pipeline/R/index.R).
## Written with explicit SQL types: dplyr::rows_*() would remap them.
.archivesColumns <- c("key", "type", "zipfile", "md5", "n_files", "size", "verified")

.archivesCreate <- function(db) {
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS archives (
      key      TEXT PRIMARY KEY,  -- object key in the bucket (see release.base_url)
      type     TEXT NOT NULL,     -- historical | historical_normals | future
      zipfile  TEXT NOT NULL,     -- path relative to the ClimateNA data root
      md5      TEXT NOT NULL,     -- MD5 of the zip (the object's ETag)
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
