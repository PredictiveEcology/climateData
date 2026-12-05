## The release's tile index and the run report.

## Index rows for one batch: one per (subset zip, year or period), for every subset zip that was
## uploaded. NULL when the batch has no manifest (it failed).
pipeline_index_rows <- function(spec, uploads, manifestById, outRoot) {
  manifest <- manifestById[[spec$id]]
  if (is.null(manifest)) {
    return(NULL)
  }
  m <- utils::read.delim(manifest, colClasses = "character")
  folders <- .periodFolder(spec$type, spec$periods, spec$msy, spec$gcm, spec$ssp)
  created <- as.numeric(m$time[match(folders, m$folder)])
  version <- m$climatena_version[match(folders, m$folder)]
  normals <- spec$type %in% c("historical_normals", "future_normals")

  rows <- lapply(pipeline_subsets(spec$type), function(subset) {
    rel <- pipeline_zip_relpath(spec, subset)
    up <- uploads[uploads$zipfile == rel, , drop = FALSE]
    if (nrow(up) == 0) {
      return(NULL)
    }
    df <- data.frame(
      gcm = spec$gcm,
      ssp = spec$ssp,
      msy = subset,
      period = as.character(spec$periods),
      year = suppressWarnings(as.integer(spec$periods)),
      tileid = as.integer(spec$tile),
      created = unname(created),
      zipfile = rel,
      archived = as.numeric(file.mtime(pipeline_zip_path(outRoot, spec, subset))),
      key = up$key[1],
      uploaded = up$uploaded[1],
      climatena_version = version
    )
    drop <- c(if (is.na(spec$gcm)) c("gcm", "ssp"), if (normals) "year" else "period")
    df[setdiff(names(df), drop)]
  })
  do.call(rbind, rows)
}

## Build <outRoot>/ClimateNA_tiles.sqlite for the release, from scratch: the archives fingerprints
## (with each zip's time), the four tile tables (via ClimateNA_sql(): each row's ClimateNA version
## and its archive's id, with the views that join them), the release table (with the bucket's
## `baseUrl`) and the filled land cells (`fillPoints`, from pipeline_fill_points()). Written to a
## temporary name and renamed, and left in rollback-journal mode with no -wal/-shm files.
## `uploads`, `specs` and `manifests` are all types' targets combined.
build_index <- function(
  uploads,
  specs,
  manifests,
  outRoot,
  releaseId,
  climatenaVersion,
  demResolution,
  fillPoints,
  baseUrl
) {
  manifestById <- as.list(manifests)
  names(manifestById) <- sub("[.]tsv$", "", basename(manifests))
  path <- file.path(outRoot, "ClimateNA_tiles.sqlite")
  tmp <- tempfile("index-", tmpdir = outRoot, fileext = ".sqlite")
  on.exit(unlink(paste0(tmp, c("", "-wal", "-shm"))), add = TRUE)

  db <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  .archivesCreate(db)
  if (nrow(uploads) > 0) {
    zips <- file.path(outRoot, "zips", uploads$zipfile)
    .archivesUpsert(
      db,
      data.frame(
        key = uploads$key,
        type = sub("/.*", "", uploads$zipfile),
        zipfile = uploads$zipfile,
        md5 = uploads$md5,
        n_files = vapply(zips, \(z) nrow(.zipListing(z)), integer(1)),
        size = as.numeric(file.size(zips)),
        archived = as.numeric(file.mtime(zips)),
        verified = uploads$uploaded # public object's MD5 and size checked at upload
      )
    )
  }
  archives <- DBI::dbGetQuery(db, "SELECT id, zipfile FROM archives")
  DBI::dbDisconnect(db)

  ## each row refers to its zip's archives row; the view gives back its path, key and times
  archiveCols <- c("zipfile", "archived", "key", "uploaded")
  types <- vapply(specs, `[[`, character(1), "type")
  for (type in .batchTypes) {
    rows <- lapply(specs[types == type], pipeline_index_rows, uploads, manifestById, outRoot)
    rows <- do.call(rbind, rows)
    con <- ClimateNA_sql(tmp, type) # creates the table even when the release has no such rows
    if (!is.null(rows) && nrow(rows) > 0) {
      rows$archive <- archives$id[match(rows$zipfile, archives$zipfile)]
      DBI::dbAppendTable(con$db, paste0("tiles_", type), rows[setdiff(names(rows), archiveCols)])
    }
    DBI::dbDisconnect(con$db)
  }

  db <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  .releaseCreate(db)
  .releaseWrite(
    db,
    data.frame(
      release_id = releaseId,
      climatena_version = climatenaVersion,
      dem_resolution = demResolution,
      base_url = baseUrl,
      created = as.numeric(Sys.time())
    )
  )
  .filledCellsCreate(db)
  .filledCellsWrite(db, fillPoints)
  DBI::dbExecute(db, "PRAGMA wal_checkpoint(TRUNCATE)")
  DBI::dbExecute(db, "PRAGMA journal_mode = DELETE")
  DBI::dbDisconnect(db)

  stopifnot(!file.exists(paste0(tmp, c("-wal", "-shm"))))
  file.rename(tmp, path)
  path
}

## Write <outRoot>/report.csv: every error and warning targets has recorded for the pipeline's
## current targets, and every subset zip that is missing from the uploads (its batch, zip or upload
## failed), with `settings` rows. Empty when all is well.
build_report <- function(index, specs, uploads, outRoot, settings = NULL) {
  meta <- pipeline_current_meta(targets::tar_meta(
    fields = c("type", "children", "error", "warnings"),
    store = targets::tar_path_store()
  ))
  problems <- rbind(
    data.frame(target = meta$name, kind = "error", message = meta$error)[!is.na(meta$error), ],
    data.frame(target = meta$name, kind = "warning", message = meta$warnings)[
      !is.na(meta$warnings),
    ]
  )
  missing <- lapply(specs, function(spec) {
    rel <- vapply(pipeline_subsets(spec$type), \(s) pipeline_zip_relpath(spec, s), character(1))
    rel <- setdiff(rel, uploads$zipfile)
    if (length(rel) == 0) {
      return(NULL)
    }
    data.frame(target = spec$id, kind = "incomplete", message = paste("not uploaded:", rel))
  })
  ## `settings`: pipeline_settings_vs_available()
  problems <- do.call(rbind, c(list(problems), missing, list(settings)))
  out <- file.path(outRoot, "report.csv")
  utils::write.csv(problems, out, row.names = FALSE)
  out
}

## The rows of `meta` (tar_meta(), with type and children) for targets the pipeline still has: a
## branch counts only while its pattern lists it. A branch the pipeline no longer makes (e.g. a
## tile dropped from the release) keeps its last error in the store until tar_prune().
pipeline_current_meta <- function(meta) {
  current <- unlist(meta$children[meta$type %in% "pattern"])
  meta[!(meta$type %in% "branch") | meta$name %in% current, , drop = FALSE]
}

## release.yml's years, periods, GCMs and SSPs for each type it builds, against available() (what
## users can request): one "settings" row per field that differs. The old build scripts read these
## from available(); 2.2.3 shipped an index that stopped short of it.
pipeline_settings_vs_available <- function(cfg) {
  span <- function(x) seq(as.integer(x[[1]]), as.integer(x[[2]]))
  ours <- list(
    historical = list(years = span(cfg$historical_years)),
    future = list(years = span(cfg$future_years), gcms = unlist(cfg$gcms), ssps = unlist(cfg$ssps)),
    historical_normals = list(periods = unlist(cfg$historical_periods)),
    future_normals = list(
      periods = unlist(cfg$future_periods),
      gcms = unlist(cfg$gcms),
      ssps = unlist(cfg$ssps)
    )
  )
  listed <- function(x) if (length(x) == 0) "none" else paste(utils::head(x, 10), collapse = ", ")
  rows <- list()
  for (type in intersect(names(ours), unlist(cfg$types))) {
    av <- available(type)
    for (field in names(ours[[type]])) {
      a <- as.character(ours[[type]][[field]])
      b <- as.character(av[[field]])
      if (!setequal(a, b)) {
        rows[[length(rows) + 1]] <- data.frame(
          target = "release.yml",
          kind = "settings",
          message = paste0(
            type,
            " ",
            field,
            ": not in release.yml: ",
            listed(setdiff(b, a)),
            "; not in available(): ",
            listed(setdiff(a, b))
          )
        )
      }
    }
  }
  if (length(rows) == 0) {
    return(data.frame(target = character(0), kind = character(0), message = character(0)))
  }
  do.call(rbind, rows)
}
