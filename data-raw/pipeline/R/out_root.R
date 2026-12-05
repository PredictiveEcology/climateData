## Each resolution's release needs its own out_root: the two releases' raw outputs have the same
## names but different DEM tiles, so a run at the other resolution would delete and rerun every
## period, overwriting the first release's outputs.

## Stops, naming both resolutions, unless `outRoot` holds the release at `demResolution`. The first
## run stamps it (<out_root>/dem_resolution); an out_root from before the stamp takes the
## resolution from its index. _targets.R calls this only under tar_make(), as it writes the stamp.
pipeline_check_out_root <- function(outRoot, demResolution) {
  stamp <- file.path(outRoot, "dem_resolution")
  have <- if (file.exists(stamp)) {
    trimws(readLines(stamp, n = 1L, warn = FALSE))
  } else {
    pipeline_index_resolution(file.path(outRoot, "ClimateNA_tiles.sqlite"))
  }
  if (length(have) == 1L && !is.na(have) && !identical(have, demResolution)) {
    stop(
      "out_root ",
      outRoot,
      " holds the ",
      have,
      " release, but this release's dem_resolution is ",
      demResolution,
      ": give each resolution its own out_root in _local.R (a run here would rerun every period ",
      "and overwrite the ",
      have,
      " outputs)",
      call. = FALSE
    )
  }
  if (!file.exists(stamp)) {
    dir.create(outRoot, recursive = TRUE, showWarnings = FALSE)
    writeLines(demResolution, stamp)
  }
  invisible(outRoot)
}

## The dem_resolution an index records (release table), or NA when there is no index or none is
## recorded. Opened read-only.
pipeline_index_resolution <- function(index) {
  if (!file.exists(index)) {
    return(NA_character_)
  }
  db <- DBI::dbConnect(RSQLite::SQLite(), index, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(db))
  if (!"release" %in% DBI::dbListTables(db)) {
    return(NA_character_)
  }
  if (!"dem_resolution" %in% DBI::dbListFields(db, "release")) {
    return(NA_character_)
  }
  x <- DBI::dbGetQuery(db, "SELECT dem_resolution FROM release LIMIT 1")$dem_resolution
  if (length(x) == 1L) x else NA_character_
}
