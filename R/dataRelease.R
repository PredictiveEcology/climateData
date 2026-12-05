#' Identify the climate data release behind the installed package
#'
#' Each climateData release ships a tile index pointing at one release of the ClimateNA
#' archives in the Arbutus bucket. Use this to tell releases apart, e.g. in the cache key of
#' code that caches `prepClimateLayers()` results, so a new data release isn't served from an
#' old cache.
#'
#' @return a list with `release_id` (e.g. `"cna-v7.70-3arcmin"`), `climatena_version` (the
#'   ClimateNA release that produced the data) and `dem_resolution` (e.g. `"3arcmin"`). Indexes
#'   made before releases were recorded (before climateData 2.3.0) give `release_id = "pre-2.3.0"`.
#'
#' @export
#' @examples
#' climateDataRelease()$release_id
climateDataRelease <- function() {
  ## read-only, in place: called on every run of code that caches, often by many processes at once
  db <- sqlite_connect_db(ClimateNA_tiles_sqlite(), readonly = TRUE)
  on.exit(DBI::dbDisconnect(db), add = TRUE)

  if (!DBI::dbExistsTable(db, "release")) {
    return(list(
      release_id = "pre-2.3.0",
      climatena_version = NA_character_,
      dem_resolution = "3arcmin"
    ))
  }
  r <- DBI::dbGetQuery(
    db,
    "SELECT release_id, climatena_version, dem_resolution FROM release LIMIT 1"
  )
  as.list(r[1, ])
}

## The bucket's public URL from the index's release table: an archive's URL is
## <base_url>/<key>. Indexes from before climateData 2.3.0 point at Google Drive and have none.
.indexBaseUrl <- function(dbfile = ClimateNA_tiles_sqlite()) {
  db <- sqlite_connect_db(dbfile, readonly = TRUE)
  on.exit(DBI::dbDisconnect(db), add = TRUE)
  url <- if (
    DBI::dbExistsTable(db, "release") && "base_url" %in% DBI::dbListFields(db, "release")
  ) {
    DBI::dbGetQuery(db, "SELECT base_url FROM release LIMIT 1")$base_url
  }
  if (length(url) != 1L || is.na(url) || !nzchar(url)) {
    stop(
      dbfile,
      " has no bucket URL (release.base_url): it is a Drive index from before ",
      "climateData 2.3.0, whose archives are no longer served. Update climateData.",
      call. = FALSE
    )
  }
  url
}
