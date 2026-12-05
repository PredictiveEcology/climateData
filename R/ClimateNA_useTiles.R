utils::globalVariables(c(
  "key", "period", "tileid", "year"
))

#' Identify ClimateNA tiles overlapping a study area
#'
#' @template studyArea
#'
#' @return integer. vector of tile IDs.
#'
#' @export
#' @importFrom reproducible postProcessTo
#' @importFrom sf st_read
whereAmI <- function(studyArea) {
  sf::st_read(ClimateNA_tiles_gpkg(), quiet = TRUE) |>
    reproducible::postProcessTo(from = _, to = studyArea) |>
    (function(x) x$id)()
}

#' Extract a table from the ClimateNA sqlite database
#'
#' Reads the tile index of the data release that `options(climateData.resolution)` selects (see
#' [ClimateNA_tiles_sqlite()]).
#'
#' @template ClimateNA_type
#' @template ClimateNA_tile
#' @template ClimateNA_years
#' @template ClimateNA_msy
#' @template ClimateNA_gcmssp
#'
#' @return `data.frame`
#'
#' @export
#' @importFrom DBI dbDisconnect
#' @importFrom dplyr collect filter
#'
#' @examples
#' (getClimateTable(type = "historical", tile = 1, msy = "M", years = 2011:2020))
#' (getClimateTable(type = "future", tile = 1, msy = "Y", years = 2051:2060,
#'                  gcm = "CanESM5", ssp = 370))
#' (getClimateTable(type = "historical_normals", tile = 1, msy = "Y"))
#' (getClimateTable(type = "future_normals", tile = 1, msy = "Y",
#'                  gcm = "CanESM5", ssp = 370)) ## none yet available
getClimateTable <- function(
  type = NULL,
  tile = NULL,
  years = NULL,
  msy = NULL,
  gcm = NULL,
  ssp = NULL
) {
  stopifnot(type %in% .allowedClimateTypes, !is.null(tile), !is.null(msy))

  if (isTRUE(grepl("future", type))) {
    stopifnot(!is.null(gcm), !is.null(ssp))
  }

  if (isFALSE(grepl("normals", type))) {
    stopifnot(!is.null(years))
  }

  dbdf <- ClimateNA_sql(ClimateNA_tiles_sqlite(), type, readonly = TRUE)
  climate_db <- dbdf[["db"]]
  climate_df <- dbdf[["df"]]
  on.exit(DBI::dbDisconnect(climate_db), add = TRUE)

  climate_dt <- if (type == "historical") {
    dplyr::filter(climate_df, tileid %in% !!tile, msy %in% !!msy, year %in% !!years)
  } else if (type == "future") {
    dplyr::filter(
      climate_df,
      tileid %in% !!tile,
      msy %in% !!msy,
      year %in% !!years,
      gcm == !!gcm,
      ssp == !!as.character(ssp)
    )
  } else if (type == "historical_normals") {
    ## all periods in single zip
    dplyr::filter(climate_df, tileid %in% !!tile, msy %in% !!msy)
  } else if (type == "future_normals") {
    ## all periods in single zip per gcm_ssp
    dplyr::filter(
      climate_df,
      tileid %in% !!tile,
      msy %in% !!msy,
      gcm == !!gcm,
      ssp == !!as.character(ssp)
    )
  }
  climate_dt <- dplyr::collect(climate_dt)
}

#' Get historical or future climate normals periods
#'
#' @template ClimateNA_type
#' @template ClimateNA_tile
#' @template ClimateNA_msy
#' @template ClimateNA_gcmssp
#'
#' @return character.
#'
#' @export
#' @importFrom dplyr pull
getNormalsPeriods <- function(type = NULL, tile = NULL, msy = "Y", gcm = NULL, ssp = NULL) {
  if (type %in% c("historical", "future")) {
    type <- paste0(type, "_normals")
  }

  getClimateTable(type = type, tile = tile, msy = msy, gcm = gcm, ssp = ssp) |>
    dplyr::pull(period) |>
    unique()
}

#' Look up the URLs for a set of climate tiles
#'
#' Reads the tile index of the data release that `options(climateData.resolution)` selects (see
#' [ClimateNA_tiles_sqlite()]).
#'
#' @template ClimateNA_type
#' @template ClimateNA_tile
#' @template ClimateNA_years
#' @template ClimateNA_msy
#' @template ClimateNA_gcmssp
#'
#' @return list of data frames, one per tile (named by tile id), with one row per archive:
#'   `url`, the archive's public URL, and `md5`, its MD5 checksum as recorded in the tile index.
#'
#' @export
#' @importFrom data.table .SD as.data.table
getClimateURLs <- function(
  type = NULL,
  tile = NULL,
  years = NULL,
  msy = NULL,
  gcm = NULL,
  ssp = NULL
) {
  climate_dt <- getClimateTable(
    type = type,
    tile = tile,
    years = years,
    msy = msy,
    gcm = gcm,
    ssp = ssp
  ) |>
    as.data.table()
  ## a row whose archive is missing from the archives table (a broken index) has no key
  lost <- climate_dt[is.na(key)]
  if (nrow(lost) > 0) {
    when <- if ("year" %in% names(lost)) lost$year else lost$period
    stop(
      "The tile index ",
      ClimateNA_tiles_sqlite(),
      " has no archives row for ",
      paste(unique(paste("tile", lost$tileid, when, lost$msy)), collapse = ", "),
      call. = FALSE
    )
  }
  subsetdt <- climate_dt[, .SD, .SDcols = c("tileid", "key")] |> unique()
  baseUrl <- .indexBaseUrl()
  md5 <- .archiveMd5(unique(subsetdt$key))
  url <- lapply(unique(subsetdt$tileid), function(t) {
    k <- subsetdt[tileid == t, key]
    data.frame(url = paste0(baseUrl, "/", k), md5 = unname(md5[k]))
  })
  names(url) <- unique(subsetdt$tileid)

  return(url)
}

## The MD5 the tile index records for each archive key, named by key. Stops naming any key that the
## index's archives table lacks (a broken index), rather than return NA.
.archiveMd5 <- function(keys, dbfile = ClimateNA_tiles_sqlite()) {
  db <- sqlite_connect_db(dbfile, readonly = TRUE)
  on.exit(DBI::dbDisconnect(db), add = TRUE)
  a <- DBI::dbGetQuery(db, "SELECT key, md5 FROM archives WHERE key = ?", params = list(keys))
  md5 <- stats::setNames(a$md5, a$key)[keys]
  if (anyNA(md5)) {
    stop(
      paste(keys[is.na(md5)], collapse = ", "),
      ": not in the archives table of the tile index ",
      dbfile,
      call. = FALSE
    )
  }
  md5
}

#' Download and extract multiple archives per tile (by decade)
#'
#' @template ClimateNA_tile
#'
#' @param climateURLs list of data frames of tile archives (`url` and `md5`, as returned by
#'   [getClimateURLs()]), named by tile id.
#'
#' @param climatePath character string specifying the directory path to put climate data. Use a
#'   folder per data release, as `prepClimateLayers()` does: the two resolutions' archives and
#'   files have the same names, and an extraction is cached by the archive's MD5, the variables
#'   and this folder, so a folder shared by both can be left holding the other release's files.
#'
#' @param needVars A character vector of the climate variables to extract from the zip files,
#'   with a prefix of either `historical_` or `future_`.
#'   e.g., `c("historical_CMD_sm", "future_CMD_sp")`.
#'   If `NULL`, the default, then all files will be extracted.
#'
#' @return (invisibly) a list with one element per tile, of no use: `getClimateTiles()` is called
#'   for its side effect, the tile's archives downloaded to and extracted in
#'   `<climatePath>/<tile>`.
#'
#' @export
getClimateTiles <- function(tile, climateURLs, climatePath, needVars = NULL) {
  if (is.null(needVars)) {
    needVars <- ""
  }
  climateVars <- unique(gsub("historical\\_|future\\_|projected_", "", needVars))
  climateVars <- unique(gsub("_normal", "", climateVars)) #normals are in their own archive
  climateVarsGrep <- paste(climateVars, collapse = "|")

  lapply(tile, function(climateTile) {
    workingPath <- file.path(climatePath, climateTile)
    reproducible::checkPath(workingPath, create = TRUE)
    ## TODO: the zip files are being put inside the tile directory, but should be one level up
    climateTileChar <- paste0("tile_", climateTile)
    archives <- climateURLs[[as.character(climateTile)]]
    out <- Map(url = archives$url, md5 = archives$md5, function(url, md5) {
      zip <- .fetchArchive(url, md5, workingPath)
      newFiles <- extractJustAFew(workingPath, zip, climateVarsGrep)
      message("extracted to ", workingPath, ":\n", paste(newFiles, collapse = ", "))
    }) |>
      Cache(
        .functionName = paste0(
          "fetchClimateTiles_climateData_",
          basename(climatePath),
          "_",
          climateTileChar
        ),
        .cacheExtra = list(
          md5 = archives$md5,
          climateVarsGrep = climateVarsGrep,
          workingPath = workingPath
        )
      )
    names(out) <- rep(climateTileChar, length(out))

    return(out)
  }) |>
    invisible()
}

extractJustAFew <- function(workingPath, archiveFile, climateVarsGrep) {
  fia <- .listFilesInArchive(archiveFile)
  filesToExtract <- grep(climateVarsGrep, fia, value = TRUE)
  fff <- .whichExtractFn(archiveFile, args = list())
  tf <- tempfile()
  args <- list(file.path(archiveFile), files = filesToExtract)
  dir.create(tf, showWarnings = FALSE, recursive = TRUE)
  nam <- if (requireNamespace("archive", quietly = TRUE)) "dir" else "exdir"
  exdir <- list(tf) |> stats::setNames(nam)

  args <- append(args, exdir)
  lala <- do.call(fff$fun, args)
  if (any(fs::is_absolute_path(lala))) {
    if (nzchar(fs::path_common(c(tf, lala)))) {
      lala <- fs::path_rel(lala, tf)
    }
  }

  dirsToMake <- unique(dirname(file.path(workingPath, lala)))
  de <- dir.exists(dirsToMake)
  if (any(de %in% FALSE)) {
    silence <- lapply(dirsToMake[de %in% FALSE], dir.create, showWarnings = FALSE, recursive = TRUE)
  }
  unlink(file.path(workingPath, lala), recursive = TRUE, force = TRUE)
  reproducible::linkOrCopy(
    file.path(tf, lala),
    file.path(workingPath, lala),
    symlink = FALSE,
    verbose = FALSE
  )
  lala
}

#' Build climate mosaic rasters from ClimateNA tiles
#'
#' Internal functions run in parallel by `buildClimateMosaics()` and
#' `buildClimateMosaicsNormals()` to create the raster mosaics.
#' For best performance, it's arguments should be small to minimize serialization overhead
#' between the main R process and the workers.
#'
#' @param y integer specifying a single data year.
#'
#' @template ClimateNA_climVars
#'
#' @template ClimateNA_tile
#'
#' @template ClimateNA_srcdstdir
#'
#' @keywords internal
#' @rdname climateMosaicsParallel
climateMosaicsParallel <- function(y, climVars, tile, srcdir, dstdir) {
  lapply(climVars, function(v) {
    srcfiles <- srcdir |>
      ## anchor at the path separator: "6$" alone also matches tile directories 16, 26, ...
      fs::dir_ls(regexp = paste0("(/|\\\\)", tile, "$", collapse = "|"), type = "directory") |>
      ## match the year in the directory's OWN name: the full path may contain it too (".../1990-2020/...")
      fs::dir_ls(regexp = paste0("[^/\\\\]*", y, "[^/\\\\]*$"), type = "directory") |>
      fs::dir_ls(regexp = paste0("(/|\\\\)", v, "[.]asc$"), type = "file")

    stopifnot(length(srcfiles) > 0)

    ## vrts must be a single layer, so need to do e.g. monthly climVars by each month
    lapply(unique(basename(srcfiles)), function(mv) {
      mv <- tools::file_path_sans_ext(mv)
      fname <- paste(mv, basename(basename(srcdir)), y, "t", paste(tile, collapse = "-"), sep = "_")
      # dstvrt <- file.path(tempdir(), paste0(fname, ".vrt"))
      dsttif <- file.path(dstdir, paste0(fname, ".tif"))

      # ss <- mget(ls())
      # save(ss, file = paste0("~/tmp/stuff", basename(tempfile()), ".rda"))
      ## cells ClimateNA computed without a DEM elevation are already NA in the archives
      if (length(srcfiles) == 1) {
        newMosaic <- terra::rast(srcfiles)
      } else {
        newMosaic <- lapply(srcfiles, terra::rast) |> terra::sprc() |> terra::mosaic()
      }

      writeRaster(newMosaic, filename = dsttif, overwrite = TRUE)

      ## TODO: by default, layer name is filename; update this to be `mv`
      # sf::gdal_utils(util = "buildvrt", source = srcfiles, destination = dstvrt)
      # sf::gdal_utils(util = "warp", source = dstvrt, destination = dsttif)

      # on.exit(file.remove(dstvrt), add = TRUE)

      return(dsttif)
    }) |>
      unlist()
  }) |>
    unlist()
}

#' Build climate mosaic rasters from ClimateNA tiles
#'
#' @template ClimateNA_type
#'
#' @template ClimateNA_tile
#'
#' @template ClimateNA_climVars
#'
#' @template ClimateNA_years
#'
#' @template ClimateNA_gcmssp
#'
#' @template ClimateNA_srcdstdir
#'
#' @template cl
#'
#' @return character. filepaths corresponding to the raster mosaic files for each `climVar`.
#'         invoked for the side effect of creating these raster mosaics on disk.
#'
#' @export
#' @importFrom fs dir_ls
#' @importFrom future.apply future_lapply
#' @importFrom parallel parLapply stopCluster
#' @importFrom parallelly availableCores
#' @importFrom reproducible checkPath
#' @importFrom sf gdal_utils
#' @importFrom tools file_path_sans_ext
#'
#' @rdname buildClimateMosaics
buildClimateMosaics <- function(
  type,
  tile,
  climVars,
  years,
  gcm = NULL,
  ssp = NULL,
  srcdir = NULL,
  dstdir = NULL,
  cl = NULL
) {
  if (any(grepl("_normal$", climVars))) {
    stop(
      "At least one of 'climVars' is a climate normal variable; ",
      "use buildClimateMosaicsNormals() for these."
    )
  }

  if (any(is.null(srcdir), is.null(dstdir))) {
    stop("both 'srcdir' and 'dstdir' must specified and non-NULL.")
  }

  srcdir <- checkPath(srcdir, create = TRUE)
  dstdir <- checkPath(dstdir, create = TRUE)

  if (getOption("climateData.parallel.backend") == "parallel") {
    if (is.null(cl)) {
      ## TODO: use pemisc::optimalClusterNum() to determine cores based on number of years and tiles
      cores <- min(length(years), parallelly::availableCores(constraints = "connections"))

      cl <- parallelly::makeClusterPSOCK(
        cores,
        default_packages = c("fs", "sf", "terra"),
        rscript_libs = .libPaths(),
        autoStop = TRUE
      )
      on.exit(parallel::stopCluster(cl), add = TRUE)
    }

    ## don't flatten the out list; want to access list of climate variables per year
    tifs <- parallel::parLapply(
      cl,
      years,
      fun = climateMosaicsParallel,
      climVars = climVars,
      tile = tile,
      srcdir = srcdir,
      dstdir = dstdir
    )
  } else if (getOption("climateData.parallel.backend") == "future") {
    tifs <- future.apply::future_lapply(
      years,
      FUN = climateMosaicsParallel,
      climVars = climVars,
      tile = tile,
      srcdir = srcdir,
      dstdir = dstdir
    )
  } else {
    stopForInvalidBackend()
  }

  names(tifs) <- paste0(type, "_", years)

  return(tifs)
}

#' @param p character string specifying the period.
#'
#' @keywords internal
#' @rdname climateMosaicsParallel
climateMosaicsNormalsParallel <- function(
  p,
  climVars,
  tile,
  srcdir,
  dstdir,
  gcm = NULL,
  ssp = NULL
) {
  ## future normals: several scenarios share a tile folder, so select this scenario's period
  ## folder exactly (named as ClimateNA writes it, e.g. CanESM5_ssp245_2011-2040Y)
  periodRegexp <- if (is.null(gcm)) {
    paste0("[^/\\\\]*", p, "[^/\\\\]*$")
  } else {
    paste0("(/|\\\\)", .periodFolder("future_normals", p, "Y", gcm, ssp), "$")
  }
  scenario <- if (is.null(gcm)) NULL else paste0(gcm, "_ssp", ssp)
  lapply(climVars, function(v) {
    nv <- strsplit(v, "_normal")[[1]]
    srcfiles <- srcdir |>
      ## anchor at the path separator: "6$" alone also matches tile directories 16, 26, ...
      fs::dir_ls(regexp = paste0("(/|\\\\)", tile, "$", collapse = "|"), type = "directory") |>
      fs::dir_ls(regexp = periodRegexp, type = "directory") |>
      fs::dir_ls(regexp = paste0("(/|\\\\)", nv, "[.]asc$"), type = "file")

    stopifnot(length(srcfiles) > 0)

    ## vrts must be a single layer, so need to do e.g. monthly climVars by each month
    lapply(unique(basename(srcfiles)), function(mv) {
      mv <- tools::file_path_sans_ext(mv)
      fname <- paste(
        c(mv, basename(srcdir), scenario, p, "t", paste(tile, collapse = "-")),
        collapse = "_"
      )
      dstvrt <- file.path(tempdir(), paste0(fname, ".vrt"))
      dsttif <- file.path(dstdir, paste0(fname, ".tif"))

      ## TODO: by default, layer name is filename; update this to be `mv`
      sf::gdal_utils(util = "buildvrt", source = srcfiles, destination = dstvrt)
      sf::gdal_utils(util = "warp", source = dstvrt, destination = dsttif)

      on.exit(file.remove(dstvrt), add = TRUE)

      return(dsttif)
    }) |>
      unlist()
  }) |>
    unlist()
}

#' @template ClimateNA_period
#'
#' @export
#' @rdname buildClimateMosaics
buildClimateMosaicsNormals <- function(
  type,
  tile,
  climVars,
  period,
  gcm = NULL,
  ssp = NULL,
  srcdir = NULL,
  dstdir = NULL,
  cl = NULL
) {
  if (!all(grepl("_normal$", climVars))) {
    stop(
      "At least one of 'climVars' is not a climate normal variable; ",
      "use buildClimateMosaics() for these."
    )
  }

  if (any(is.null(srcdir), is.null(dstdir))) {
    stop("both 'srcdir' and 'dstdir' must specified and non-NULL.")
  }

  srcdir <- checkPath(srcdir, create = TRUE)
  dstdir <- checkPath(dstdir, create = TRUE)

  if (getOption("climateData.parallel.backend") == "parallel") {
    if (is.null(cl)) {
      ## TODO: use pemisc::optimalClusterNum() to determine cores based on number of periods and tiles
      cores <- min(length(period), parallelly::availableCores(constraints = "connections"))

      cl <- parallelly::makeClusterPSOCK(
        cores,
        default_packages = c("fs", "sf", "terra"),
        rscript_libs = .libPaths(),
        autoStop = TRUE
      )
      on.exit(parallel::stopCluster(cl), add = TRUE)
    }

    ## don't flatten the out list; want to access list of climate variables per year
    tifs <- parallel::parLapply(
      cl,
      period,
      fun = climateMosaicsNormalsParallel,
      climVars = climVars,
      tile = tile,
      srcdir = srcdir,
      dstdir = dstdir,
      gcm = gcm,
      ssp = ssp
    )
  } else if (getOption("climateData.parallel.backend") == "future") {
    tifs <- future.apply::future_lapply(
      period,
      FUN = climateMosaicsNormalsParallel,
      climVars = climVars,
      tile = tile,
      srcdir = srcdir,
      dstdir = dstdir,
      gcm = gcm,
      ssp = ssp
    )
  } else {
    stopForInvalidBackend()
  }
  names(tifs) <- paste0(type, "_", period)

  return(tifs)
}

#' Climate Stacks by Year
#'
#' @param tifs character specifying the filepaths to the climate rasters
#'
#' @template ClimateNA_type
#'
#' @template ClimateNA_climVars
#'
#' @template ClimateNA_years
#'
#' @return list of `SpatRaster`s
#'
#' @export
#' @importFrom terra rast
#' @rdname climateStacksByYear
climateStacksByYear <- function(tifs, climVars, type, years) {
  if (length(tifs) > 0) {
    namesPerYear <- paste0(type, "_", years)
    climStacks_msy <- lapply(namesPerYear, function(y) {
      rs <- lapply(tifs[[y]], function(files) {
        r <- terra::rast(files)
        shortName <- vapply(basename(files), function(f) strsplit(f, "_")[[1]][1], character(1))
        names(r) <- shortName

        return(r)
      }) |>
        terra::rast()
      names(rs) <- climVars

      return(rs)
    })
    names(climStacks_msy) <- namesPerYear
  } else {
    climStacks_msy <- list()
  }

  return(climStacks_msy)
}

#' @template ClimateNA_period
#'
#' @export
#' @importFrom terra rast
#' @rdname climateStacksByYear
climateStacksByPeriod <- function(tifs, climVars, type, period) {
  stopifnot(length(type) == 1, type %in% c("historical", "future"))
  if (length(tifs) > 0) {
    namesPerPeriod <- paste0(type, "_", period)
    climStacks_nrm <- lapply(namesPerPeriod, function(p) {
      rs <- lapply(tifs[[p]], function(files) {
        r <- terra::rast(files)
        shortName <- vapply(basename(files), function(f) strsplit(f, "_")[[1]][1], character(1))
        names(r) <- shortName

        return(r)
      }) |>
        terra::rast()
      shortName <- gsub(paste0("_", type), replacement = "", x = climVars)
      names(rs) <- shortName
      return(rs)
    })
    names(climStacks_nrm) <- namesPerPeriod
  } else {
    climStacks_nrm <- list()
  }

  return(climStacks_nrm)
}
