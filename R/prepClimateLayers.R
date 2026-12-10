.allowedClimDotsNames <- c("historical_period", "historical_years", "future_period", "future_years")

## Internal functions that build the layers `prepClimateLayers()` caches. Their bodies are part of the
## cache key, so a change to any of them (e.g. `climateMosaicsParallel()`) rebuilds the cached
## layers.
.climateBuilders <- c(
  "climateMosaicsParallel",
  "climateMosaicsNormalsParallel",
  "climateStacksByYear",
  "climateStacksByPeriod",
  "calcStackLayersType",
  "calcAsIs",
  "calcMDC",
  "calcCumMDC"
)

#' Digest of the bodies of the layer-building functions
#'
#' @param envir environment in which to find `.climateBuilders`.
#' @return a digest string.
#' @keywords internal
#' @importFrom reproducible .robustDigest
climateBuilderDigest <- function(envir = topenv()) {
  mget(.climateBuilders, envir = envir) |>
    lapply(function(f) list(formals(f), body(f))) |>
    .robustDigest()
}

#' Determine MSYN type of a climate variable
#'
#' @template ClimateNA_climVars
#'
#' @export
#' @rdname climVarTypes
whichMSYN <- function(climVars) {
  vapply(
    climVars,
    function(x) {
      if (grepl("_normal$", x)) {
        "N" ## all normals are yearly/annual?
      } else if (grepl(".*_(wt|sp|sm|at)$", x)) {
        "S"
      } else if (grepl(".*[0-1][1-9]$", x)) {
        "M"
      } else {
        "Y"
      }
    },
    character(1)
  )
}

#' @export
#' @importFrom dplyr first
#' @rdname climVarTypes
whichTypes <- function(climVars) {
  vapply(
    climVars,
    function(x) {
      type <- strsplit(x, "_") |> unlist() |> dplyr::first()
      type <- ifelse(grepl("_normal$", x), paste0(type, "_normal"), type)
      return(type)
    },
    character(1)
  )
}

#' Extract historical or future years (or periods) from a climate variables list
#'
#' @template climVarsList
#'
#' @param type character string specifying one of:
#'        `r paste0("'", paste0(.allowedClimDotsNames, collapse = "', '"), "'")`.
#'
#' @export
extractTimes <- function(climateVarsList, type) {
  stopifnot(type %in% .allowedClimDotsNames)

  lapply(climateVarsList, function(v) {
    v[[".dots"]][[type]]
  }) |>
    unlist() |>
    unname() |>
    unique() |>
    sort()
}

#' Prepare rasters for derived and 'as-is' climate variables
#'
#' Archives are downloaded and extracted to a subfolder of `srcdir` named for the data release
#' (`climateDataRelease()$release_id`, e.g. `cna-v7.70-1arcmin`), and the rasters are written to
#' the subfolder of `dstdir` of the same name. A new release's archives keep the earlier names,
#' and the 1 and 3 arcmin releases' files have the same names, so they would otherwise not
#' replace files already there. Folders from earlier releases are not used again and can be
#' deleted. `options(climateData.resolution)` chooses the release (see [ClimateNA_tiles_sqlite()]);
#' set it in the R process that calls `prepClimateLayers()`, as a new process (e.g. a targets
#' worker) starts with the default, 1 arcmin.
#'
#' @template climVarsList
#'
#' @template ClimateNA_srcdstdir
#'
#' @template ClimateNA_tile
#'
#' @template ClimateNA_gcmssp
#'
#' @template cl
#'
#' @template studyArea
#'
#' @param studyAreaName character string giving  the name of the study area.
#'
#' @template rasterToMatch
#'
#' @param currentModuleName character string giving the name of the current module.
#'                          used to tag `Cache` entries.
#'
#' @param ... additional arguments (not used)
#'
#' @export
#' @importFrom dplyr first last
#' @importFrom purrr transpose
#' @importFrom reproducible .robustDigest Cache postProcessTo
#' @importFrom sf st_union
#' @importFrom terra aggregate rast set.names
#' @importFrom stringr str_remove
#'
#' @examples
#' if (require("archive", quietly = TRUE) &&
#'     require("SpaDES.tools", quietly = TRUE) &&
#'     !isTRUE(as.logical(Sys.getenv("CI", "false")))) {
#'   dPath <- file.path(tempdir(), "test_prepClimateLayers")
#'   climateType <- "historical"
#'   climatePath <- file.path(dPath, "climate") |> reproducible::checkPath(create = TRUE)
#'   climatePathOut <- file.path(climatePath, "outputs") |> reproducible::checkPath(create = TRUE)
#'   historical_prd <- c("1951_1980", "1981_2010")
#'   historical_yrs <- c(2011:2015)
#'   future_yrs <- c(2021:2025)
#'   GCM <- "CanESM5"
#'   SSP <- 370
#'   studyArea <- SpaDES.tools::randomStudyArea(size = 1e10)
#'   rasterToMatch <- terra::rast(studyArea, resolution = 250) |>
#'     terra::rasterize(studyArea, y = _)
#'
#'   ## ATA mixes seasonal and normal variables; uses custom fun
#'   ## CMI uses yearly variable; no fun (as is)
#'   ## FFP uses yearly  variable; no fun (as is); similar name to bFFP and eFFP
#'   ## MDC uses monthly vars; uses custom fun
#'   climateVariables <- list(
#'     historical_CMI = list(
#'       vars = "historical_CMI",
#'       fun = quote(calcAsIs),
#'       .dots = list(historical_years = historical_yrs)
#'     ),
#'     historical_FFP_normal = list(
#'       vars = "historical_FFP_normal", ## ensure FFP only; not bFFP nor eFFP
#'       fun = quote(calcAsIs),
#'       .dots = list(historical_period = historical_prd)
#'     ),
#'     future_FFP = list(
#'       vars = "future_FFP", ## ensure FFP only; not bFFP nor eFFP
#'       fun = quote(calcAsIs),
#'       .dots = list(future_years = future_yrs)
#'     ),
#'     historical_MDC = list(
#'       vars = c(sprintf("historical_PPT%02d", 4:9), sprintf("historical_Tmax%02d", 4:9)),
#'       fun = quote(calcMDC),
#'       .dots = list(historical_years = historical_yrs)
#'     ),
#'     future_CMD_sm = list(
#'       vars = "future_CMD_sm",
#'       fun = quote(calcAsIs),
#'       .dots = list(future_years = future_yrs)
#'     )
#'   )
#'
#'   climateRasters <- prepClimateLayers(
#'     climateVarsList = climateVariables,
#'     srcdir = climatePath,    ## raw inputs, downloaded from the bucket
#'     dstdir = climatePathOut, ## intermediate + final outputs
#'     gcm = GCM,
#'     ssp = SSP,
#'     cl = NULL,
#'     studyArea = studyArea,
#'     studyAreaName = "my_study_area",
#'     rasterToMatch = rasterToMatch
#'   )
#' }
prepClimateLayers <- function(
  climateVarsList,
  srcdir,
  dstdir,
  tile = NULL,
  gcm = NULL,
  ssp = NULL,
  cl = NULL,
  studyArea = NULL,
  studyAreaName = NULL,
  rasterToMatch = NULL,
  currentModuleName = "NoModule",
  ...
) {
  stopifnot(
    !missing(srcdir),
    !missing(dstdir),
    (!is.null(tile) && is.null(studyArea) && is.null(rasterToMatch)) || ## pass tile but not sA/RTM
      (is.null(tile) && !is.null(studyArea) && !is.null(rasterToMatch)) ## pass sA/RTM but not tile
  )

  ## one folder per data release, for downloads and outputs: a new release's zips keep the old
  ## names, and the two resolutions' files have the same names
  releaseId <- climateDataRelease()$release_id
  climatePath <- file.path(srcdir, releaseId)
  climatePathOut <- file.path(dstdir, releaseId)

  ## need full study area perimeter w/o subpolygons
  if (!is.null(studyArea)) {
    if (is(studyArea, "sf")) {
      studyArea <- sf::st_union(studyArea)
    } else if (is(studyArea, "SpatVector")) {
      studyArea <- terra::aggregate(studyArea)
    }
  }

  if (is.null(tile) && !is.null(studyArea) && !is.null(rasterToMatch)) {
    tile <- whereAmI(studyArea)
  }

  ## determine which climate vars are needed from climateVarsList$newVar$var
  ## annual vars: XXX
  ## monthly vars: XXX00
  ## seasonal vars: XXX_zz
  ## normal vars: will need to be prefixed with 'normal_'
  needVars <- purrr::transpose(climateVarsList)[["vars"]] |> unlist() |> unname() |> unique()
  .stopIfLegacyRadiation(needVars)
  types <- whichTypes(needVars)
  MSYN <- whichMSYN(needVars)
  unique_types_msy <- paste0(types, "_", MSYN) |>
    gsub("_normal", "", x = _) |>
    unique() |>
    .consolidateClimateTypes()

  ## determine which years / periods we need to get
  historical_years <- extractTimes(climateVarsList, "historical_years")
  historical_period <- extractTimes(climateVarsList, "historical_period")
  future_years <- extractTimes(climateVarsList, "future_years")
  future_period <- extractTimes(climateVarsList, "future_period")

  ## 2. download and extract multiple archives per tile (by decade)
  climPreProcessOut <- lapply(unique_types_msy, function(type_msyn) {
    if (type_msyn %in% c("historical_M", "historical_S", "historical_Y", "historical_MSY")) {
      type <- "historical"
      msy <- strsplit(type_msyn, "historical_")[[1]] |> dplyr::last()
      climatePath_type <- file.path(climatePath, type)
      urls <- getClimateURLs(type = type, tile = tile, years = historical_years, msy = msy)
      out <- getClimateTiles(
        tile = tile,
        climateURLs = urls,
        climatePath = climatePath_type,
        needVars = needVars
      )
      allDirs <- file.path(
        climatePath_type,
        rep(tile, length(historical_years)),
        paste0("Year_", historical_years, msy)
      ) |>
        sort()
    } else if (type_msyn == "historical_N") {
      type <- "historical_normals"
      climatePath_type <- file.path(climatePath, "historical", "normals")
      urls <- getClimateURLs(type = type, tile = tile, msy = "Y")
      out <- getClimateTiles(
        tile = tile,
        climateURLs = urls,
        climatePath = climatePath_type,
        needVars = needVars
      )
      allDirs <- file.path(
        climatePath_type,
        rep(tile, length(historical_period)),
        paste0("Normal_", historical_period, "Y")
      ) |>
        sort()
    } else if (type_msyn %in% c("future_M", "future_S", "future_Y", "future_MSY")) {
      type <- "future"
      msy <- strsplit(type_msyn, "future_")[[1]] |> dplyr::last()
      climatePath_type <- file.path(climatePath, type)
      urls <- getClimateURLs(
        type = type,
        tile = tile,
        years = future_years,
        msy = msy,
        gcm = gcm,
        ssp = ssp
      )
      out <- getClimateTiles(
        tile = tile,
        climateURLs = urls,
        climatePath = climatePath_type,
        needVars = needVars
      )
      allDirs <- file.path(
        climatePath_type,
        rep(tile, length(future_years)),
        paste0(gcm, "_ssp", ssp, "@", future_years, msy)
      ) |>
        sort()
    } else if (type_msyn == "future_N") {
      type <- "future_normals"
      climatePath_type <- file.path(climatePath, "future", "normals")
      urls <- getClimateURLs(type = type, tile = tile, msy = "Y", gcm = gcm, ssp = ssp)
      out <- getClimateTiles(
        tile = tile,
        climateURLs = urls,
        climatePath = climatePath_type,
        needVars = needVars
      )
      ## every tile x period, with the folder name ClimateNA writes (e.g. CanESM5_ssp245_2011-2040Y)
      allDirs <- file.path(
        climatePath_type,
        rep(tile, each = length(future_period)),
        rep(.periodFolder("future_normals", future_period, "Y", gcm, ssp), times = length(tile))
      ) |>
        sort()
    } else {
      stop("unknown climate variable type: ", type_msyn)
    }

    .stopIfMissingClimateDirs(allDirs)

    return(out)
  })

  ## 3. load data into R -- build vrts and write mosaic tifs to disk
  ##    these are **unprojected** tile mosaics and will need to be postProcessed

  ## historical
  vars_hist_msy <- grep("^historical_", needVars, value = TRUE) |>
    grep("_normal$", x = _, value = TRUE, invert = TRUE) |>
    gsub("^historical_", "", x = _) ## strip prefix
  stopifnot(all(vars_hist_msy %in% .allowedClimateVars_MSY))

  if (length(vars_hist_msy) > 0) {
    tifs_hist_msy <- buildClimateMosaics(
      type = "historical",
      tile = tile,
      climVars = vars_hist_msy,
      years = historical_years,
      srcdir = file.path(climatePath, "historical"),
      dstdir = climatePathOut,
      cl = cl
    )
  } else {
    tifs_hist_msy <- list()
  }

  ## historical_normals
  vars_hist_nrm <- grep("^historical_", needVars, value = TRUE) |>
    grep("_normal$", x = _, value = TRUE) |>
    gsub("^historical_", "", x = _) ## strip prefix
  stopifnot(all(sub("_normal$", "", vars_hist_nrm) %in% .allowedClimateVars_nrm))

  if (length(vars_hist_nrm) > 0) {
    tifs_hist_nrm <- buildClimateMosaicsNormals(
      type = "historical",
      tile = tile,
      climVars = vars_hist_nrm,
      period = historical_period,
      srcdir = file.path(climatePath, "historical", "normals"),
      dstdir = climatePathOut,
      cl = cl
    )
  } else {
    tifs_hist_nrm <- list()
  }

  ## future
  vars_futu_msy <- grep("^future_", needVars, value = TRUE) |>
    grep("_normal$", x = _, value = TRUE, invert = TRUE) |>
    gsub("^future_", "", x = _) ## strip prefix
  stopifnot(all(vars_futu_msy %in% .allowedClimateVars_MSY))

  if (length(vars_futu_msy) > 0) {
    tifs_futu_msy <- buildClimateMosaics(
      type = "future",
      tile = tile,
      climVars = vars_futu_msy,
      years = future_years,
      gcm = gcm,
      ssp = ssp,
      srcdir = file.path(climatePath, "future"),
      dstdir = climatePathOut,
      cl = cl
    )
  } else {
    tifs_futu_msy <- list()
  }

  ## future_normals
  vars_futu_nrm <- grep("^future_", needVars, value = TRUE) |>
    grep("_normal$", x = _, value = TRUE) |>
    gsub("^future_", "", x = _) ## strip prefix
  stopifnot(all(sub("_normal$", "", vars_futu_nrm) %in% .allowedClimateVars_nrm))

  if (length(vars_futu_nrm) > 0) {
    tifs_futu_nrm <- buildClimateMosaicsNormals(
      type = "future",
      tile = tile,
      climVars = vars_futu_nrm,
      period = future_period,
      gcm = gcm,
      ssp = ssp,
      srcdir = file.path(climatePath, "future", "normals"),
      dstdir = climatePathOut,
      cl = cl
    )
  } else {
    tifs_futu_nrm <- list()
  }

  ## TODO: is this strictly necessary; wouldn't GDAL buildvrt fail during buildClimateMosaics()?
  tifs_msy <- append(tifs_hist_msy, tifs_futu_msy)
  tifs_nrm <- append(tifs_hist_nrm, tifs_futu_nrm)
  tifs <- append(tifs_msy, tifs_nrm)
  tifFiles <- unlist(tifs)
  lost <- tifFiles[!file.exists(tifFiles)]
  if (length(lost) > 0) {
    stop(
      "These mosaic rasters were not written to ",
      climatePathOut,
      ": ",
      paste(basename(lost), collapse = ", "),
      ". Check that their archives were downloaded and extracted in ",
      climatePath,
      ".",
      call. = FALSE
    )
  }

  ## ClimateNA v7.41 (August 01, 2023) release note:
  ## Climate variables with decimals are no longer converted to integers in raster format.
  climStacks_historical_MSY <- climateStacksByYear(
    tifs = tifs_hist_msy,
    climVars = vars_hist_msy,
    type = "historical",
    years = historical_years
  )

  climStacks_historical_N <- climateStacksByPeriod(
    tifs = tifs_hist_nrm,
    climVars = vars_hist_nrm,
    type = "historical",
    period = historical_period
  )

  climStacks_future_MSY <- climateStacksByYear(
    tifs = tifs_futu_msy,
    climVars = vars_futu_msy,
    type = "future",
    years = future_years
  )

  climStacks_future_N <- climateStacksByPeriod(
    tifs = tifs_futu_nrm,
    climVars = vars_futu_nrm,
    type = "future",
    period = future_period
  )

  climStacks <- c(
    climStacks_historical_MSY,
    climStacks_future_MSY,
    climStacks_historical_N,
    climStacks_future_N
  )

  ## 4. do `climateVarsList$newVar$fun` to the tifs (still **unprojected**)
  climDataFun <- lapply(climateVarsList, function(newClimVar) {
    climVars <- newClimVar[["vars"]]
    climFun <- newClimVar[["fun"]]
    climDots <- newClimVar[[".dots"]]

    ## assert/check that climVars correspond to names(climDots)
    vars_hist_msy <- climVars[grepl("^historical_", climVars) & !grepl("_normal$", climVars)]
    if (length(vars_hist_msy) > 0) {
      stopifnot("historical_years" %in% names(climDots))
    }

    vars_hist_nrm <- climVars[grepl("^historical_.*_normal", climVars)]
    if (length(vars_hist_nrm) > 0) {
      stopifnot("historical_period" %in% names(climDots))
    }

    vars_futu_msy <- climVars[grepl("^future", climVars) & !grepl("_normal$", climVars)]
    if (length(vars_futu_msy) > 0) {
      stopifnot("future_years" %in% names(climDots))
    }

    vars_futu_nrm <- climVars[grepl("^future_.*_normal", climVars)]
    if (length(vars_futu_nrm) > 0) {
      stopifnot("future_period" %in% names(climDots))
    }

    if (any(!names(climDots) %in% .allowedClimDotsNames)) {
      warning(glue::glue(
        "'climateVarsList' element '.dots' with possibly incorrect name:\n{names(climDots)}"
      ))
    }
    ## end assertions/checks
    funOut <- do.call(eval(climFun), list(stacks = climStacks, layers = climVars, .dots = climDots))

    return(funOut)
  })

  ## 5. post-process (i.e., GIS) the now-whole rasters for the studyArea
  if (is.null(studyAreaName)) {
    studyAreaName <- paste0("tiles_", paste0(tile, collapse = "-"))
  }

  digest4cache <- c(
    "climatePathOut",
    "currentModuleName",
    "releaseId",
    .allowedClimDotsNames,
    "rasterToMatch",
    "studyArea",
    "studyAreaName"
  ) |>
    mget(envir = environment()) |>
    c(builders = climateBuilderDigest()) |>
    .robustDigest(object = _)

  climData <- lapply(names(climDataFun), function(nm) {
    newClimRast <- climDataFun[[nm]]
    type <- strsplit(nm, "_")[[1]] |> dplyr::first()
    var <- stringr::str_remove(nm, paste0(type, "_"))
    fname <- paste(var, type, studyAreaName, sep = "_")
    climRast <- postProcessTo(
      from = newClimRast,
      to = rasterToMatch,
      maskTo = studyArea,
      writeTo = file.path(climatePathOut, paste0(fname, ".tif")),
      gdal = if (terra::nlyr(newClimRast) > 1) climateStackGdalOptions(), ## an argument, so in the Cache() key
      useCache = FALSE, ## use internal cache for postProcessTo
      overwrite = TRUE
    ) |>
      Cache(
        omitArgs = c("to", "maskTo", "overwrite"), # don't digest these each time
        .functionName = paste0("prepClimateLayers_", fname),
        .cacheExtra = digest4cache,
        quick = c("writeTo", "climatePath", "climatePathOut"), # don't cache on outputs
        userTags = c(paste0(type[1]), fname)
      )
    # terra::time(climRast, tstep = "year") <- years ## TODO: what about monthly?

    return(climRast)
  })
  names(climData) <- names(climDataFun) ## TODO: verify

  return(climData)
}

## Which archives to download, from the needed "<type>_<M|S|Y|N>" types. An MSY ("all") archive
## holds every file of the M, S and Y archives (checked: 180 monthly, 60 seasonal and 25 yearly
## files per year). Seasonal variables alone come from the S archives that v3.0.0 data releases
## publish; with monthly or yearly ones, from MSY. Once MSY is needed, M and Y come from it too --
## downloading them separately is redundant, and some older M archives on the server are
## incomplete (e.g. tile 46's future 2080s lacks 2085), which stopped runs.
.consolidateClimateTypes <- function(types) {
  for (tp in c("historical", "future")) {
    if (paste0(tp, "_S") %in% types && any(paste0(tp, c("_M", "_Y")) %in% types)) {
      types[types == paste0(tp, "_S")] <- paste0(tp, "_MSY")
    }
  }
  for (tp in c("historical", "future")) {
    if (paste0(tp, "_MSY") %in% types) {
      types <- sub(paste0("^", tp, "_(M|Y)$"), paste0(tp, "_MSY"), types)
    }
  }
  unique(types)
}

#' GDAL creation options for the multi-layer climate stacks
#'
#' A yearly layer is read on its own (one `year<YYYY>` layer out of ~90), which is slow if the
#' layers are pixel-interleaved in 1-row strips (GDAL's default): every read decompresses all
#' layers. Band-interleaved 256 x 256 tiles (GDAL's usual tile size: small enough that one layer
#' touches few tiles, big enough to compress well) let a single layer be read without touching
#' the others. Compression is left to terra's default (LZW).
#'
#' `prepClimateLayers()` writes its multi-layer stacks with these options. Code that rewrites
#' those stacks, or caches a call to `prepClimateLayers()`, can use them too: add the value to
#' the cache key (e.g., `.cacheExtra`), because `Cache()` digests a function's source, not the
#' values it refers to.
#'
#' @return character vector of GDAL creation options, for `terra::writeRaster(gdal = )` or
#'   `reproducible::postProcessTo(gdal = )`.
#' @export
climateStackGdalOptions <- function() {
  c("INTERLEAVE=BAND", "TILED=YES", "BLOCKXSIZE=256", "BLOCKYSIZE=256")
}
