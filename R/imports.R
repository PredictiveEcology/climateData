#' non-exported objects and functions from other packages
#'
#' @importFrom utils getFromNamespace
#' @keywords internal
#' @rdname imports
assessGoogle <- utils::getFromNamespace("assessGoogle", "reproducible")

#' @rdname imports
.listFilesInArchive <- utils::getFromNamespace(".listFilesInArchive", "reproducible")

#' @rdname imports
.whichExtractFn <- utils::getFromNamespace(".whichExtractFn", "reproducible")

## climateData downloads the climate archives and makeClimateDEM()'s DEM with httr2 itself
## (.downloadArchive()).
