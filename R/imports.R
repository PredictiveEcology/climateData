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

## climateData downloads the climate archives with httr2 itself (.downloadArchive()).

## makeClimateDEM() downloads its DEM from Google Drive through reproducible::prepInputs(), which
## needs googledrive but has it only in Suggests, so climateData imports it to make sure it is
## installed.
#' @importFrom googledrive as_id
NULL
