#' non-exported objects and functions from other packages
#'
#' @importFrom utils getFromNamespace
#' @keywords internal
#' @rdname imports
.listFilesInArchive <- utils::getFromNamespace(".listFilesInArchive", "reproducible")

#' @rdname imports
.whichExtractFn <- utils::getFromNamespace(".whichExtractFn", "reproducible")
