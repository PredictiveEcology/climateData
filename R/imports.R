#' non-exported objects and functions from other packages
#'
#' @importFrom utils getFromNamespace
#' @keywords internal
#' @rdname imports
.listFilesInArchive <- utils::getFromNamespace(".listFilesInArchive", "reproducible")

#' @rdname imports
.whichExtractFn <- utils::getFromNamespace(".whichExtractFn", "reproducible")

## httr2 and curl are not called here: reproducible only suggests them, and without them its
## downloads fall back to download.file(), with no retries and no MD5 ETag check.
#' @importFrom curl new_handle
#' @importFrom httr2 request
NULL
