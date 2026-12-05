## Downloading the archives: public objects in a bucket, each checked against the MD5 that the
## tile index records for it (archives.md5).

## The request for `url`: up to 3 tries, retrying transient HTTP errors and network failures
## (e.g. a DNS timeout), which httr2 >= 1.0.4 retries only with `retry_on_failure`.
.archiveRequest <- function(url) {
  httr2::request(url) |> httr2::req_retry(max_tries = 3, retry_on_failure = TRUE)
}

## Download `url` to `destfile`; HTTP errors propagate once the tries are used up.
.downloadArchive <- function(url, destfile) {
  httr2::req_perform(.archiveRequest(url), path = destfile)
  invisible(destfile)
}

## The archive at `url` as `<dir>/<basename(url)>` with MD5 `md5`: kept when already there,
## otherwise downloaded (to a temporary file in `dir`, renamed into place once its MD5 matches).
## A mismatch is downloaded once more, then stops with the URL and both MD5s.
.fetchArchive <- function(url, md5, dir) {
  dest <- file.path(dir, basename(url))
  if (file.exists(dest) && identical(unname(tools::md5sum(dest)), md5)) {
    return(dest)
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  .removeStaleParts(dir, basename(url))
  got <- NA_character_
  for (i in 1:2) {
    tmp <- tempfile(paste0(basename(url), "."), tmpdir = dir, fileext = ".part")
    on.exit(unlink(tmp), add = TRUE)
    message("Downloading ", url)
    .downloadArchive(url, tmp)
    got <- unname(tools::md5sum(tmp))
    if (identical(got, md5)) {
      unlink(dest)
      if (!file.rename(tmp, dest)) {
        stop("Couldn't move the download of ", url, " into place as ", dest, call. = FALSE)
      }
      return(dest)
    }
    unlink(tmp)
  }
  stop(
    "The download of ",
    url,
    " doesn't match the tile index: expected MD5 ",
    md5,
    ", got ",
    got,
    ". Try again later; if it persists, report it at ",
    "https://github.com/PredictiveEcology/climateData/issues",
    call. = FALSE
  )
}

## Remove `zip`'s partial downloads in `dir` (<zip>.<random>.part) left by a session killed
## mid-download, whose on.exit() never ran: those unmodified for a day, so never a download still
## running in another process.
.removeStaleParts <- function(dir, zip) {
  f <- list.files(dir, all.files = TRUE, full.names = TRUE)
  f <- f[startsWith(basename(f), paste0(zip, ".")) & endsWith(f, ".part")]
  old <- difftime(Sys.time(), file.mtime(f), units = "days") > 1
  unlink(f[which(old)])
}
