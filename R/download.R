## Downloading the archives (public objects in a bucket): through reproducible::preProcess(), so
## that they are retried, checked against the server's MD5 ETag, logged, and shared between
## destinationPaths when options(reproducible.destinationPathShared) is set.

## The archive at `url` as `<dir>/<basename(url)>`, downloaded unless already there. `archive = NA`
## keeps preProcess() from extracting it: callers extract what they need.
.fetchArchive <- function(url, dir) {
  reproducible::preProcess(
    url = url,
    targetFile = basename(url),
    archive = NA,
    fun = NA,
    destinationPath = dir
  )$targetFilePath
}
