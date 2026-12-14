## Downloading the archives (public objects in a bucket): through reproducible::preProcess(), so
## that they are retried, checked against the server's MD5 ETag, logged, and shared between
## destinationPaths when options(reproducible.destinationPathShared) is set. Each archive is also
## checked against the MD5 the tile index records for it: preProcess() keeps a file that fails its
## ETag check twice with the same bytes.

## The archive at `url` as `<dir>/<basename(url)>` with MD5 `md5`, downloaded unless already there.
## `archive = NA` keeps preProcess() from extracting it: callers extract what they need. A copy
## with another MD5 is forgotten and downloaded once more; a second mismatch stops with both MD5s.
.fetchArchive <- function(url, dir, md5) {
  got <- NA_character_
  for (i in 1:2) {
    path <- reproducible::preProcess(
      url = url,
      targetFile = basename(url),
      archive = NA,
      fun = NA,
      destinationPath = dir
    )$targetFilePath
    got <- unname(tools::md5sum(path))
    if (identical(got, md5)) {
      return(path)
    }
    .forgetArchive(basename(path), dir)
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

## Remove `file` from `dir` and from the shared copy of `dir`'s downloads, with its `.hash`
## sidecar and its CHECKSUMS.txt row, so that preProcess() has nothing left to trust.
.forgetArchive <- function(file, dir) {
  shared <- getOption("reproducible.destinationPathShared")
  dirs <- c(dir, shared, file.path(shared, tools::file_path_sans_ext(file)))
  findSidecars <- utils::getFromNamespace(".findRemoteHashSidecars", "reproducible")
  for (d in dirs) {
    unlink(c(file.path(d, file), findSidecars(file, d)))
    checksums <- file.path(d, "CHECKSUMS.txt")
    if (file.exists(checksums)) {
      reproducible::purgeChecksums(checksums, file)
    }
  }
}
