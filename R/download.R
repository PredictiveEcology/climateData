## Downloading the archives (public objects in a bucket): through reproducible::preProcess(), so
## that they are retried, checked against the server's MD5 ETag, logged, and shared between
## destinationPaths when options(reproducible.destinationPathShared) is set. Each archive is also
## checked against the MD5 the tile index records for it: preProcess() keeps a file that fails its
## ETag check twice with the same bytes.

## The archive at `url` as `<dir>/<basename(url)>` with MD5 `md5`, downloaded unless already there.
## `archive = NA` keeps preProcess() from extracting it: callers extract what they need. A copy
## with another MD5 is forgotten and downloaded once more; a second mismatch stops with both MD5s.
## The MD5 is computed only for a file this call put in `dir` (preProcess() doesn't say whether it
## downloaded or linked, so: the file is new or its size or time changed) or that no `.hash`
## sidecar vouches for. A file unchanged and vouched for was checked when it arrived, so a later
## run reads none of the tiles it already has. The cost: a tile damaged on disk without its size
## or time changing is not noticed on later runs (the code before this hashed every tile every
## time).
.fetchArchive <- function(url, dir, md5) {
  file <- basename(url)
  findSidecars <- utils::getFromNamespace(".findRemoteHashSidecars", "reproducible")
  got <- NA_character_
  for (i in 1:2) {
    before <- file.info(file.path(dir, file))[, c("size", "mtime")]
    path <- reproducible::preProcess(
      url = url,
      targetFile = file,
      archive = NA,
      fun = NA,
      destinationPath = dir
    )$targetFilePath
    after <- file.info(path)[, c("size", "mtime")]
    vouched <- length(findSidecars(file, dir)) > 0L
    if (vouched && isTRUE(all(before == after))) {
      return(path)
    }
    got <- unname(tools::md5sum(path))
    if (identical(got, md5)) {
      return(path)
    }
    .forgetArchive(file, dir, got)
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

## Remove `file`, which has MD5 `bad`, from `dir`, with its `.hash` sidecar and its CHECKSUMS.txt
## row, so that preProcess() has nothing left to trust. The copy in
## `reproducible.destinationPathShared` goes only if it has the same MD5: another job may have put
## a good copy there since, and other study areas are using that one. That part runs under the lock
## preProcess() holds while it fills the shared folder for this file, so it never hashes or deletes
## a copy that is being renamed in, and never removes a file a job is about to link.
.forgetArchive <- function(file, dir, bad) {
  findSidecars <- utils::getFromNamespace(".findRemoteHashSidecars", "reproducible")
  forget <- function(d) {
    unlink(c(file.path(d, file), findSidecars(file, d)))
    checksums <- file.path(d, "CHECKSUMS.txt")
    if (file.exists(checksums)) {
      reproducible::purgeChecksums(checksums, file)
    }
  }
  forget(dir)
  shared <- getOption("reproducible.destinationPathShared")
  if (is.null(shared)) {
    return(invisible())
  }
  withStashLock <- utils::getFromNamespace(".withStashLock", "reproducible")
  stashLockDir <- utils::getFromNamespace(".stashLockDir", "reproducible")
  withStashLock(list(dir = stashLockDir(shared), name = file), {
    for (d in c(shared, file.path(shared, tools::file_path_sans_ext(file)))) {
      if (file.exists(file.path(d, file)) &&
          identical(unname(tools::md5sum(file.path(d, file))), bad)) {
        forget(d)
      }
    }
  })
  invisible()
}
