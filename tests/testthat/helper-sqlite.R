## A copy of the shipped tile index in its own temporary folder (removed when the calling test ends),
## so a test can tell whether anything else appears beside it.
dbCopy <- function(env = parent.frame()) {
  d <- tempfile("extdata")
  dir.create(d)
  f <- file.path(d, "ClimateNA_tiles.sqlite")
  file.copy(ClimateNA_tiles_sqlite(), f)
  withr::defer({
    Sys.chmod(d, "755")
    unlink(d, recursive = TRUE)
  }, envir = env)
  f
}
