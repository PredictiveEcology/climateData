## Paths from _local.R reach zip, docker and rclone through the shell (system2()), unquoted: a path
## with a space or a quote would break those calls part-way through a run.

## Stops, naming the settings, when a path in `local` (_local.R) holds a space or a quote.
pipeline_check_paths <- function(local) {
  keys <- c("climatena_dir", "dem_dir", "out_root", "work_dir")
  bad <- keys[vapply(
    keys,
    function(k) isTRUE(grepl("[[:space:]'\"]", local[[k]] %||% "")),
    logical(1)
  )]
  if (length(bad) > 0) {
    stop(
      "_local.R: ",
      paste(bad, collapse = ", "),
      " must not hold spaces or quotes (the pipeline passes paths to zip, docker and rclone ",
      "through the shell)",
      call. = FALSE
    )
  }
  invisible(local)
}
