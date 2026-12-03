## Refreshing the bucket's browsable catalogue (one index.html per folder, from buckethost's
## generateIndexes()) after uploads. It lists every object in the bucket and rewrites every page,
## the pages of the bucket's other data too, so `settings` (release.yml's `catalogue` block:
## heading, disclaimer_html, host_note) must match the settings its other users run it with.

## Rewrite the catalogue for `bucket` through the rclone `remote`; list(pages, at) or, in a dry
## run or with `settings$refresh` FALSE, NULL with nothing read or written. `index` only orders
## it after the index. `generate` is buckethost::generateIndexes() unless given (tests).
pipeline_catalogue <- function(index, bucket, remote, settings, dryRun, generate = NULL) {
  if (isTRUE(dryRun) || isFALSE(settings$refresh)) {
    return(NULL)
  }
  generate <- generate %||% buckethost::generateIndexes
  pages <- generate(
    container = bucket$container,
    endpoint = bucket$endpoint,
    remote = remote,
    heading = settings$heading,
    disclaimerHtml = settings$disclaimer_html %||% "",
    hostNote = settings$host_note,
    quiet = TRUE
  )
  list(pages = length(pages), at = as.numeric(Sys.time()))
}
