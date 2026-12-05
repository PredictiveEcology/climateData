## Publishing a batch's zips to the release's bucket (Arbutus object storage, S3 through rclone),
## as objects <prefix>/<release_id>/<zipfile>, or as an earlier release's object when the zip is
## identical. `bucket` is release.yml's `bucket` block: endpoint, container (project id and
## bucket, as in the public URL) and prefix.
##
## Uploads run on the main node, where the rclone remote (`rclone_remote` in _local.R) is set up,
## in parallel on the "uploads" crew controller. Every object is uploaded public (new objects are
## private otherwise) and in a single part, so its ETag is its MD5; each is then checked with an
## anonymous HEAD, as a user's download sees it.

.s3UploadFlags <- c("--s3-acl", "public-read", "--s3-upload-cutoff", "1G")

## The bucket's public URL; an object's URL is <base_url>/<key>.
pipeline_s3_base_url <- function(bucket) {
  paste0(bucket$endpoint, "/", bucket$container)
}

## The object key of a zip of the release.
pipeline_s3_key <- function(bucket, releaseId, zipfile) {
  paste(bucket$prefix, releaseId, zipfile, sep = "/")
}

## rclone's path for a key: the remote and the bare bucket name (the container without the
## project id).
pipeline_s3_path <- function(remote, bucket, key) {
  paste0(remote, ":", sub("^.*:", "", bucket$container), "/", key)
}

## Run rclone; list(status, stdout, stderr).
pipeline_rclone <- function(args) {
  err <- tempfile()
  on.exit(unlink(err))
  out <- suppressWarnings(system2("rclone", args, stdout = TRUE, stderr = err))
  list(
    status = attr(out, "status") %||% 0L,
    stdout = out,
    stderr = if (file.exists(err)) readLines(err, warn = FALSE) else character(0)
  )
}

## What the key holds, from an authenticated listing: 0 rows (no object) or 1 row (id = key,
## md5). Stops naming the key when rclone fails.
pipeline_s3_state <- function(remote, bucket, key) {
  r <- pipeline_rclone(c(
    "lsjson",
    "--hash",
    "--hash-type",
    "MD5",
    "--files-only",
    pipeline_s3_path(remote, bucket, key)
  ))
  if (r$status != 0) {
    stop("rclone couldn't list ", key, ": ", paste(r$stderr, collapse = " "))
  }
  x <- jsonlite::fromJSON(paste(r$stdout, collapse = ""), simplifyVector = FALSE)
  if (length(x) == 0) {
    return(data.frame(id = character(0), md5 = character(0)))
  }
  data.frame(id = key, md5 = x[[1]]$Hashes$md5 %||% NA_character_)
}

## Upload a zip as the key's object, public and in a single part. Stops naming the key when
## rclone fails.
pipeline_s3_put <- function(remote, bucket, key, zip) {
  r <- pipeline_rclone(c("copyto", .s3UploadFlags, zip, pipeline_s3_path(remote, bucket, key)))
  if (r$status != 0) {
    stop("rclone couldn't upload ", key, ": ", paste(r$stderr, collapse = " "))
  }
  invisible(key)
}

## An anonymous HEAD of a public URL, as a user's download sees it: list(status, size, md5 (the
## ETag), modified (epoch seconds)). An HTTP error status is returned, not raised.
pipeline_s3_head <- function(url) {
  resp <- httr2::req_perform(pipeline_s3_head_request(url))
  hdr <- function(name) httr2::resp_header(resp, name) %||% NA_character_
  modified <- hdr("Last-Modified")
  list(
    status = httr2::resp_status(resp),
    size = as.numeric(hdr("Content-Length")),
    md5 = gsub('"', "", hdr("ETag")),
    modified = if (is.na(modified)) NA_real_ else as.numeric(curl::parse_date(modified))
  )
}

## The HEAD request: up to 3 tries, retrying transient HTTP errors and network failures (a DNS
## timeout failed four upload branches of the 3 arcmin release at once).
pipeline_s3_head_request <- function(url) {
  httr2::request(url) |>
    httr2::req_method("HEAD") |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_retry(max_tries = 3, retry_on_failure = TRUE)
}

## Every zip path below the release that a batch can produce.
pipeline_zip_relpaths <- function(spec) {
  vapply(pipeline_subsets(spec$type), \(s) pipeline_zip_relpath(spec, s), character(1))
}

## The `archives` rows (key, zipfile, md5) of an earlier release's index whose objects are in this
## bucket (`baseUrl`), for reusing them; none when the file is missing, has no archives, or its
## release has another base URL or none (a Drive index, before climateData 2.3.0). Read from a
## copy, so the index is never opened in place.
pipeline_previous_archives <- function(index, baseUrl) {
  none <- data.frame(key = character(0), zipfile = character(0), md5 = character(0))
  if (length(index) == 0 || !file.exists(index)) {
    return(none)
  }
  tmp <- tempfile(fileext = ".sqlite")
  on.exit(unlink(paste0(tmp, c("", "-wal", "-shm"))), add = TRUE)
  for (ext in c("", "-wal", "-shm")) {
    if (file.exists(paste0(index, ext))) {
      file.copy(paste0(index, ext), paste0(tmp, ext))
    }
  }
  db <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  on.exit(DBI::dbDisconnect(db), add = TRUE, after = FALSE)
  tables <- DBI::dbListTables(db)
  if (!all(c("archives", "release") %in% tables)) {
    return(none)
  }
  if (!"base_url" %in% DBI::dbListFields(db, "release")) {
    return(none)
  }
  url <- DBI::dbGetQuery(db, "SELECT base_url FROM release LIMIT 1")$base_url
  if (!identical(url, baseUrl)) {
    return(none)
  }
  x <- DBI::dbGetQuery(db, "SELECT key, zipfile, md5 FROM archives WHERE key IS NOT NULL")
  if (nrow(x) == 0) none else x
}

## The previous release's archives rows that this release could reuse, written once to a small
## lookup database (indexed, rollback-journal mode, so upload workers can open it read-only and
## query only their own zips). Returns only the path, so its value never changes: the rows change
## whenever a scenario is added (they are cut to specs_all), and a value that followed them would
## rerun every upload branch. An upload that already ran needs no new lookup.
pipeline_previous_lookup <- function(index, specs, outRoot, baseUrl) {
  prev <- pipeline_previous_archives(index, baseUrl)
  prev <- prev[prev$zipfile %in% unlist(lapply(specs, pipeline_zip_relpaths)), , drop = FALSE]
  prev <- prev[order(prev$zipfile), , drop = FALSE]
  path <- file.path(outRoot, "previous_archives.sqlite")
  tmp <- paste0(path, ".tmp")
  unlink(tmp)
  db <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  DBI::dbExecute(db, "CREATE TABLE prev (zipfile TEXT, key TEXT, md5 TEXT)")
  DBI::dbAppendTable(db, "prev", prev[c("zipfile", "key", "md5")])
  DBI::dbExecute(db, "CREATE INDEX prev_zipfile ON prev (zipfile)")
  DBI::dbDisconnect(db)
  file.rename(tmp, path)
  list(path = path)
}

## The previous release's rows for one batch's zips, from pipeline_previous_lookup().
pipeline_previous_rows <- function(lookup, spec) {
  db <- DBI::dbConnect(RSQLite::SQLite(), lookup$path, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(db))
  DBI::dbGetQuery(
    db,
    "SELECT key, zipfile, md5 FROM prev WHERE zipfile = ?",
    params = list(unname(pipeline_zip_relpaths(spec)))
  )
}

## Upload one zip (see upload_zips()); its row, with key, uploaded and source set.
pipeline_upload_zip <- function(zip, out, previous, bucket, releaseId, remote, replaceChanged) {
  baseUrl <- pipeline_s3_base_url(bucket)
  same <- previous[previous$zipfile == out$zipfile & previous$md5 == out$md5, , drop = FALSE]
  if (nrow(same) > 0) {
    h <- pipeline_s3_head(paste0(baseUrl, "/", same$key[1]))
    if (identical(as.integer(h$status), 200L) && identical(h$md5, out$md5)) {
      out$key <- same$key[1]
      out$uploaded <- h$modified
      out$source <- "reused"
      return(out)
    }
  }

  key <- pipeline_s3_key(bucket, releaseId, out$zipfile)
  act <- .uploadAction(
    pipeline_s3_state(remote, bucket, key),
    out$md5,
    key,
    replace = replaceChanged,
    released = key %in% previous$key
  )
  if (act$action != "found") {
    pipeline_s3_put(remote, bucket, key, zip)
  }

  url <- paste0(baseUrl, "/", key)
  h <- pipeline_s3_head(url)
  ## found with the zip's MD5 but not public (an upload without the ACL): every rerun would find
  ## it and fail here, so the same bytes go up again, public
  if (act$action == "found" && !identical(as.integer(h$status), 200L)) {
    pipeline_s3_put(remote, bucket, key, zip)
    act$action <- "upload"
    h <- pipeline_s3_head(url)
  }
  if (!identical(as.integer(h$status), 200L)) {
    stop("not public: an anonymous HEAD of ", url, " gave HTTP ", h$status)
  }
  if (!identical(h$md5, out$md5) || !isTRUE(h$size == file.size(zip))) {
    stop(
      "the public object's MD5 and size (",
      h$md5,
      ", ",
      h$size,
      ") differ from the zip's (",
      out$md5,
      ", ",
      file.size(zip),
      ")"
    )
  }
  out$key <- key
  out$uploaded <- h$modified
  out$source <- c(found = "found", update = "updated", upload = "uploaded")[[act$action]]
  out
}

## Upload one batch's zips. Each zip is, in order of preference:
##   - "reused": an earlier release (`lookup`, from pipeline_previous_lookup()) has the identical
##     zip in this bucket, still public with that MD5;
##   - "found": the zip's key already holds it (an interrupted run);
##   - "updated": the key holds another MD5 (the zip was rebuilt), replaced in place. Only with
##     replaceChanged (replace_changed in _local.R), and never for a key the previous release's
##     index refers to (.uploadAction() stops); otherwise the upload stops, naming the zip;
##   - "uploaded" as a new object.
## Every object is then checked with an anonymous HEAD: public, with the zip's MD5 and size.
## With dryRun nothing in the bucket is read or written: `source` is "reused" (key from `lookup`,
## not checked) or "dry run" (key NA). Returns one row per zip: subset, key, md5, zipfile (path
## below the release), uploaded (the object's Last-Modified, epoch seconds; NA in a dry run) and
## source.
upload_zips <- function(
  zips,
  spec,
  bucket,
  releaseId,
  dryRun,
  lookup,
  remote = "arbutus",
  replaceChanged = FALSE
) {
  pipeline_load() # .uploadAction(); an upload worker starts without the package
  previous <- if (length(zips) > 0) pipeline_previous_rows(lookup, spec)
  rows <- lapply(zips, function(zip) {
    subset <- basename(dirname(zip))
    out <- data.frame(
      subset = subset,
      key = NA_character_,
      md5 = unname(tools::md5sum(zip)),
      zipfile = pipeline_zip_relpath(spec, subset),
      uploaded = NA_real_,
      source = "dry run"
    )
    if (isTRUE(dryRun)) {
      prev <- previous$key[previous$zipfile == out$zipfile & previous$md5 == out$md5]
      if (length(prev) > 0) {
        out$key <- prev[1]
        out$source <- "reused"
      }
      return(out)
    }
    tryCatch(
      pipeline_upload_zip(zip, out, previous, bucket, releaseId, remote, replaceChanged),
      error = \(e) stop(out$zipfile, ": ", conditionMessage(e), call. = FALSE)
    )
  })
  if (length(rows) == 0) {
    ## an errored zips branch (error = "null")
    return(data.frame(
      subset = character(0),
      key = character(0),
      md5 = character(0),
      zipfile = character(0),
      uploaded = numeric(0),
      source = character(0)
    ))
  }
  do.call(rbind, rows)
}
