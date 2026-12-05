#' What to do with a zip in the bucket
#'
#' Given the objects already under the zip's key (one at most in a bucket): reuse one with the
#' same MD5 (`"found"`); else, if `replace`, replace a differing one in place (`"update"`); else
#' upload a new object (`"upload"`). When several candidates differ, the one with ID `key` is
#' updated; if none has it, this stops. Without `replace`, a differing object stops the upload,
#' so a release's files change only when the maintainer asks (`replace_changed` in `_local.R`).
#' An object a released index refers to (`released`) is never replaced: installed copies of that
#' release check downloads against its MD5, so a fix to released data needs a new release id.
#'
#' @param there data.frame with columns `id` and `md5` (`NA` when the store gives none).
#' @param md5 character. The zip's MD5.
#' @param key character or `NULL`. The zip's object key, if it has one.
#' @param replace logical. Replace a differing object in place?
#' @param released logical. Does a released index (the previous release's) refer to `key`?
#'
#' @return list: `action` (`"found"`, `"update"` or `"upload"`) and `id` (`NA` for `"upload"`).
#'
#' @keywords internal
.uploadAction <- function(there, md5, key = NULL, replace = FALSE, released = FALSE) {
  same <- which(there$md5 %in% md5)
  if (length(same) > 0) {
    return(list(action = "found", id = there$id[same[1]]))
  }
  if (nrow(there) == 0) {
    return(list(action = "upload", id = NA_character_))
  }
  id <- if (!is.null(key) && any(there$id %in% key)) {
    key
  } else if (nrow(there) == 1) {
    there$id
  } else {
    stop(
      "several same-named files differ from the zip (",
      paste(there$id, collapse = ", "),
      ") and none is the index's; remove the stray ones"
    )
  }
  if (isTRUE(released)) {
    stop(
      "a released index refers to ",
      id,
      ", which differs from the zip. It is never replaced: installed copies check downloads ",
      "against its MD5. A fix to released data needs a new release_id"
    )
  }
  if (!isTRUE(replace)) {
    stop(
      "the bucket's object ",
      id,
      " differs from the zip; set replace_changed = TRUE in _local.R to replace it in place"
    )
  }
  list(action = "update", id = id)
}
