# What to do with a zip in the bucket

Given the objects already under the zip's key (one at most in a bucket):
reuse one with the same MD5 (`"found"`); else, if `replace`, replace a
differing one in place (`"update"`); else upload a new object
(`"upload"`). When several candidates differ, the one with ID `key` is
updated; if none has it, this stops. Without `replace`, a differing
object stops the upload, so a release's files change only when the
maintainer asks (`replace_changed` in `_local.R`). An object a released
index refers to (`released`) is never replaced: installed copies of that
release check downloads against its MD5, so a fix to released data needs
a new release id.

## Usage

``` r
.uploadAction(there, md5, key = NULL, replace = FALSE, released = FALSE)
```

## Arguments

- there:

  data.frame with columns `id` and `md5` (`NA` when the store gives
  none).

- md5:

  character. The zip's MD5.

- key:

  character or `NULL`. The zip's object key, if it has one.

- replace:

  logical. Replace a differing object in place?

- released:

  logical. Does a released index (the previous release's) refer to
  `key`?

## Value

list: `action` (`"found"`, `"update"` or `"upload"`) and `id` (`NA` for
`"upload"`).
