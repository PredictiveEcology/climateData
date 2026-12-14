## A local HTTP server (httpuv, in a background R process) for tests of the archive downloads. It
## serves the files of `dir` as the archive host does: each answer carries the file's MD5 as its
## ETag. Every request is appended to `log`, so a test can count the downloads. Returns the base
## URL, the log file's path and the process; the server stops with the calling test.
local_archive_server <- function(dir, env = parent.frame()) {
  skip_if_not_installed("withr")
  skip_if_not_installed("httpuv")
  skip_if_not_installed("callr")
  log <- withr::local_tempfile(.local_envir = env)
  file.create(log)
  port <- httpuv::randomPort()
  bg <- callr::r_bg(
    function(dir, log, port) {
      httpuv::runServer(
        "127.0.0.1",
        port,
        list(call = function(req) {
          f <- file.path(dir, basename(req$PATH_INFO))
          cat(req$REQUEST_METHOD, basename(req$PATH_INFO), "\n", file = log, append = TRUE)
          if (!file.exists(f)) {
            return(list(status = 404L, headers = list(), body = "not found"))
          }
          list(
            status = 200L,
            headers = list(
              "Content-Type" = "application/zip",
              "Content-Encoding" = "identity", ## httpuv gzips otherwise, hiding the bytes
              "Content-Length" = as.character(file.size(f)), ## a HEAD answer has no body to count
              ETag = paste0('"', unname(tools::md5sum(f)), '"')
            ),
            body = if (identical(req$REQUEST_METHOD, "HEAD")) {
              ""
            } else {
              readBin(f, "raw", file.size(f))
            }
          )
        })
      )
    },
    list(dir = dir, log = log, port = port)
  )
  withr::defer(bg$kill(), envir = env)
  url <- paste0("http://127.0.0.1:", port)
  for (i in 1:50) {
    if (!bg$is_alive()) {
      skip("the local test server did not start")
    }
    up <- tryCatch(
      {
        close(socketConnection("127.0.0.1", port, open = "r+", timeout = 1))
        TRUE
      },
      error = function(e) FALSE,
      warning = function(w) FALSE
    )
    if (up) break
    Sys.sleep(0.1)
  }
  ## requests made while checking that the server is up don't count
  file.create(log)
  list(url = url, log = log, process = bg)
}

## the GET requests the server has had
serverGets <- function(server, name) {
  r <- readLines(server$log)
  sum(r == paste("GET", name, ""))
}

## a tile zip of `files` (name = content) in a new folder; returns its path
local_tile_zip <- function(name, files, env = parent.frame()) {
  src <- withr::local_tempdir(.local_envir = env)
  out <- withr::local_tempdir(.local_envir = env)
  for (f in names(files)) {
    dir.create(dirname(file.path(src, f)), showWarnings = FALSE, recursive = TRUE)
    writeLines(files[[f]], file.path(src, f))
  }
  withr::with_dir(src, utils::zip(file.path(out, name), names(files), flags = "-q"))
  out
}
