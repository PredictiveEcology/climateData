## pipeline_catalogue() (data-raw/pipeline/R/catalogue.R) refreshes the bucket's browsable
## catalogue after uploads. It rewrites every page in the bucket, the pages of other people's
## data too, so it must pass the bucket's live settings and never run in a dry run.
catalogueEnv <- function() {
  f <- test_path("..", "..", "data-raw", "pipeline", "R", "catalogue.R")
  skip_if_not(file.exists(f), "data-raw/pipeline not available")
  e <- new.env()
  sys.source(f, envir = e)
  e
}

catalogueBucket <- list(
  endpoint = "https://object-arbutus.alliancecan.ca",
  container = "529feda02d404836b0e91b1d360b4df0:predictiveecology",
  prefix = "climateData"
)
catalogueSettings <- list(
  heading = NULL,
  disclaimer_html = "",
  host_note = "Hosted on an S3-compatible object store."
)

test_that("the catalogue isn't touched in a dry run", {
  e <- catalogueEnv()
  called <- FALSE
  expect_null(e$pipeline_catalogue(
    "idx",
    catalogueBucket,
    "arbutus",
    catalogueSettings,
    TRUE,
    generate = \(...) called <<- TRUE
  ))
  expect_false(called)
})

test_that("the catalogue is generated with the bucket and the live settings", {
  e <- catalogueEnv()
  args <- NULL
  out <- e$pipeline_catalogue(
    "idx",
    catalogueBucket,
    "arbutus",
    catalogueSettings,
    FALSE,
    generate = function(...) {
      args <<- list(...)
      c(a = "<html/>", b = "<html/>")
    }
  )
  expect_identical(args$container, catalogueBucket$container)
  expect_identical(args$endpoint, catalogueBucket$endpoint)
  expect_identical(args$remote, "arbutus")
  expect_true("heading" %in% names(args))
  expect_null(args$heading)
  expect_identical(args$disclaimerHtml, "")
  expect_identical(args$hostNote, "Hosted on an S3-compatible object store.")
  expect_identical(out$pages, 2L)
})

test_that("the catalogue leaves out the folders the bucket's other users exclude", {
  e <- catalogueEnv()
  args <- NULL
  e$pipeline_catalogue(
    "idx",
    catalogueBucket,
    "arbutus",
    c(catalogueSettings, list(exclude = "wbi")),
    FALSE,
    generate = function(...) {
      args <<- list(...)
      character(0)
    }
  )
  expect_identical(args$exclude, "wbi")
})

test_that("the catalogue excludes nothing when release.yml lists no folders", {
  e <- catalogueEnv()
  args <- NULL
  e$pipeline_catalogue(
    "idx",
    catalogueBucket,
    "arbutus",
    catalogueSettings,
    FALSE,
    generate = function(...) {
      args <<- list(...)
      character(0)
    }
  )
  expect_identical(args$exclude, character(0))
})
