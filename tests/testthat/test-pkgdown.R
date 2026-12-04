## Every topic _pkgdown.yml's reference index lists must exist: pkgdown stops the site build on one
## that matches nothing (a removed export left behind). Runs from a source checkout only.
test_that("the pkgdown reference index lists only documented topics", {
  skip_if_not_installed("yaml")
  root <- test_path("..", "..")
  cfg <- file.path(root, "_pkgdown.yml")
  skip_if_not(file.exists(cfg) && dir.exists(file.path(root, "man")), "not a source checkout")
  listed <- unlist(lapply(yaml::read_yaml(cfg)$reference, `[[`, "contents"))
  listed <- listed[!grepl("(", listed, fixed = TRUE)] ## selectors such as starts_with()
  rd <- list.files(file.path(root, "man"), "[.]Rd$", full.names = TRUE)
  aliases <- unlist(lapply(rd, function(f) {
    sub("^\\\\alias\\{(.*)\\}$", "\\1", grep("^\\\\alias\\{", readLines(f), value = TRUE))
  }))
  expect_identical(setdiff(listed, aliases), character(0))
})
