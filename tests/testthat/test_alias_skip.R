context("Skipped alias variables")

test_that("columns can be selected without the alias variable", {
  path <- system.file("extdata", "myproject2.dtas", package = "readstata13")
  exdir <- tempfile()
  unzip(path, exdir = exdir)
  on.exit(unlink(exdir, recursive = TRUE))
  persons <- list.files(exdir, "^persons.*dta$", full.names = TRUE, recursive = TRUE)

  # reading all columns warns about the alias variable
  full <- suppressWarnings(read.dta13(persons))
  alias <- "median"

  for (cols in list("income", "ratio", setdiff(names(full), alias))) {
    dat <- read.dta13(persons, select.cols = cols)
    expect_equal(dat, full[cols], check.attributes = FALSE)
  }
})
