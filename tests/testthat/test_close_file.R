context("Closing files after errors")

test_that("a failed read does not leave the file open", {
  f <- tempfile()
  writeLines("<stata_dta><header><release>999</release>", f)

  for (i in seq_len(200))
    expect_error(read.dta13(f), "File version")
})
