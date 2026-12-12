# read_json_to_list() on gzipped JSON. From v0.70.0 it handed jsonlite a
# text-mode gzfile, which jsonlite cannot read ("can only read from a binary
# connection"), so every .json.gz failed.

test_that("read_json_to_list reads .json.gz exactly as the plain .json", {
  x <- list(name = "Côte d’Ivoire", v = c(1.5, NA, 3),
            m = matrix(1:6, 2), nested = list(flag = TRUE, k = 2L))
  f <- withr::local_tempfile(fileext = ".json")
  gz <- paste0(f, ".gz")
  withr::defer(unlink(gz))
  suppressMessages(write_json_or_gz(x, f, write_json = TRUE, write_gz = TRUE))

  plain <- read_json_to_list(f)
  expect_identical(plain$name, x$name)
  expect_identical(read_json_to_list(gz), plain)

  # the .gz test ignores case
  gz_upper <- withr::local_tempfile(fileext = ".JSON.GZ")
  expect_true(file.copy(gz, gz_upper))
  expect_identical(read_json_to_list(gz_upper), plain)
})
