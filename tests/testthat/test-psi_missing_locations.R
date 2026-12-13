# Red team 2026-12, ML-5: a MOSAIC location with no climate data dropped out of
# the suitability panel without a message (the panel is built on the climate
# rows), est_suitability() then predicted no psi for it, and
# data-raw/make_config_default.R only warned before giving psi_jt an all-NA row
# that the engine rejected at run time.

test_that("compile_suitability_data warns about MOSAIC locations with no climate data", {
  d <- data.frame(iso_code = c("AGO", "AGO", "BDI"), year = 2020L, week = 1:3)
  expect_warning(
    miss <- MOSAIC:::.csd_warn_missing_climate(d, c("AGO", "BDI", "MOZ", "COD")),
    "no climate data for 2 MOSAIC location\\(s\\): COD, MOZ")
  expect_identical(miss, c("COD", "MOZ"))
  expect_no_warning(none <- MOSAIC:::.csd_warn_missing_climate(d, c("AGO", "BDI")))
  expect_identical(none, character(0))
  # Wired in right after the panel merge.
  body_txt <- deparse(body(MOSAIC::compile_suitability_data))
  expect_true(any(grepl(".csd_warn_missing_climate(d, iso_codes_mosaic)", body_txt,
                        fixed = TRUE)))
})

test_that("make_config_default.R stops when a modeled location has no psi", {
  src <- testthat::test_path("..", "..", "data-raw", "make_config_default.R")
  skip_if_not(file.exists(src), "data-raw/ not available (installed check)")
  exprs <- parse(src, keep.source = FALSE)
  i <- which(vapply(exprs, function(e)
    identical(deparse(e)[1], "missing_iso <- setdiff(j, names(last_by_iso))"), logical(1)))
  expect_length(i, 1L)
  env <- new.env()
  env$j <- c("AGO", "BDI", "ZZZ")
  env$last_by_iso <- c(AGO = 1, BDI = 2)
  eval(exprs[[i]], env)
  expect_error(eval(exprs[[i + 1L]], env), "No psi predictions for 1 modeled location\\(s\\): ZZZ")
  env$j <- c("AGO", "BDI")
  eval(exprs[[i]], env)
  expect_no_error(eval(exprs[[i + 1L]], env))
})
