# Custom-locations path of est_epidemic_peaks(): custom codes pass through,
# `locations` restricts the input, and hand-curated peaks of countries absent
# from the surveillance data (BEN, CIV, COG, ...) are not emitted.

.cl_peaks_paths <- function(envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  dates <- seq(as.Date("2019-01-01"), as.Date("2021-12-31"), by = "day")
  bump <- function(center, height, width = 20) height * exp(-0.5 * (as.numeric(dates - as.Date(center)) / width)^2)
  d <- rbind(
    data.frame(date = dates, iso_code = "XAA", cases = round(bump("2019-06-01", 80) + bump("2021-03-01", 50))),
    data.frame(date = dates, iso_code = "XAB", cases = round(bump("2020-08-01", 120))),
    data.frame(date = dates, iso_code = "XAC", cases = 0)
  )
  utils::write.csv(d, file.path(root, "cholera_surveillance_daily_combined.csv"), row.names = FALSE)
  list(DATA_CHOLERA_DAILY = root, MODEL_INPUT = file.path(root, "input"))
}

test_that("custom location codes get detected peaks and no foreign curated peaks", {
  PATHS <- .cl_peaks_paths()
  out <- suppressMessages(est_epidemic_peaks(PATHS))
  expect_true(all(out$iso_code %in% c("XAA", "XAB", "XAC")))
  expect_setequal(unique(out$iso_code), c("XAA", "XAB"))
  expect_equal(sum(out$iso_code == "XAA"), 2)
  xab <- out[out$iso_code == "XAB", ]
  expect_equal(nrow(xab), 1)
  expect_lt(abs(as.numeric(as.Date(xab$peak_date) - as.Date("2020-08-01"))), 5)
  f <- utils::read.csv(file.path(PATHS$MODEL_INPUT, "param_epidemic_peaks.csv"))
  expect_setequal(unique(f$iso_code), c("XAA", "XAB"))
})

test_that("`locations` restricts the surveillance input", {
  PATHS <- .cl_peaks_paths()
  out <- suppressMessages(est_epidemic_peaks(PATHS, locations = "XAB"))
  expect_identical(unique(out$iso_code), "XAB")
  expect_error(suppressMessages(est_epidemic_peaks(PATHS, locations = "XZZ")), "No surveillance data")
})
