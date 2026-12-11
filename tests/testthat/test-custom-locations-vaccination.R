# Custom-locations path of est_vaccination_rate(): `vaccination_data`,
# `locations` and `population` replace the MODEL_INPUT vaccination file,
# MOSAIC::iso_codes_mosaic and the demographics file. Fake three-letter codes.

.cl_vacc_run <- function(...) {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  PATHS <- list(MODEL_INPUT = root, DATA_DEMOGRAPHICS = root)
  suppressMessages(est_vaccination_rate(PATHS, max_rate_per_day = 1000, ...))
  list(dir = root,
       red = utils::read.csv(file.path(root, "data_vaccinations_GTFCC_WHO_redistributed.csv"),
                             stringsAsFactors = FALSE),
       nu = utils::read.csv(file.path(root, "param_nu_vaccination_rate_GTFCC_WHO.csv"),
                            stringsAsFactors = FALSE))
}

.cl_vacc_data <- data.frame(
  iso_code = c("XAA", "XAB", "XAA"),
  campaign_date = c("2020-01-10", "2020-02-01", "2020-06-01"),
  doses_shipped = c(5500, 2000, 300),
  stringsAsFactors = FALSE
)

test_that("supplied vaccination_data is squared over the supplied locations", {
  out <- .cl_vacc_run(date_start = "2020-01-01", date_stop = "2020-12-31",
                      vaccination_data = .cl_vacc_data,
                      locations = c("XAA", "XAB", "XAC"),
                      population = data.frame(iso_code = c("XAA", "XAB", "XAC"),
                                              total_population = c(1e5, 5e4, 2e4)))
  nu <- out$nu
  expect_setequal(unique(nu$j), c("XAA", "XAB", "XAC"))
  expect_equal(nrow(nu), 3 * 366)
  tot <- tapply(nu$parameter_value, nu$j, sum)
  expect_equal(as.numeric(tot[c("XAA", "XAB", "XAC")]), c(5800, 2000, 0))
  # max_rate_per_day respected
  expect_lte(max(nu$parameter_value), 1000)
  # nu_1 + nu_2 = nu (no round info: all first doses)
  nu1 <- utils::read.csv(file.path(out$dir, "param_nu_1_vaccination_rate_GTFCC_WHO.csv"))
  expect_equal(sum(nu1$parameter_value), 7800)
  # prop_vaccinated uses the supplied population; labels fall back to the code
  red <- out$red
  last <- red[red$iso_code == "XAA" & red$date == max(red$date[red$iso_code == "XAA"]), ]
  expect_equal(last$prop_vaccinated, 5800 / 1e5)
  expect_equal(unique(red$country[red$iso_code == "XAB"]), "XAB")
})

test_that("a vaccination_data location outside `locations` is not squared in", {
  out <- .cl_vacc_run(date_start = "2020-01-01", date_stop = "2020-12-31",
                      vaccination_data = .cl_vacc_data, locations = "XAA",
                      population = data.frame(iso_code = "XAA", total_population = 1e5))
  expect_identical(unique(out$nu$j), "XAA")
})

test_that("malformed custom inputs are rejected", {
  root <- withr::local_tempdir()
  PATHS <- list(MODEL_INPUT = root, DATA_DEMOGRAPHICS = root)
  expect_error(est_vaccination_rate(PATHS, max_rate_per_day = 1000,
                                    vaccination_data = .cl_vacc_data[, -3]), "doses_shipped")
  expect_error(suppressMessages(est_vaccination_rate(
    PATHS, max_rate_per_day = 1000, vaccination_data = .cl_vacc_data, locations = "XAA",
    population = data.frame(iso_code = "XAA", pop = 1))), "total_population")
})

test_that("the default location set is still iso_codes_mosaic", {
  expect_true(is.null(formals(est_vaccination_rate)$locations))
  out <- .cl_vacc_run(date_start = "2020-01-01", date_stop = "2020-01-31",
                      vaccination_data = data.frame(iso_code = "AGO", campaign_date = "2020-01-05",
                                                    doses_shipped = 10),
                      population = data.frame(iso_code = MOSAIC::iso_codes_mosaic,
                                              total_population = 1e6))
  expect_setequal(unique(out$nu$j), MOSAIC::iso_codes_mosaic)
})
