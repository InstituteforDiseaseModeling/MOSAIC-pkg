# Custom-locations path of est_demographic_rates(): `locations`,
# `demographics_data` and `who_data`. Fake three-letter codes; a location absent
# from the cholera-death table keeps its all-cause mortality.

.cl_demog <- function() {
  yrs <- 2010:2026
  rbind(
    data.frame(iso_code = "XAA", year = yrs, total_population = 1e6 * 1.02^(yrs - 2010),
               births_per_1000 = 30, deaths_per_1000 = 8),
    data.frame(iso_code = "XAB", year = yrs, total_population = 5e5,
               births_per_1000 = 25, deaths_per_1000 = 10)
  )
}

.cl_demog_paths <- function(envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  for (d in c("processed/demographics", "who", "input")) dir.create(file.path(root, d), recursive = TRUE)
  list(DATA_PROCESSED = file.path(root, "processed"), DATA_WHO_ANNUAL = file.path(root, "who"),
       MODEL_INPUT = file.path(root, "input"))
}

.cl_read_param <- function(PATHS, f) utils::read.csv(file.path(PATHS$MODEL_INPUT, f), stringsAsFactors = FALSE)

test_that("demographics_data + who_data + locations give per-location daily rates", {
  PATHS <- .cl_demog_paths()
  who <- data.frame(iso_code = "XAA", year = 2007:2029, deaths_total = 365 * 2)  # 2 cholera deaths/day
  utils::capture.output(suppressMessages(
    est_demographic_rates(PATHS, "2015-01-01", "2016-12-31", "none",
                          locations = c("XAA", "XAB"), demographics_data = .cl_demog(),
                          who_data = who)))
  d <- .cl_read_param(PATHS, "param_d_death_rate.csv")
  N <- .cl_read_param(PATHS, "param_N_population_size.csv")
  b <- .cl_read_param(PATHS, "param_b_birth_rate.csv")
  expect_setequal(unique(d$j), c("XAA", "XAB"))
  expect_equal(nrow(d), 2 * 731)
  # XAB has no cholera-death rows: death rate = crude rate, untouched, not NA
  expect_false(anyNA(d$parameter_value))
  expect_equal(unique(round(d$parameter_value[d$j == "XAB"], 12)), round(10 / 1000 / 365, 12))
  # XAA: 2 deaths/day subtracted
  xaa <- d$t == "2015-07-01" & d$j == "XAA"
  pop <- 1e6 * 1.02^5
  expect_equal(d$parameter_value[xaa], (8 * pop / 1000 / 365 - 2) / pop, tolerance = 1e-10)
  expect_equal(unique(round(b$parameter_value[b$j == "XAB"], 12)), round(25 / 1000 / 365, 12))
  expect_equal(N$parameter_value[N$j == "XAB"][1], 5e5)
})

test_that("supplied data frames match the same tables read from PATHS", {
  PATHS <- .cl_demog_paths()
  who <- data.frame(iso_code = "XAA", year = 2007:2029, deaths_total = 100)
  utils::write.csv(.cl_demog(), file.path(PATHS$DATA_PROCESSED, "demographics/UN_world_population_prospects_annual.csv"),
                   row.names = FALSE)
  utils::write.csv(who, file.path(PATHS$DATA_WHO_ANNUAL, "who_afro_annual.csv"), row.names = FALSE)
  run <- function(...) {
    utils::capture.output(suppressMessages(
      est_demographic_rates(PATHS, "2015-01-01", "2015-12-31", "spline", locations = c("XAA", "XAB"), ...)))
    .cl_read_param(PATHS, "param_d_death_rate.csv")
  }
  a <- run()
  b <- run(demographics_data = .cl_demog(), who_data = who)
  expect_identical(a, b)
})

test_that("a requested location without demographic data warns", {
  PATHS <- .cl_demog_paths()
  expect_warning(utils::capture.output(suppressMessages(
    est_demographic_rates(PATHS, "2015-01-01", "2015-12-31", "none", locations = c("XAA", "XZZ"),
                          demographics_data = .cl_demog(),
                          who_data = data.frame(iso_code = "XAA", year = 2015, deaths_total = 0)))),
    "XZZ")
})
