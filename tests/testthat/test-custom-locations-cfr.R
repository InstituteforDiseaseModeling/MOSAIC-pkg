# Custom-locations path of est_CFR_hierarchical(): a caller-supplied annual
# table (`who_data`) and location set (`locations`) replace the WHO file and
# MOSAIC::iso_codes_mosaic. Synthetic data with fake three-letter codes.

skip_if_not_installed("mgcv")

.cl_cfr_data <- function(seed = 3, years = 2000:2020) {
  set.seed(seed)
  isos <- c("XAA", "XAB", "XAC")
  base <- stats::setNames(qlogis(c(0.01, 0.02, 0.04)), isos)
  d <- expand.grid(iso_code = isos, year = years, stringsAsFactors = FALSE)
  d$cases_total <- rpois(nrow(d), 2000)
  d$deaths_total <- rbinom(nrow(d), d$cases_total, plogis(base[d$iso_code] + rnorm(nrow(d), 0, 0.3)))
  d   # no `country` column on purpose: the custom contract does not need one
}

.cl_cfr_paths <- function(envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  dir.create(file.path(root, "who")); dir.create(file.path(root, "input"))
  list(DATA_WHO_ANNUAL = file.path(root, "who"), MODEL_INPUT = file.path(root, "input"))
}

test_that("who_data + locations fit the supplied table and predict only the given locations", {
  PATHS <- .cl_cfr_paths()
  who <- .cl_cfr_data()
  locs <- c("XAA", "XAB", "XAC", "XAD")   # XAD has no data: pooled
  res <- est_CFR_hierarchical(PATHS, who_data = who, locations = locs, k_year = 5, k_trend = 4,
                              forecast_years = 2L, validate = FALSE, save_diagnostics = FALSE,
                              verbose = FALSE)
  p <- res$predictions
  expect_setequal(unique(p$iso_code), locs)
  expect_true(all(p$pooled[p$iso_code == "XAD"]))
  expect_false(any(p$pooled[p$iso_code != "XAD"]))
  expect_equal(p$country[p$iso_code == "XAA"][1], "XAA")
  expect_equal(range(p$year), c(2000, 2022))
  # ordering of the location CFRs is recovered
  m <- tapply(p$cfr_estimate[p$year == 2020], p$iso_code[p$year == 2020], mean)
  expect_true(m[["XAA"]] < m[["XAB"]] && m[["XAB"]] < m[["XAC"]])
  for (f in c("param_mu_disease_mortality.csv", "cfr_hierarchical_estimates.csv",
              "cfr_temporal_trend.csv", "cfr_country_effects.csv", "cfr_model_summary.rds"))
    expect_true(file.exists(file.path(PATHS$MODEL_INPUT, f)), info = f)
  est <- utils::read.csv(file.path(PATHS$MODEL_INPUT, "cfr_hierarchical_estimates.csv"))
  expect_setequal(unique(est$iso_code), locs)
  expect_false(any(grepl("^X", list.files(PATHS$DATA_WHO_ANNUAL))))  # nothing written to inputs
})

test_that("a supplied who_data gives the same fit as the same table read from file", {
  PATHS <- .cl_cfr_paths()
  who <- .cl_cfr_data()
  who$country <- who$iso_code
  utils::write.csv(who, file.path(PATHS$DATA_WHO_ANNUAL, "who_afro_annual.csv"), row.names = FALSE)
  args <- list(PATHS = PATHS, locations = c("XAA", "XAB", "XAC"), k_year = 5, k_trend = 4,
               validate = FALSE, save_diagnostics = FALSE, verbose = FALSE)
  a <- do.call(est_CFR_hierarchical, args)
  b <- do.call(est_CFR_hierarchical, c(args, list(who_data = who)))
  expect_equal(a$predictions, b$predictions)
})

test_that("the default location set is still iso_codes_mosaic", {
  who <- .cl_cfr_data()
  est <- MOSAIC:::.cfr_estimate(who, k_year = 5, k_trend = 4, forecast_years = 0L)
  expect_setequal(unique(est$predictions$iso_code), MOSAIC::iso_codes_mosaic)
  expect_identical(MOSAIC:::.cfr_locations(NULL), MOSAIC::iso_codes_mosaic)
})

test_that("a malformed who_data is rejected", {
  PATHS <- .cl_cfr_paths()
  who <- .cl_cfr_data()
  expect_error(est_CFR_hierarchical(PATHS, who_data = who[, c("iso_code", "year", "cases_total")],
                                    validate = FALSE, save_diagnostics = FALSE, verbose = FALSE),
               "deaths_total")
  expect_error(est_CFR_hierarchical(PATHS, who_data = rbind(who, who[1, ]),
                                    validate = FALSE, save_diagnostics = FALSE, verbose = FALSE),
               "duplicated")
})
