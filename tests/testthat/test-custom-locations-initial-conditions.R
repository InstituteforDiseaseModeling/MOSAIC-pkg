# Custom-locations paths of the initial-condition builders:
#  - est_initial_V1_V2(events = ...) bypasses the GTFCC country-name file;
#  - est_initial_R() defaults t0 to config$date_start (not today's date);
#  - est_initial_E_I() / est_initial_S() run on non-ISO location codes.

.cl_events <- data.frame(
  iso_code = c("XAA", "XAA", "XAA"),
  req_id = c("R1", "R1", "R1"),
  round_id = c(NA, "C01-R01", "C01-R02"),
  event_type = c("Delivery", "Round", "Round"),
  event_date = c("2023-01-01", "2023-01-10", "2023-02-10"),
  doses = c(2e5, 1e5, 8e4),
  vaccine = c("Shanchol", NA, NA),
  stringsAsFactors = FALSE
)

test_that("est_initial_V1_V2(events =) builds priors for custom codes, fallback elsewhere", {
  cfg <- list(location_name = c("XAA", "XAB"), N_j_initial = c(1e6, 5e5), date_start = "2024-01-01")
  out <- est_initial_V1_V2(list(ROOT = tempfile()), cfg, events = .cl_events, verbose = FALSE)
  v1 <- out$parameters_location$prop_V1_initial$location
  v2 <- out$parameters_location$prop_V2_initial$location
  expect_named(v1, c("XAA", "XAB"))
  expect_gt(v1$XAA$parameters$shape1, 1)   # data-driven
  expect_gt(v2$XAA$parameters$shape1, 1)
  expect_equal(v1$XAB$parameters, list(shape1 = 0.5, shape2 = 49.5))   # fallback
  expect_equal(v2$XAB$parameters, list(shape1 = 0.5, shape2 = 99.5))
  # events after date_start are ignored -> fallback
  late <- est_initial_V1_V2(list(ROOT = tempfile()), utils::modifyList(cfg, list(date_start = "2022-06-01")),
                            events = .cl_events, verbose = FALSE)
  expect_equal(late$parameters_location$prop_V1_initial$location$XAA$parameters,
               list(shape1 = 0.5, shape2 = 49.5))
})

test_that("est_initial_V1_V2(events =) equals the GTFCC-file path for the same events", {
  root <- withr::local_tempdir()
  csv_dir <- file.path(root, "ees-cholera-mapping", "data", "cholera", "epicentre", "gtfcc")
  dir.create(csv_dir, recursive = TRUE)
  raw <- .cl_events; raw$country <- "Angola"; raw$iso_code <- NULL
  utils::write.csv(raw, file.path(csv_dir, "cholera_vacc_requests.csv"), row.names = FALSE, na = "")
  cfg <- list(location_name = "AGO", N_j_initial = 1e6, date_start = "2024-01-01")
  a <- est_initial_V1_V2(list(ROOT = root), cfg, verbose = FALSE)
  ev <- .cl_events; ev$iso_code <- "AGO"
  b <- est_initial_V1_V2(list(ROOT = tempfile()), cfg, events = ev, verbose = FALSE)
  expect_equal(a, b)
})

test_that("est_initial_V1_V2 rejects events missing required columns", {
  cfg <- list(location_name = "XAA", N_j_initial = 1e6, date_start = "2024-01-01")
  expect_error(est_initial_V1_V2(list(), cfg, events = .cl_events[, -7], verbose = FALSE), "vaccine")
})

.cl_R_paths <- function(envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  who_dir <- file.path(root, "processed", "WHO", "annual"); dem_dir <- file.path(root, "demographics")
  dir.create(who_dir, recursive = TRUE); dir.create(dem_dir, recursive = TRUE)
  utils::write.csv(data.frame(iso_code = rep(c("XAA", "XAB"), each = 3), year = rep(2020:2022, 2),
                              cases_total = c(2000, 1500, 1000, 800, 3000, 400)),
                   file.path(who_dir, "who_afro_annual.csv"), row.names = FALSE)
  utils::write.csv(data.frame(iso_code = rep(c("XAA", "XAB"), each = 4), year = rep(2020:2023, 2),
                              total_population = rep(c(1e6, 3e5), each = 4)),
                   file.path(dem_dir, "UN_world_population_prospects_annual.csv"), row.names = FALSE)
  list(DATA_PROCESSED = file.path(root, "processed"), DATA_DEMOGRAPHICS = dem_dir)
}

test_that("est_initial_R defaults t0 to config$date_start, and warns without one", {
  PATHS <- .cl_R_paths()
  run <- function(cfg, ...) suppressMessages(est_initial_R(PATHS, MOSAIC::priors_default, cfg, n_samples = 20,
                                                           disaggregate = FALSE, verbose = FALSE, seed = 1, ...))
  cfg <- list(location_name = c("XAA", "XAB"), date_start = "2023-01-01")
  a <- run(cfg)
  expect_equal(a$metadata$initial_conditions_R$t0, "2023-01-01")
  expect_named(a$parameters_location$prop_R_initial$parameters$location, c("XAA", "XAB"))
  # explicit t0 still wins and matches
  b <- run(cfg, t0 = as.Date("2023-01-01"))
  expect_identical(a$parameters_location, b$parameters_location)
  c <- run(cfg, t0 = as.Date("2022-06-01"))
  expect_equal(c$metadata$initial_conditions_R$t0, "2022-06-01")
  expect_warning(run(list(location_name = "XAA")), "date_start absent")
})

test_that("est_initial_E_I and est_initial_S run on custom location codes", {
  root <- withr::local_tempdir()
  dates <- seq(as.Date("2024-01-01"), by = "day", length.out = 90)
  utils::write.csv(rbind(data.frame(date = dates, iso_code = "XAA", cases = rep(c(2, 5, 0, 7, 3), length.out = 90)),
                         data.frame(date = dates, iso_code = "XAB", cases = 0)),
                   file.path(root, "cholera_surveillance_daily_combined.csv"), row.names = FALSE)
  utils::write.csv(data.frame(date = as.Date("2024-01-15"), iso_code = c("XAA", "XAB"),
                              total_population = c(1e6, 2e5)),
                   file.path(root, "UN_world_population_prospects_daily.csv"), row.names = FALSE)
  PATHS <- list(DATA_CHOLERA_DAILY = root, DATA_DEMOGRAPHICS = root)
  cfg <- list(location_name = c("XAA", "XAB"), date_start = "2024-03-01")
  ei <- suppressWarnings(est_initial_E_I(PATHS, MOSAIC::priors_default, cfg, n_samples = 50,
                                         lookback_days = 30, verbose = FALSE, seed = 2))
  locE <- ei$parameters_location$prop_E_initial$parameters$location
  expect_setequal(names(locE), c("XAA", "XAB"))
  expect_gt(locE$XAA$shape1 / (locE$XAA$shape1 + locE$XAA$shape2),
            locE$XAB$shape1 / (locE$XAB$shape1 + locE$XAB$shape2))
  pr <- MOSAIC::priors_default
  for (nm in names(ei$parameters_location))
    pr$parameters_location[[nm]] <- ei$parameters_location[[nm]]
  s <- suppressWarnings(est_initial_S(PATHS, pr, cfg, n_samples = 50, verbose = FALSE, seed = 3))
  expect_setequal(names(s$parameters_location$prop_S_initial$parameters$location), c("XAA", "XAB"))
  expect_equal(s$metadata$initial_conditions_S$t0, "2024-03-01")
})
