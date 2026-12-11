# =============================================================================
# End to end through a stubbed run_MOSAIC(): with save_ll_locations = TRUE the
# ll_<CODE> columns land in samples.parquet right after `likelihood`, and with
# sample_iota_imp = TRUE the iota_imp_j_<CODE> draws land there like any
# location parameter. Neither the ll_* columns nor anything else changes the
# posterior machinery's view of what a parameter is.
# =============================================================================

test_that("run_MOSAIC writes ll_<CODE> and iota_imp_j_<CODE> into samples.parquet", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  local_test_root()
  iso <- c("MOZ", "MWI")
  config <- get_location_config(iso = iso, config = MOSAIC::config_default)
  for (f in c("metadata", "zeta_ratio", "decay_days_spread", "reported_cases_weight",
              "reported_deaths_weight", "reported_tier", "output_file_path")) config[[f]] <- NULL
  priors <- get_location_priors(iso = iso, priors = MOSAIC::priors_default)
  priors$parameters_global$iota_imp_j <- list(
    distribution = "lognormal", parameters = list(meanlog = -3, sdlog = 1))
  n_loc <- length(config$location_name)
  n_t <- ncol(config$reported_cases)
  oc <- matrix(as.numeric(config$reported_cases), nrow = n_loc)
  od <- matrix(as.numeric(config$reported_deaths), nrow = n_loc)
  oc[!is.finite(oc)] <- 0; od[!is.finite(od)] <- 0
  # Deterministic stub engine whose output depends on a sampled parameter, so
  # draws differ and the likelihood ranks them (as helper-stub-run.R).
  fake_engine <- function(config, seed = NULL, quiet = FALSE, ...) {
    s <- if (!is.null(seed)) as.numeric(seed)[1] else 1
    b <- as.numeric(config$beta_j0_tot)
    mult <- pmax(1 + 0.4 * sin(s * 0.7 + b * 3e4), 0.05)
    cases <- oc * mult; deaths <- od * mult      # mult recycles down the location rows
    cases[] <- pmax(0, round(cases)); deaths[] <- pmax(0, round(deaths))
    list(params = config, results = list(reported_cases = cases, reported_deaths = deaths,
         new_symptomatic = round(cases * config$chi_epidemic / config$rho)), seed = as.integer(s))
  }
  control <- mosaic_control_defaults(
    calibration = list(n_simulations = 60L, n_iterations = 1L),
    sampling = list(sample_iota_imp = TRUE),
    likelihood = list(save_ll_locations = TRUE),
    targets = list(min_best_subset = 10L, max_best_subset = 40L, ESS_param = 20),
    predictions = list(n_iter_ensemble = 1L, n_iter_best = 1L, capture_trajectories = FALSE),
    parallel = list(enable = FALSE, n_cores = 1L, progress = FALSE),
    paths = list(plots = FALSE, clean_output = TRUE), logging = list(verbose = FALSE))
  dir_output <- withr::local_tempdir()
  testthat::with_mocked_bindings(
    suppressWarnings(suppressMessages(run_MOSAIC(config = config, priors = priors,
                                                 dir_output = dir_output, control = control,
                                                 resume = FALSE))),
    run_simulation = fake_engine, .package = "MOSAIC")

  smp <- as.data.frame(arrow::read_parquet(file.path(dir_output, "2_calibration", "samples.parquet")))
  ll_cols <- paste0("ll_", iso)
  nm <- names(smp)
  expect_identical(nm[match("likelihood", nm) + seq_along(ll_cols)], ll_cols)
  ok <- is.finite(smp$likelihood)
  expect_gt(sum(ok), 0)
  expect_equal(unname(rowSums(as.matrix(smp[ok, ll_cols]))), smp$likelihood[ok])

  iota_cols <- paste0("iota_imp_j_", iso)
  expect_true(all(iota_cols %in% nm))
  expect_true(all(is.finite(as.matrix(smp[, iota_cols])) & as.matrix(smp[, iota_cols]) > 0))
  expect_gt(stats::sd(smp[[iota_cols[1]]]), 0)

  # The posterior summaries never list an ll_* column as a parameter.
  q <- utils::read.csv(file.path(dir_output, "2_calibration", "posterior", "posterior_quantiles.csv"),
                       stringsAsFactors = FALSE)
  expect_false(any(q$parameter %in% ll_cols))
  # ... and summarise iota_imp_j as a location parameter (estimated_parameters row).
  qi <- q[q$parameter %in% iota_cols, ]
  expect_setequal(unique(qi$parameter), iota_cols)
  expect_true(all(qi$scale == "location"))
})

test_that("convert_config_to_matrix names iota_imp_j per location", {
  cfg <- MOSAIC::config_simulation_epidemic
  cfg$iota_imp_j <- c(0.1, 0.2, 0.3)
  v <- MOSAIC::convert_config_to_matrix(cfg)
  expect_identical(unname(v[paste0("iota_imp_j_", cfg$location_name)]), c(0.1, 0.2, 0.3))
  one <- MOSAIC::get_location_config(iso = "BAR", config = cfg)
  expect_identical(names(MOSAIC::convert_config_to_matrix(one))[
    grepl("^iota_imp", names(MOSAIC::convert_config_to_matrix(one)))], "iota_imp_j_BAR")
  # Absent (every national config): no column.
  expect_false(any(grepl("^iota_imp", names(MOSAIC::convert_config_to_matrix(MOSAIC::config_simulation_epidemic)))))
})
