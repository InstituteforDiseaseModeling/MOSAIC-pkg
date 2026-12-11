# =============================================================================
# Per-location log-likelihood output (MOSAIC-Kenya plan section 0.2)
#
# calc_model_likelihood(return_ll_locations = TRUE) attaches the per-location
# terms the total sums; run_MOSAIC() writes them as ll_<CODE> columns of
# samples.parquet when control$likelihood$save_ll_locations = TRUE. They are
# diagnostics: the defaults must not change any return value, and no
# downstream reader may treat them as parameters.
# =============================================================================

.llc_inputs <- function() {
  cfg <- MOSAIC::config_simulation_epidemic
  sim <- MOSAIC::run_simulation(cfg, seed = 5L, quiet = TRUE)$results
  list(cfg = cfg, sim = sim)
}

.llc_score <- function(inp, ...) {
  suppressWarnings(MOSAIC::calc_model_likelihood(
    obs_cases = inp$cfg$reported_cases, est_cases = inp$sim$reported_cases,
    obs_deaths = inp$cfg$reported_deaths, est_deaths = inp$sim$reported_deaths,
    config = inp$cfg, nb_k_cases = 1, nb_k_deaths = 1, ...))
}

test_that("the default return is unchanged and carries no attribute", {
  inp <- .llc_inputs()
  ll <- .llc_score(inp)
  expect_null(attributes(ll))
  expect_identical(.llc_score(inp, return_ll_locations = FALSE), ll)
})

test_that("return_ll_locations = TRUE attaches named per-location terms summing to the total", {
  inp <- .llc_inputs()
  ll  <- .llc_score(inp)
  llr <- .llc_score(inp, return_ll_locations = TRUE)
  per <- attr(llr, "ll_locations")
  expect_identical(as.numeric(llr), ll)                     # the value itself is unchanged
  expect_identical(names(per), inp$cfg$location_name)
  expect_length(per, 3L)
  expect_equal(sum(per, na.rm = TRUE), ll)

  # Location weights are applied inside the terms.
  w <- c(1, 0.5, 2)
  llw <- .llc_score(inp, weights_location = w, return_ll_locations = TRUE)
  expect_equal(attr(llw, "ll_locations"), per * w)
})

test_that("a location with nothing to score is NA, and an all-NA score has no attribute", {
  inp <- .llc_inputs()
  inp$cfg$reported_cases[2, ] <- NA
  inp$cfg$reported_deaths[2, ] <- NA
  per <- attr(.llc_score(inp, return_ll_locations = TRUE), "ll_locations")
  expect_true(is.na(per[["BAR"]]))
  expect_true(all(is.finite(per[c("FOO", "BAZ")])))

  inp$cfg$reported_cases[] <- NA
  inp$cfg$reported_deaths[] <- NA
  expect_identical(.llc_score(inp, return_ll_locations = TRUE), NA_real_)
})

test_that("save_ll_locations defaults to FALSE", {
  expect_false(MOSAIC::mosaic_control_defaults()$likelihood$save_ll_locations)
  expect_identical(MOSAIC:::.mosaic_ll_location_cols(c("KAA", "UGA")), c("ll_KAA", "ll_UGA"))
})

# The per-sim worker, with the sampler and the engine mocked (as in
# test-review-runmosaic-worker-errors.R) so it runs on the real scorer.
.llc_worker <- function(save_ll, n_iterations = 1L) {
  inp <- .llc_inputs()
  cfg <- inp$cfg
  ls <- list(weight_cases = 1, weight_deaths = 1, eps_rel_cases = 0.02, eps_rel_deaths = 0.25,
             .nb_k_cases_resolved = 1, .nb_k_deaths_resolved = 1, weights_location = NULL,
             weight_peak_timing = 0, weight_peak_magnitude = 0, weight_cumulative_total = 0,
             weight_wis = 0, sigma_peak_time = 1, sigma_peak_log = 0.5,
             save_ll_locations = save_ll)
  pn <- c("gamma_1", paste0("tau_i_", cfg$location_name))
  testthat::with_mocked_bindings(
    suppressWarnings(MOSAIC:::.mosaic_run_simulation_worker(
      sim_id = 1L, n_iterations = n_iterations, priors = NULL, config = cfg, PATHS = NULL,
      dir_cal_samples = withr::local_tempdir(), param_names_all = pn,
      param_lookup = MOSAIC:::.mosaic_build_param_lookup(pn, cfg$location_name),
      sampling_args = list(), io = MOSAIC::mosaic_control_defaults()$io,
      likelihood_settings = ls, write_shard = FALSE)),
    sample_parameters = function(...) cfg,
    run_simulation = function(config, seed = NULL, quiet = TRUE, ...) {
      r <- inp$sim
      # Different seeds give different paths, so the replicates differ.
      if (!is.null(seed) && seed > 1L) r$reported_cases <- r$reported_cases + 1L
      list(results = r)
    },
    .package = "MOSAIC")
}

test_that("the worker writes ll_<CODE> after likelihood only when asked", {
  off <- .llc_worker(FALSE)
  expect_identical(colnames(off), c("sim", "iter", "seed_sim", "seed_iter", "likelihood",
                                    "gamma_1", "tau_i_FOO", "tau_i_BAR", "tau_i_BAZ"))

  on <- .llc_worker(TRUE)
  expect_identical(colnames(on), c("sim", "iter", "seed_sim", "seed_iter", "likelihood",
                                   "ll_FOO", "ll_BAR", "ll_BAZ",
                                   "gamma_1", "tau_i_FOO", "tau_i_BAR", "tau_i_BAZ"))
  # Same likelihood and parameters either way; the ll_* sum to the total.
  expect_identical(on[, colnames(off), drop = FALSE], off)
  expect_equal(sum(on[1, c("ll_FOO", "ll_BAR", "ll_BAZ")]), unname(on[1, "likelihood"]))
  expect_equal(as.numeric(on[1, c("tau_i_FOO", "tau_i_BAR", "tau_i_BAZ")]),
               MOSAIC::config_simulation_epidemic$tau_i)
})

test_that("with several iterations each ll_<CODE> is collapsed by its own log-mean-exp", {
  on <- .llc_worker(TRUE, n_iterations = 2L)
  off <- .llc_worker(FALSE, n_iterations = 2L)
  expect_identical(nrow(on), 1L)
  expect_identical(on[, colnames(off), drop = FALSE], off)
  expect_true(all(is.finite(on[1, c("ll_FOO", "ll_BAR", "ll_BAZ")])))
})

test_that("downstream parameter selectors ignore ll_* columns", {
  # The ESS / weight-health / posterior code select parameters through the
  # estimated_parameters inventory, whose base names never include `ll`.
  est <- get("estimated_parameters", envir = asNamespace("MOSAIC"))
  expect_false("ll" %in% est$parameter_name)
  pc <- MOSAIC:::.mosaic_weight_health_param_cols(c("likelihood", "ll_KAA", "ll_UGA",
                                                    "beta_j0_tot_KAA", "gamma_1"))
  expect_false(any(grepl("^ll_", pc)))
})
