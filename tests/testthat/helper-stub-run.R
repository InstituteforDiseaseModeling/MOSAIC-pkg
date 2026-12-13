# Stubbed single-location run_MOSAIC() for the posterior regression tests
# (test-posterior-stub-runs.R). The engine is replaced by a deterministic stub
# whose output depends on the sampled beta_j0_tot and psi_star_a, so draws
# differ and the likelihood ranks them. The run is sequential: a mocked binding
# exists only in this process. dev/fixtures/make_calibration_report_fixtures.R
# uses it for the MOZ calibration-report fixture.
#
# The two golden fixtures are frozen snapshots of older releases and are not
# regenerated. fixtures/stub_posterior_golden_v121.rds is
# .stub_posterior_snapshot() of .stub_run_mosaic(mode = "fixed") run on the
# MOSAIC 1.2.1 source tree (commit ba71c4e7d) with this file sourced into it;
# fixtures/stub_posterior_golden_v130.rds is the same on the 1.3.0 tree (commit
# 7ccdb0caf) with this file as it stood then. The scripts that made them are not
# in the repository. Each fixture and its test run the same calibration.

# The inputs the golden fixtures (stub_posterior_golden_v121.rds, _v130.rds) were made
# on: config_default v7.1 and priors_default v18.1, MOZ only. Frozen at the
# November 2026 rebuild (config v8.0, MOSAIC 1.9.0), which changed both objects.
.stub_golden_inputs <- function() {
  readRDS(test_path("fixtures", "stub_inputs_config71_priors181_MOZ.rds"))
}

.stub_run_mosaic <- function(dir_output, weighting = NULL, mode = c("fixed", "auto"),
                             n_sims = 150L, optimize_subset = NULL, targets_extra = list(),
                             plots = FALSE, ll_mode = c("normal", "onegood", "allfail"),
                             calib_extra = list(), predictions_extra = list(), keep_tier = FALSE,
                             assign_targets = FALSE, resume = FALSE, clean_output = NULL,
                             io_extra = list(), iso = "MOZ", inputs = NULL, cluster = NULL) {
  mode <- match.arg(mode)
  ll_mode <- match.arg(ll_mode)
  # `cluster` goes to run_MOSAIC(cluster =). Its workers would run the real
  # engine (the stub is mocked in this process only), so a test that passes one
  # stops the run before it simulates.
  # `inputs` (list(config, priors)) replaces the shipped config_default and
  # priors_default. The golden comparisons pass .stub_golden_inputs(), the MOZ
  # inputs their fixtures were made on, so a rebuild of the data objects does
  # not move them; every other caller runs on the shipped objects.
  config <- get_location_config(iso = iso, config = if (is.null(inputs)) MOSAIC::config_default else inputs$config)
  drop <- c("metadata", "zeta_ratio", "decay_days_spread", "reported_cases_weight",
            "reported_deaths_weight", "reported_tier", "output_file_path")
  if (isTRUE(keep_tier)) drop <- setdiff(drop, "reported_tier")
  for (f in drop) config[[f]] <- NULL
  priors <- get_location_priors(iso = iso, priors = if (is.null(inputs)) MOSAIC::priors_default else inputs$priors)
  n_loc <- length(config$location_name)
  n_t <- as.integer(as.Date(config$date_stop) - as.Date(config$date_start)) + 1L
  oc <- matrix(as.numeric(config$reported_cases), nrow = n_loc)
  od <- matrix(as.numeric(config$reported_deaths), nrow = n_loc)
  oc[!is.finite(oc)] <- 0; od[!is.finite(od)] <- 0
  fake_engine <- function(config, seed = NULL, quiet = FALSE, ...) {
    # "allfail": the engine rejects every simulation, so no draw is valid.
    if (identical(ll_mode, "allfail")) stop("stub engine: every simulation fails")
    s <- if (!is.null(seed)) as.numeric(seed)[1] else 1
    b <- tryCatch(as.numeric(config$beta_j0_tot)[1], error = function(e) 0); if (!is.finite(b)) b <- 0
    g <- tryCatch(as.numeric(config$psi_star_a)[1], error = function(e) 1); if (!is.finite(g)) g <- 1
    mult <- max(1 + 0.4 * sin(s * 0.7 + b * 3e4) + 0.3 * (g - 1), 0.05)
    cases <- matrix(oc * mult, n_loc, n_t); deaths <- matrix(od * mult, n_loc, n_t)
    cases[] <- pmax(0, round(cases)); deaths[] <- pmax(0, round(deaths))
    # "onegood": every simulation but seed 7 fails (non-finite output), the
    # degenerate run of red team round 1 (C2).
    if (identical(ll_mode, "onegood") && s != 7) { cases[] <- NA_real_; deaths[] <- NA_real_ }
    list(params = config, results = list(reported_cases = cases, reported_deaths = deaths,
         new_symptomatic = round(cases * config$chi_epidemic / config$rho)), seed = as.integer(s))
  }
  # min/max_best_subset bound the legacy "saturated" tier search (the 1.2.1
  # golden run); the other schemes ignore them.
  targets <- list(min_best_subset = 10L, max_best_subset = 60L)
  if (!is.null(weighting)) targets$posterior_weighting <- weighting
  targets[names(targets_extra)] <- targets_extra
  calib <- if (identical(mode, "auto")) {
    list(n_simulations = NULL, n_iterations = 1L, batch_size_adaptive = 60L,
         min_batches_adaptive = 3L, min_draws = 180L, max_simulations_total = 420L,
         max_batch_predictive = 120L)
  } else list(n_simulations = as.integer(n_sims), n_iterations = 1L)
  calib[names(calib_extra)] <- calib_extra
  predictions <- list(n_iter_ensemble = 1L, n_iter_best = 1L, capture_trajectories = FALSE)
  if (!is.null(optimize_subset)) predictions$optimize_subset <- optimize_subset
  predictions[names(predictions_extra)] <- predictions_extra
  # assign_targets = TRUE builds the control the way most launchers do (the
  # lesson #13 pattern): the full defaults, then the targets assigned into them.
  control <- mosaic_control_defaults(
    calibration = calib, targets = if (isTRUE(assign_targets)) NULL else targets,
    predictions = predictions,
    parallel = list(enable = FALSE, n_cores = 1L, progress = FALSE),
    paths = list(plots = plots, clean_output = clean_output %||% !isTRUE(resume)),
    logging = list(verbose = FALSE))
  control$io[names(io_extra)] <- io_extra
  if (isTRUE(assign_targets)) for (k in names(targets)) control$targets[[k]] <- targets[[k]]
  res <- testthat::with_mocked_bindings(
    suppressWarnings(suppressMessages(run_MOSAIC(config = config, priors = priors,
                                                 dir_output = dir_output, control = control,
                                                 resume = resume, cluster = cluster))),
    run_simulation = fake_engine, .package = "MOSAIC")
  # run_MOSAIC()'s return value rides along as an attribute.
  invisible(structure(dir_output, result = res))
}

# The pieces of a finished run the posterior regression compares.
.stub_posterior_snapshot <- function(dir_output) {
  smp <- as.data.frame(arrow::read_parquet(file.path(dir_output, "2_calibration", "samples.parquet")))
  keep <- intersect(c("sim", "likelihood", "is_best_subset", "weight_best",
                      "is_best_subset_opt", "weight_best_opt", "weight_retained"), names(smp))
  q <- utils::read.csv(file.path(dir_output, "2_calibration", "posterior", "posterior_quantiles.csv"),
                       stringsAsFactors = FALSE)
  # v1.2.1 wrote a spurious weight_all row (fixed in 1.3.0); no real row changed.
  q <- q[q$parameter != "weight_all", ]
  rownames(q) <- NULL
  post <- jsonlite::read_json(file.path(dir_output, "2_calibration", "posterior", "posteriors.json"))
  post$metadata <- NULL   # carries the run directory path and a timestamp
  pick <- function(f) {
    e <- readRDS(file.path(dir_output, "2_calibration", f))
    e[intersect(c("cases_median", "cases_mean", "deaths_median", "deaths_mean", "ci_bounds",
                  "predictive_median", "parameter_weights", "seeds", "n_param_sets"), names(e))]
  }
  medoid <- file.path(dir_output, "2_calibration", "best_model", "config_medoid.json")
  list(samples = smp[, keep], quantiles = q, posteriors = post,
       ensemble_candidate = pick("ensemble_candidate.rds"),
       ensemble_optimized = pick("ensemble_optimized.rds"),
       medoid_seed = if (file.exists(medoid)) jsonlite::read_json(medoid)$seed else NULL)
}
