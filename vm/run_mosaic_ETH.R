
# Load required packages
library(MOSAIC)


# Create output directory and set up logging
dir_output <- path.expand("~/MOSAIC/output/ETH_auto")

# An interrupted run in dir_output is resumed, not wiped: run_MOSAIC(resume =
# TRUE) with clean_output = FALSE. A run killed while sampling continues from
# its shards; one killed after sampling (2_calibration/samples.parquet with the
# marker 2_calibration/state/sampling_complete.rds, MOSAIC 1.5.0+) restarts
# post-calibration. A complete run (3_results/summary.json), a samples.parquet
# combined before MOSAIC 1.5.0 (no marker), or FORCE_RERUN = TRUE runs fresh and
# wipes the directory. Resuming needs the config, priors and control of the
# interrupted run (run_MOSAIC() stops otherwise): after changing them, delete
# dir_output or set FORCE_RERUN = TRUE.
FORCE_RERUN <- FALSE
resume_run <- !FORCE_RERUN && dir.exists(dir_output) &&
  !file.exists(file.path(dir_output, "3_results", "summary.json")) &&
  (!file.exists(file.path(dir_output, "2_calibration", "samples.parquet")) ||
     file.exists(file.path(dir_output, "2_calibration", "state", "sampling_complete.rds")))
if (!dir.exists(dir_output)) dir.create(dir_output, recursive = TRUE)

set_root_directory("~/MOSAIC")


priors_ETH <- get_location_priors(iso="ETH")
config_ETH <- get_location_config(iso="ETH")

control_ETH <- mosaic_control_defaults()

control_ETH$calibration$n_simulations <- NULL   # NULL = adaptive/auto mode; integer = fixed mode
control_ETH$calibration$n_iterations <- 2
control_ETH$calibration$batch_size_adaptive <- 500
control_ETH$calibration$min_batches_adaptive <- 5
control_ETH$calibration$min_draws <- 5000
control_ETH$calibration$max_simulations_total <- 150000   # budget cap (MOSAIC 1.4.0 adaptive mode)

control_ETH$parallel$enable <- TRUE
control_ETH$parallel$n_cores <- parallel::detectCores()-1

# The best-fit ensemble and its convergence status use the package defaults
# (ESS_best 200 at best_subset_ratio 0.2).

control_ETH$sampling$sample_tau_i <- FALSE
control_ETH$sampling$sample_mobility_gamma <- FALSE   # Gravity model exponent
control_ETH$sampling$sample_mobility_omega <- FALSE   # Mobility rate

control_ETH$likelihood$weight_cases <- 1
control_ETH$likelihood$weight_deaths <- 0.05

control_ETH$predictions$n_iter_best <- 30
control_ETH$predictions$n_iter_ensemble <- 5

control_ETH$paths$clean_output <- !resume_run   # never wipe a run being resumed
control_ETH$io <- mosaic_io_presets("fast")

result_ETH <- run_MOSAIC(
     dir_output = dir_output,
     config = config_ETH,
     priors = priors_ETH,
     control = control_ETH,
     resume = resume_run
)
