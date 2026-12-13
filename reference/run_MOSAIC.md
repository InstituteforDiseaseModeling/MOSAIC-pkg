# Run MOSAIC Calibration Workflow

**Complete Bayesian calibration workflow with full control over model
specification.**

This function accepts pre-configured config and priors objects,
allowing:

- Completely custom configs (non-standard locations, custom data)

- Fine-grained control over all model parameters

- Testing with synthetic configurations

Executes the full MOSAIC calibration workflow:

1.  Simulation of prior draws: a fixed budget, or adaptive batches that
    stop when the sampling checks of the simulation-convergence status
    ([`calc_convergence_status`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/calc_convergence_status.md);
    ensemble ESS, Monte Carlo error, k-hat) are green at two consecutive
    checks, or at `max_simulations_total`, or once
    `min_batches_adaptive` batches have run without a single draw with a
    finite likelihood (the status is then RED, "Run failed: no usable
    draws", and the run log quotes the first error a worker recorded)

2.  The coarsened posterior over all draws and the ensemble members
    (`targets$posterior_weighting`; default `"bestfit"`), with the
    convergence status of those members

3.  The posterior ensemble, the optional subset optimiser, and the
    parameter posterior from the same members

4.  Posterior predictive checks, `summary.json` (schema 2) and
    `calibration_diagnostics.json`

## Usage

``` r
run_MOSAIC(
  config,
  priors,
  dir_output,
  control = NULL,
  resume = FALSE,
  cluster = NULL,
  ...
)

run_mosaic(
  config,
  priors,
  dir_output,
  control = NULL,
  resume = FALSE,
  cluster = NULL,
  ...
)
```

## Arguments

- config:

  Named list of simulation configuration (REQUIRED). Contains
  location_name, reported_cases, reported_deaths, and all model
  parameters. Create with custom data or obtain via
  [`get_location_config()`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/get_location_config.md).

- priors:

  Named list of prior distributions (REQUIRED). Contains distribution
  specifications for all parameters. Create custom or obtain via
  [`get_location_priors()`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/get_location_priors.md).

- dir_output:

  Character. Output directory for this calibration run (REQUIRED). All
  results will be saved here. Must be unique per run.

- control:

  Control list created with
  [`mosaic_control_defaults()`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/mosaic_control_defaults.md).
  If `NULL`, uses defaults. Controls calibration strategy, parameter
  sampling, parallelization, and output settings. Key settings:

  - `calibration$n_simulations`: NULL for auto mode, integer for fixed
    mode

  - `calibration$n_iterations`: stochastic engine iterations per
    parameter set (default: 3)

  - `calibration$max_simulations_total`: Budget cap of the adaptive mode
    (default: 150000)

  - `sampling`: Which parameters to sample vs hold fixed

  - `parallel`: Cluster settings for parallel execution

- resume:

  Logical (default `FALSE`). When `TRUE`, the run reconstructs
  calibration state from the per-sim shards already present in
  `<dir_output>/2_calibration/samples/` and continues instead of
  starting fresh. The shards on disk are the sole source of truth (an
  internal `resume_checkpoint.rds` restores the adaptive ESS/phase state
  when present, and is removed when the run completes; otherwise the
  state is reconstructed from the shards). Behaviour by mode: in
  adaptive (auto) mode the run continues from `max(sim_id)+1` and does
  *not* backfill interior gaps (a lost/quarantined shard reduces the
  pool); in fixed mode any missing id within the target is re-run so the
  exact target is met. With `resume = FALSE`, shards already in the
  samples directory and an earlier run's `2_calibration/samples.parquet`
  are moved to `2_calibration/samples_stale_<time>/` (never pooled), and
  the post-calibration artifacts of an earlier run into the same
  directory (`summary.json`, the ensembles, ...) and its resume
  checkpoint are removed, before sampling starts.

  **Post-calibration resume (MOSAIC 1.5.0).** Once sampling has
  finished, the shards are combined into `2_calibration/samples.parquet`
  and a marker, `2_calibration/state/sampling_complete.rds`, records the
  calibration state, the draws and the global RNG state before the
  shards are deleted. A run killed after that point – in the CFR pilot,
  the ensembles, the trajectory reduction or the in-run figures –
  resumes with `resume = TRUE`: sampling is skipped and post-calibration
  restarts from `samples.parquet`, giving the same posteriors, ensembles
  and medoid as an uninterrupted run with the same control. Resuming a
  *completed* run (`3_results/summary.json` present) is a no-op that
  logs a message, leaves the directory untouched and returns the
  recorded counts and status.

  Resume is **rejected** (hard error) when:

  - `control$paths$clean_output = TRUE` (the wipe would delete the
    shards);

  - the shards were already combined by a MOSAIC release before 1.5.0
    (no sampling marker) – a consolidated
    `2_calibration/samples.parquet` exists that the on-disk shards would
    shrink. Such a run, finished or killed in post-calibration, must be
    restarted with `resume = FALSE`;

  - the supplied `config`, `priors`, `control$likelihood`,
    `control$sampling`, `control$calibration$n_iterations`, or the
    calibration mode (auto vs fixed) differ from those persisted in
    `1_inputs/` (each changes the draws or likelihood, making the pool
    incomparable);

  - the shards were simulated by another version of the transmission
    engine: `1_inputs/environment.json` lacks the current
    engine-semantics stamp (every run started before MOSAIC 0.100.0) or
    records another one, or the directory holds draws but no
    `environment.json` at all (pooling draws from two engines would mix
    two models);

  - the likelihood-value provenance differs – i.e. the existing shards
    were scored by a different likelihood implementation than the
    current session would produce (a likelihood change that altered
    values).

  Has no effect when no shards exist (equivalent to a fresh run).

- cluster:

  Optional pre-built R parallel cluster. When provided, skips cluster
  creation and teardown, reusing existing workers. Useful for staged
  estimation where multiple `run_MOSAIC` calls share a cluster. The
  caller retains ownership of any cluster passed and is responsible for
  stopping it after `run_MOSAIC` returns. A worker that has died (in an
  earlier run, say) is left out of the run with a warning; if every
  worker has died, the run stops.

- ...:

  Reserved. Supplying a removed argument (`dask_spec`) or any
  unrecognised argument raises an error naming it rather than silently
  ignoring it. See
  [removed_api](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/removed_api.md).

## Value

Invisibly returns a list with:

- dirs:

  Named list of output directories

- files:

  Named list of key output files

- summary:

  Named list with run statistics: batches, sims, `convergence_status`
  (green / yellow / red), `stopping_rule_met` (`NA` in fixed mode), the
  deprecated `converged` / `convergence_evaluated` (FALSE in fixed
  mode), resume counts and runtime

## Control Structure

See
[`mosaic_control_defaults()`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/mosaic_control_defaults.md)
for complete documentation. The control structure contains:

- calibration:

  n_simulations, n_iterations, max_simulations_total,
  batch_size_adaptive, etc.

- sampling:

  sample_tau_i, sample_mobility_gamma, sample_beta_j0_tot, etc.

- parallel:

  enable, n_cores, type, progress

- paths:

  clean_output, plots

- targets:

  posterior_weighting, coarsening_alpha, best_subset_ratio, ESS_best,
  min/max_ensemble_members, status_thresholds, etc.

- io:

  format, compression, compression_level

## Output Files

Results are organized in a structured directory tree under `dir_output`,
with `run.log` and `_README.md` at its root:

- `1_inputs/`: the inputs as the run used them: `config.json`,
  `priors.json`, `control.json`, `environment.json` (package, R and
  system versions, and git provenance; a value that could not be read is
  JSON null) and, when the travel-probability fit is in the model
  inputs, `mobility_tau_ci.csv`

- `2_calibration/samples.parquet`: every draw, with its parameters,
  likelihood, weights and ensemble flags (the per-batch shards under
  `2_calibration/samples/` are deleted once combined)

- `2_calibration/posterior/`: `posterior_quantiles.csv`,
  `posteriors.json`

- `2_calibration/diagnostics/`: `convergence_diagnostics.json`,
  `convergence_results.parquet`, `parameter_ess.csv`,
  `nb_dispersion.csv`

- `2_calibration/best_model/config_medoid.json`: the medoid member's
  configuration (no `config_best.json` is written)

- `2_calibration/ensemble_candidate.rds`, `ensemble_optimized.rds` (the
  optimized subset, else the candidate ensemble again),
  `medoid_ensemble.rds` and, when subset optimization ran,
  `subset_opt.rds`: `mosaic_ensemble` objects, saved without their
  per-draw arrays unless `control$io$persist_ensemble_arrays = TRUE`

- `2_calibration/trajectories_ensemble.rds` (when
  `control$predictions$capture_trajectories`),
  `spatial_hazard_ensemble.rds`, `coupling_ensemble.rds`,
  `pi_ij_ensemble.rds`: what the trajectory and spatial figures are
  drawn from; `deaths_integration.rds`: the reported-CFR fit the
  ensemble deaths are redrawn from

- `2_calibration/state/`: `run_state.json` and the state a resume
  continues from

- `3_results/summary.json`: the machine-readable run summary
  (convergence status, ensemble metrics, wall time)

- `3_results/calibration_diagnostics.json`: every number and display
  string of the calibration report, written whatever `plots` is

- `3_results/posterior/`: `parameter_estimates.csv`, `cfr_posterior.csv`

- `3_results/predictions/`: `predictions_ensemble_<LOC>.csv` and
  `predictions_medoid_<LOC>.csv` with their combined `*_all.csv`, and
  `trajectories_<LOC>.csv` (when trajectories are captured).
  `predicted_central` is the engine-level central line (before
  observation noise; by default the weighted median for cases and the
  weighted mean for deaths), while `predicted_median` and the `ci_*`
  columns are quantiles of the observation-level posterior predictive
  draws. `predicted_median` always lies within the intervals, but
  `predicted_central` need not: on a day when nearly all deaths draws
  are 0 the 95% bounds are 0 while the mean is not. Days before the
  scoring window (the burn-in) are `NA`.

- `3_results/figures/`: the diagnostic, posterior, prediction, spatial
  and trajectory figures and `diagnostics/calibration_report.pdf`, when
  `plots = TRUE`; `diagnostics/model_fit_windows.csv` and
  `diagnostics/parameter_sensitivity.csv` are written whatever `plots`
  is

## See also

[`mosaic_control_defaults()`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/mosaic_control_defaults.md)
for building control structures

## Examples

``` r
if (FALSE) { # \dontrun{
# === BASIC RUN ===

# Config and priors for one country, from the package defaults
config <- get_location_config(iso = "ETH")
priors <- get_location_priors(iso = "ETH")

run_MOSAIC(
  config = config,
  priors = priors,
  dir_output = "./output"
)

# === MULTI-LOCATION WITH CUSTOM CONTROL ===

config <- get_location_config(iso = c("ETH", "KEN", "TZA"))
priors <- get_location_priors(iso = c("ETH", "KEN", "TZA"))

ctrl <- mosaic_control_defaults(
  calibration = list(
    n_simulations = 5000,  # Fixed mode
    n_iterations = 5
  ),
  parallel = list(enable = TRUE, n_cores = 16)
)

run_MOSAIC(config, priors, "./output", ctrl)

# === CUSTOM PRIORS FOR SENSITIVITY ===

config <- get_location_config(iso = "ETH")
priors <- get_location_priors(iso = "ETH")

# Tighten the departure-probability (tau_i) prior for ETH. Location priors
# live under priors$parameters_location; tau_i is lognormal(meanlog, sdlog).
tau_eth <- priors$parameters_location$tau_i$location$ETH$parameters
tau_eth$sdlog <- tau_eth$sdlog / 2
priors$parameters_location$tau_i$location$ETH$parameters <- tau_eth

run_MOSAIC(config, priors, "./output")

# === COMPLETELY CUSTOM CONFIG ===

# A config can also be built from scratch with make_simulation_config(), and
# location names need not be ISO codes (e.g. "MOZ_Cabo_Delgado"). The priors
# must then use the same location names: every location-specific prior is
# keyed by name under priors$parameters_location$<parameter>$location.

# === RESUME AN INTERRUPTED RUN ===

# If a calibration is killed mid-run, re-call with resume = TRUE and the same
# config/priors/output directory. Completed simulations on disk are reused and
# the run continues from the next sim_id (bit-identical to an uninterrupted run).
# A run killed after sampling finished (in post-calibration) skips sampling
# and redoes only post-calibration; a completed run is left as it is.
run_MOSAIC(config, priors, "./output", resume = TRUE)
} # }
```
