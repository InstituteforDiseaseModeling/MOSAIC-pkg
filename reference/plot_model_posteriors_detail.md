# Plot Detailed Prior to Posterior Distributions

Creates detailed multi-panel visualizations showing the progression from
prior to posterior distributions: all valid draws, the posterior over
them (weight_all) and the ensemble members, with ESS and KL metrics.

## Usage

``` r
plot_model_posteriors_detail(
  quantiles_file,
  results_file,
  priors_file,
  posteriors_file = NULL,
  diagnostics_file = NULL,
  output_dir = "./results/plots",
  subset_col = "is_best_subset",
  weight_col = "weight_best",
  verbose = TRUE,
  locations = NULL
)
```

## Arguments

- quantiles_file:

  Path to the posterior_quantiles.csv file from
  calc_model_posterior_quantiles

- results_file:

  Path to samples.parquet file containing all simulation results

- priors_file:

  Path to priors.json file

- posteriors_file:

  Path to posteriors.json file (optional, for theoretical distributions)

- diagnostics_file:

  Path to convergence_diagnostics.json file (optional, for ESS values)

- output_dir:

  Directory to save plots (default: "./results/plots")

- subset_col:

  Character name of the boolean subset-membership column used to select
  the "best subset" panel of the detailed posterior plot. Defaults to
  `"is_best_subset"`. Pass `"is_best_subset_opt"` to plot the
  optimizer-refined subset.

- weight_col:

  Character name of the per-row weight column paired with `subset_col`.
  Defaults to `"weight_best"`.

- verbose:

  Logical; print progress messages (default: TRUE)

- locations:

  Optional character vector of ISO codes selecting which outputs to
  draw: `NULL` (default) draws the global pages and every location,
  `character(0)` draws only the global pages, and a vector of codes
  draws only those locations. Lets a caller split the work across
  processes; see
  [`render_MOSAIC_figures`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/render_MOSAIC_figures.md).

## Value

List of plot filenames created (invisible)

## Examples

``` r
if (FALSE) { # \dontrun{
dir_output <- "~/MOSAIC/output/ETH_fixed"   # a run_MOSAIC() output directory
plot_model_posteriors_detail(
  quantiles_file = file.path(dir_output, "2_calibration", "posterior", "posterior_quantiles.csv"),
  results_file = file.path(dir_output, "2_calibration", "samples.parquet"),
  priors_file = file.path(dir_output, "1_inputs", "priors.json"),
  posteriors_file = file.path(dir_output, "2_calibration", "posterior", "posteriors.json"),
  output_dir = file.path(tempdir(), "posterior_detail")
)
} # }
```
