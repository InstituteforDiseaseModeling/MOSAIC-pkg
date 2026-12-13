# Plot Model Posterior Quantiles

Creates visualizations of posterior parameter quantiles from calibration
results. Generates both global parameter plots and location-specific
parameter plots. Supports comparison of multiple posterior sources.

## Usage

``` r
plot_model_posterior_quantiles(
  csv_files,
  output_dir = "./figures",
  plot_types = "both",
  verbose = TRUE
)
```

## Arguments

- csv_files:

  Character vector of paths to posterior_quantiles.csv files from
  calc_model_posterior_quantiles()

- output_dir:

  Directory to save plots (default: "./figures")

- plot_types:

  Character vector specifying which plot types to create ("global",
  "location", "both"). Default: "both"

- verbose:

  Logical, whether to print progress messages (default: TRUE)

## Value

List of ggplot objects (invisibly)

## Details

The function creates:

- Caterpillar plots showing median and credible intervals for each
  estimation type

- Separate plots for global and location-specific parameters

- Color-coded visualization by estimation type (automatically detected):

  - Prior samples (dark grey)

  - Calibration posterior (blue)

  - Other types (automatically assigned from color palette)

- Supports comparison of any number of estimation types

- Dynamically adapts to whatever types are present in the data

- Expects standardized CSV format with consistent column names

- Saves plots as PNG files in the output directory

## Examples

``` r
if (FALSE) { # \dontrun{
# Single posterior file, from a run_MOSAIC() output directory
dir_output <- "~/MOSAIC/output/ETH_fixed"   # a run_MOSAIC() output directory
q_file <- file.path(dir_output, "2_calibration", "posterior", "posterior_quantiles.csv")
plot_model_posterior_quantiles(q_file, output_dir = file.path(tempdir(), "figures"))

# Compare multiple sources, e.g. two calibrations of the same location
q_file_2 <- file.path("~/MOSAIC/output/ETH_auto", "2_calibration", "posterior",
                      "posterior_quantiles.csv")
plot_model_posterior_quantiles(
  csv_files = c(q_file, q_file_2),
  output_dir = file.path(tempdir(), "comparison_plots")
)
} # }
```
