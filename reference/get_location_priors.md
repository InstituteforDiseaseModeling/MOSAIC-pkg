# Get Location-Specific Priors

Extracts priors for specific location(s) from a priors object while
maintaining the exact structure of MOSAIC::priors_default. Keeps all
global parameters and filters location-specific parameters to only
include the requested location(s).

## Usage

``` r
get_location_priors(iso, priors = NULL)
```

## Arguments

- iso:

  Character vector of location names to extract (e.g. "ETH", c("ETH",
  "KEN") or "MOZ_Cabo_Delgado"), matched exactly; a name not found is
  upper-cased, so ISO3 codes may be given in any case.

- priors:

  A priors list object in the format of MOSAIC::priors_default. If NULL,
  will use MOSAIC::priors_default.

## Value

A priors list object with the same structure as the input, containing:

- All metadata (unchanged)

- All global parameters (unchanged)

- Location-specific parameters filtered to only the requested
  location(s)

- The reported-CFR prior block `mu_jt` (when present), its per-location
  table filtered the same way

## Details

This function preserves the exact structure of the priors object:

- `metadata`: Copied unchanged

- `parameters_global`: All global parameters preserved

- `parameters_location`: Filtered to include only the specified
  locations

- `mu_jt`: Global widths kept; per-location table filtered

The function validates that all requested locations exist in the priors
before extracting. If any location is missing, an error is thrown
listing the missing locations and available locations.

## Examples

``` r
if (FALSE) { # \dontrun{
# Extract priors for Ethiopia
eth_priors <- get_location_priors(iso = "ETH")

# Extract priors for multiple countries
east_africa_priors <- get_location_priors(
  iso = c("ETH", "KEN", "UGA", "TZA")
)

# Use with a custom priors object (here a copy of the defaults)
my_custom_priors <- priors_default
my_priors <- get_location_priors(
  priors = my_custom_priors,
  iso = "SEN"
)

# Use extracted priors with sample_parameters
eth_config <- get_location_config(iso = "ETH")
config_sampled <- sample_parameters(
  priors = eth_priors,
  config = eth_config,
  seed = 123
)
} # }
```
