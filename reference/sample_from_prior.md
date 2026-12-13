# Sample from Prior Distribution (Simplified)

A simplified unified function to sample values from prior distributions.
Expects all priors to have consistent structure with \$distribution and
\$parameters slots.

## Usage

``` r
sample_from_prior(n = 1, prior, verbose = FALSE)
```

## Arguments

- n:

  Integer. Number of samples to draw (default: 1).

- prior:

  List. Prior object containing 'distribution' and 'parameters' slots.

- verbose:

  Logical. If TRUE, print warnings for NULL or invalid priors (default:
  FALSE).

## Value

Numeric vector of length n containing samples from the prior
distribution. Returns NA values if prior is NULL/invalid.

## Details

This simplified version expects every prior to have a consistent
structure:

- `$distribution`: Character string naming the distribution type

- `$parameters`: List containing the distribution parameters

Supported distributions:

- **beta**: parameters\$shape1, parameters\$shape2

- **gamma**: parameters\$shape, parameters\$rate

- **lognormal**: parameters\$meanlog, parameters\$sdlog OR
  parameters\$mean, parameters\$sd; optional parameters\$lower /
  parameters\$upper truncate the draw (meanlog/sdlog then describe the
  untruncated distribution)

- **normal**: parameters\$mean, parameters\$sd

- **truncnorm**: parameters\$mean, parameters\$sd, parameters\$a (lower
  bound), parameters\$b (upper bound)

- **uniform**: parameters\$min, parameters\$max

- **discrete_uniform**: parameters\$min, parameters\$max (returns
  integers)

- **gompertz**: parameters\$b, parameters\$eta

- **fixed**: parameters\$value (genuinely converged, returns constant)

- **frozen**: parameters\$value (frozen in previous stage, returns
  constant)

## Examples

``` r
# Sample from a beta distribution
prior_beta <- list(
  distribution = "beta",
  parameters = list(shape1 = 2, shape2 = 5)
)
sample_from_prior(n = 10, prior = prior_beta)
#>  [1] 0.13650377 0.08116917 0.33454228 0.21417037 0.50032347 0.14512470
#>  [7] 0.20200593 0.30935470 0.25804039 0.51010547

# Sample from a truncated normal distribution
prior_truncnorm <- list(
  distribution = "truncnorm",
  parameters = list(mean = 0, sd = 1, a = -2, b = 2)
)
sample_from_prior(n = 10, prior = prior_truncnorm)
#>  [1] -0.04450354  1.47840525  1.38449579 -0.18460532 -1.22498785  0.91221998
#>  [7]  1.05683949  0.12392081 -0.28349745 -0.56112941
```
