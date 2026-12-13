# Sample Parameters from Prior Distributions

This function samples parameter values from prior distributions and
creates a MOSAIC config file with the sampled values. It supports all
distribution types used in MOSAIC priors and provides explicit control
over which parameters to sample.

## Usage

``` r
sample_parameters(
  PATHS = NULL,
  priors = NULL,
  config = NULL,
  seed,
  sample_args = NULL,
  verbose = TRUE,
  validate = TRUE,
  ...
)
```

## Arguments

- PATHS:

  Unused, and accepted so existing calls keep working: sampling reads no
  file, so no MOSAIC root directory is needed.

- priors:

  A priors list object. If NULL, will use MOSAIC::priors_default.

- config:

  A config template list. If NULL, will use MOSAIC::config_default.

- seed:

  Random seed for reproducible sampling (required).

- sample_args:

  Named list of logical values controlling which parameters to sample.
  Each element should be named as `sample_[parameter]` with a logical
  value. Available options include:

  - sample_alpha_1: Population mixing within metapops (default FALSE;
    PINNED, see Details)

  - sample_alpha_2: Degree of frequency driven transmission (default
    FALSE; pinned, weakly identified)

  - sample_decay_days_short: Minimum V. cholerae survival (default TRUE)

  - sample_decay_days_spread: Spread between min and max V. cholerae
    survival; decay_days_long is derived as short + spread (default
    TRUE)

  - sample_decay_shape_1: First Beta shape for decay (default TRUE)

  - sample_decay_shape_2: Second Beta shape for decay (default TRUE)

  - sample_epsilon: Immunity (default TRUE)

  - sample_gamma_1: Recovery rate (default TRUE)

  - sample_gamma_2: Recovery rate (default TRUE)

  - sample_iota: Incubation rate (default TRUE)

  - sample_kappa: V. cholerae 50 percent infectious dose concentration
    (default FALSE; PINNED at `config_default$kappa` = 1e6 since
    v0.89.0)

  - sample_mobility_gamma: Mobility distance decay parameter (default
    TRUE)

  - sample_mobility_omega: Mobility population scaling parameter
    (default TRUE)

  - sample_omega_1: Vaccine waning rate one dose (default TRUE)

  - sample_omega_2: Vaccine waning rate two doses (default TRUE)

  - sample_phi_1: Initial vaccine effectiveness one dose (default TRUE)

  - sample_phi_2: Initial vaccine effectiveness two doses (default TRUE)

  - sample_chi_endemic: PPV among suspected cases during endemic periods
    (default TRUE)

  - sample_chi_epidemic: PPV among suspected cases during epidemic
    periods (default TRUE)

  - sample_rho: Care-seeking rate (default TRUE)

  - sample_rho_deaths: Surveillance capture rate of true cholera deaths
    (default FALSE; PINNED at `config_default$rho_deaths` = 0.42). The
    engine converts the reported CFR `mu_jt` to a per-onset fatality
    probability by dividing by `rho_deaths` and then thins true deaths
    by it, so the parameter cancels from reported deaths exactly and
    carries no likelihood information; it sets only the level of true
    deaths. The Beta(36.95, 51.02) prior is retained in `priors_default`
    as the literature record and for sensitivity runs; set TRUE to
    re-enable the draw.

  - sample_sigma: Symptomatic fraction (default TRUE)

  - sample_zeta_1: Symptomatic shedding rate (default TRUE)

  - sample_zeta_ratio: Symptomatic-to-asymptomatic shedding ratio
    (default TRUE)

  - sample_beta_j0_tot: Total transmission rate (default TRUE)

  - sample_p_beta: Proportion of human-to-human transmission (default
    TRUE)

  - sample_tau_i: Diffusion (default TRUE)

  - sample_theta_j: WASH coverage (default TRUE)

  - sample_a_1_j: Seasonality, cosine coefficient of the first harmonic
    (default TRUE). See Seasonal envelope below.

  - sample_a_2_j: Seasonality, cosine coefficient of the second harmonic
    (default TRUE)

  - sample_b_1_j: Seasonality, sine coefficient of the first harmonic
    (default TRUE)

  - sample_b_2_j: Seasonality, sine coefficient of the second harmonic
    (default TRUE)

  - sample_epidemic_threshold: Location-specific case-reporting PPV
    switch threshold (default TRUE)

  - sample_delta_reporting_cases: Symptom-onset-to-case reporting delay
    in days (default TRUE)

  - sample_psi_star_a: Suitability calibration shape/gain (default TRUE)

  - sample_psi_star_b: Suitability calibration scale/offset (default
    TRUE)

  - sample_psi_star_z: Suitability calibration smoothing (default TRUE)

  - sample_psi_star_k: Suitability calibration time offset (default
    TRUE). The config's `psi_star_a/b/z/k` are applied to `psi_jt` by
    [`calc_psi_star()`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/calc_psi_star.md)
    whenever any flag is TRUE or any value differs from the identity (a
    = 1, b = 0, z = 1, k = 0), so pinned values take effect too.
    `config` should carry the raw, uncalibrated `psi_jt`, as
    `config_default` and
    [`get_location_config()`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/get_location_config.md)
    do. A returned config is marked with the attribute
    `psi_star_applied = TRUE` and carries the field
    `config$psi_star_applied = TRUE`, which survives JSON (e.g.
    `config_medoid.json`); passed back in as the template, its `psi_jt`
    is left as is when every psi_star flag is FALSE, and sampling stops
    with an error when any psi_star flag is TRUE, so the transform is
    never applied twice.

  - sample_initial_conditions: Initial condition proportions (default
    TRUE). V1, V2, E, I and R are drawn from their per-location priors
    and S is the residual, so the `prop_S_initial` prior is not used.

  - ic_moment_match: Derive E and I from the first week of reported
    cases that starts within the first 28 days of the window and the
    sampled reporting chain (sigma, rho, chi_endemic, iota, gamma_1,
    gamma_2), as the stocks in balance with that incidence; a location
    with no reported case in its first 28 days keeps its prior E and I.
    Only active when sample_initial_conditions is TRUE. (default FALSE)

  If NULL, the defaults listed above are used: every parameter is
  sampled except `alpha_1`, `alpha_2`, `kappa` and `rho_deaths`, which
  stay at their config values. These are the same defaults as
  `mosaic_control_defaults()$sampling`.

  The reported case fatality ratio `mu_jt` is not sampled. It is a
  \[location x day\] matrix carried by the config, and calibration
  integrates its level and year-to-year deviations out of the deaths
  likelihood analytically
  ([`calc_log_likelihood_deaths_integrated`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/calc_log_likelihood_deaths_integrated.md)).
  The flags `sample_CFR_target`, `sample_mu_j_baseline`,
  `sample_mu_j_epidemic_factor` and `sample_delta_reporting_deaths` were
  removed with the parameters they controlled in v0.96.0; supplying one
  raises a warning and has no effect.

- verbose:

  Logical indicating whether to print progress messages. Default TRUE.

- validate:

  Logical indicating whether to run post-sampling validation. Default
  TRUE.

- ...:

  Additional individual sample\_\* arguments for backward compatibility.
  These override values in sample_args if both are provided. An
  unrecognised name raises a warning and has no effect.

## Value

A MOSAIC config list with sampled parameter values.

## Seasonal envelope

The four seasonal coefficients set the human transmission rate
`beta_jt_human = beta_j0_hum * (1 + f(t))`, with
`f(t) = a_1 cos(2 pi t/p) + b_1 sin(2 pi t/p) + a_2 cos(4 pi t/p) + b_2 sin(4 pi t/p)`
and t the calendar day of the year. Each coefficient is drawn
independently from its per-location Normal prior and the draw is not
constrained. At the prior means the envelope `1 + f(t)` is at least 0.1
all year
([`est_seasonal_dynamics()`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/est_seasonal_dynamics.md)),
but a draw can take it below zero for part of the year: with
`priors_default` v19.0 this happens in about a third of draws averaged
over the 40 locations (0 to 72 percent by location; Mozambique 22,
Malawi 38), for 33 days of the year in the median such draw (61 at the
90th percentile). The model specification accepts this rather than
narrowing the priors (`04-model-description.Rmd`, Seasonality). The
engine clamps the human force of infection at zero on those days, so the
draw has no human-to-human transmission there while environmental
transmission continues, and the run's `beta_jt_human` result channel is
zero there. The clamp raises the year's mean human rate above
`beta_j0_hum` by 0.6 percent in the median such draw (3.4 percent at the
90th percentile). Calibration neither favours nor avoids these draws: in
the v2026-11.30 national calibrations their share among the ensemble
members (26 percent averaged over 28 countries) equals their share among
all draws (26 percent).

## Examples

``` r
if (FALSE) { # \dontrun{
# Sample all parameters (default)
config_sampled <- sample_parameters(seed = 123)

# Sample only disease progression parameters using sample_args
config_sampled <- sample_parameters(
  seed = 123,
  sample_args = list(
    sample_mobility_omega = FALSE,
    sample_mobility_gamma = FALSE,
    sample_kappa = FALSE
  )
)

# Backward compatibility: still works with individual arguments
config_sampled <- sample_parameters(
  seed = 123,
  sample_mobility_omega = FALSE,
  sample_mobility_gamma = FALSE,
  sample_kappa = FALSE
)
} # }
```
