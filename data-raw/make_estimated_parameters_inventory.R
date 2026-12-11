#!/usr/bin/env Rscript

#' make_estimated_parameters.R
#'
#' Create an estimated parameters inventory for the MOSAIC package
#' This inventory contains metadata for all stochastic parameters that are
#' estimated through Bayesian sampling in the MOSAIC modeling framework
#'
#' @author John Giles
#' @date 2025

library(MOSAIC)
library(dplyr)

# Set up paths
MOSAIC::set_root_directory("~/MOSAIC")
PATHS <- MOSAIC::get_paths()
# As in make_config_default.R: MODEL_INPUT lives inside MOSAIC-pkg, so under a
# git worktree get_paths() points it at the canonical checkout. Write into the
# tree this script runs from.
.pkg_here <- normalizePath(getwd(), mustWork = TRUE)
if (!file.exists(file.path(.pkg_here, "DESCRIPTION"))) {
     stop("Run this script from the MOSAIC-pkg root: no DESCRIPTION in ", .pkg_here)
}
PATHS$MODEL_INPUT <- file.path(.pkg_here, "model", "input")

# Load existing data objects to extract information
data("config_default", package = "MOSAIC")
data("priors_default", package = "MOSAIC")
data("iso_codes_mosaic", package = "MOSAIC")

# =============================================================================
# 1. DEFINE CORE PARAMETER METADATA
# =============================================================================

# Initialize estimated parameters inventory data frame
# Contains metadata for all stochastic parameters estimated through Bayesian sampling
estimated_parameters <- data.frame(
  parameter_name = character(),
  display_name = character(),
  description = character(),
  units = character(),
  distribution = character(),
  scale = character(),
  category = character(),
  order = integer(),
  order_scale = character(),
  order_category = character(),
  order_parameter = character(),
  stringsAsFactors = FALSE
)

# =============================================================================
# 2. GLOBAL PARAMETERS (ALPHABETICAL)
# =============================================================================

# Only stochastic global parameters - organized by category, then alphabetically
global_params <- data.frame(
  parameter_name = c(
    # Transmission (1 param). alpha_1 is per-location since priors_default
    # v15.16 (parameters_location$alpha_1) -- it lives in transmission_params.
    "alpha_2",
    # Environmental (9 params) - reordered
    # decay_days_long is DERIVED (= decay_days_short + decay_days_spread) and
    # zeta_2 is DERIVED (= zeta_1 / zeta_ratio). Both are included in the inventory
    # (v0.28.11) so their posteriors are fit from the simulated sample quantiles and
    # rendered in plot_model_distributions. Priors are NOT defined for derived params,
    # so update_priors_from_posteriors will skip them during staged merges
    # (update_priors_from_posteriors.R:157-161 "not in original priors" guard).
    "decay_days_short",
    "decay_days_spread",
    "decay_days_long",
    "decay_shape_1",
    "decay_shape_2",
    "zeta_1",
    "zeta_ratio",
    "zeta_2",
    "kappa",
    # Disease (4 params) - reordered
    "iota",
    "sigma",
    "gamma_1",
    "gamma_2",
    # Immunity (5 params) - reordered
    "phi_1",
    "phi_2",
    "omega_1",
    "omega_2",
    "epsilon",
    # Surveillance (5 params)
    "chi_endemic",
    "chi_epidemic",
    "delta_reporting_cases",
    "rho",
    "rho_deaths",
    # Mobility (2 params)
    "mobility_gamma",
    "mobility_omega"
  ),
  display_name = c(
    # Transmission
    "Frequency-Driven Transmission",
    # Environmental - reordered (9 params, including derived decay_days_long and zeta_2)
    "Minimum V. cholerae Survival",
    "V. cholerae Survival Spread",
    "Maximum V. cholerae Survival (derived)",
    "Decay Shape Parameter 1",
    "Decay Shape Parameter 2",
    "Symptomatic Shedding Rate",
    "Shedding Ratio (Sym/Asym)",
    "Asymptomatic Shedding Rate (derived)",
    "50% Infectious Dose",
    # Disease - reordered
    "Incubation Rate",
    "Proportion Symptomatic",
    "Symptomatic Recovery Rate",
    "Asymptomatic Recovery Rate",
    # Immunity - reordered
    "One-Dose Vaccine Effectiveness",
    "Two-Dose Vaccine Effectiveness",
    "One-Dose Vaccine Waning Rate",
    "Two-Dose Vaccine Waning Rate",
    "Natural Immunity Waning Rate",
    # Surveillance
    "PPV in Endemic Periods",
    "PPV in Epidemic Periods",
    "Case Reporting Delay",
    "Care-Seeking Probability",
    "Death Detection Rate",
    # Mobility
    "Mobility Distance Decay",
    "Mobility Population Scaling"
  ),
  description = c(
    # Transmission
    "Degree of frequency driven transmission (0-1)",
    # Environmental - reordered
    "Minimum V. cholerae survival time in environment",
    "Spread between min and max V. cholerae survival time (decay_days_long - decay_days_short)",
    "Maximum V. cholerae survival time in environment (DERIVED = decay_days_short + decay_days_spread)",
    "First shape parameter of Beta distribution for V. cholerae decay",
    "Second shape parameter of Beta distribution for V. cholerae decay",
    "Shedding rate for symptomatic infections",
    "Ratio of symptomatic to asymptomatic shedding rate (zeta_1 / zeta_2)",
    "Shedding rate for asymptomatic infections (DERIVED = zeta_1 / zeta_ratio)",
    "Half-saturation dose of the environmental dose-response W/(kappa + W), applied to the per-capita environmental load W/N",
    # Disease - reordered
    "Rate parameter for incubation period (per day, 1/iota = mean incubation time)",
    "Proportion of infections that are symptomatic",
    "Recovery rate for symptomatic/severe infections",
    "Recovery rate for asymptomatic/mild infections",
    # Immunity - reordered
    "Initial vaccine effectiveness for one dose",
    "Initial vaccine effectiveness for two dose",
    "Vaccine waning rate for one-dose vaccination",
    "Vaccine waning rate for two-dose vaccination",
    "Natural immunity waning rate",
    # Surveillance
    "Positive predictive value of suspected cholera cases in endemic periods",
    "Positive predictive value of suspected cholera cases in epidemic periods",
    "Days from symptom onset to case report in surveillance data; since MOSAIC v0.96.0 deaths are reported on the same lag",
    "Probability a symptomatic infection is reported as a suspected case",
    "Probability a true cholera death is captured by surveillance (informative prior derived from SSA meta-analysis: Routh 2017, Shikanga 2009, Bwire 2013)",
    # Mobility
    "Distance decay parameter for human mobility",
    "Population scaling parameter for human mobility"
  ),
  units = c(
    # Transmission
    "proportion",
    # Environmental - reordered (decay_days_short, decay_days_spread, decay_days_long,
    # decay_shape_1, decay_shape_2, zeta_1, zeta_ratio, zeta_2, kappa)
    # kappa: the engine's dose is W/N (cells per capita, sim_components.R), not a
    # water concentration, so kappa is a per-capita half-saturation dose.
    "days", "days", "days", "dimensionless", "dimensionless",
    "bacteria/day (rate)", "dimensionless (ratio)", "bacteria/day (rate)", "cells per capita (W/N)",
    # Disease - reordered
    "per day (rate)", "proportion", "per day (rate)", "per day (rate)",
    # Immunity - reordered
    "proportion", "proportion", "per day (rate)", "per day (rate)", "per day (rate)",
    # Surveillance (5 params)
    "proportion", "proportion", "days", "proportion", "proportion",
    # Mobility
    "dimensionless", "dimensionless"
  ),
  distribution = c(
    # Transmission
    "beta",
    # Environmental - reordered (9 params, including derived decay_days_long and zeta_2)
    # decay_days_short: TruncNorm; decay_days_spread: TruncNorm (replaces direct decay_days_long
    #   prior in v0.27.0); decay_days_long: DERIVED = short + spread, posterior fit as truncnorm
    #   (v0.28.11); decay_shape_1/2: TruncNorm ([0.1, 10]); zeta_1/zeta_ratio/kappa: lognormal;
    #   zeta_2: DERIVED = zeta_1/zeta_ratio, posterior fit as lognormal (v0.28.11).
    # Derived params have no prior row in priors_default — the `distribution` column below
    # records the posterior family we expect; update_priors_from_posteriors.R:157-161 safely
    # skips them during staged merges because updated$parameters_global[[derived]] is NULL.
    "truncnorm", "truncnorm", "truncnorm", "truncnorm", "truncnorm",
    "lognormal", "lognormal", "lognormal", "lognormal",
    # Disease - reordered
    "lognormal", "beta", "lognormal", "lognormal",
    # Immunity - reordered
    "beta", "beta", "gamma", "gamma", "lognormal",
    # Surveillance (5 params)
    # chi_endemic, chi_epidemic: Beta; delta_reporting_cases: TruncNorm prior ([0,7]); rho: Beta; rho_deaths: Beta
    "beta", "beta", "truncnorm", "beta", "beta",
    # Mobility
    "gamma", "gamma"
  ),
  scale = "global",
  category = c(
    # Transmission
    "transmission",
    # Environmental - reordered (9 params)
    "environmental", "environmental", "environmental", "environmental", "environmental",
    "environmental", "environmental", "environmental", "environmental",
    # Disease - reordered
    "disease", "disease", "disease", "disease",
    # Immunity - reordered
    "immunity", "immunity", "immunity", "immunity", "immunity",
    # Surveillance (5 params)
    "surveillance", "surveillance", "surveillance", "surveillance", "surveillance",
    # Mobility
    "mobility", "mobility"
  ),
  order = 1:26,
  order_scale = "01",
  order_category = c(
    # Transmission (01)
    "01",
    # Environmental (02) - 9 params
    "02", "02", "02", "02", "02", "02", "02", "02", "02",
    # Disease (03)
    "03", "03", "03", "03",
    # Immunity (04)
    "04", "04", "04", "04", "04",
    # Surveillance (05): chi_endemic, chi_epidemic, delta_reporting_cases, rho, rho_deaths
    "05", "05", "05", "05", "05",
    # Mobility (06)
    "06", "06"
  ),
  order_parameter = c(
    # Transmission (alpha_2)
    "01",
    # Environmental (9 in plot order: decay_days_short, decay_days_spread, decay_days_long,
    # decay_shape_1, decay_shape_2, zeta_1, zeta_ratio, zeta_2, kappa)
    "01", "02", "03", "04", "05", "06", "07", "08", "09",
    # Disease (iota, sigma, gamma_1, gamma_2)
    "01", "02", "03", "04",
    # Immunity (phi_1, phi_2, omega_1, omega_2, epsilon)
    "01", "02", "03", "04", "05",
    # Surveillance (chi_endemic, chi_epidemic, delta_reporting_cases, rho, rho_deaths)
    "01", "02", "03", "04", "05",
    # Mobility
    "01", "02"
  ),
  stringsAsFactors = FALSE
)

# Add posterior distribution columns to global_params.
#
# RUNTIME BEHAVIOR (v0.19.25+, issue #64 fix):
# When priors are provided to calc_model_posterior_quantiles():
#   - Non-uniform priors: posterior is fitted in the SAME family as the prior
#   - Uniform priors: posterior family is inferred from parameter domain:
#       * min >= 0 and max <= 1 → beta  (proportion)
#       * min >= 0              → lognormal  (positive real)
#       * otherwise             → normal  (unconstrained)
#   - The posterior_distribution column below documents the expected runtime
#     result and serves as a fallback when priors are not provided.
#
# posterior_lower / posterior_upper supply hard truncation bounds passed to
# fit_truncnorm_from_ci() for the bounded integer parameter delta_reporting_cases.
global_params$posterior_distribution <- c(
  # Transmission: beta prior → beta posterior
  "beta",
  # Environmental (9 params): all non-uniform after v0.27.0 — posterior family matches
  # prior family via the family-match guard in update_priors_from_posteriors.R.
  #   decay_days_short: truncnorm → truncnorm
  #   decay_days_spread: truncnorm → truncnorm
  #   decay_days_long (DERIVED): posterior fit as truncnorm from short+spread samples (v0.28.11)
  #   decay_shape_1/2: truncnorm → truncnorm (bounds [0.1, 10] preserved)
  #   zeta_1, zeta_ratio, kappa: lognormal → lognormal
  #   zeta_2 (DERIVED): posterior fit as lognormal from zeta_1/zeta_ratio samples (v0.28.11)
  "truncnorm", "truncnorm", "truncnorm", "truncnorm", "truncnorm",
  "lognormal", "lognormal", "lognormal", "lognormal",
  # Disease: unchanged
  "lognormal", "beta", "lognormal", "lognormal",
  # Immunity: unchanged
  "beta", "beta", "gamma", "gamma", "lognormal",
  # Surveillance: chi_endemic/epidemic unchanged; delta_reporting_cases uniform → truncnorm
  #   posterior with hard bounds enforcing the integer support; rho unchanged; rho_deaths Beta→Beta
  "beta", "beta", "truncnorm", "beta", "beta",
  # Mobility: unchanged
  "gamma", "gamma"
)
global_params$posterior_lower <- c(
  NA,                                    # transmission
  # environmental (9): short, spread, long (DERIVED min=1.01), shape_1, shape_2, zeta_1,
  # zeta_ratio, zeta_2 (DERIVED min=0, handled by lognormal support), kappa
  NA, NA, 1.01, NA, NA, NA, NA, NA, NA,
  NA, NA, NA, NA,                        # disease
  NA, NA, NA, NA, NA,                    # immunity
  NA, NA, 0, NA, NA,                     # surveillance (delta_reporting_cases lower = 0; rho/rho_deaths NA)
  NA, NA                                 # mobility
)
global_params$posterior_upper <- c(
  NA,                                    # transmission
  # environmental (9): decay_days_long DERIVED max = short_max + spread_max = 60 + 365 = 425
  NA, NA, 425, NA, NA, NA, NA, NA, NA,
  NA, NA, NA, NA,                        # disease
  NA, NA, NA, NA, NA,                    # immunity
  NA, NA, 7, NA, NA,                     # surveillance (delta_reporting_cases = 7; rho/rho_deaths NA)
  NA, NA                                 # mobility
)

# =============================================================================
# 3. LOCATION-SPECIFIC PARAMETERS (BY CATEGORY)
# =============================================================================

# Initial conditions parameters (only proportions)
initial_params <- data.frame(
  parameter_name = c(
    "prop_S_initial",
    "prop_E_initial",
    "prop_I_initial",
    "prop_R_initial",
    "prop_V1_initial",
    "prop_V2_initial"
  ),
  display_name = c(
    "Initial Susceptible Proportion",
    "Initial Exposed Proportion",
    "Initial Infected Proportion",
    "Initial Recovered Proportion",
    "Initial One-Dose Vaccinated Proportion",
    "Initial Two-Dose Vaccinated Proportion"
  ),
  description = c(
    "Proportion of population susceptible at start (diagnostic reference: sample_parameters() sets S to the simplex residual of the sampled V1/V2/E/I/R, it does not draw this prior)",
    "Proportion of population exposed at start",
    "Proportion of population infected at start",
    "Proportion of population recovered/immune at start",
    "Proportion with one vaccine dose at start",
    "Proportion with two vaccine doses at start"
  ),
  units = c(
    "proportion", "proportion",
    "proportion", "proportion",
    "proportion", "proportion"
  ),
  distribution = c(
    "beta", "beta",
    "beta", "beta",
    "beta", "beta"
  ),
  posterior_distribution = c(
    "beta", "beta",
    "beta", "beta",
    "beta", "beta"
  ),
  posterior_lower = rep(NA_real_, 6),
  posterior_upper = rep(NA_real_, 6),
  scale = "location",
  category = "initial_conditions",
  order = 23:28,
  order_scale = "02",
  order_category = "01",
  order_parameter = sprintf("%02d", 1:6),
  stringsAsFactors = FALSE
)

# Transmission parameters
# Note: beta_j0_hum and beta_j0_env are derived quantities (beta_j0_tot * p_beta and
# beta_j0_tot * (1-p_beta)) — they are not sampled parameters and must not appear here.
# alpha_1 (population mixing) has been per-location since priors_default v15.16
# (parameters_location$alpha_1; sample_alpha_1 draws a length-nL vector that
# convert_config_to_matrix() names alpha_1_<ISO>), so it is listed here, not in
# global_params -- a "global" row made calc_model_posterior_quantiles() look for
# a bare `alpha_1` column and drop the alpha_1_<ISO> posteriors.
transmission_params <- data.frame(
  parameter_name = c(
    "alpha_1",
    "beta_j0_tot",
    "p_beta"
  ),
  display_name = c(
    "Population Mixing",
    "Total Base Transmission Rate",
    "Human-to-Human Proportion"
  ),
  description = c(
    "Population mixing within metapops (0-1, 1 = well-mixed)",
    "Total base transmission rate (human + environmental)",
    "Proportion of total transmission that is human-to-human"
  ),
  units = c(
    "proportion", "per day", "proportion"
  ),
  distribution = c("beta", "lognormal", "beta"),
  posterior_distribution = c("beta", "lognormal", "beta"),
  posterior_lower = rep(NA_real_, 3),
  posterior_upper = rep(NA_real_, 3),
  scale = "location",
  category = "transmission",
  order = 29:31,
  order_scale = "02",
  order_category = "02",
  order_parameter = sprintf("%02d", 1:3),
  stringsAsFactors = FALSE
)

# Seasonality parameters
seasonality_params <- data.frame(
  parameter_name = c("a_1_j", "a_2_j", "b_1_j", "b_2_j"),
  display_name = c(
    "Seasonality Coefficient a1", "Seasonality Coefficient a2",
    "Seasonality Coefficient b1", "Seasonality Coefficient b2"
  ),
  description = c(
    "First Fourier cosine coefficient for seasonality",
    "Second Fourier cosine coefficient for seasonality",
    "First Fourier sine coefficient for seasonality",
    "Second Fourier sine coefficient for seasonality"
  ),
  units = "dimensionless",
  distribution = c("normal", "normal", "normal", "normal"),
  posterior_distribution = c("normal", "normal", "normal", "normal"),
  posterior_lower = rep(NA_real_, 4),
  posterior_upper = rep(NA_real_, 4),
  scale = "location",
  category = "seasonality",
  order = 33:36,
  order_scale = "02",
  order_category = "03",
  order_parameter = sprintf("%02d", 1:4),
  stringsAsFactors = FALSE
)

# Spatial/mobility parameters
spatial_params <- data.frame(
  parameter_name = c("tau_i", "theta_j"),
  display_name = c(
    "Travel Probability",
    "WASH Coverage"
  ),
  description = c(
    "Daily probability that a resident is away from their home location (per-day departure fraction)",
    "WASH coverage index (proportion with adequate water, sanitation, hygiene)"
  ),
  units = c("probability per day", "proportion"),
  # tau_i: the shipped prior is lognormal (priors_default parameters_location$tau_i,
  # all 40 ISOs; values ~2e-4, so P(tau_i > 1) is negligible).
  distribution = c("lognormal", "beta"),
  posterior_distribution = c("lognormal", "beta"),
  posterior_lower = rep(NA_real_, 2),
  posterior_upper = rep(NA_real_, 2),
  scale = "location",
  category = c("mobility", "spatial"),
  order = 37:38,
  order_scale = "02",
  order_category = c("04", "05"),
  order_parameter = c("01", "01"),
  stringsAsFactors = FALSE
)

# Location-specific observation parameter (MOSAIC v0.96.0). epidemic_threshold is
# the Isym/N point prevalence at which the case-reporting PPV switches from
# chi_endemic to chi_epidemic; it no longer touches mortality. The v0.96.0
# mortality model has no sampled location parameters (mu_jt is integrated out of
# the deaths likelihood), so mu_j_baseline, mu_j_epidemic_factor and the four
# derived cfr_* rows are gone. `order`, `order_category` and `order_parameter` are
# overwritten below by the .cur_order accumulator.
#
# epidemic_threshold: Truncnorm with per-location proportional bounds (v0.28.0).
#   Bounds a/b are read from the prior template per location at fit time
#   (calc_model_posterior_distributions.R), so posterior_lower/upper stay NA.
threshold_params <- data.frame(
  parameter_name = "epidemic_threshold",
  display_name = "Epidemic PPV Threshold",
  description = "Isym/N point prevalence at which the case-reporting PPV switches from chi_endemic to chi_epidemic",
  units = "proportion (Isym/N)",
  distribution = "truncnorm",
  posterior_distribution = "truncnorm",
  posterior_lower = NA_real_,
  posterior_upper = NA_real_,
  scale = "location",
  category = "surveillance",
  order = NA_integer_,            # OVERWRITTEN BELOW (.cur_order accumulator)
  order_scale = "02",
  order_category = "06",          # OVERWRITTEN BELOW
  order_parameter = NA_character_, # OVERWRITTEN BELOW
  stringsAsFactors = FALSE
)

# Importation rate (MOSAIC-Kenya plan 0.3; sample_iota_imp, default FALSE).
# iota_imp_j scales the config's external_pressure_jt (calc_external_pressure())
# into a per-susceptible force of infection, on the beta_j0_hum scale. OPTIONAL:
# national configs carry neither field and priors_default holds no prior for it
# (a custom-locations priors object supplies one), so it is exempt from the
# priors_default agreement checks below. Its row only matters when a samples file
# has iota_imp_j_<ISO> columns.
importation_params <- data.frame(
  parameter_name = "iota_imp_j",
  display_name = "Importation Rate",
  description = "Per-capita rate on the external infection pressure from locations not simulated (external_pressure_jt)",
  units = "per day",
  distribution = "lognormal",
  posterior_distribution = "lognormal",
  posterior_lower = NA_real_,
  posterior_upper = NA_real_,
  scale = "location",
  category = "mobility",
  order = NA_integer_,             # OVERWRITTEN BELOW (.cur_order accumulator)
  order_scale = "02",
  order_category = "05",
  order_parameter = NA_character_, # OVERWRITTEN BELOW
  stringsAsFactors = FALSE
)

# Calibration parameters for psi_star
calibration_params <- data.frame(
  parameter_name = c("psi_star_a", "psi_star_b", "psi_star_z", "psi_star_k"),
  display_name = c(
    "Suitability Shape/Gain",
    "Suitability Scale/Offset",
    "Suitability Smoothing",
    "Suitability Time Offset"
  ),
  description = c(
    "Shape/gain parameter for logit calibration of NN suitability (a>1 sharpens, a<1 flattens)",
    "Scale/offset parameter for logit calibration (shifts baseline up/down)",
    "Smoothing weight for causal EWMA (z=1: no smoothing, z<1: smoothing)",
    "Time offset in days for suitability calibration (k>0: delay, k<0: advance)"
  ),
  units = c("dimensionless", "dimensionless", "proportion", "days"),
  # psi_star_a prior is Truncnorm(1, 0.5, [0,Inf]) in make_priors_default.R — corrected from lognormal (v0.14.35)
  distribution = c("truncnorm", "normal", "beta", "truncnorm"),
  posterior_distribution = c("truncnorm", "normal", "beta", "truncnorm"),
  posterior_lower = rep(NA_real_, 4),
  posterior_upper = rep(NA_real_, 4),
  scale = "location",
  category = "environmental",
  order = 40:43,
  order_scale = "02",
  order_category = "07",
  order_parameter = sprintf("%02d", 1:4),
  stringsAsFactors = FALSE
)

# =============================================================================
# 4. REORGANIZE LOCATION-SPECIFIC PARAMETERS BY CATEGORY ORDER
# =============================================================================

# Combine location parameters in the requested order:
# initial_conditions, transmission, seasonality, environmental, other (mobility, spatial, disease)
#
# All order ranges are computed dynamically from group sizes so adding /
# removing rows from any group (e.g. rho_deaths, the retired mu_j_* / cfr_* rows)
# doesn't require updating downstream constants.
.cur_order <- nrow(global_params)

# Initial conditions
initial_params$order <- (.cur_order + 1):(.cur_order + nrow(initial_params))
.cur_order <- .cur_order + nrow(initial_params)
# order_category = "01"

# Transmission parameters (3 params: alpha_1, beta_j0_tot, p_beta)
transmission_params$order <- (.cur_order + 1):(.cur_order + nrow(transmission_params))
transmission_params$order_category <- "02"
.cur_order <- .cur_order + nrow(transmission_params)

# Seasonality parameters
seasonality_params$order <- (.cur_order + 1):(.cur_order + nrow(seasonality_params))
seasonality_params$order_category <- "03"
.cur_order <- .cur_order + nrow(seasonality_params)

# Environmental parameters (psi_star calibration params)
calibration_params$order <- (.cur_order + 1):(.cur_order + nrow(calibration_params))
calibration_params$order_category <- "04"
.cur_order <- .cur_order + nrow(calibration_params)

# Other parameters: surveillance (epidemic_threshold), mobility (tau_i), spatial (theta_j)
# and importation (iota_imp_j, last so every earlier row keeps its order).
other_params <- rbind(
  threshold_params,  # epidemic_threshold
  spatial_params,    # tau_i, theta_j
  importation_params # iota_imp_j
)
n_other <- nrow(other_params)
other_params$order <- (.cur_order + 1):(.cur_order + n_other)
other_params$order_category <- rep("05", n_other)
other_params$order_parameter <- sprintf("%02d", seq_len(n_other))

# =============================================================================
# 5. COMBINE ALL PARAMETER GROUPS
# =============================================================================

estimated_parameters <- rbind(
  global_params,
  initial_params,
  transmission_params,
  seasonality_params,
  calibration_params,
  other_params
)

# =============================================================================
# 6. VALIDATE INVENTORY
# =============================================================================

validate_inventory <- function(inventory) {
  cat("\n========== PARAMETER INVENTORY VALIDATION ==========\n\n")

  # Check for duplicate parameter names
  dup_params <- inventory$parameter_name[duplicated(inventory$parameter_name)]
  if (length(dup_params) > 0) {
    cat("⚠ WARNING: Duplicate parameter names found:\n")
    print(dup_params)
  } else {
    cat("✓ No duplicate parameter names\n")
  }

  # Check for duplicate orders
  dup_orders <- inventory$order[duplicated(inventory$order)]
  if (length(dup_orders) > 0) {
    cat("⚠ WARNING: Duplicate orders found:\n")
    print(dup_orders)
  } else {
    cat("✓ No duplicate orders\n")
  }

  # Check parameters have distributions
  no_dist <- inventory[is.na(inventory$distribution), ]
  if (nrow(no_dist) > 0) {
    cat("⚠ WARNING: Parameters without distributions:\n")
    print(no_dist$parameter_name)
  } else {
    cat("✓ All parameters have distributions\n")
  }

  # Summary statistics
  cat("\n========== INVENTORY SUMMARY ==========\n")
  cat("Total parameters:", nrow(inventory), "\n")
  cat("Global parameters:", sum(inventory$scale == "global"), "\n")
  cat("Location-specific parameters:", sum(inventory$scale == "location"), "\n")

  # Category breakdown
  cat("\nParameters by category:\n")
  cat_summary <- table(inventory$category)
  for (cat in names(sort(cat_summary))) {
    cat("  ", cat, ":", cat_summary[cat], "\n")
  }

  # Scale breakdown
  cat("\nParameters by scale:\n")
  scale_summary <- table(inventory$scale)
  for (sc in names(sort(scale_summary))) {
    cat("  ", sc, ":", scale_summary[sc], "\n")
  }

  # Distribution breakdown
  cat("\nParameters by distribution:\n")
  dist_summary <- table(inventory$distribution)
  for (dist in names(sort(dist_summary))) {
    if (!is.na(dist)) {
      cat("  ", dist, ":", dist_summary[dist], "\n")
    }
  }

  cat("\n========================================\n")
}

# Run validation
validate_inventory(estimated_parameters)

# The inventory's scale must agree with where priors_default holds each prior.
# Derived parameters (no prior entry) are allowed to be inventory-only.
.derived_params <- c("decay_days_long", "zeta_2")
# Optional parameters with no priors_default prior (supplied by a custom priors object).
.optional_params <- c("iota_imp_j")
.inv_scale <- setNames(estimated_parameters$scale, estimated_parameters$parameter_name)
.bad_global <- setdiff(names(.inv_scale)[.inv_scale == "global"],
                       c(names(priors_default$parameters_global), .derived_params))
.bad_location <- setdiff(names(.inv_scale)[.inv_scale == "location"],
                         c(names(priors_default$parameters_location), .optional_params))
if (length(.bad_global) || length(.bad_location)) {
  stop("Inventory scale disagrees with priors_default: global-but-not-in-parameters_global = ",
       paste(.bad_global, collapse = ", "), "; location-but-not-in-parameters_location = ",
       paste(.bad_location, collapse = ", "))
}
# ... and each non-derived row's prior family must match the shipped prior.
.prior_family <- function(nm, sc) {
  if (sc == "global") return(priors_default$parameters_global[[nm]]$distribution)
  locs <- priors_default$parameters_location[[nm]]$location
  unique(vapply(locs, function(x) x$distribution, character(1)))
}
for (.i in seq_len(nrow(estimated_parameters))) {
  .nm <- estimated_parameters$parameter_name[.i]
  if (.nm %in% c(.derived_params, .optional_params)) next
  .fam <- .prior_family(.nm, estimated_parameters$scale[.i])
  if (length(.fam) != 1L || .fam != estimated_parameters$distribution[.i]) {
    stop(sprintf("Inventory distribution for %s is '%s' but priors_default has '%s'",
                 .nm, estimated_parameters$distribution[.i], paste(.fam, collapse = "/")))
  }
}

# =============================================================================
# 6. SORT BY ORDER COLUMN FOR CONSISTENCY
# =============================================================================

estimated_parameters <- estimated_parameters[order(estimated_parameters$order), ]

# Reset row names
rownames(estimated_parameters) <- NULL

# =============================================================================
# 7. ADD METADATA TO INVENTORY
# =============================================================================

attr(estimated_parameters, "creation_date") <- Sys.Date()
attr(estimated_parameters, "version") <- "1.3.0"
attr(estimated_parameters, "description") <- paste(
  "Comprehensive parameter inventory for MOSAIC cholera transmission model.",
  "Includes metadata, categorization, and distribution information for all model parameters."
)

# =============================================================================
# 8. SAVE AS PACKAGE DATA
# =============================================================================

# Save to package data
usethis::use_data(estimated_parameters, overwrite = TRUE)

# Also save as CSV for reference
csv_path <- file.path(PATHS$MODEL_INPUT, "estimated_parameters.csv")
write.csv(estimated_parameters, csv_path, row.names = FALSE)

cat("\n✓ Parameters inventory successfully created and saved!\n")
cat("  - Package data: data/estimated_parameters.rda\n")
cat("  - CSV backup: ", csv_path, "\n\n")

# =============================================================================
# 9. DEMONSTRATE USAGE EXAMPLES
# =============================================================================

cat("========== USAGE EXAMPLES ==========\n\n")

# Example 1: Get parameters by distribution
cat("Example 1 - Parameters by distribution (first 5):\n")
print(head(estimated_parameters[, c("parameter_name", "distribution")], 5))

# Example 2: Get parameters by category
cat("\nExample 2 - Transmission parameters:\n")
transmission <- estimated_parameters[estimated_parameters$category == "transmission", ]
print(transmission[, c("parameter_name", "display_name", "units")])

# Example 3: Parameters by scale
cat("\nExample 3 - Parameters by scale:\n")
scale_counts <- table(estimated_parameters$scale)
print(scale_counts)

# Example 4: Generate sampling flags from inventory
cat("\nExample 4 - Generate sampling flags:\n")
sampling_flags <- setNames(
  as.list(rep(TRUE, nrow(estimated_parameters))),
  paste0("sample_", estimated_parameters$parameter_name)
)
cat("Total sampling flags generated:", length(sampling_flags), "\n")
cat("All flags set to TRUE for stochastic parameters:", sum(unlist(sampling_flags)), "\n")

cat("\n========================================\n")
