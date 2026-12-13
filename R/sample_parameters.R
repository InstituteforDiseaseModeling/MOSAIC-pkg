#' Sample Parameters from Prior Distributions
#'
#' This function samples parameter values from prior distributions and creates a MOSAIC config file
#' with the sampled values. It supports all distribution types used in MOSAIC priors and provides
#' explicit control over which parameters to sample.
#'
#' @param PATHS Unused, and accepted so existing calls keep working: sampling reads no file, so no MOSAIC root directory is needed.
#' @param priors A priors list object. If NULL, will use MOSAIC::priors_default.
#' @param config A config template list. If NULL, will use MOSAIC::config_default.
#' @param seed Random seed for reproducible sampling (required).
#'
#' @param sample_args Named list of logical values controlling which parameters to sample.
#'   Each element should be named as \code{sample_[parameter]} with a logical value.
#'   Available options include:
#'   \itemize{
#'     \item sample_alpha_1: Population mixing within metapops (default FALSE; PINNED, see Details)
#'     \item sample_alpha_2: Degree of frequency driven transmission (default FALSE; pinned, weakly identified)
#'     \item sample_decay_days_short: Minimum V. cholerae survival (default TRUE)
#'     \item sample_decay_days_spread: Spread between min and max V. cholerae
#'       survival; decay_days_long is derived as short + spread (default TRUE)
#'     \item sample_decay_shape_1: First Beta shape for decay (default TRUE)
#'     \item sample_decay_shape_2: Second Beta shape for decay (default TRUE)
#'     \item sample_epsilon: Immunity (default TRUE)
#'     \item sample_gamma_1: Recovery rate (default TRUE)
#'     \item sample_gamma_2: Recovery rate (default TRUE)
#'     \item sample_iota: Incubation rate (default TRUE)
#'     \item sample_kappa: V. cholerae 50 percent infectious dose concentration
#'       (default FALSE; PINNED at \code{config_default$kappa} = 1e6 since v0.89.0)
#'     \item sample_mobility_gamma: Mobility distance decay parameter (default TRUE)
#'     \item sample_mobility_omega: Mobility population scaling parameter (default TRUE)
#'     \item sample_omega_1: Vaccine waning rate one dose (default TRUE)
#'     \item sample_omega_2: Vaccine waning rate two doses (default TRUE)
#'     \item sample_phi_1: Initial vaccine effectiveness one dose (default TRUE)
#'     \item sample_phi_2: Initial vaccine effectiveness two doses (default TRUE)
#'     \item sample_chi_endemic: PPV among suspected cases during endemic periods (default TRUE)
#'     \item sample_chi_epidemic: PPV among suspected cases during epidemic periods (default TRUE)
#'     \item sample_rho: Care-seeking rate (default TRUE)
#'     \item sample_rho_deaths: Surveillance capture rate of true cholera deaths
#'       (default FALSE; PINNED at \code{config_default$rho_deaths} = 0.42). The
#'       engine converts the reported CFR \code{mu_jt} to a per-onset fatality
#'       probability by dividing by \code{rho_deaths} and then thins true deaths
#'       by it, so the parameter cancels from reported deaths exactly and carries
#'       no likelihood information; it sets only the level of true deaths. The
#'       Beta(36.95, 51.02) prior is retained in \code{priors_default} as the
#'       literature record and for sensitivity runs; set TRUE to re-enable the draw.
#'     \item sample_sigma: Symptomatic fraction (default TRUE)
#'     \item sample_zeta_1: Symptomatic shedding rate (default TRUE)
#'     \item sample_zeta_ratio: Symptomatic-to-asymptomatic shedding ratio (default TRUE)
#'     \item sample_beta_j0_tot: Total transmission rate (default TRUE)
#'     \item sample_p_beta: Proportion of human-to-human transmission (default TRUE)
#'     \item sample_tau_i: Diffusion (default TRUE)
#'     \item sample_theta_j: WASH coverage (default TRUE)
#'     \item sample_a_1_j: Seasonality, cosine coefficient of the first
#'       harmonic (default TRUE). See Seasonal envelope below.
#'     \item sample_a_2_j: Seasonality, cosine coefficient of the second
#'       harmonic (default TRUE)
#'     \item sample_b_1_j: Seasonality, sine coefficient of the first
#'       harmonic (default TRUE)
#'     \item sample_b_2_j: Seasonality, sine coefficient of the second
#'       harmonic (default TRUE)
#'     \item sample_epidemic_threshold: Location-specific case-reporting PPV switch threshold (default TRUE)
#'     \item sample_delta_reporting_cases: Symptom-onset-to-case reporting delay in days (default TRUE)
#'     \item sample_psi_star_a: Suitability calibration shape/gain (default TRUE)
#'     \item sample_psi_star_b: Suitability calibration scale/offset (default TRUE)
#'     \item sample_psi_star_z: Suitability calibration smoothing (default TRUE)
#'     \item sample_psi_star_k: Suitability calibration time offset (default TRUE).
#'       The config's \code{psi_star_a/b/z/k} are applied to \code{psi_jt} by
#'       \code{calc_psi_star()} whenever any flag is TRUE or any value differs
#'       from the identity (a = 1, b = 0, z = 1, k = 0), so pinned values take
#'       effect too. \code{config} should carry the raw, uncalibrated
#'       \code{psi_jt}, as \code{config_default} and \code{get_location_config()}
#'       do. A returned config is marked with the attribute
#'       \code{psi_star_applied = TRUE} and carries the field
#'       \code{config$psi_star_applied = TRUE}, which survives JSON (e.g.
#'       \code{config_medoid.json}); passed back in as the template, its
#'       \code{psi_jt} is left as is when every psi_star flag is FALSE, and
#'       sampling stops with an error when any psi_star flag is TRUE, so the
#'       transform is never applied twice.
#'     \item sample_initial_conditions: Initial condition proportions (default TRUE).
#'       V1, V2, E, I and R are drawn from their per-location priors and S is
#'       the residual, so the \code{prop_S_initial} prior is not used.
#'     \item ic_moment_match: Derive E and I from the first week of reported
#'       cases that starts within the first 28 days of the window and the sampled
#'       reporting chain (sigma, rho, chi_endemic, iota, gamma_1, gamma_2), as the
#'       stocks in balance with that incidence; a location with no reported case
#'       in its first 28 days keeps its prior E and I. Only active when
#'       sample_initial_conditions is TRUE. (default FALSE)
#'   }
#'   If NULL, the defaults listed above are used: every parameter is sampled
#'   except \code{alpha_1}, \code{alpha_2}, \code{kappa} and \code{rho_deaths},
#'   which stay at their config values. These are the same defaults as
#'   \code{mosaic_control_defaults()$sampling}.
#'
#'   The reported case fatality ratio \code{mu_jt} is not sampled. It is a
#'   \[location x day\] matrix carried by the config, and calibration integrates
#'   its level and year-to-year deviations out of the deaths likelihood
#'   analytically (\code{\link{calc_log_likelihood_deaths_integrated}}). The
#'   flags \code{sample_CFR_target}, \code{sample_mu_j_baseline},
#'   \code{sample_mu_j_epidemic_factor} and \code{sample_delta_reporting_deaths}
#'   were removed with the parameters they controlled in v0.96.0; supplying one
#'   raises a warning and has no effect.
#' @param ... Additional individual sample_* arguments for backward compatibility.
#'   These override values in sample_args if both are provided. An unrecognised
#'   name raises a warning and has no effect.
#'
#' @param verbose Logical indicating whether to print progress messages. Default TRUE.
#' @param validate Logical indicating whether to run post-sampling validation. Default TRUE.
#'
#' @section Seasonal envelope:
#' The four seasonal coefficients set the human transmission rate
#' \code{beta_jt_human = beta_j0_hum * (1 + f(t))}, with
#' \code{f(t) = a_1 cos(2 pi t/p) + b_1 sin(2 pi t/p) + a_2 cos(4 pi t/p) +
#' b_2 sin(4 pi t/p)} and t the calendar day of the year. Each coefficient is
#' drawn independently from its per-location Normal prior and the draw is not
#' constrained. At the prior means the envelope \code{1 + f(t)} is at least 0.1
#' all year (\code{est_seasonal_dynamics()}), but a draw can take it below zero
#' for part of the year: with \code{priors_default} v19.0 this happens in about
#' a third of draws averaged over the 40 locations (0 to 72 percent by
#' location; Mozambique 22, Malawi 38), for 33 days of the year in the median
#' such draw (61 at the 90th percentile). The model specification accepts this
#' rather than narrowing the priors (\code{04-model-description.Rmd},
#' Seasonality). The engine clamps the human force of infection at zero on
#' those days, so the draw has no human-to-human transmission there while
#' environmental transmission continues, and the run's \code{beta_jt_human}
#' result channel is zero there. The clamp raises the year's mean human rate
#' above \code{beta_j0_hum} by 0.6 percent in the median such draw (3.4 percent
#' at the 90th percentile). Calibration neither favours nor avoids these
#' draws: in the v2026-11.30 national calibrations their share among the
#' ensemble members (26 percent averaged over 28 countries) equals their share
#' among all draws (26 percent).
#'
#' @return A MOSAIC config list with sampled parameter values.
#'
#' @importFrom jsonlite fromJSON
#' @importFrom stats rbeta rgamma rlnorm rnorm runif
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Sample all parameters (default)
#' config_sampled <- sample_parameters(seed = 123)
#'
#' # Sample only disease progression parameters using sample_args
#' config_sampled <- sample_parameters(
#'   seed = 123,
#'   sample_args = list(
#'     sample_mobility_omega = FALSE,
#'     sample_mobility_gamma = FALSE,
#'     sample_kappa = FALSE
#'   )
#' )
#'
#' # Backward compatibility: still works with individual arguments
#' config_sampled <- sample_parameters(
#'   seed = 123,
#'   sample_mobility_omega = FALSE,
#'   sample_mobility_gamma = FALSE,
#'   sample_kappa = FALSE
#' )
#' }
sample_parameters <- function(
  # Required and core arguments
  PATHS = NULL,
  priors = NULL,
  config = NULL,
  seed,

  # New unified sampling control
  sample_args = NULL,

  # Other options
  verbose = TRUE,
  validate = TRUE,

  # Individual sampling controls for backward compatibility
  ...
) {

  # ============================================================================
  # Process sampling arguments
  # ============================================================================

  # Canonical sampling flags and their defaults (shared with create_sampling_args())
  default_sample_args <- .mosaic_default_sample_args()

  # Start with defaults
  final_sample_args <- default_sample_args

  # Override with sample_args if provided
  removed_flags <- paste0("sample_", .MOSAIC_REMOVED_MORTALITY_PARAMS)
  if (!is.null(sample_args)) {
    for (name in names(sample_args)) {
      if (name %in% names(default_sample_args)) {
        final_sample_args[[name]] <- sample_args[[name]]
      } else if (name %in% removed_flags) {
        warning(name, " was removed in MOSAIC v0.96.0 together with the parameter it ",
                "controlled; it is ignored. The reported CFR mu_jt is integrated out of ",
                "the deaths likelihood rather than sampled.", call. = FALSE)
      } else {
        warning("Unknown sampling parameter: ", name)
      }
    }
  }

  # Override with individual arguments from ... for backward compatibility
  dots <- list(...)
  for (name in names(dots)) {
    if (name %in% names(default_sample_args)) {
      final_sample_args[[name]] <- dots[[name]]
    } else if (name %in% removed_flags) {
      warning(name, " was removed in MOSAIC v0.96.0 together with the parameter it ",
              "controlled; it is ignored.", call. = FALSE)
    } else {
      warning("Unknown sampling parameter: ", name)
    }
  }

  # Extract individual values for use in the function
  for (name in names(final_sample_args)) {
    assign(name, final_sample_args[[name]])
  }

  # Input validation
  if (missing(seed) || !is.numeric(seed) || length(seed) != 1) {
    stop("seed must be a single numeric value")
  }

  # Preserve RNG state
  old_seed <- if (exists(".Random.seed", envir = .GlobalEnv)) {
    get(".Random.seed", envir = .GlobalEnv)
  } else {
    NULL
  }
  on.exit({
    if (!is.null(old_seed)) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    }
  })

  # Set seed for reproducibility
  set.seed(seed)

  # Load required objects if not provided. Sampling reads no file, so PATHS is
  # never resolved: get_paths() would stop when no MOSAIC root is set.
  if (is.null(priors)) {
    if (verbose) cat("Loading MOSAIC::priors_default from package data...\n")
    priors <- MOSAIC::priors_default
  }

  if (is.null(config)) {
    if (verbose) cat("Loading MOSAIC::config_default from package data...\n")
    config <- MOSAIC::config_default
  }

  # Extract sampling flags from function arguments
  sampling_flags <- .extract_sampling_flags(environment())

  # Create a copy of config to modify
  config_sampled <- config

  # Get location information
  locations <- config$location_name
  n_locations <- length(locations)

  if (verbose) {
    cat("\n", paste(rep("=", 50), collapse = ""), "\n", sep = "")
    cat("Starting parameter sampling\n")
    cat("Random seed:", seed, "\n")
    cat("Number of locations:", n_locations, "\n")
    cat(paste(rep("=", 50), collapse = ""), "\n\n", sep = "")
  }

  # Sample global parameters
  config_sampled <- .sample_global_parameters_impl(
    config_sampled,
    priors$parameters_global,
    sampling_flags,
    verbose
  )


  # Derive decay_days_long from decay_days_short + decay_days_spread (v0.27.0).
  # Algebraically guarantees decay_days_short < decay_days_long as required by
  # make_simulation_config(), replacing the pre-v0.27 post-hoc swap that corrupted
  # the joint distribution whenever it triggered.
  if (!is.null(config_sampled$decay_days_short) &&
      !is.null(config_sampled$decay_days_spread)) {
    config_sampled$decay_days_long <-
      config_sampled$decay_days_short + config_sampled$decay_days_spread
  }

  # Sample location-specific parameters
  config_sampled <- .sample_location_parameters_impl(
    config_sampled,
    priors$parameters_location,
    locations,
    sampling_flags,
    verbose
  )

  # Sample and normalize initial conditions if requested
  if (sample_initial_conditions) {
    config_sampled <- .sample_initial_conditions_impl(
      config_sampled,
      priors$parameters_location,
      locations,
      ic_moment_match = ic_moment_match,
      verbose = verbose
    )
  }

  # Apply psi_star calibration to psi_jt matrix if psi_star parameters were sampled
  config_sampled <- .apply_psi_star_calibration(config_sampled, sampling_flags, verbose)

  # Update seed in config
  config_sampled$seed <- seed

  # Validate the sampled config (skip in worker hot loop for performance)
  if (validate) {
    is_valid <- validate_sampled_config(config_sampled, verbose)
    if (!is_valid) {
      warning("Sampled config failed validation checks. Please review the warnings above.")
    }
  }

  if (verbose) {
    cat("\n", paste(rep("=", 50), collapse = ""), "\n", sep = "")
    cat("Parameter sampling complete!\n")

    # Count sampled parameters
    n_global_sampled <- sum(unlist(sampling_flags[intersect(names(sampling_flags), names(priors$parameters_global))]))
    n_location_sampled <- sum(unlist(sampling_flags[intersect(names(sampling_flags), names(priors$parameters_location))])) * n_locations

    cat("Sampled", n_global_sampled, "global parameters\n")
    cat("Sampled", n_location_sampled, "location-specific parameter values\n")
    cat(paste(rep("=", 50), collapse = ""), "\n", sep = "")
  }

  # R-side metadata: the psi_star_applied attribute and field (the engine ignores both)
  return(config_sampled)
}

#' Default sampling flags for sample_parameters()
#'
#' The single definition of every \code{sample_*} flag that
#' \code{sample_parameters()} understands, with its default and the meaning of
#' the parameter it controls. \code{sample_parameters()},
#' \code{create_sampling_args()} and \code{mosaic_control_defaults()} all read it.
#' @noRd
.mosaic_default_sample_args <- function() {
  list(
    # === GLOBAL PARAMETERS ===
    # Transmission mixing exponents
    sample_alpha_1 = FALSE,            # Population mixing exponent. PINNED by default: per-location
    # alpha_1 is collinear with log(beta_j0_tot) in the endemic regime and with any
    # coupling multiplier at invasion, so 40 free draws buy nothing -- the 250k-draw
    # continental posterior moved it 0.057 prior SD, inside the 0.146 random-subset
    # null. Set TRUE only for a deliberate mixing-exponent experiment.
    sample_alpha_2 = FALSE,            # Frequency-dependence degree. PINNED by default (weakly identified; psi absorbs the signal)

    # Environmental decay (decay_days_long is derived = short + spread)
    sample_decay_days_short = TRUE,    # Short V. cholerae survival time in the environment (days)
    sample_decay_days_spread = TRUE,   # Long minus short survival time (days)
    sample_decay_shape_1 = TRUE,       # First Beta shape mapping suitability to survival time
    sample_decay_shape_2 = TRUE,       # Second Beta shape mapping suitability to survival time

    # Natural history
    sample_epsilon = TRUE,             # Waning rate of natural immunity (R -> S)
    sample_gamma_1 = TRUE,             # Recovery rate, symptomatic infections
    sample_gamma_2 = TRUE,             # Recovery rate, asymptomatic infections
    sample_iota = TRUE,                # Incubation rate (E -> I)
    sample_kappa = FALSE,              # Half-saturation (50%) infectious dose of V. cholerae. PINNED at
                                       # config_default$kappa = 1e6 since v0.89.0 (per-capita dose-response)
    sample_sigma = TRUE,               # Symptomatic fraction of infections
    sample_zeta_1 = TRUE,              # Shedding rate, symptomatic infections
    sample_zeta_ratio = TRUE,          # Symptomatic-to-asymptomatic shedding ratio

    # Mobility
    sample_mobility_gamma = TRUE,      # Gravity-model distance-decay exponent
    sample_mobility_omega = TRUE,      # Gravity-model population-scaling exponent

    # Vaccination
    sample_omega_1 = TRUE,             # Waning rate of one-dose vaccine immunity
    sample_omega_2 = TRUE,             # Waning rate of two-dose vaccine immunity
    sample_phi_1 = TRUE,               # Vaccine effectiveness, one dose
    sample_phi_2 = TRUE,               # Vaccine effectiveness, two doses

    # Observation process
    sample_chi_endemic = TRUE,         # PPV among suspected cases (endemic periods)
    sample_chi_epidemic = TRUE,        # PPV among suspected cases (epidemic periods)
    sample_rho = TRUE,                 # Care-seeking (reporting) probability of a symptomatic infection
    sample_rho_deaths = FALSE,         # Death capture probability. PINNED at config_default$rho_deaths =
                                       # 0.42 (cancels from reported deaths exactly; see roxygen)

    # === LOCATION-SPECIFIC PARAMETERS ===
    # Transmission
    sample_beta_j0_tot = TRUE,         # Total baseline transmission rate
    sample_p_beta = TRUE,              # Proportion of transmission that is human-to-human
    sample_tau_i = TRUE,               # Daily departure (travel) probability
    sample_theta_j = TRUE,             # WASH coverage

    # Seasonality: Fourier coefficients of the human transmission rate
    sample_a_1_j = TRUE,               # Cosine coefficient, first harmonic
    sample_a_2_j = TRUE,               # Cosine coefficient, second harmonic
    sample_b_1_j = TRUE,               # Sine coefficient, first harmonic
    sample_b_2_j = TRUE,               # Sine coefficient, second harmonic

    # Reporting
    sample_epidemic_threshold = TRUE,  # Symptomatic prevalence (Isym/N) switching the case PPV from endemic to epidemic
    sample_delta_reporting_cases = TRUE, # Symptom-onset-to-report delay (deaths are reported on the same lag)

    # psi_star calibration of environmental suitability (calc_psi_star())
    sample_psi_star_a = TRUE,          # Shape/gain
    sample_psi_star_b = TRUE,          # Scale/offset
    sample_psi_star_z = TRUE,          # Smoothing
    sample_psi_star_k = TRUE,          # Time offset

    # === INITIAL CONDITIONS ===
    sample_initial_conditions = TRUE,  # Initial compartment proportions (S, V1, V2, E, I, R)
    ic_moment_match = FALSE            # Derive E/I from the first case week (within 28 days) + reporting chain
  )
}

#' Extract sampling flags from function environment
#' @noRd
.extract_sampling_flags <- function(env) {
  # Get all objects from the environment
  all_vars <- ls(env)

  # Filter to only sample_* variables
  sample_vars <- grep("^sample_", all_vars, value = TRUE)

  # Exclude IC controls as they're handled separately
  sample_vars <- setdiff(sample_vars, c("sample_initial_conditions", "ic_moment_match"))

  # Create list with cleaned names
  flags <- lapply(sample_vars, function(var) {
    get(var, envir = env)
  })

  # Clean names (remove "sample_" prefix)
  names(flags) <- gsub("^sample_", "", sample_vars)

  return(flags)
}

# Removed unnecessary loading functions - objects are loaded directly in main function

#' Format value for verbose output
#' @noRd
.format_verbose_value <- function(value) {
  if (is.null(value)) return("NULL")
  if (length(value) == 1) {
    if (is.na(value)) return("NA")
    if (!is.numeric(value)) return(as.character(value))
    # Auto-format single numeric
    if (abs(value) >= 0.01 && abs(value) <= 10000) {
      return(format(round(value, 4), scientific = FALSE))
    }
    return(format(value, scientific = TRUE, digits = 3))
  }

  # Vector formatting
  n <- length(value)
  if (n <= 4) {
    formatted <- .format_numeric_vector(value)
    return(paste0("[", paste(formatted, collapse = ", "), "]"))
  }

  # Show first 3 and last for long vectors
  first <- .format_numeric_vector(value[1:3])
  last <- .format_numeric_vector(value[n])
  return(paste0("[", paste(first, collapse = ", "),
                ", ... (n=", n, "), ", last, "]"))
}

#' Helper to format numeric vectors consistently
#' @noRd
.format_numeric_vector <- function(vals) {
  sapply(vals, function(v) {
    if (is.na(v)) return("NA")
    if (!is.numeric(v)) return(as.character(v))
    if (abs(v) >= 0.01 && abs(v) <= 10000) {
      return(format(round(v, 4), scientific = FALSE))
    }
    format(v, scientific = TRUE, digits = 3)
  })
}

#' Parameters removed from the model in v0.96.0
#'
#' The pre-v0.96.0 mortality model's parameters. A priors object older than
#' priors_default v16.0 still carries priors for them; the sampler skips them
#' (with a one-time warning) instead of writing them into the config, where they
#' would mark it as a pre-v0.96.0 config.
#' @keywords internal
.MOSAIC_REMOVED_MORTALITY_PARAMS <- c("CFR_target", "mu_j_baseline", "mu_j_epidemic_factor",
                                      "mu_j_slope", "delta_reporting_deaths")

.skip_removed_param <- function(param_name) {
  if (!param_name %in% .MOSAIC_REMOVED_MORTALITY_PARAMS) return(FALSE)
  .mosaic_warn_once(paste0("removed_prior_", param_name), paste0(
    "The priors object carries a prior for `", param_name, "`, which was removed from the ",
    "model in MOSAIC v0.96.0; it is not sampled. Use priors_default v16.0 or later."))
  TRUE
}

#' Sample global parameters implementation
#' @noRd
.sample_global_parameters_impl <- function(config_sampled, global_params,
                                         sampling_flags, verbose) {

  if (verbose) cat("Processing global parameters...\n")

  for (param_name in names(global_params)) {

    if (.skip_removed_param(param_name)) next

    # Check if we should sample this parameter
    should_sample <- sampling_flags[[param_name]]

    # Default to TRUE if flag not found (for backward compatibility)
    if (is.null(should_sample)) should_sample <- TRUE

    if (should_sample) {
      sampled_value <- sample_from_prior(
        n = 1,
        prior = global_params[[param_name]],
        verbose = FALSE
      )

      # sample_from_prior() returns NA (without an error) for a 'failed' prior or
      # NA hyperparameters; fall back to the config value as the location sampler does
      if (length(sampled_value) != 1L || is.na(sampled_value)) {
        if (!(param_name %in% names(config_sampled)) || is.null(config_sampled[[param_name]])) {
          stop("Prior for global parameter '", param_name, "' returned NA and the config ",
               "has no value to fall back on. Please check priors configuration.",
               call. = FALSE)
        }
        .mosaic_warn_once(paste0("global_prior_na_", param_name), paste0(
          "Prior for global parameter '", param_name, "' returned NA (failed or NA ",
          "hyperparameters); keeping the config value ",
          .format_verbose_value(config_sampled[[param_name]]), "."))
        next
      }

      # delta_reporting_cases is in integer days; make_simulation_config() rejects non-integers
      if (identical(param_name, "delta_reporting_cases")) {
        sampled_value <- as.integer(round(sampled_value))
      }

      config_sampled[[param_name]] <- sampled_value

      if (verbose) {
        cat("  - Sampling:", param_name, "=",
            .format_verbose_value(sampled_value), "\n")
      }

    } else {
      if (verbose) {
        default_value <- config_sampled[[param_name]]
        cat("  - Keeping default:", param_name, "=",
            .format_verbose_value(default_value), "\n")
      }
      # Verify the parameter exists in config
      if (!(param_name %in% names(config_sampled))) {
        warning("Parameter '", param_name,
                "' not found in config template and not sampled")
      }
    }
  }

  return(config_sampled)
}

#' Sample location-specific parameters implementation
#' @noRd
.sample_location_parameters_impl <- function(config_sampled, location_params,
                                           locations, sampling_flags, verbose) {

  if (verbose) cat("\nProcessing location-specific parameters...\n")

  n_locations <- length(locations)

  # IC proportion params are controlled by sample_initial_conditions, not individual flags
  ic_prop_names <- c("prop_S_initial", "prop_E_initial", "prop_I_initial",
                     "prop_R_initial", "prop_V1_initial", "prop_V2_initial")

  for (param_name in names(location_params)) {

    if (.skip_removed_param(param_name)) next

    # Check if we should sample this parameter
    should_sample <- sampling_flags[[param_name]]

    # IC proportions are governed by the sample_initial_conditions flag
    if (param_name %in% ic_prop_names) {
      should_sample <- FALSE  # Never sample here -- handled by .sample_initial_conditions_impl
    }

    # Default to TRUE if flag not found (for backward compatibility)
    if (is.null(should_sample)) should_sample <- TRUE

    if (should_sample) {
      param_info <- location_params[[param_name]]

      # Initialize vector for this parameter - FIX for uninitialized variable bug
      sampled_values <- numeric(n_locations)

      # Track any sampling failures
      failed_locations <- character()

      # Sample for each location
      for (i in seq_along(locations)) {
        iso <- locations[i]

        # Get distribution info for this location
        if (!is.null(param_info$location[[iso]])) {

          # The location-specific prior already has the correct structure
          # with distribution and parameters slots
          dist_info <- param_info$location[[iso]]

          sampled_value <- tryCatch(
            sample_from_prior(n = 1, prior = dist_info, verbose = FALSE),
            error = function(e) {
              warning("Failed to sample ", param_name, " for location ", iso, ": ", e$message)
              NULL
            }
          )

          if (is.null(sampled_value)) {
            sampled_values[i] <- NA
            failed_locations <- c(failed_locations, iso)
          } else if (is.na(sampled_value)) {
            # Sampling returned NA (e.g. NA prior parameters): fall back to the config value,
            # warning once per parameter and location as the global sampler does
            if (param_name %in% names(config_sampled)) {
              default_value <- config_sampled[[param_name]][i]
              .mosaic_warn_once(paste0("location_prior_na_", param_name, "_", iso), paste0(
                "Prior for location parameter '", param_name, "' in ", iso, " returned NA ",
                "(failed or NA hyperparameters); keeping the config value ",
                .format_verbose_value(default_value), "."))
              sampled_values[i] <- default_value
            } else {
              warning("Cannot fall back to default for ", param_name, " in ", iso)
              sampled_values[i] <- NA
              failed_locations <- c(failed_locations, iso)
            }
          } else {
            sampled_values[i] <- sampled_value
          }

        } else {
          warning("No prior found for ", param_name, " in location ", iso)
          sampled_values[i] <- NA
          failed_locations <- c(failed_locations, iso)
        }
      }

      # Check for sampling failures
      if (length(failed_locations) > 0) {
        stop("Failed to sample parameter '", param_name,
             "' for locations: ", paste(failed_locations, collapse = ", "),
             "\nPlease check priors configuration.")
      }

      config_sampled[[param_name]] <- sampled_values

      if (verbose) {
        cat("  - Sampling:", param_name, "=",
            .format_verbose_value(sampled_values), "\n")
      }

    } else {
      if (verbose) {
        default_values <- config_sampled[[param_name]]
        cat("  - Keeping defaults:", param_name, "=",
            .format_verbose_value(default_values), "\n")
      }

      if (!(param_name %in% names(config_sampled))) {
        warning("Parameter '", param_name,
                "' not found in config template and not sampled")
      }
    }
  }

  # Derive beta_j0_hum and beta_j0_env from beta_j0_tot and p_beta if sampled
  if ("beta_j0_tot" %in% names(config_sampled) && "p_beta" %in% names(config_sampled)) {

    if (verbose) cat("\n  Deriving transmission components from beta_j0_tot and p_beta...\n")

    # Initialize vectors if they don't exist
    if (is.null(config_sampled$beta_j0_hum)) {
      config_sampled$beta_j0_hum <- numeric(n_locations)
    }
    if (is.null(config_sampled$beta_j0_env)) {
      config_sampled$beta_j0_env <- numeric(n_locations)
    }

    # Derive transmission components for each location
    for (i in seq_along(locations)) {
      config_sampled$beta_j0_hum[i] <- config_sampled$p_beta[i] * config_sampled$beta_j0_tot[i]
      config_sampled$beta_j0_env[i] <- (1 - config_sampled$p_beta[i]) * config_sampled$beta_j0_tot[i]
    }

    if (verbose) {
      cat("  - Derived beta_j0_hum =", .format_verbose_value(config_sampled$beta_j0_hum), "\n")
      cat("  - Derived beta_j0_env =", .format_verbose_value(config_sampled$beta_j0_env), "\n")
    }
  }


  # Derive zeta_2 from zeta_1 and zeta_ratio (zeta_2 = zeta_1 / zeta_ratio).
  # zeta_2 > 0 always holds (ratio of two positive draws). zeta_2 <= zeta_1
  # holds because the zeta_ratio prior is a lognormal truncated below at 1
  # (parameters$lower = 1, drawn by sample_from_prior(); see
  # est_zeta_ratio_prior()). A priors object whose zeta_ratio entry has no
  # `lower` (priors_default before the rebuild that adds it, or a custom
  # prior) still puts Phi(-meanlog/sdlog) of its mass below 1 -- about 16%
  # for the direct channel (meanlog 4.31, sdlog 4.39) -- and nothing here
  # re-imposes the ordering.
  if ("zeta_1" %in% names(config_sampled) && "zeta_ratio" %in% names(config_sampled)) {

    if (verbose) cat("\n  Deriving zeta_2 from zeta_1 and zeta_ratio...\n")

    config_sampled$zeta_2 <- config_sampled$zeta_1 / config_sampled$zeta_ratio

    if (verbose) {
      cat("  - Derived zeta_2 =", .format_verbose_value(config_sampled$zeta_2), "\n")
    }
  }

  return(config_sampled)
}

#' Sample Initial Conditions Implementation
#'
#' Sample initial condition proportions and convert to counts with normalization
#' @noRd
.sample_initial_conditions_impl <- function(config_sampled, location_params,
                                          locations, ic_moment_match = FALSE,
                                          verbose = FALSE) {
  if (verbose) cat("\nProcessing initial conditions...\n")

  # Sample proportions for each compartment
  sampled_props <- .sample_ic_proportions(location_params, locations, verbose)

  # Moment-match: override E and I proportions using the first week of reported
  # cases (within the first 28 days) and the already-sampled reporting chain

  if (isTRUE(ic_moment_match)) {
    sampled_props <- .moment_match_E_I(config_sampled, sampled_props, locations, verbose)
  }

  # Update prop_*_initial fields to match the final normalized proportions
  ic_compartments_all <- colnames(sampled_props)
  for (comp in ic_compartments_all) {
    prop_field <- paste0("prop_", comp, "_initial")
    if (prop_field %in% names(config_sampled)) {
      config_sampled[[prop_field]] <- sampled_props[, comp]
    }
  }

  # Normalize and convert to counts
  config_sampled <- .props_to_counts(config_sampled, sampled_props, locations, verbose)

  return(config_sampled)
}

#' Sample initial condition proportions
#' @noRd
.sample_ic_proportions <- function(location_params, locations, verbose) {
     n_locations <- length(locations)

     # Define IC compartments - NOTE: S is calculated/adjusted, not sampled
     ic_compartments_all    <- c("S", "V1", "V2", "E", "I", "R")
     ic_compartments_sample <- c("V1", "V2", "E", "I", "R")  # Only sample these
     ic_param_names_sample  <- paste0("prop_", ic_compartments_sample, "_initial")

     # Initialize matrix to store sampled proportions
     sampled_props <- matrix(NA_real_, nrow = n_locations, ncol = length(ic_compartments_all))
     colnames(sampled_props) <- ic_compartments_all
     rownames(sampled_props) <- locations

     # Sample proportions for V1, V2, E, I, R only (NOT S)
     for (i in seq_along(ic_compartments_sample)) {

          comp <- ic_compartments_sample[i]
          param_name <- ic_param_names_sample[i]

          # Track values for verbose output
          sampled_values <- numeric(n_locations)

          param_info <- location_params[[param_name]]

          if (is.null(param_info)) {

               stop("Cannot find parameter info for: ", comp)

          } else {

               # Sample for each location
               for (j in seq_along(locations)) {

                    iso <- locations[j]

                    # Get distribution info for this location
                    if (!is.null(param_info$location[[iso]])) {

                         # The location-specific prior already has the correct structure
                         # with distribution and parameters slots
                         dist_info <- param_info$location[[iso]]

                         sampled_value <- tryCatch({
                              sample_from_prior(
                                   n = 1,
                                   prior = dist_info,
                                   verbose = FALSE
                              )
                         }, error = function(e) {
                              warning("Failed to sample ", param_name, " for location ", iso,
                                      ": ", e$message)
                              NA
                         })

                         # guard against negative draw due to a custom prior mistake
                         if (is.finite(sampled_value) && sampled_value < 0) sampled_value <- 0

                         sampled_props[j, comp] <- sampled_value
                         sampled_values[j]      <- sampled_value

                    } else {

                         stop("Cannot find parameter info for: ", locations[j])

                    }
               }
          }

          if (verbose) {
               cat("  - Sampling:", param_name, "=",
                   .format_verbose_value(sampled_values), "\n")
          }
     }

     # ---------------------------------------------------------------------------
     # Simple constraint:
     # If total = S + V1 + V2 + E + I + R >= 1, set S = 0 and normalize the rest
     # Otherwise set S = 1 - (V1 + V2 + E + I + R)
     # This guarantees nonnegativity and sum-to-one.
     # ---------------------------------------------------------------------------

     if (verbose) cat("  - Enforcing IC constraint (S=0 when total >= 1; else S residual)...\n")

     for (j in seq_along(locations)) {

          # Sum of sampled non-S compartments
          other_sum <- sum(sampled_props[j, ic_compartments_sample])

          if (!is.finite(other_sum)) {
               stop("Non-finite initial condition proportion(s) at location ", locations[j])
          }

          if (other_sum >= 1) {
               # Overfull case: set S=0, normalize the others to sum to 1
               sampled_props[j, "S"] <- 0
               if (other_sum == 0) {
                    # Degenerate (all zeros) -- put all mass in S (rare, but safe-guard)
                    sampled_props[j, ic_compartments_sample] <- 0
                    sampled_props[j, "S"] <- 1
               } else {
                    sampled_props[j, ic_compartments_sample] <-
                         sampled_props[j, ic_compartments_sample] / other_sum
               }
          } else {
               # Feasible: use residual for S
               sampled_props[j, "S"] <- 1 - other_sum
          }

          # Final numerical sanity
          total_sum <- sum(sampled_props[j, ])
          if (!is.finite(total_sum) || abs(total_sum - 1) > 1e-12) {
               stop("CRITICAL: Normalization failed for location ", locations[j],
                    ". Sum after constraint = ", total_sum)
          }

          # Nonnegativity guard (tiny negatives from floating point)
          sampled_props[j, ] <- pmax(sampled_props[j, ], 0)

          # (Optional) tiny re-normalization after pmax
          s <- sum(sampled_props[j, ])
          if (abs(s - 1) > 1e-12) {
               sampled_props[j, ] <- sampled_props[j, ] / s
          }
     }

     # Verbose preview (first few locations)
     if (verbose) {
          cat("  \u2713 Initial conditions sampled and constrained\n")

          cat("\n  Summary of initial conditions (first up to 3 locations):\n")
          for (j in 1:min(3, n_locations)) {
               cat(sprintf("    %s: S=%.6f, V1=%.6f, V2=%.6f, E=%.8f, I=%.8f, R=%.6f (sum=%.12f)\n",
                           locations[j],
                           sampled_props[j, "S"],  sampled_props[j, "V1"], sampled_props[j, "V2"],
                           sampled_props[j, "E"],  sampled_props[j, "I"],  sampled_props[j, "R"],
                           sum(sampled_props[j, ])))
          }
          if (n_locations > 3) {
               cat("    ... (", n_locations - 3, " more locations)\n", sep = "")
          }
     }

     return(sampled_props)
}


#' Moment-match E and I initial proportions
#'
#' Derives E and I proportions from the first week of reported cases that starts
#' within the first 28 days of the window and the already-sampled reporting chain
#' (sigma, rho, chi_endemic, iota, gamma_1, gamma_2), then re-normalises all
#' compartments to sum to 1. E and I are the engine's stocks in balance with that
#' incidence (I is the total, which the engine splits by sigma). A location with
#' no reported case in its first 28 days keeps its prior E and I.
#'
#' @param config_sampled Config list with already-sampled parameters and reported_cases.
#' @param sampled_props Matrix of IC proportions (rows = locations, cols = S/V1/V2/E/I/R).
#' @param locations Character vector of location names (ISO codes).
#' @param verbose Logical for progress messages.
#' @return Updated sampled_props matrix with moment-matched E and I.
#' @noRd
.moment_match_E_I <- function(config_sampled, sampled_props, locations, verbose) {

  # Extract reporting chain parameters (already sampled)
  sigma       <- config_sampled$sigma        # symptomatic fraction
  rho         <- config_sampled$rho          # care-seeking rate
  chi_endemic <- config_sampled$chi_endemic  # PPV among suspected cases
  iota        <- config_sampled$iota         # incubation rate (E -> I)
  gamma_1     <- config_sampled$gamma_1      # symptomatic recovery rate (Isym -> R)
  gamma_2     <- config_sampled$gamma_2      # asymptomatic recovery rate (Iasym -> R)

  # reported_cases is a matrix (n_locations x T). Compute the first-week
  # window per location -- prior versions of this function unlist()ed the
  # full matrix and used a single scalar obs_week1 for every country, which
  # made the moment match location-invariant.
  obs_mat <- config_sampled$reported_cases
  if (is.null(obs_mat)) {
    if (verbose) cat("  - ic_moment_match: no reported_cases in config, using prior ICs\n")
    return(sampled_props)
  }
  # Reshape vectors as a single-location row matrix (1 x T). The function
  # indexes obs_mat[j, ] expecting each row to be a time series; the naive
  # as.matrix(vec) returns a T x 1 column matrix and silently breaks the
  # per-location lookup for single-location callers (e.g. unit tests).
  if (!is.matrix(obs_mat)) obs_mat <- matrix(obs_mat, nrow = 1)

  # Guard: reporting chain product must be positive and non-trivial
  reporting_product <- sigma * rho  # guard only: ensures sigma > 0 and rho > 0
  if (!is.finite(reporting_product) || reporting_product < 1e-10) {
    if (verbose) cat("  - ic_moment_match: sigma*rho near zero, using prior ICs\n")
    return(sampled_props)
  }

  # Guard: need positive gamma_1, gamma_2, sigma, iota for the flow-balance stocks.
  # isTRUE() coerces NA/NULL/non-logical to FALSE so the if() never sees NA
  # (e.g. when a config omits gamma_1 or gamma_2 entirely).
  if (!isTRUE(is.finite(gamma_1) && gamma_1 > 0) ||
      !isTRUE(is.finite(gamma_2) && gamma_2 > 0) ||
      !isTRUE(is.finite(iota)    && iota    > 0) ||
      !isTRUE(is.finite(sigma)   && sigma   > 0)) {
    if (verbose) cat("  - ic_moment_match: gamma_1/gamma_2/sigma/iota non-positive, using prior ICs\n")
    return(sampled_props)
  }

  # Invert the engine's reporting draw, reported = Binom(new_symptomatic, rho) /
  # chi_endemic, to recover the daily onsets, then map them to the E and I stocks
  # in balance with that incidence below.
  N_j <- config_sampled$N_j_initial
  n_locations <- length(locations)

  # Only a case reported within the first 28 days anchors the match: the length of
  # the est_initial_E_I() window (14 days before t0 and 14 from it) on which the
  # shipped E/I priors are estimated. A location whose first case comes later is
  # quiet at t0 and keeps its prior E/I; matching it to an outbreak months or years
  # into the window would start that outbreak at t0.
  max_lead_days <- 28L

  for (j in seq_along(locations)) {

    # Per-location first-week-of-positives window, starting within the lead days
    obs_row <- as.numeric(obs_mat[j, ])
    lead <- obs_row[seq_len(min(max_lead_days, length(obs_row)))]
    positive_idx_j <- which(!is.na(lead) & lead > 0)
    if (length(positive_idx_j) == 0) {
      if (verbose) cat(sprintf("  - ic_moment_match [%s]: no positive obs in the first %d days, using prior IC\n",
                               locations[j], max_lead_days))
      next
    }
    first_pos_j  <- positive_idx_j[1]
    window_end_j <- min(first_pos_j + 6, length(obs_row))
    obs_week1_j  <- mean(obs_row[first_pos_j:window_end_j], na.rm = TRUE)
    if (!is.finite(obs_week1_j) || obs_week1_j <= 0) {
      if (verbose) cat(sprintf("  - ic_moment_match [%s]: no valid early obs, using prior IC\n",
                               locations[j]))
      next
    }

    # The engine reports INCIDENT symptomatic onsets, not the Isym stock:
    # reported = Binom(new_symptomatic, rho) / chi_endemic. Invert for the daily
    # symptomatic onsets, and divide by sigma for all onsets (both arms).
    new_symptomatic <- obs_week1_j * chi_endemic / rho
    onsets <- new_symptomatic / sigma

    # Flow-balance stocks of the engine's daily chain, whose per-tick
    # probabilities are -expm1(-rate) (sim_params()). E progresses with
    # probability -expm1(-iota) a day, so onsets = E * -expm1(-iota). Each
    # infectious arm recovers with probability -expm1(-gamma) a day, drawn on the
    # stock at the start of the tick, before that tick's onsets join it
    # (sim_phase_infectious()), so each arm's stock in balance is its onsets /
    # -expm1(-gamma).
    # I is the TOTAL infectious stock: the engine splits I_j_initial by sigma.
    E_count <- onsets / -expm1(-iota)
    I_count <- onsets * (sigma / -expm1(-gamma_1) + (1 - sigma) / -expm1(-gamma_2))
    obs_week1 <- obs_week1_j  # for the verbose message below

    # Convert to proportions of population
    prop_I <- I_count / N_j[j]
    prop_E <- E_count / N_j[j]

    # Cap: E + I cannot exceed 10% of population (biological plausibility)
    max_EI <- 0.10
    if ((prop_E + prop_I) > max_EI) {
      scale_factor <- max_EI / (prop_E + prop_I)
      prop_E <- prop_E * scale_factor
      prop_I <- prop_I * scale_factor
    }

    # Floor: ensure at least 1 person in E and I
    prop_E <- max(prop_E, 1 / N_j[j])
    prop_I <- max(prop_I, 1 / N_j[j])

    # Set moment-matched E and I
    sampled_props[j, "E"] <- prop_E
    sampled_props[j, "I"] <- prop_I

    # Re-normalise: adjust S to absorb the change
    other_sum <- sum(sampled_props[j, c("V1", "V2", "E", "I", "R")])

    if (other_sum >= 1) {
      sampled_props[j, "S"] <- 0
      sampled_props[j, c("V1", "V2", "E", "I", "R")] <-
        sampled_props[j, c("V1", "V2", "E", "I", "R")] / other_sum
    } else {
      sampled_props[j, "S"] <- 1 - other_sum
    }

    # Numerical sanity
    sampled_props[j, ] <- pmax(sampled_props[j, ], 0)
    s <- sum(sampled_props[j, ])
    if (abs(s - 1) > 1e-12) {
      sampled_props[j, ] <- sampled_props[j, ] / s
    }

    if (verbose) {
      cat(sprintf("  - ic_moment_match [%s]: obs_wk1=%.1f, I=%.0f, E=%.0f (sigma=%.4f, rho=%.4f, chi=%.4f)\n",
                  locations[j], obs_week1, I_count, E_count, sigma, rho, chi_endemic))
    }
  }

  return(sampled_props)
}


#' Convert proportions to counts
#' @noRd
.props_to_counts <- function(config_sampled, sampled_props, locations, verbose) {
  if (verbose) cat("  - Converting to counts...\n")

  N_j <- config_sampled$N_j_initial
  n_locations <- length(locations)
  ic_compartments_all <- colnames(sampled_props)

  # Hamilton (largest-remainder) apportionment per location:
  #   1. floor(props * N) for each compartment.
  #   2. Distribute the residual deficit (N - sum of floors) to compartments
  #      with the largest fractional parts, one unit at a time.
  # Guarantees sum(counts) == N exactly and all counts >= 0, replacing the
  # earlier per-compartment round() + residual-on-S fallback which could
  # leave a compartment negative or sums off by 1 when S was already the
  # largest compartment or when the recipient compartment was tiny.
  counts_mat <- matrix(0L,
                       nrow = n_locations,
                       ncol = length(ic_compartments_all),
                       dimnames = list(NULL, ic_compartments_all))
  for (j in seq_len(n_locations)) {
    target  <- sampled_props[j, ] * N_j[j]
    base    <- floor(target)
    rem     <- target - base
    deficit <- as.integer(N_j[j] - sum(base))
    if (deficit > 0) {
      ord <- order(rem, decreasing = TRUE)
      base[ord[seq_len(deficit)]] <- base[ord[seq_len(deficit)]] + 1
    } else if (deficit < 0) {
      # Only reachable when sampled_props[j, ] sums to > 1 due to numerical
      # drift; shrink compartments with smallest remainders first.
      ord <- order(rem, decreasing = FALSE)
      take <- min(-deficit, length(ord))
      base[ord[seq_len(take)]] <- base[ord[seq_len(take)]] - 1
    }
    counts_mat[j, ] <- as.integer(base)
  }

  for (comp in ic_compartments_all) {
    # unname() strips the column-name attribute that R attaches when
    # subsetting a 1-row matrix (counts_mat[, "S"] returns c(S = ...) for
    # single-location configs). Keeping the name silently propagates through
    # downstream sum() calls and makes name-sensitive tests fail.
    config_sampled[[paste0(comp, "_j_initial")]] <- unname(counts_mat[, comp])
  }

  # Hard assertions: every cell non-negative and each row sums to its N_j.
  stopifnot(all(counts_mat >= 0L))
  stopifnot(all(rowSums(counts_mat) == N_j))

  if (verbose) {
    cat("  \u2713 Initial conditions sampled and normalized\n")

    # Show detailed summary with full precision proportions and integer counts
    cat("\n  Summary of initial conditions:\n")
    cat("\n  Full precision proportions (after normalization):\n")
    for (j in 1:min(3, n_locations)) {
      cat(sprintf("    %s: S=%.15f, V1=%.15f, V2=%.15f, E=%.15f, I=%.15f, R=%.15f (sum=%.15f)\n",
                  locations[j],
                  sampled_props[j, "S"], sampled_props[j, "V1"], sampled_props[j, "V2"],
                  sampled_props[j, "E"], sampled_props[j, "I"], sampled_props[j, "R"],
                  sum(sampled_props[j, ])))
    }

    cat("\n  Integer counts (after rounding and adjustment):\n")
    for (j in 1:min(3, n_locations)) {
      cat(sprintf("    %s (N=%d): S=%d, V1=%d, V2=%d, E=%d, I=%d, R=%d (sum=%d)\n",
                  locations[j], N_j[j],
                  config_sampled$S_j_initial[j], config_sampled$V1_j_initial[j],
                  config_sampled$V2_j_initial[j], config_sampled$E_j_initial[j],
                  config_sampled$I_j_initial[j], config_sampled$R_j_initial[j],
                  sum(config_sampled$S_j_initial[j], config_sampled$V1_j_initial[j],
                      config_sampled$V2_j_initial[j], config_sampled$E_j_initial[j],
                      config_sampled$I_j_initial[j], config_sampled$R_j_initial[j])))
    }

    cat("\n  Rounded proportions (for readability):\n")
    for (j in 1:min(3, n_locations)) {
      cat("    ", locations[j], ": S=", round(sampled_props[j, "S"], 3),
          ", V1=", round(sampled_props[j, "V1"], 3),
          ", V2=", round(sampled_props[j, "V2"], 3),
          ", E=", round(sampled_props[j, "E"], 5),
          ", I=", round(sampled_props[j, "I"], 5),
          ", R=", round(sampled_props[j, "R"], 3), "\n", sep = "")
    }

    if (n_locations > 3) {
      cat("    ... (", n_locations - 3, " more locations)\n", sep = "")
    }
  }

  return(config_sampled)
}

#' Validate Sampled Config
#'
#' Helper function to validate that all required parameters are present in the sampled config
#' and have valid values.
#'
#' @param config_sampled The sampled config to validate
#' @param verbose Logical indicating whether to print validation messages
#'
#' @return Logical indicating whether the config is valid
#'
#' @export
validate_sampled_config <- function(config_sampled, verbose = TRUE) {

  # Define validation schema
  schema <- list(
    global = list(
      params = c("phi_1", "phi_2", "omega_1", "omega_2", "iota",
                "gamma_1", "gamma_2", "epsilon", "chi_endemic", "chi_epidemic",
                "rho", "rho_deaths", "sigma", "mobility_omega", "mobility_gamma",
                "zeta_1", "zeta_ratio", "zeta_2", "kappa", "alpha_2",
                "decay_days_short", "decay_days_spread", "decay_days_long",
                "decay_shape_1", "decay_shape_2",
                "delta_reporting_cases"),
      type = "scalar"
    ),
    location = list(
      params = c("beta_j0_env", "beta_j0_hum", "tau_i", "theta_j",
                "a_1_j", "a_2_j", "b_1_j", "b_2_j",
                "epidemic_threshold"),
      type = "vector"
    ),
    # alpha_1 is dual-mode (priors_default v15.16 / config_default v4.7): it has
    # a per-location prior (length-nL vector when sampled; pinned by default) but
    # a scalar alpha_1 remains engine-valid (broadcast across patches) for
    # national/legacy configs.
    # Validated as scalar OR length-nL so both forms pass. alpha_2 stays a strict
    # global scalar above.
    dual = list(
      params = c("alpha_1"),
      type = "scalar_or_vector"
    ),
    bounds = list(
      beta_j0_tot = c(0, Inf, FALSE),  # min, max, inclusive_min
      p_beta = c(0, 1, TRUE),
      beta_j0_hum = c(0, Inf, FALSE),
      beta_j0_env = c(0, Inf, FALSE)
    )
  )

  valid <- TRUE
  n_locations <- length(config_sampled$location_name)

  # Validate using schema
  for (param in schema$global$params) {
    issue <- .validate_parameter(config_sampled, param, "scalar", n_locations)
    if (!is.null(issue)) {
      if (verbose) cat("  \u26A0", issue, "\n")
      valid <- FALSE
    }
  }

  for (param in schema$location$params) {
    issue <- .validate_parameter(config_sampled, param, "vector", n_locations)
    if (!is.null(issue)) {
      if (verbose) cat("  \u26A0", issue, "\n")
      valid <- FALSE
    }
  }

  for (param in schema$dual$params) {
    issue <- .validate_parameter(config_sampled, param, "scalar_or_vector", n_locations)
    if (!is.null(issue)) {
      if (verbose) cat("  \u26A0", issue, "\n")
      valid <- FALSE
    }
  }

  # Check bounds for special parameters
  for (param in names(schema$bounds)) {
    if (param %in% names(config_sampled)) {
      bounds <- schema$bounds[[param]]
      vals <- config_sampled[[param]]
      if (bounds[3]) {  # inclusive min
        if (any(vals < bounds[1] | vals > bounds[2], na.rm = TRUE)) {
          if (verbose) cat("  \u26A0", param, "contains values outside [",
                          bounds[1], ",", bounds[2], "]\n")
          valid <- FALSE
        }
      } else {  # exclusive min
        if (any(vals <= bounds[1] | vals > bounds[2], na.rm = TRUE)) {
          if (verbose) cat("  \u26A0", param, "contains non-positive values\n")
          valid <- FALSE
        }
      }
    }
  }

  if (verbose) {
    cat(ifelse(valid, "  \u2713 Config validation passed!\n",
               "  \u2717 Config validation failed - see warnings above\n"))
  }

  return(valid)
}

#' Helper to validate a single parameter
#' @noRd
.validate_parameter <- function(config, param, type, n_locations) {
  if (!(param %in% names(config))) {
    return(paste("Missing", ifelse(type == "scalar", "global", "location"),
                 "parameter:", param))
  }

  val <- config[[param]]

  if (type == "scalar") {
    if (is.na(val) || is.null(val) || is.infinite(val)) {
      return(paste("Invalid value for", param, "=", val))
    }
  } else if (type == "scalar_or_vector") {
    # Dual-mode parameter (e.g. alpha_1): accept either a scalar (broadcast) or
    # a length-nL vector (per-location). Reject any other length.
    if (is.null(val)) {
      return(paste("Missing value for", param))
    }
    if (!(length(val) == 1L || length(val) == n_locations)) {
      return(paste("Wrong length for", param,
                  "(expected scalar or", n_locations, "got", length(val), ")"))
    }
    if (any(is.na(val) | is.infinite(val))) {
      return(paste("Invalid values in", param))
    }
  } else {  # vector
    if (length(val) != n_locations) {
      return(paste("Wrong length for", param,
                  "(expected", n_locations, "got", length(val), ")"))
    }
    if (any(is.na(val) | is.infinite(val))) {
      return(paste("Invalid values in", param))
    }
  }

  return(NULL)  # No issues
}

#' Whether a config's psi_jt already carries a psi_star calibration
#'
#' True when either the in-memory attribute or the JSON-surviving field
#' \code{psi_star_applied} is set.
#' @noRd
.psi_star_already_applied <- function(config) {
  isTRUE(attr(config, "psi_star_applied", exact = TRUE)) ||
    isTRUE(as.logical(unlist(config[["psi_star_applied"]]))[1])
}

#' Apply psi_star calibration to psi_jt matrix
#'
#' @description
#' Applies location-specific psi_star calibration parameters to transform the
#' environmental suitability matrix (psi_jt) using the calc_psi_star() function.
#' Each location gets its own calibration from the config's psi_star_a,
#' psi_star_b, psi_star_z and psi_star_k, whether they were drawn or pinned.
#'
#' @param config_sampled The configuration object with sampled parameters
#' @param sampling_flags Named list of sampling flags to determine which parameters were sampled
#' @param verbose Logical for verbose output (default FALSE)
#'
#' @return Updated config_sampled object with calibrated psi_jt matrix
#'
#' @details
#' The calibration is applied when any psi_star flag is TRUE or any config
#' psi_star value differs from the identity transform (a = 1, b = 0, z = 1,
#' k = 0). Only when every psi_star parameter is pinned at the identity is
#' psi_jt returned untouched (calc_psi_star() clips psi away from 0 and 1, so
#' an identity call is not bit-identical to skipping). This makes a pinned
#' value such as config_default's psi_star_b = 1 mean the same thing whatever
#' the sibling flags are.
#'
#' A calibrated config is marked with \code{attr(, "psi_star_applied") = TRUE}
#' and with the field \code{psi_star_applied = TRUE}; the field survives a JSON
#' round trip (the attribute does not), and either one counts as the mark.
#' A template that already carries the mark is returned untouched when no
#' psi_star flag is TRUE (its psi_star values were not redrawn, so its psi_jt
#' already reflects them) and is rejected when any flag is TRUE, because the
#' raw psi_jt needed to apply the new draw is no longer available.
#'
#' @noRd
.apply_psi_star_calibration <- function(config_sampled, sampling_flags, verbose = FALSE) {

  # ============================================================================
  # Check if calibration should be applied
  # ============================================================================

  psi_star_params <- c("psi_star_a", "psi_star_b", "psi_star_z", "psi_star_k")

  psi_star_enabled <- any(vapply(psi_star_params,
                                 function(p) isTRUE(sampling_flags[[p]]),
                                 logical(1)))

  if (.psi_star_already_applied(config_sampled)) {
    if (psi_star_enabled) {
      stop("config$psi_jt already carries a psi_star calibration (the template is a ",
           "config returned by sample_parameters()), so drawing new psi_star values ",
           "would apply calc_psi_star() twice. Pass the raw base config, e.g. ",
           "config_default or get_location_config(), or set every sample_psi_star_* ",
           "flag to FALSE.", call. = FALSE)
    }
    if (verbose) cat("  \u2139 psi_jt already calibrated by its own psi_star values, skipping\n")
    return(config_sampled)
  }

  if (!psi_star_enabled && !.psi_star_is_non_identity(config_sampled)) {
    if (verbose) cat("  \u2139 psi_star pinned at the identity transform, skipping calibration\n")
    return(config_sampled)
  }

  # Check if psi_jt matrix exists
  if (!"psi_jt" %in% names(config_sampled)) {
    if (verbose) cat("  \u26A0 psi_jt matrix not found in config, skipping psi_star calibration\n")
    return(config_sampled)
  }

  # Check if location names exist
  if (!"location_name" %in% names(config_sampled)) {
    warning("location_name not found in config, cannot apply psi_star calibration")
    return(config_sampled)
  }

  if (verbose) cat("\n\U0001F3AF Applying psi_star calibration to psi_jt matrix...\n")

  # ============================================================================
  # Setup calibration data
  # ============================================================================

  psi_original <- config_sampled$psi_jt
  locations <- config_sampled$location_name
  n_locations <- length(locations)
  n_days <- ncol(psi_original)

  if (verbose) {
    cat("  Matrix dimensions:", n_locations, "locations \u00D7", n_days, "days\n")
  }

  # Validate matrix dimensions
  if (nrow(psi_original) != n_locations) {
    warning("psi_jt matrix rows (", nrow(psi_original), ") != number of locations (", n_locations, ")")
    return(config_sampled)
  }

  # ============================================================================
  # Apply calibration location by location
  # ============================================================================

  # Tracking statistics
  n_calibrated <- 0
  n_failed <- 0
  failed_locations <- character()
  calibration_effects <- data.frame(
    location = character(),
    a = numeric(), b = numeric(), z = numeric(), k = numeric(),
    original_min = numeric(), original_max = numeric(),
    calibrated_min = numeric(), calibrated_max = numeric(),
    stringsAsFactors = FALSE
  )

  for (i in seq_along(locations)) {
    iso <- locations[i]

    tryCatch({

      # Extract psi_star parameters for this location (with fallback defaults)
      a <- if("psi_star_a" %in% names(config_sampled) && !is.null(config_sampled$psi_star_a)) {
        config_sampled$psi_star_a[i]
      } else {
        1.0  # Default: no shape transformation
      }

      b <- if("psi_star_b" %in% names(config_sampled) && !is.null(config_sampled$psi_star_b)) {
        config_sampled$psi_star_b[i]
      } else {
        0.0  # Default: no scale offset
      }

      z <- if("psi_star_z" %in% names(config_sampled) && !is.null(config_sampled$psi_star_z)) {
        config_sampled$psi_star_z[i]
      } else {
        1.0  # Default: no smoothing
      }

      k <- if("psi_star_k" %in% names(config_sampled) && !is.null(config_sampled$psi_star_k)) {
        config_sampled$psi_star_k[i]
      } else {
        0.0  # Default: no time offset
      }

      # Validate parameters
      if (!is.finite(a) || a <= 0) {
        warning("Invalid psi_star_a for location ", iso, " (", a, "), using default 1.0")
        a <- 1.0
      }
      if (!is.finite(b)) {
        warning("Invalid psi_star_b for location ", iso, " (", b, "), using default 0.0")
        b <- 0.0
      }
      if (!is.finite(z) || z <= 0 || z > 1) {
        warning("Invalid psi_star_z for location ", iso, " (", z, "), using default 1.0")
        z <- 1.0
      }
      if (!is.finite(k)) {
        warning("Invalid psi_star_k for location ", iso, " (", k, "), using default 0.0")
        k <- 0.0
      }

      # Extract daily time series for this location
      psi_timeseries <- psi_original[i, ]

      # Skip locations with all-NA time series
      if (all(is.na(psi_timeseries))) {
        if (verbose && n_calibrated < 3) {
          cat("  -", iso, ": SKIPPED (all NA values)\n")
        }
        next
      }

      # Store original statistics
      orig_min <- min(psi_timeseries, na.rm = TRUE)
      orig_max <- max(psi_timeseries, na.rm = TRUE)

      # Apply psi_star calibration
      psi_calibrated <- calc_psi_star(
        psi = psi_timeseries,
        a = a, b = b, z = z, k = k,
        fill_method = "locf",
        warn_k_rounding = FALSE  # k is sampled from continuous prior, rounding is expected
      )

      # Validate calibration result
      if (length(psi_calibrated) != n_days) {
        stop("calc_psi_star returned wrong length: ", length(psi_calibrated), " != ", n_days)
      }

      if (all(is.na(psi_calibrated))) {
        warning("calc_psi_star returned all NA values for location ", iso)
      }

      # Store calibrated statistics
      cal_min <- min(psi_calibrated, na.rm = TRUE)
      cal_max <- max(psi_calibrated, na.rm = TRUE)

      # Update the matrix in-place
      config_sampled$psi_jt[i, ] <- psi_calibrated
      n_calibrated <- n_calibrated + 1

      # Store calibration effects for reporting
      calibration_effects <- rbind(calibration_effects, data.frame(
        location = iso,
        a = a, b = b, z = z, k = k,
        original_min = orig_min, original_max = orig_max,
        calibrated_min = cal_min, calibrated_max = cal_max,
        stringsAsFactors = FALSE
      ))

      # Show detailed output for first few locations
      if (verbose && n_calibrated <= 3) {
        cat("  -", iso, ": a=", round(a,3), ", b=", round(b,3),
            ", z=", round(z,3), ", k=", round(k,1), "\n")
        cat("    Range: [", round(orig_min, 4), ",", round(orig_max, 4), "] \u2192 [",
            round(cal_min, 4), ",", round(cal_max, 4), "]\n")
      }

    }, error = function(e) {
      warning("Failed psi_star calibration for location ", iso, ": ", e$message, call. = FALSE)
      n_failed <<- n_failed + 1
      failed_locations <<- c(failed_locations, iso)
    })
  }

  if (n_calibrated > 0) {
    attr(config_sampled, "psi_star_applied") <- TRUE
    config_sampled$psi_star_applied <- TRUE
  }

  # ============================================================================
  # Report calibration results
  # ============================================================================

  if (verbose) {
    if (n_calibrated > 0) {
      cat("  \u2713 Successfully calibrated", n_calibrated, "of", n_locations, "locations\n")

      # Overall transformation statistics
      psi_final <- config_sampled$psi_jt
      cat("  \U0001F4CA Overall psi_jt transformation:\n")
      cat("     Original range: [", round(min(psi_original, na.rm=TRUE), 4),
          ",", round(max(psi_original, na.rm=TRUE), 4), "]\n")
      cat("     Calibrated range: [", round(min(psi_final, na.rm=TRUE), 4),
          ",", round(max(psi_final, na.rm=TRUE), 4), "]\n")

      # Parameter usage summary
      if (nrow(calibration_effects) > 0) {
        cat("  \U0001F4C8 Parameter ranges used:\n")
        cat("     psi_star_a: [", round(min(calibration_effects$a), 3),
            ",", round(max(calibration_effects$a), 3), "]\n")
        cat("     psi_star_b: [", round(min(calibration_effects$b), 3),
            ",", round(max(calibration_effects$b), 3), "]\n")
        cat("     psi_star_z: [", round(min(calibration_effects$z), 3),
            ",", round(max(calibration_effects$z), 3), "]\n")
        cat("     psi_star_k: [", round(min(calibration_effects$k), 1),
            ",", round(max(calibration_effects$k), 1), "] days\n")
      }
    }

    if (n_failed > 0) {
      cat("  \u26A0", n_failed, "locations failed calibration:",
          paste(head(failed_locations, 5), collapse=", "))
      if (n_failed > 5) cat(" (and", n_failed - 5, "more)")
      cat("\n")
    }

    if (n_calibrated == 0) {
      cat("  \u26A0 No locations were successfully calibrated\n")
    }
  }

  return(config_sampled)
}

#' Does the config carry psi_star values other than the identity transform?
#' @noRd
.psi_star_is_non_identity <- function(config) {
  identity_values <- c(psi_star_a = 1, psi_star_b = 0, psi_star_z = 1, psi_star_k = 0)
  for (p in names(identity_values)) {
    v <- config[[p]]
    if (!is.null(v) && any(v != identity_values[[p]], na.rm = TRUE)) return(TRUE)
  }
  FALSE
}

#' Create Sampling Arguments for Common Patterns
#'
#' Helper function to create argument lists for common sampling scenarios,
#' making it easier to work with the many parameters.
#'
#' @param pattern Character string specifying the pattern. Options:
#'   - "all": The package default flags (every parameter except alpha_1, alpha_2, kappa and rho_deaths, which stay pinned)
#'   - "none": Don't sample any parameters
#'   - "disease_only": Sample only disease progression, immunity and reporting parameters
#'   - "transmission_only": Sample only the transmission rates (beta_j0_tot, p_beta)
#'   - "mobility_only": Sample only the mobility and diffusion parameters (mobility_omega, mobility_gamma, tau_i)
#'   - "spatial_only": Same flags as "mobility_only"; the spatial coupling of the model is its mobility network
#'   - "environmental_only": Sample only shedding and environmental decay (zeta_1, zeta_ratio, decay_*)
#'   - "initial_conditions_only": Sample only initial condition proportions
#' @param seed Random seed for sampling
#' @param custom Named list of flag overrides (e.g. \code{list(sample_kappa = TRUE)}) applied after the pattern
#' @param PATHS Optional PATHS object
#' @param priors Optional priors object
#' @param config Optional config object
#'
#' @return Named list of arguments suitable for \code{do.call(sample_parameters, ...)}:
#'   \code{sample_args} (a complete named list of logical flags), \code{seed},
#'   and \code{PATHS}, \code{priors} and \code{config} when supplied.
#'
#' @details
#' Every pattern other than "all" sets each \code{sample_*} flag to FALSE except
#' the ones the pattern names. No pattern turns on a parameter the package pins
#' by default (\code{alpha_1}, \code{alpha_2}, \code{kappa}, \code{rho_deaths});
#' re-enable one explicitly through \code{custom}. \code{ic_moment_match} keeps its default (FALSE)
#' unless set in \code{custom}. With every psi_star flag FALSE, the config's
#' psi_star values are still applied to \code{psi_jt} when they differ from the
#' identity transform (see \code{\link{sample_parameters}}).
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Sample only disease parameters
#' args <- create_sampling_args("disease_only", seed = 123)
#' config <- do.call(sample_parameters, args)
#'
#' # Sample all except mobility
#' args <- create_sampling_args("all", seed = 123,
#'   custom = list(sample_mobility_omega = FALSE,
#'                 sample_mobility_gamma = FALSE))
#' config <- do.call(sample_parameters, args)
#' }
create_sampling_args <- function(pattern = "all",
                               seed,
                               custom = list(),
                               PATHS = NULL,
                               priors = NULL,
                               config = NULL) {

  if (missing(seed) || !is.numeric(seed)) {
    stop("seed must be provided and numeric")
  }

  flags <- .mosaic_default_sample_args()
  flag_names <- setdiff(names(flags), "ic_moment_match")

  mobility_flags <- c("sample_mobility_omega", "sample_mobility_gamma", "sample_tau_i")
  pattern_flags <- list(
    disease_only = c("sample_phi_1", "sample_phi_2",
                     "sample_omega_1", "sample_omega_2",
                     "sample_gamma_1", "sample_gamma_2",
                     "sample_epsilon", "sample_chi_endemic",
                     "sample_chi_epidemic", "sample_rho",
                     "sample_sigma", "sample_iota"),
    transmission_only = c("sample_beta_j0_tot", "sample_p_beta"),
    mobility_only = mobility_flags,
    spatial_only = mobility_flags,
    environmental_only = c("sample_zeta_1", "sample_zeta_ratio",
                           "sample_decay_days_short", "sample_decay_days_spread",
                           "sample_decay_shape_1", "sample_decay_shape_2"),
    initial_conditions_only = "sample_initial_conditions"
  )

  if (identical(pattern, "all")) {
    # Keep the package defaults
  } else if (identical(pattern, "none")) {
    flags[flag_names] <- FALSE
  } else if (length(pattern) == 1L && pattern %in% names(pattern_flags)) {
    flags[flag_names] <- as.list(flag_names %in% pattern_flags[[pattern]])
  } else {
    stop("Unknown pattern: ", pattern,
         ". Choose from: all, none, disease_only, transmission_only, ",
         "mobility_only, spatial_only, environmental_only, initial_conditions_only")
  }

  # Apply custom overrides
  for (name in names(custom)) {
    if (name %in% names(flags)) {
      flags[[name]] <- custom[[name]]
    } else {
      warning("Unknown parameter in custom overrides: ", name)
    }
  }

  args <- list(sample_args = flags, seed = seed)
  if (!is.null(PATHS)) args$PATHS <- PATHS
  if (!is.null(priors)) args$priors <- priors
  if (!is.null(config)) args$config <- config

  return(args)
}

#' Check Sampled Parameter Against Prior
#'
#' Helper function to compare sampled parameter values against their prior distributions
#' to verify sampling is working correctly.
#'
#' @param config_sampled The sampled config
#' @param priors The priors list
#' @param param_name Name of parameter to check
#' @param location Optional location code for location-specific parameters
#'
#' @return Data frame with one row: \code{parameter}, \code{location} ("global" for a
#'   global parameter), \code{sampled_value}, \code{distribution} and
#'   \code{expected_mean}, the mean of the prior as \code{sample_from_prior()} draws it
#'   (truncation included; \code{NA} for gompertz, discrete_uniform and failed priors).
#'
#' @export
check_sampled_parameter <- function(config_sampled, priors,
                                   param_name, location = NULL) {

  result <- data.frame(
    parameter = param_name,
    location = ifelse(is.null(location), "global", location),
    sampled_value = NA_real_,
    distribution = NA_character_,
    expected_mean = NA_real_,
    stringsAsFactors = FALSE
  )

  # Get sampled value from config, and the prior: the global prior, or the
  # location's entry of a location-specific prior
  if (is.null(location)) {
    # Global parameter
    if (param_name %in% names(config_sampled)) {
      result$sampled_value <- config_sampled[[param_name]]
    }
    prior_info <- priors$parameters_global[[param_name]]

  } else {
    # Location-specific parameter
    if (param_name %in% names(config_sampled)) {
      loc_idx <- which(config_sampled$location_name == location)
      if (length(loc_idx) > 0) {
        result$sampled_value <- config_sampled[[param_name]][loc_idx]
      }
    }
    prior_info <- priors$parameters_location[[param_name]]$location[[location]]
  }

  # Expected mean of the prior as sample_from_prior() draws it; it stays NA for
  # gompertz, discrete_uniform and failed priors
  if (!is.null(prior_info)) {
    result$distribution <- prior_info$distribution
    params <- prior_info$parameters
    dist <- tolower(prior_info$distribution)

    if (dist == "beta") {
      s1 <- params$shape1
      s2 <- params$shape2
      result$expected_mean <- s1 / (s1 + s2)
    } else if (dist == "gamma") {
      result$expected_mean <- params$shape / params$rate
    } else if (dist == "lognormal") {
      # (meanlog, sdlog), else (mean, sd) converted to them as sample_from_prior()
      # does; optional lower/upper truncate the parent lognormal
      meanlog <- params$meanlog
      sdlog <- params$sdlog
      if ((is.null(meanlog) || is.null(sdlog)) &&
          isTRUE(params$mean > 0) && isTRUE(params$sd > 0)) {
        sdlog <- sqrt(log(1 + (params$sd / params$mean)^2))
        meanlog <- log(params$mean) - sdlog^2 / 2
      }
      if (!is.null(meanlog) && !is.null(sdlog)) {
        result$expected_mean <- .lognormal_trunc_mean(meanlog, sdlog,
                                                      params$lower, params$upper)
      }
    } else if (dist == "truncnorm") {
      # Normal(mean, sd) truncated to [a, b]. The mass is taken from the tail the
      # window lies in, so a window far from the mean does not cancel to zero
      # (truncnorm::etruncnorm() returns the window midpoint beyond about 7 sd).
      tn <- unlist(params[c("mean", "sd", "a", "b")])
      if (length(tn) == 4L && !anyNA(tn) && tn[["sd"]] > 0) {
        al <- (tn[["a"]] - tn[["mean"]]) / tn[["sd"]]
        be <- (tn[["b"]] - tn[["mean"]]) / tn[["sd"]]
        mass <- if (al > 0) {
          stats::pnorm(al, lower.tail = FALSE) - stats::pnorm(be, lower.tail = FALSE)
        } else {
          stats::pnorm(be) - stats::pnorm(al)
        }
        result$expected_mean <- tn[["mean"]] +
          tn[["sd"]] * (stats::dnorm(al) - stats::dnorm(be)) / mass
      }
    } else if (dist == "normal") {
      result$expected_mean <- params$mean
    } else if (dist == "uniform") {
      result$expected_mean <- (params$min + params$max) / 2
    } else if (dist %in% c("fixed", "frozen")) {
      result$expected_mean <- params$value
    }
  }

  return(result)
}
