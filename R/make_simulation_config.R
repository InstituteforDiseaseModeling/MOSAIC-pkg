#' Create a Simulation Configuration File
#'
#' This function generates a JSON/HDF5/YAML configuration file to be used as transmission model simulation parameters.
#' It validates all input parameters and, if an output file path is provided, writes the parameters to a file.
#' The file extension determines which output format is used:
#' - .json or .json.gz → written with write_list_to_json,
#' - .h5, .hdf5, .h5.gz or .hdf5.gz → written with write_list_to_hdf5,
#' - .yaml or .yaml.gz → written with write_list_to_yaml.
#'
#' @param output_file_path A character string representing the full file path of the output file.
#'        Must have a .json, .json.gz, .h5, .hdf5, .h5.gz, .hdf5.gz, .yaml, or .yaml.gz extension.
#'        If NULL, no file is written. The validated parameters are returned either way.
#' @param seed Integer scalar giving the random seed value for the simulation run.
#'
#' ## Initialization
#' Parameters defining the simulation window and the initial compartment sizes
#' (and optional proportions) for each location.
#'
#' @param date_start Start date for the simulation period in "YYYY-MM-DD" format. If provided as a character string,
#'        it will be converted to a Date object.
#' @param date_stop End date for the simulation period in "YYYY-MM-DD" format. If provided as a character string,
#'        it will be converted to a Date object.
#' @param location_name A character vector giving the names of each metapopulation location: ISO codes
#'        for national configs, or any unique names (e.g. "MOZ_Cabo_Delgado") that start with a letter and
#'        contain only letters, digits, "_", "." or "-"; \code{run_MOSAIC()} checks them.
#'        The order and names here must match those used in the initial population vectors.
#' @param N_j_initial A named numeric or integer vector of length equal to \code{location_name} giving the total
#' initial population size for each location. Note that total population size must be the sum of all model compartments.
#' @param S_j_initial A named numeric or integer vector of length equal to location_name giving the starting number
#'        of susceptible individuals for each location. Names must match location_name.
#' @param E_j_initial A named numeric or integer vector of length equal to location_name giving the starting number
#'        of exposed individuals for each location. Names must match location_name.
#' @param I_j_initial A named numeric or integer vector of length equal to location_name giving the starting number
#'        of infected individuals for each location. Names must match location_name.
#' @param R_j_initial A named numeric or integer vector of length equal to location_name giving the starting number
#'        of recovered individuals for each location. Names must match location_name.
#' @param V1_j_initial A named numeric or integer vector of length equal to location_name giving the starting number
#'        of individuals in vaccine compartment V1 for each location. Names must match location_name.
#' @param V2_j_initial A named numeric or integer vector of length equal to location_name giving the starting number
#'        of individuals in vaccine compartment V2 for each location. Names must match location_name.
#' @param prop_S_initial Optional. A named numeric vector of length equal to location_name giving the starting proportion
#'        of susceptible individuals for each location. Values must be in \code{[0,1]}. Names must match location_name.
#'        These proportion fields are provided for analysis convenience but are not required by the transmission model.
#' @param prop_E_initial Optional. A named numeric vector of length equal to location_name giving the starting proportion
#'        of exposed individuals for each location. Values must be in \code{[0,1]}. Names must match location_name.
#' @param prop_I_initial Optional. A named numeric vector of length equal to location_name giving the starting proportion
#'        of infected individuals for each location. Values must be in \code{[0,1]}. Names must match location_name.
#' @param prop_R_initial Optional. A named numeric vector of length equal to location_name giving the starting proportion
#'        of recovered individuals for each location. Values must be in \code{[0,1]}. Names must match location_name.
#' @param prop_V1_initial Optional. A named numeric vector of length equal to location_name giving the starting proportion
#'        of individuals in vaccine compartment V1 for each location. Values must be in \code{[0,1]}. Names must match location_name.
#' @param prop_V2_initial Optional. A named numeric vector of length equal to location_name giving the starting proportion
#'        of individuals in vaccine compartment V2 for each location. Values must be in \code{[0,1]}. Names must match location_name.
#'
#' ## Demographics
#' Time-varying birth and mortality rate matrices.
#'
#' @param b_jt A matrix of birth rates with rows equal to length(location_name) and columns equal to the daily
#'        sequence from date_start to date_stop. Values must be finite.
#' @param d_jt A matrix of mortality rates with rows equal to length(location_name) and columns equal to the daily
#'        sequence from date_start to date_stop. Values must be finite.
#'
#' ## Vaccination
#' OCV dosing schedules, dose effectiveness, waning rates, and eligible
#' source compartments.
#'
#' @param nu_1_jt A matrix of first-dose OCV vaccinations for each location and time step (finite, non-negative).
#' @param nu_2_jt A matrix of second-dose OCV vaccinations for each location and time step (finite, non-negative).
#' @param phi_1 Effectiveness of one dose of OCV (numeric in \[0, 1\]).
#' @param phi_2 Effectiveness of two doses of OCV (numeric in \[0, 1\]).
#' @param omega_1 Waning immunity rate for one dose (numeric >= 0).
#' @param omega_2 Waning immunity rate for two doses (numeric >= 0).
#' @param nu_jt_sources Character vector of compartment names eligible for first-dose vaccination
#'        (default \code{c("S", "E", "Isym", "Iasym", "R")}). Must be a non-empty subset of
#'        \code{c("S", "E", "Isym", "Iasym", "R")}, each named at most once. The engine draws
#'        first doses proportionally from all listed compartments, in the order given.
#'
#' ## Infection dynamics
#' Transition rates between SEIR compartments and the reported case fatality
#' ratio `mu_jt`.
#'
#' @param iota Incubation rate `E -> I` (numeric > 0, per day). Note this is
#'        a *rate*, not a period -- prior median ~0.71/day. The engine uses
#'        `iota * E` as the flow out of E.
#' @param gamma_1 Symptomatic shedding-duration rate `I_sym -> R` (numeric,
#'        `>= 0`, per day; "severe / symptomatic" branch).
#' @param gamma_2 Asymptomatic shedding-duration rate `I_asym -> R` (numeric,
#'        `>= 0`, per day; "mild / asymptomatic" branch).
#' @param epsilon Natural-infection immunity waning rate `R -> S` (numeric,
#'        `>= 0`, per day). Distinct from vaccine waning (`omega_1`, `omega_2`).
#' @param mu_jt Reported case fatality ratio (reported deaths per reported
#'        suspected case) by location and day: a matrix with rows equal to
#'        length(location_name) and columns equal to the daily sequence from
#'        date_start to date_stop, a per-location vector (constant in time) or a
#'        scalar. Values in \[0, 1). The returned config always carries the full
#'        matrix. The engine converts it each tick to the probability that a new
#'        symptomatic onset is fatal, `mu_jt * rho / (rho_deaths * chi_epidemic)`,
#'        so reported deaths over reported cases equal `mu_jt` on epidemic-PPV
#'        ticks. On endemic-PPV ticks the reported CFR is
#'        `mu_jt * chi_endemic / chi_epidemic`, so in an endemic-dominated location
#'        the calibrated `mu_jt` (and true deaths with it) can exceed the observed
#'        CFR by up to `chi_epidemic / chi_endemic`. Build it from WHO annual data
#'        with `est_CFR_hierarchical()` and `make_mu_jt()`.
#' @param mu_j_slope **Deprecated and ignored.** The linear-in-time mortality trend
#'        `(1 + mu_j_slope * tick/nticks)` was removed from the engine in v0.95.0
#'        (CFR restructure R3): it is not estimable from the deaths series, it
#'        double-counted the `s(year)` term already inside `CFR_target`, and no
#'        secular trend in cholera CFR is documented. Retained only so that
#'        existing calls that pass `mu_j_slope` explicitly do not fail with an
#'        unused-argument error; any value supplied is silently dropped and is
#'        **not** returned in the config.
#' @param mu_j_baseline **Removed in v0.96.0.** The pre-v0.96.0 baseline daily
#'        mortality hazard. Supplying it marks the input as a config written for
#'        the retired mortality model, whose `mu_jt` field was never read by any
#'        engine, so the call is refused rather than silently reinterpreting that
#'        matrix. Retained in the signature so the refusal names the problem.
#' @param mu_j_epidemic_factor **Removed in v0.96.0.** The pre-v0.96.0 epidemic
#'        mortality multiplier; treated exactly like `mu_j_baseline`.
#'
#' ## Observation Processes
#' Surveillance-cascade parameters mapping true infections and deaths to
#' reported counts.
#'
#' @param rho Care-seeking rate: probability a symptomatic individual
#'        presents to surveillance (numeric in \[0, 1\]). *Not* a reporting
#'        fraction and *not* sigma -- this is the upstream care-seeking
#'        step of the surveillance cascade.
#' @param rho_deaths Death detection rate: probability a true cholera death is captured by surveillance (numeric in (0, 1]). The engine thins true deaths by it to produce reported_deaths, and divides by it when converting the reported CFR `mu_jt` to a per-onset fatality probability, so it sets true deaths without moving reported deaths.
#' @param sigma Proportion of infections that are symptomatic (numeric in \[0, 1\]).
#' @param chi_endemic Positive predictive value among suspected cases during endemic periods (numeric in (0, 1]).
#' @param chi_epidemic Positive predictive value among suspected cases during epidemic periods (numeric in (0, 1]).
#' @param epidemic_threshold Isym/N point prevalence threshold that switches the case-reporting PPV
#'        between `chi_endemic` and `chi_epidemic`. Numeric scalar or length-n vector in \[0, 1\].
#' @param delta_reporting_cases Symptom-onset-to-surveillance reporting delay
#'        in days (a single non-negative integer; required). *Not* infection-to-report --
#'        incubation is handled separately by the E compartment and `iota`.
#' @param delta_reporting_deaths **Deprecated and ignored.** Since v0.96.0 a death
#'        is reported on the same lag as its case (`delta_reporting_cases`), as the
#'        surveillance record it is scored against does. Retained so older configs
#'        still load; any value supplied is dropped and not returned.
#'
#' ## Spatial model
#' Location coordinates and the gravity-model mobility parameters governing
#' between-location movement.
#'
#' @param longitude A numeric vector of longitudes for each location, in \[-180, 180\]. Must be same length as location_name.
#' @param latitude A numeric vector of latitudes for each location, in \[-90, 90\]. Must be same length as location_name.
#' @param mobility_omega Exponent weight for destination population in the gravity mobility model. Must be numeric and non-negative.
#' @param mobility_gamma Exponent weight for distance decay in the gravity mobility model. Must be numeric and non-negative.
#' @param tau_i Departure probability for each origin location (numeric vector of length(location_name) in \[0, 1\]).
#'
#' ## Force of Infection (human-to-human)
#' Baseline transmission rates, seasonal forcing harmonics, and FOI mixing
#' exponents for direct human-to-human transmission.
#'
#' @param beta_j0_tot Total baseline transmission rate (human + environmental). Optional numeric vector of
#'        length(location_name). If provided with p_beta, used to derive beta_j0_hum and beta_j0_env.
#' @param p_beta Proportion of total transmission that is human-to-human (0-1). Optional numeric vector of
#'        length(location_name). If provided with beta_j0_tot, used to derive beta_j0_hum and beta_j0_env.
#' @param beta_j0_hum Baseline human-to-human transmission rate (numeric vector of length(location_name)).
#'        If beta_j0_tot and p_beta are provided, this will be validated against beta_j0_tot * p_beta.
#' @param a_1_j Vector of sine amplitude coefficients (1st harmonic) for each location. Numeric, length = length(location_name).
#' @param a_2_j Vector of sine amplitude coefficients (2nd harmonic) for each location. Numeric, length = length(location_name).
#' @param b_1_j Vector of cosine amplitude coefficients (1st harmonic) for each location. Numeric, length = length(location_name).
#' @param b_2_j Vector of cosine amplitude coefficients (2nd harmonic) for each location. Numeric, length = length(location_name).
#' @param p Period of the seasonal forcing function. Scalar numeric > 0. Default is 365 for daily annual seasonality.
#' @param alpha_1 FOI mixing exponent applied to the infectious term `(I/N)`
#'        (numeric in (0, 1\]; 1 = well-mixed contacts). Dual-mode
#'        (laser-cholera v0.16.0+): a scalar applied uniformly across patches,
#'        or a per-location vector of length `length(location_name)`.
#' @param alpha_2 Exponent on `N_jt` in the FOI denominator
#'        (numeric in \[0, 1\]). `alpha_2 = 1` is frequency-dependent
#'        transmission (FOI proportional to `I/N`); `alpha_2 = 0` is
#'        density-dependent (FOI proportional to `I`). A single global scalar:
#'        the engine rejects a per-location vector.
#'
#' ## Force of Infection (environment-to-human)
#' Environmental suitability, its calibration parameters, shedding rates, and
#' \emph{V. cholerae} decay parameters for environment-to-human transmission.
#'
#' @param beta_j0_env Baseline environment-to-human transmission rate (numeric vector of length(location_name)).
#'        If beta_j0_tot and p_beta are provided, this will be validated against beta_j0_tot * (1 - p_beta).
#' @param theta_j Proportion with adequate WASH (numeric vector of length(location_name) in \[0, 1\]).
#' @param psi_jt Matrix of environmental suitability values (matrix with rows = length(location_name) and columns
#'        equal to the daily sequence from date_start to date_stop). Values must be finite and in \[0, 1\], and
#'        each location needs a positive value on at least one day: the engine scales environmental
#'        transmission by suitability over its mean across time at that location.
#' @param psi_star_a Shape/gain parameter for logit calibration of psi_jt (numeric vector of length(location_name) > 0).
#'        Values > 1 sharpen peaks, values < 1 flatten peaks. Default 1.0 (no transformation).
#' @param psi_star_b Scale/offset parameter for logit calibration of psi_jt (numeric vector of length(location_name)).
#'        Shifts baseline up/down on logit scale. Default 0.0 (no offset).
#' @param psi_star_z Smoothing weight for causal EWMA of calibrated psi_jt (numeric vector of length(location_name) in (0,1]).
#'        1.0 = no smoothing, < 1.0 = apply smoothing. Default 1.0 (no smoothing).
#' @param psi_star_k Time offset in days for psi_jt calibration (numeric vector of length(location_name)).
#'        Positive values = forward/delay, negative values = backward/advance. Default 0.0 (no offset).
#' @param zeta_1 Shedding rate (numeric > 0).
#' @param zeta_2 Asymptomatic shedding rate (numeric > 0). Derived by sample_parameters() as zeta_1 / zeta_ratio.
#' @param kappa Concentration required for 50% infection (numeric > 0).
#' @param decay_days_short Time constant (in days) for short-term survival of *V. cholerae* in the environment.
#'        Must be > 0 and < decay_days_long.
#' @param decay_days_long Time constant (in days) for long-term survival of *V. cholerae* in the environment.
#'        Must be > 0 and > decay_days_short.
#' @param decay_shape_1 First shape parameter for beta distribution controlling how environmental suitability maps to
#'        the decay rate of *V. cholerae* in the environment. Must be numeric > 0.
#' @param decay_shape_2 Second shape parameter for beta distribution controlling how environmental suitability maps to
#'        the decay rate of *V. cholerae* in the environment. Must be numeric > 0.
#'
#' ## Reported data
#' Observed surveillance series and epidemic-peak metadata used by the
#' likelihood.
#'
#' @param reported_cases Matrix of daily reported cholera cases. Must be integer. NA allowed.
#'        nrow=length(location_name), ncol=length(t).
#' @param reported_deaths Matrix of daily reported cholera deaths. Must be integer. NA allowed.
#'        nrow=length(location_name), ncol=length(t).
#' @param epidemic_peaks Optional data.frame of observed epidemic peaks consumed by the
#'        peak-timing / peak-magnitude shape terms in \code{calc_model_likelihood()} (R and
#'        the Python port in laser-cholera). Must contain two character columns:
#'        \code{iso_code} (matching entries in \code{location_name}) and \code{peak_date}
#'        (ISO \code{YYYY-MM-DD} strings parseable by \code{as.Date}). NULL allowed; when
#'        NULL the peak shape terms contribute 0 to the likelihood.
#'
#'
#' @param sigfigs Ignored; retained for backward compatibility. No rounding is applied, and supplying it raises a warning.
#'
#' @return The validated list of parameters (invisibly when \code{output_file_path} is
#'         provided, after the parameters are written to a file in the format
#'         determined by the file extension).
#'
#' @examples
#' # Two locations over 2024 (366 days). The config is returned and, because
#' # output_file_path is given, also written as JSON.
#' config <- make_simulation_config(
#'      output_file_path = file.path(tempdir(), "parameters.json"),
#'      seed = 123,
#'      date_start = "2024-01-01",
#'      date_stop = "2024-12-31",
#'      location_name = c("Location_A", "Location_B"),
#'      N_j_initial = c("Location_A" = 1000, "Location_B" = 1000),
#'      S_j_initial = c("Location_A" = 900, "Location_B" = 900),
#'      E_j_initial = c("Location_A" = 0, "Location_B" = 0),
#'      I_j_initial = c("Location_A" = 50, "Location_B" = 50),
#'      R_j_initial = c("Location_A" = 50, "Location_B" = 50),
#'      V1_j_initial = c("Location_A" = 0, "Location_B" = 0),
#'      V2_j_initial = c("Location_A" = 0, "Location_B" = 0),
#'      b_jt = matrix(data = 0.0015, nrow = 2, ncol = 366),
#'      d_jt = matrix(data = 0.001, nrow = 2, ncol = 366),
#'      nu_1_jt = matrix(data = 0, nrow = 2, ncol = 366),
#'      nu_2_jt = matrix(data = 0, nrow = 2, ncol = 366),
#'      phi_1 = 0.8,
#'      phi_2 = 0.85,
#'      omega_1 = 0.1,
#'      omega_2 = 0.12,
#'      iota = 1.4,
#'      gamma_1 = 0.2,
#'      gamma_2 = 0.25,
#'      epsilon = 0.05,
#'      mu_jt = c(0.02, 0.015),
#'      rho = 0.9,
#'      rho_deaths = 0.4,
#'      sigma = 0.5,
#'      chi_endemic = 0.5,
#'      chi_epidemic = 0.75,
#'      epidemic_threshold = 1e-4,
#'      delta_reporting_cases = 0,
#'      beta_j0_hum = c(0.05, 0.03),
#'      a_1_j = c(0.02, 0.02),
#'      a_2_j = c(0.01, 0.01),
#'      b_1_j = c(0.03, 0.03),
#'      b_2_j = c(0.01, 0.01),
#'      p     = 365,
#'      longitude = c(36.8, 37.0),
#'      latitude = c(-1.3, -1.2),
#'      mobility_omega = 1.0,
#'      mobility_gamma = 2.0,
#'      tau_i = c(0.1, 0.2),
#'      alpha_1 = 0.95,
#'      alpha_2 = 1,
#'      beta_j0_env = c(0.02, 0.04),
#'      theta_j = c(0.6, 0.7),
#'      psi_jt = matrix(data = 0.5, nrow = 2, ncol = 366),
#'      psi_star_a = c(1, 1),
#'      psi_star_b = c(0, 0),
#'      psi_star_z = c(1, 1),
#'      psi_star_k = c(0, 0),
#'      zeta_1 = 0.5,
#'      zeta_2 = 0.4,
#'      kappa = 10^5,
#'      decay_days_short  = 3,
#'      decay_days_long   = 90,
#'      decay_shape_1     = 1,
#'      decay_shape_2     = 1,
#'      reported_cases    = matrix(NA, nrow=2, ncol=366),
#'      reported_deaths   = matrix(NA, nrow=2, ncol=366)
#' )
#' config$location_name
#' dim(config$psi_jt)
#'
#' @export
#'

make_simulation_config <- function(output_file_path = NULL,
                              seed = NULL,

                              # Initialization
                              date_start = NULL,
                              date_stop = NULL,
                              location_name = NULL,
                              N_j_initial = NULL,
                              S_j_initial = NULL,
                              E_j_initial = NULL,
                              I_j_initial = NULL,
                              R_j_initial = NULL,
                              V1_j_initial = NULL,
                              V2_j_initial = NULL,
                              prop_S_initial = NULL,
                              prop_E_initial = NULL,
                              prop_I_initial = NULL,
                              prop_R_initial = NULL,
                              prop_V1_initial = NULL,
                              prop_V2_initial = NULL,

                              # Demographics
                              b_jt = NULL,
                              d_jt = NULL,

                              ## Vaccination
                              nu_1_jt = NULL,
                              nu_2_jt = NULL,
                              phi_1 = NULL,
                              phi_2 = NULL,
                              omega_1 = NULL,
                              omega_2 = NULL,
                              nu_jt_sources = c("S", "E", "Isym", "Iasym", "R"),

                              ## Infection dynamics
                              iota = NULL,
                              gamma_1 = NULL,
                              gamma_2 = NULL,
                              epsilon = NULL,
                              mu_jt = NULL,  # Reported CFR by location and day (v0.96.0)
                              mu_j_baseline = NULL,  # REMOVED v0.96.0: marks a pre-v0.96.0 config (refused)
                              mu_j_slope = NULL,  # DEPRECATED + IGNORED: legacy-config tolerance only (see @param)
                              mu_j_epidemic_factor = NULL,  # REMOVED v0.96.0: marks a pre-v0.96.0 config (refused)

                              # Observation Processes
                              rho = NULL,
                              rho_deaths = NULL,  # Death detection rate (laser-cholera#49)
                              sigma = NULL,
                              # Case reporting parameters (surveillance PPV, regime-dependent)
                              chi_endemic = NULL,
                              chi_epidemic = NULL,
                              epidemic_threshold = NULL,  # Isym/N threshold for the case-reporting PPV switch
                              delta_reporting_cases = NULL,  # Symptom-onset-to-case reporting delay
                              delta_reporting_deaths = NULL,  # DEPRECATED + IGNORED: deaths are reported on the case lag (v0.96.0)

                              # Spatial model
                              longitude = NULL,
                              latitude = NULL,
                              mobility_omega = NULL,
                              mobility_gamma = NULL,
                              tau_i = NULL,

                              # Force of Infection (human-to-human)
                              beta_j0_tot = NULL,
                              p_beta = NULL,
                              beta_j0_hum = NULL,
                              a_1_j = NULL,
                              a_2_j = NULL,
                              b_1_j = NULL,
                              b_2_j = NULL,
                              p = 365L,
                              alpha_1 = NULL,
                              alpha_2 = NULL,

                              # Force of Infection (environment-to-human)
                              beta_j0_env = NULL,
                              theta_j = NULL,
                              psi_jt = NULL,
                              psi_star_a = NULL,
                              psi_star_b = NULL,
                              psi_star_z = NULL,
                              psi_star_k = NULL,
                              zeta_1 = NULL,
                              zeta_2 = NULL,
                              kappa = NULL,
                              decay_days_short = NULL,
                              decay_days_long = NULL,
                              decay_shape_1 = NULL,
                              decay_shape_2 = NULL,

                              ## Reported data
                              reported_cases = NULL,
                              reported_deaths = NULL,
                              epidemic_peaks = NULL,

                              # Outputs
                              sigfigs = 8
) {

     if (!missing(sigfigs)) {
          warning("`sigfigs` is ignored: make_simulation_config() applies no rounding.", call. = FALSE)
     }

     message('Validating parameter values...')

     # A config written for the pre-v0.96.0 mortality model carries
     # mu_j_baseline / mu_j_epidemic_factor, and often a `mu_jt` matrix that no
     # engine ever read. Accepting it would silently promote that dead matrix to
     # the reported CFR, so it is refused with the reason.
     if (!is.null(mu_j_baseline) || !is.null(mu_j_epidemic_factor)) {
          stop("This config was written for the pre-v0.96.0 mortality model (it supplies ",
               paste(c("mu_j_baseline", "mu_j_epidemic_factor")[
                    c(!is.null(mu_j_baseline), !is.null(mu_j_epidemic_factor))], collapse = " and "),
               "). That model's `mu_jt` field was never read by any engine, so it is not ",
               "reinterpreted as the reported case fatality ratio. Drop those fields and supply ",
               "a v0.96.0 `mu_jt` (see make_mu_jt()).", call. = FALSE)
     }

     # Every check below tests .mosaic_finite_numeric() before comparing values,
     # so an NA, a string or a vector given for a scalar is refused naming the
     # field rather than failing inside R's own comparison ("missing value where
     # TRUE/FALSE needed"). The checks refuse at least what the engine
     # (sim_params()) refuses.
     if (!.mosaic_finite_numeric(seed, 1L) || seed <= 0 || seed %% 1 != 0) {
          stop("'seed' must be provided as an integer scalar greater than zero.")
     }

     # Convert date_start and date_stop to Date objects if provided as character strings.
     if (is.character(date_start)) {
          date_start_converted <- tryCatch(as.Date(date_start), error = function(e) as.Date(NA))
          if (length(date_start_converted) != 1L || is.na(date_start_converted)) {
               stop("date_start is not in a valid date format. Expected 'YYYY-MM-DD'.")
          } else {
               date_start <- date_start_converted
          }
     }

     if (is.character(date_stop)) {
          date_stop_converted <- tryCatch(as.Date(date_stop), error = function(e) as.Date(NA))
          if (length(date_stop_converted) != 1L || is.na(date_stop_converted)) {
               stop("date_stop is not in a valid date format. Expected 'YYYY-MM-DD'.")
          } else {
               date_stop <- date_stop_converted
          }
     }

     # Combine all parameters into a named list.
     params <- list(
          seed              = seed,
          date_start        = date_start,
          date_stop         = date_stop,
          location_name     = location_name,
          N_j_initial       = N_j_initial,
          S_j_initial       = S_j_initial,
          E_j_initial       = E_j_initial,
          I_j_initial       = I_j_initial,
          R_j_initial       = R_j_initial,
          V1_j_initial      = V1_j_initial,
          V2_j_initial      = V2_j_initial,
          b_jt              = b_jt,
          d_jt              = d_jt,
          nu_1_jt           = nu_1_jt,
          nu_2_jt           = nu_2_jt,
          phi_1             = phi_1,
          phi_2             = phi_2,
          omega_1           = omega_1,
          omega_2           = omega_2,
          nu_jt_sources     = nu_jt_sources,
          iota              = iota,
          gamma_1           = gamma_1,
          gamma_2           = gamma_2,
          epsilon           = epsilon,
          mu_jt             = mu_jt,
          rho               = rho,
          rho_deaths        = rho_deaths,
          sigma             = sigma,
          chi_endemic       = chi_endemic,
          chi_epidemic      = chi_epidemic,
          epidemic_threshold = epidemic_threshold,
          longitude         = longitude,
          latitude          = latitude,
          mobility_omega    = mobility_omega,
          mobility_gamma    = mobility_gamma,
          tau_i             = tau_i,
          beta_j0_hum       = beta_j0_hum,
          a_1_j             = a_1_j,
          a_2_j             = a_2_j,
          b_1_j             = b_1_j,
          b_2_j             = b_2_j,
          p                 = p,
          alpha_1           = alpha_1,
          alpha_2           = alpha_2,
          beta_j0_env       = beta_j0_env,
          theta_j           = theta_j,
          psi_jt            = psi_jt,
          psi_star_a        = psi_star_a,
          psi_star_b        = psi_star_b,
          psi_star_z        = psi_star_z,
          psi_star_k        = psi_star_k,
          zeta_1            = zeta_1,
          zeta_2            = zeta_2,
          kappa             = kappa,
          decay_days_short  = decay_days_short,
          decay_days_long   = decay_days_long,
          decay_shape_1     = decay_shape_1,
          decay_shape_2     = decay_shape_2,
          reported_cases    = reported_cases,
          reported_deaths   = reported_deaths
     )

     # Add optional parameters if they are not NULL
     if (!is.null(beta_j0_tot)) {
          params$beta_j0_tot <- beta_j0_tot
     }
     if (!is.null(p_beta)) {
          params$p_beta <- p_beta
     }

     # Add optional proportion parameters if provided
     if (!is.null(prop_S_initial)) {
          params$prop_S_initial <- prop_S_initial
     }
     if (!is.null(prop_E_initial)) {
          params$prop_E_initial <- prop_E_initial
     }
     if (!is.null(prop_I_initial)) {
          params$prop_I_initial <- prop_I_initial
     }
     if (!is.null(prop_R_initial)) {
          params$prop_R_initial <- prop_R_initial
     }
     if (!is.null(prop_V1_initial)) {
          params$prop_V1_initial <- prop_V1_initial
     }
     if (!is.null(prop_V2_initial)) {
          params$prop_V2_initial <- prop_V2_initial
     }

     # Required (run_simulation() cannot run without it), so a NULL is reported
     # by the NULL check below. Appended here rather than in the list above to
     # keep the field order configs have always had.
     params <- c(params, list(delta_reporting_cases = delta_reporting_cases))

     # Optional epidemic peaks pass-through; NULL is allowed (see docstring +
     # the !is.null guard in the validation block below). Insert conditionally
     # so the generic NULL-sweep doesn't reject configs that legitimately omit
     # surveillance peaks (e.g. synthetic simulation fixtures).
     if (!is.null(epidemic_peaks)) {
          params$epidemic_peaks <- epidemic_peaks
     }

     # Check for NULL values in required parameters
     null_fields <- names(params)[sapply(params, is.null)]
     if (length(null_fields) > 0) {
          stop("The following parameters are NULL and must be provided: ", paste(null_fields, collapse = ", "))
     }

     # Validate date formats.
     if (!lubridate::is.Date(date_start) || length(date_start) != 1L || is.na(date_start) ||
         !grepl("^\\d{4}-\\d{2}-\\d{2}$", as.character(date_start))) {
          stop("date_start must be in the format 'YYYY-MM-DD'. Provided: ", paste(date_start, collapse = ", "))
     }

     if (!lubridate::is.Date(date_stop) || length(date_stop) != 1L || is.na(date_stop) ||
         !grepl("^\\d{4}-\\d{2}-\\d{2}$", as.character(date_stop))) {
          stop("date_stop must be in the format 'YYYY-MM-DD'. Provided: ", paste(date_stop, collapse = ", "))
     }
     if (date_stop < date_start) {
          stop("date_stop (", date_stop, ") precedes date_start (", date_start, ").")
     }

     t <- seq.Date(as.Date(date_start), as.Date(date_stop), by = "day")

     if (!is.character(location_name)) {
          stop("location_name must be a character vector.")
     }


     # Validate initial population vectors.
     for (v in c("N_j_initial", "S_j_initial", "E_j_initial",
                 "I_j_initial", "R_j_initial", "V1_j_initial", "V2_j_initial")) {

          vec <- params[[v]]

          # Allow numeric or integer, but require all entries are whole numbers ≥ 0
          if (!.mosaic_finite_numeric(vec) || any(vec < 0) || any(vec != floor(vec))) {
               stop(v, " must be numeric, finite, non-negative and integer-valued (no fractions).",
                    call. = FALSE)
          }

          # Must match number of locations
          if (length(vec) != length(location_name)) {
               stop(v, " must be a vector of length equal to number of locations.", call. = FALSE)
          }

          # If named, names must match location_name
          if (!is.null(names(vec)) && !all(names(vec) == location_name)) {
               stop(v, " names must match the provided location_name values.", call. = FALSE)
          }

          # finally coerce to integer
          params[[v]] <- as.integer(vec)
     }

     # Validate optional proportion parameters if present
     prop_params <- c("prop_S_initial", "prop_E_initial", "prop_I_initial",
                      "prop_R_initial", "prop_V1_initial", "prop_V2_initial")

     for (v in prop_params) {
          if (!is.null(params[[v]])) {
               vec <- params[[v]]

               # Must be numeric with values in [0,1]
               if (!.mosaic_finite_numeric(vec) || any(vec < 0) || any(vec > 1)) {
                    stop(v, " must be numeric with values in [0,1].", call. = FALSE)
               }

               # Must match number of locations
               if (length(vec) != length(location_name)) {
                    stop(v, " must be a vector of length equal to number of locations.", call. = FALSE)
               }

               # If named, names must match location_name
               if (!is.null(names(vec)) && !all(names(vec) == location_name)) {
                    stop(v, " names must match the provided location_name values.", call. = FALSE)
               }
          }
     }

     # If proportion parameters are provided, validate they sum to 1.0 per location
     all_prop_present <- all(sapply(prop_params, function(v) !is.null(params[[v]])))
     if (all_prop_present) {
          for (i in seq_along(location_name)) {
               prop_sum <- params$prop_S_initial[i] + params$prop_E_initial[i] +
                          params$prop_I_initial[i] + params$prop_R_initial[i] +
                          params$prop_V1_initial[i] + params$prop_V2_initial[i]
               if (abs(prop_sum - 1.0) > 1e-6) {
                    warning(sprintf("Initial condition proportions don't sum to 1.0 for %s: sum = %.6f",
                                  location_name[i], prop_sum), call. = FALSE)
               }
          }

          # Validate consistency between counts and proportions (if both present)
          for (i in seq_along(location_name)) {
               count_params <- c("S_j_initial", "E_j_initial", "I_j_initial",
                               "R_j_initial", "V1_j_initial", "V2_j_initial")
               for (j in seq_along(count_params)) {
                    count_field <- count_params[j]
                    prop_field <- prop_params[j]
                    expected_count <- round(params[[prop_field]][i] * params$N_j_initial[i])
                    actual_count <- params[[count_field]][i]
                    if (abs(expected_count - actual_count) > 1) {
                         warning(sprintf("Inconsistency for %s in %s: prop=%.4f gives count=%d, but actual=%d",
                                       prop_field, location_name[i], params[[prop_field]][i],
                                       expected_count, actual_count), call. = FALSE)
                    }
               }
          }
     }

     # Check compartments sum to N_j_initial (allow small tolerance)
     total_j <- params$S_j_initial +
          params$E_j_initial +
          params$I_j_initial +
          params$R_j_initial +
          params$V1_j_initial +
          params$V2_j_initial

     mismatch_idx <- which(abs(total_j - params$N_j_initial) > .Machine$double.eps^0.5)
     if (length(mismatch_idx)) {
          stop(
               "For location(s): ", paste(params$location_name[mismatch_idx], collapse = ", "),
               " the sum of S,E,I,R,V1,V2 does not match N_j_initial."
          )
     }

     # Demographics validation.
     if (!is.matrix(b_jt) || nrow(b_jt) != length(location_name) || ncol(b_jt) != length(t)) {
          stop("b_jt must be a matrix with rows equal to length(location_name) and columns equal to the daily sequence from date_start to date_stop.")
     }

     if (!is.matrix(d_jt) || nrow(d_jt) != length(location_name) || ncol(d_jt) != length(t)) {
          stop("d_jt must be a matrix with rows equal to length(location_name) and columns equal to the daily sequence from date_start to date_stop.")
     }
     for (nm in c("b_jt", "d_jt")) {
          bad <- .mosaic_bad_rows(params[[nm]], function(m) !is.finite(m))
          if (length(bad)) {
               stop("All values in ", nm, " must be finite numbers; they are not for location(s): ",
                    paste(location_name[bad], collapse = ", "), ".")
          }
     }

     ## Vaccination validation.
     if (!is.matrix(nu_1_jt) || nrow(nu_1_jt) != length(location_name) || ncol(nu_1_jt) != length(t)) {
          stop("nu_1_jt must be a matrix with rows equal to length(location_name) and columns equal to the daily sequence from date_start to date_stop.")
     }
     if (!is.matrix(nu_2_jt) || nrow(nu_2_jt) != length(location_name) || ncol(nu_2_jt) != length(t)) {
          stop("nu_2_jt must be a matrix with rows equal to length(location_name) and columns equal to the daily sequence from date_start to date_stop.")
     }
     for (nm in c("nu_1_jt", "nu_2_jt")) {
          bad <- .mosaic_bad_rows(params[[nm]], function(m) !is.finite(m) | m < 0)
          if (length(bad)) {
               stop("All values in ", nm, " must be finite, non-negative dose counts; they are not for ",
                    "location(s): ", paste(location_name[bad], collapse = ", "), ".")
          }
     }

     if (!.mosaic_finite_numeric(phi_1, 1L) || phi_1 < 0 || phi_1 > 1) {
          stop("phi_1 must be numeric and within the range [0, 1] (a single finite value).")
     }
     if (!.mosaic_finite_numeric(phi_2, 1L) || phi_2 < 0 || phi_2 > 1) {
          stop("phi_2 must be numeric and within the range [0, 1] (a single finite value).")
     }

     if (!.mosaic_finite_numeric(omega_1, 1L) || omega_1 < 0) {
          stop("omega_1 must be a numeric scalar greater than or equal to zero (and finite).")
     }
     if (!.mosaic_finite_numeric(omega_2, 1L) || omega_2 < 0) {
          stop("omega_2 must be a numeric scalar greater than or equal to zero (and finite).")
     }

     valid_sources <- c("S", "E", "Isym", "Iasym", "R")
     if (!is.character(nu_jt_sources) || length(nu_jt_sources) < 1 || !all(nu_jt_sources %in% valid_sources) ||
         anyDuplicated(nu_jt_sources) > 0L) {
          stop(paste0("nu_jt_sources must be a non-empty character vector with entries from: ",
                      paste(valid_sources, collapse = ", "), ", each at most once."))
     }

     ## Infection dynamics validation.
     if (!.mosaic_finite_numeric(iota, 1L) || iota <= 0) {
          stop("iota must be a numeric scalar greater than zero (and finite).")
     }

     if (!.mosaic_finite_numeric(gamma_1, 1L) || gamma_1 < 0) {
          stop("gamma_1 must be a numeric scalar greater than or equal to zero (and finite).")
     }
     if (!.mosaic_finite_numeric(gamma_2, 1L) || gamma_2 < 0) {
          stop("gamma_2 must be a numeric scalar greater than or equal to zero (and finite).")
     }

     if (!.mosaic_finite_numeric(epsilon, 1L) || epsilon < 0) {
          stop("epsilon must be a numeric scalar greater than or equal to zero (and finite).")
     }

     # Reported case fatality ratio by location and day (v0.96.0). A scalar or a
     # per-location vector is expanded to the full [nL x nT] matrix so every
     # config carries one schema; `mu_j_slope` survives in the signature only as
     # legacy-config tolerance and is dropped silently (see @param mu_j_slope).
     nL_mu <- length(location_name); nT_mu <- length(t)
     if (!is.numeric(mu_jt)) stop("mu_jt must be numeric.")
     if (is.matrix(mu_jt)) {
          if (nrow(mu_jt) != nL_mu || ncol(mu_jt) != nT_mu) {
               stop("mu_jt must be a matrix with rows equal to length(location_name) and columns equal to ",
                    "the daily sequence from date_start to date_stop, a per-location vector, or a scalar.")
          }
     } else if (length(mu_jt) %in% c(1L, nL_mu)) {
          mu_jt <- matrix(as.numeric(mu_jt), nrow = nL_mu, ncol = nT_mu)
     } else if (nL_mu == 1L && length(mu_jt) == nT_mu) {
          # A one-location daily series (how JSON returns a [1 x nT] matrix).
          mu_jt <- matrix(as.numeric(mu_jt), nrow = 1L)
     } else {
          stop("mu_jt must be a matrix with rows equal to length(location_name) and columns equal to ",
               "the daily sequence from date_start to date_stop, a per-location vector, or a scalar.")
     }
     if (any(!is.finite(mu_jt)) || any(mu_jt < 0) || any(mu_jt >= 1)) {
          stop("All values in mu_jt must be finite and in [0, 1).")
     }
     params$mu_jt <- mu_jt

     # Observation Processes validation.
     if (!.mosaic_finite_numeric(rho, 1L) || rho < 0 || rho > 1) {
          stop("rho must be a numeric scalar between 0 and 1.")
     }
     if (!.mosaic_finite_numeric(rho_deaths, 1L) || rho_deaths < 0 || rho_deaths > 1) {
          stop("rho_deaths must be a numeric scalar between 0 and 1.")
     }
     if (rho_deaths == 0 && any(mu_jt > 0)) {
          stop("rho_deaths is 0, so no death is ever reported, yet mu_jt asks for a positive reported CFR.")
     }
     if (!.mosaic_finite_numeric(sigma, 1L) || sigma < 0 || sigma > 1) {
          stop("sigma must be a numeric scalar between 0 and 1.")
     }
     # Case reporting parameters validation
     if (!.mosaic_finite_numeric(chi_endemic, 1L) || chi_endemic <= 0 || chi_endemic > 1) {
          stop("chi_endemic must be a numeric scalar in (0, 1].")
     }
     if (!.mosaic_finite_numeric(chi_epidemic, 1L) || chi_epidemic <= 0 || chi_epidemic > 1) {
          stop("chi_epidemic must be a numeric scalar in (0, 1].")
     }
     # The engine's per-onset fatality probability must stay below 1.
     if (rho_deaths > 0) {
          p_max <- max(mu_jt) * rho / (rho_deaths * chi_epidemic)
          if (p_max >= 1) {
               stop(sprintf(paste0("max(mu_jt) * rho / (rho_deaths * chi_epidemic) = %.3f: no per-onset ",
                                   "fatality probability can produce that reported CFR with these ",
                                   "reporting parameters."), p_max))
          }
     }
     if (!.mosaic_finite_numeric(epidemic_threshold, c(1L, length(location_name))) ||
         any(epidemic_threshold < 0) || any(epidemic_threshold > 1)) {
          stop("epidemic_threshold must be numeric with all values in [0, 1], either a scalar or a vector of length equal to location_name.")
     }
     # The engine reads the case lag as one whole number of days.
     if (!is.numeric(delta_reporting_cases) || length(delta_reporting_cases) != 1L ||
         !is.finite(delta_reporting_cases) || delta_reporting_cases < 0 ||
         delta_reporting_cases != floor(delta_reporting_cases)) {
          stop("delta_reporting_cases must be a single non-negative integer.")
     }

     # Force of Infection (human-to-human).
     
     # Validate beta_j0_tot and p_beta if provided (they are optional)
     nL <- length(location_name)
     if (!is.null(beta_j0_tot)) {
          if (!.mosaic_finite_numeric(beta_j0_tot, nL) || any(beta_j0_tot < 0)) {
               stop("beta_j0_tot must be a numeric vector of length equal to location_name and values greater than or equal to zero.")
          }
     }
     
     if (!is.null(p_beta)) {
          if (!.mosaic_finite_numeric(p_beta, nL) || any(p_beta < 0 | p_beta > 1)) {
               stop("p_beta must be a numeric vector of length equal to location_name with values between 0 and 1.")
          }
     }

     # beta_j0_hum and beta_j0_env are always required, and are checked before
     # their relationship to beta_j0_tot and p_beta is.
     if (!.mosaic_finite_numeric(beta_j0_hum, nL) || any(beta_j0_hum < 0)) {
          stop("beta_j0_hum must be a numeric vector of length equal to location_name and values greater than or equal to zero.")
     }
     if (!.mosaic_finite_numeric(beta_j0_env, nL) || any(beta_j0_env < 0)) {
          stop("beta_j0_env must be a numeric vector of length equal to location_name and values greater than or equal to zero.")
     }

     # If both beta_j0_tot and p_beta are provided, validate the mathematical relationship
     if (!is.null(beta_j0_tot) && !is.null(p_beta)) {
          # Check beta_j0_hum relationship
          expected_hum <- p_beta * beta_j0_tot
          tolerance <- 1e-10
          if (any(abs(beta_j0_hum - expected_hum) > tolerance)) {
               warning("beta_j0_hum does not match p_beta * beta_j0_tot. Expected values will be used for validation.")
          }
          
          # Check beta_j0_env relationship  
          expected_env <- (1 - p_beta) * beta_j0_tot
          if (any(abs(beta_j0_env - expected_env) > tolerance)) {
               warning("beta_j0_env does not match (1 - p_beta) * beta_j0_tot. Expected values will be used for validation.")
          }
          
          # Check total consistency
          total_check <- beta_j0_hum + beta_j0_env
          if (any(abs(total_check - beta_j0_tot) > tolerance)) {
               warning("beta_j0_hum + beta_j0_env does not equal beta_j0_tot. Please check transmission parameter values.")
          }
     }
     
     for (nm in c("a_1_j", "a_2_j", "b_1_j", "b_2_j")) {
          if (!.mosaic_finite_numeric(params[[nm]], nL)) {
               stop(nm, " must be a numeric vector of length equal to location_name (finite values).")
          }
     }
     if (!.mosaic_finite_numeric(p, 1L) || p <= 0) {
          stop("p must be a numeric scalar greater than zero.")
     }

     # Gravity mobility parameters.
     if (!.mosaic_finite_numeric(longitude, nL) || any(abs(longitude) > 180)) {
          stop("longitude must be a numeric vector of length equal to location_name with values in [-180, 180].")
     }
     if (!.mosaic_finite_numeric(latitude, nL) || any(abs(latitude) > 90)) {
          stop("latitude must be a numeric vector of length equal to location_name with values in [-90, 90].")
     }
     if (!.mosaic_finite_numeric(mobility_omega, 1L) || mobility_omega < 0) {
          stop("mobility_omega must be a numeric scalar greater than or equal to zero.")
     }
     if (!.mosaic_finite_numeric(mobility_gamma, 1L) || mobility_gamma < 0) {
          stop("mobility_gamma must be a numeric scalar greater than or equal to zero.")
     }
     if (!.mosaic_finite_numeric(tau_i, nL) || any(tau_i < 0 | tau_i > 1)) {
          stop("tau_i must be a numeric vector of length equal to location_name and values between 0 and 1.")
     }
     # alpha_1 is dual-mode: a global scalar OR a per-location vector of
     # length(location_name), which sim_params() broadcasts or indexes by patch
     # (priors_default carries a per-location alpha_1 prior, pinned by default).
     # alpha_2 is a single global scalar: sim_params() reads it with .sim_scalar(),
     # which rejects any other length. Ranges match the engine: alpha_1 in (0, 1]
     # (strict > 0 -- 0 collapses the I-dependence to a constant), alpha_2 in [0, 1].
     if (!.mosaic_finite_numeric(alpha_1, c(1L, nL)) || any(alpha_1 <= 0 | alpha_1 > 1)) {
          stop("alpha_1 must be numeric in (0, 1], either a scalar or a vector of length equal to location_name.")
     }
     if (!is.numeric(alpha_2) || length(alpha_2) != 1L || is.na(alpha_2) ||
         alpha_2 < 0 || alpha_2 > 1) {
          stop("alpha_2 must be a single numeric value in [0, 1].")
     }

     # Force of Infection (environment-to-human).
     if (!.mosaic_finite_numeric(theta_j, nL) || any(theta_j < 0 | theta_j > 1)) {
          stop("theta_j must be a numeric vector of length equal to location_name and values between 0 and 1.")
     }
     if (!is.matrix(psi_jt) || nrow(psi_jt) != length(location_name) || ncol(psi_jt) != length(t)) {
          stop("psi_jt must be a matrix with rows equal to location_name and columns equal to the daily sequence from date_start to date_stop.")
     }
     # The suitability values the engine refuses: anything non-finite or outside
     # [0, 1], and a location with no positive value (it scales environmental
     # transmission by psi over its mean across time at each location).
     if (!is.numeric(psi_jt)) stop("psi_jt must be numeric.")
     psi_bad <- which(rowSums(!is.finite(psi_jt) | psi_jt < 0 | psi_jt > 1) > 0)
     if (length(psi_bad)) {
          stop("All values in psi_jt must be finite and in [0, 1]; they are not for location(s): ",
               paste(location_name[psi_bad], collapse = ", "), ".")
     }
     psi_zero <- which(rowSums(psi_jt > 0) == 0)
     if (length(psi_zero)) {
          stop("psi_jt is 0 on every day for location(s): ", paste(location_name[psi_zero], collapse = ", "),
               ". The engine divides suitability by its mean over time at each location, so it cannot ",
               "run one whose mean is 0. To switch off environmental transmission at a location, set ",
               "its beta_j0_env to 0 and keep psi_jt positive.")
     }
     if (!.mosaic_finite_numeric(psi_star_a, nL) || any(psi_star_a <= 0)) {
          stop("psi_star_a must be a numeric vector of length equal to location_name with values greater than zero.")
     }
     if (!.mosaic_finite_numeric(psi_star_b, nL)) {
          stop("psi_star_b must be a numeric vector of length equal to location_name (finite values).")
     }
     if (!.mosaic_finite_numeric(psi_star_z, nL) || any(psi_star_z <= 0 | psi_star_z > 1)) {
          stop("psi_star_z must be a numeric vector of length equal to location_name with values in (0, 1].")
     }
     if (!.mosaic_finite_numeric(psi_star_k, nL)) {
          stop("psi_star_k must be a numeric vector of length equal to location_name (finite values).")
     }
     if (!.mosaic_finite_numeric(zeta_1, 1L) || zeta_1 <= 0) {
          stop("zeta_1 must be a numeric scalar greater than zero (and finite).")
     }
     if (!.mosaic_finite_numeric(zeta_2, 1L) || zeta_2 <= 0) {
          stop("zeta_2 must be a numeric scalar greater than zero (and finite).")
     }

     if (!.mosaic_finite_numeric(kappa, 1L) || kappa <= 0) {
          stop("kappa must be a numeric scalar greater than zero (and finite).")
     }

     # Environmental decay parameter validation.
     if (!.mosaic_finite_numeric(decay_days_short, 1L) || decay_days_short <= 0) {
          stop("decay_days_short must be a numeric scalar greater than zero (and finite).")
     }
     if (!.mosaic_finite_numeric(decay_days_long, 1L) || decay_days_long <= 0) {
          stop("decay_days_long must be a numeric scalar greater than zero (and finite).")
     }
     if (decay_days_short >= decay_days_long) {
          stop("decay_days_short must be less than decay_days_long.")
     }
     if (!.mosaic_finite_numeric(decay_shape_1, 1L) || decay_shape_1 <= 0) {
          stop("decay_shape_1 must be a numeric scalar greater than zero (and finite).")
     }
     if (!.mosaic_finite_numeric(decay_shape_2, 1L) || decay_shape_2 <= 0) {
          stop("decay_shape_2 must be a numeric scalar greater than zero (and finite).")
     }

     ## Reported data checks
     # If reported_cases or reported_deaths exist, they must be integer matrices with dimensions matching (locations x t).
     if (!is.matrix(reported_cases) || nrow(reported_cases) != length(location_name) || ncol(reported_cases) != length(t)) {
          stop("reported_cases must be a matrix with rows = length(location_name) and columns = length(t).")
     }
     not_na_rc <- !is.na(reported_cases)
     if ((any(not_na_rc) && !is.numeric(reported_cases)) ||
         any(reported_cases[not_na_rc] != floor(reported_cases[not_na_rc]))) {
          stop("reported_cases must be integer (NA allowed).")
     }

     if (!is.matrix(reported_deaths) || nrow(reported_deaths) != length(location_name) || ncol(reported_deaths) != length(t)) {
          stop("reported_deaths must be a matrix with rows = length(location_name) and columns = length(t).")
     }
     not_na_rd <- !is.na(reported_deaths)
     if ((any(not_na_rd) && !is.numeric(reported_deaths)) ||
         any(reported_deaths[not_na_rd] != floor(reported_deaths[not_na_rd]))) {
          stop("reported_deaths must be integer (NA allowed).")
     }

     # epidemic_peaks: optional 2-column data.frame keyed on iso_code + peak_date.
     # Consumed by the peak shape terms of calc_model_likelihood() (R + Python port,
     # laser-cholera#47). Stored as character columns so the structure survives JSON
     # round-tripping unchanged.
     if (!is.null(epidemic_peaks)) {
          if (!is.data.frame(epidemic_peaks)) {
               stop("epidemic_peaks must be a data.frame with columns 'iso_code' and 'peak_date'.")
          }
          required_cols <- c("iso_code", "peak_date")
          missing_cols  <- setdiff(required_cols, names(epidemic_peaks))
          if (length(missing_cols) > 0) {
               stop(sprintf("epidemic_peaks is missing required column(s): %s",
                            paste(missing_cols, collapse = ", ")))
          }
          epidemic_peaks$iso_code  <- as.character(epidemic_peaks$iso_code)
          epidemic_peaks$peak_date <- as.character(epidemic_peaks$peak_date)
          # Use explicit format so non-matching strings become NA (rather than
          # erroring as as.Date() does in current R versions). NA inputs stay NA.
          parsed_dates <- as.Date(epidemic_peaks$peak_date, format = "%Y-%m-%d")
          bad_dates <- is.na(parsed_dates) & !is.na(epidemic_peaks$peak_date)
          if (any(bad_dates)) {
               stop(sprintf("epidemic_peaks$peak_date contains %d unparseable date(s); expected 'YYYY-MM-DD'.",
                            sum(bad_dates)))
          }
          unknown_iso <- setdiff(unique(epidemic_peaks$iso_code), location_name)
          if (length(unknown_iso) > 0) {
               stop(sprintf(
                    paste0("epidemic_peaks contains iso_code(s) not in location_name: %s. ",
                           "The peak-shape likelihood terms in calc_model_likelihood() and ",
                           "the epidemic-peak plots index peaks by location, so a peak for a ",
                           "location that is not in the config has nowhere to go. Pre-filter via ",
                           "MOSAIC:::.filter_epidemic_peaks(peaks, date_start, date_stop, location_name)."),
                    paste(unknown_iso, collapse = ", ")), call. = FALSE)
          }
          # Off-window peaks would silently snap to t=1 / t=N in the
          # peak-shape likelihood terms; warn the caller rather than
          # erroring so older configs still load.
          out_of_window <- !is.na(parsed_dates) &
               (parsed_dates < as.Date(date_start) |
                parsed_dates > as.Date(date_stop))
          if (any(out_of_window)) {
               warning(sprintf(
                    paste0("epidemic_peaks contains %d row(s) with peak_date outside ",
                           "[%s, %s]; these will not contribute to peak-shape likelihood ",
                           "terms. Pre-filter via MOSAIC:::.filter_epidemic_peaks() at ",
                           "build time."),
                    sum(out_of_window), date_start, date_stop), call. = FALSE)
          }
          params$epidemic_peaks <- epidemic_peaks
     }

     message("All parameters have passed config checks.")

     # Convert date objects to character in the final param list
     params$date_start <- as.character(date_start)
     params$date_stop  <- as.character(date_stop)

     # Remove dimnames from all list objects (skip data.frames — they need their
     # column names preserved for downstream JSON record-style serialisation, e.g.
     # epidemic_peaks).
     message("Cleaning parameter list for output...")
     for (nm in names(params)) {

          val <- params[[nm]]

          if (is.data.frame(val)) {

               next

          } else if (is.matrix(val) || length(dim(val)) > 1) {

               dimnames(val) <- NULL
               params[[nm]] <- val

          } else if (is.vector(val) && !is.list(val)) {

               names(val) <- NULL
               params[[nm]] <- val

          }
     }


     if (!is.null(output_file_path)) {
          if (grepl("\\.json(\\.gz)?$", output_file_path, ignore.case = TRUE)) {
               MOSAIC::write_list_to_json(params, output_file_path, compress = grepl("\\.gz$", output_file_path))
          } else if (grepl("\\.(h5|hdf5)(\\.gz)?$", output_file_path, ignore.case = TRUE)) {
               MOSAIC::write_list_to_hdf5(params, output_file_path,
                                          compress_chunks = TRUE,
                                          compress_file = grepl("\\.gz$", output_file_path))
          } else if (grepl("\\.yaml(\\.gz)?$", output_file_path, ignore.case = TRUE)) {
               MOSAIC::write_list_to_yaml(params, output_file_path, compress = grepl("\\.gz$", output_file_path))
          } else {
               stop("Unsupported file format. The output file must have a .json, .json.gz, .h5, .hdf5, .h5.gz, .hdf5.gz, .yaml, or .yaml.gz extension.")
          }
          return(invisible(params))
     }

     message("simulation config returned as list object (no file written as output).")
     return(params)

}

# TRUE for a numeric vector with one of the lengths in `len` (any non-zero
# length when NULL) whose values are all finite. make_simulation_config() tests
# it before comparing values, so a bad value is refused naming its field.
.mosaic_finite_numeric <- function(x, len = NULL) {
     is.numeric(x) && length(x) > 0L && (is.null(len) || length(x) %in% len) && all(is.finite(x))
}

# Rows (locations) of a numeric matrix where `bad(m)` is TRUE anywhere; every
# row when the matrix is not numeric.
.mosaic_bad_rows <- function(m, bad) {
     if (!is.numeric(m)) return(seq_len(nrow(m)))
     which(rowSums(bad(m)) > 0)
}
