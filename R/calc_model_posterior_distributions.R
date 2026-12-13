#' Calculate Model Posterior Distributions from Quantiles
#'
#' @description
#' Fits theoretical distributions to posterior quantiles and creates a posteriors.json
#' file that mirrors the structure of the priors.json file with updated parameter values.
#'
#' @importFrom MOSAIC fit_beta_from_ci fit_gamma_from_ci fit_gompertz_from_ci
#' @importFrom MOSAIC fit_lognormal_from_ci fit_normal_from_ci fit_truncnorm_from_ci fit_uniform_from_ci
#'
#' @param quantiles_file Path to the posterior_quantiles.csv file (default: "./results/posterior_quantiles.csv")
#' @param priors_file Path to the priors.json file to use as template
#' @param output_dir Directory to save posteriors.json (default: "./results")
#' @param control Optional control list (or path to control.json). When provided,
#'   sampling flags are used to distinguish frozen parameters (sampling flag FALSE,
#'   tagged \code{"frozen"}) from genuinely converged parameters (sampling flag TRUE,
#'   tagged \code{"fixed"}).
#' @param verbose Logical; print progress messages (default: TRUE)
#'
#' @return List containing:
#' \describe{
#'   \item{posteriors}{The complete posteriors object}
#'   \item{n_parameters_updated}{Number of parameters successfully updated}
#'   \item{n_parameters_failed}{Number of parameters that failed to fit}
#'   \item{output_file}{Path to the created posteriors.json file}
#' }
#'
#' @details
#' The function:
#' 1. Reads the posterior_quantiles.csv file produced by calc_model_posterior_quantiles
#' 2. Processes all quantile rows in the file (user controls what to include)
#' 3. Loads the priors.json as a template structure
#' 4. For each posterior parameter in the quantiles table:
#'    - Extracts the 2.5%, 50%, and 97.5% quantiles
#'    - Calls the appropriate fit_*_from_ci function based on distribution type
#'    - Updates the corresponding entry in the posteriors structure
#' 5. Removes from the output every parameter (global, or location/parameter
#'    pair) that does not appear in the quantiles file, so posteriors.json holds
#'    only the estimated parameters and is not a drop-in full priors file
#'    (use \code{\link{update_priors_from_posteriors}} to merge it back into a
#'    priors object). Rows of scale \code{"unknown"} (columns outside the
#'    \code{estimated_parameters} template) are skipped silently and are not
#'    counted as failures
#' 6. Properly handles location-specific parameters for single or multiple countries
#' 7. Writes posteriors.json to the output directory
#'
#' @examples
#' \dontrun{
#' # Standard usage after running calc_model_posterior_quantiles, here on the
#' # files of a run_MOSAIC() output directory
#' dir_output <- "~/MOSAIC/output/ETH_fixed"   # a run_MOSAIC() output directory
#' posterior_dists <- calc_model_posterior_distributions(
#'   quantiles_file = file.path(dir_output, "2_calibration", "posterior", "posterior_quantiles.csv"),
#'   priors_file = file.path(dir_output, "1_inputs", "priors.json"),
#'   output_dir = file.path(tempdir(), "posterior")
#' )
#' }
#'
#' @export
calc_model_posterior_distributions <- function(
    quantiles_file = "./results/posterior_quantiles.csv",
    priors_file,
    output_dir = "./results",
    control = NULL,
    verbose = TRUE
) {

    # Distribution-specific parameter fields recognised by sample_from_prior().
    # fit_*_from_ci() functions return additional diagnostic fields (fitted_mode,
    # fitted_mean, fitted_var, fitted_sd, fitted_ci, input_mode, input_ci, etc.)
    # that are useful for one-time inspection but should NOT be persisted into
    # posteriors.json.  Keeping only the canonical fields ensures posteriors.json
    # stays clean across staged-estimation cycles where posteriors become priors.
    .dist_core_fields <- .mosaic_dist_core_fields()

    if (verbose) message("\n=== Calculating Posterior Distributions from Quantiles ===\n")

    # ---- Build frozen-parameter set from control ----
    # Parameters with sample_X = FALSE were deliberately frozen for this stage.
    # They get tagged "frozen" (not "fixed") so update_priors_from_posteriors()
    # can restore the original prior for the next stage.
    frozen_params <- character()
    if (!is.null(control)) {
        if (is.character(control) && length(control) == 1L) {
            if (file.exists(control)) {
                if (verbose) message("Loading control from: ", control)
                control <- jsonlite::read_json(control)
            } else {
                warning("Control file not found: ", control, " \u2014 skipping frozen detection")
                control <- NULL
            }
        }
        if (is.list(control) && !is.null(control$sampling)) {
            sampling_flags <- control$sampling
            # Map flag names to actual parameter names (same special cases as run_MOSAIC.R)
            special_map <- list(
              beta_j0_tot = c("beta_j0_tot", "beta_j0_hum", "beta_j0_env"),
              initial_conditions = c("prop_S_initial", "prop_E_initial", "prop_I_initial",
                                     "prop_R_initial", "prop_V1_initial", "prop_V2_initial")
            )
            for (flag_name in names(sampling_flags)) {
                if (startsWith(flag_name, "sample_") && identical(sampling_flags[[flag_name]], FALSE)) {
                    param_base_name <- sub("^sample_", "", flag_name)
                    if (param_base_name %in% names(special_map)) {
                        frozen_params <- c(frozen_params, special_map[[param_base_name]])
                    } else {
                        frozen_params <- c(frozen_params, param_base_name)
                    }
                }
            }
            frozen_params <- unique(frozen_params)
            if (verbose && length(frozen_params) > 0) {
                message("  Frozen parameters (sample_* = FALSE): ",
                        paste(frozen_params, collapse = ", "))
            }
        }
    }

    # Validate inputs
    if (!file.exists(quantiles_file)) {
        stop("Quantiles file not found: ", quantiles_file)
    }
    if (!file.exists(priors_file)) {
        stop("Priors file not found: ", priors_file)
    }

    # Create output directory if needed
    if (!dir.exists(output_dir)) {
        dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
        if (verbose) message("Created output directory: ", output_dir)
    }

    # Load quantiles table
    if (verbose) message("Loading posterior quantiles from: ", quantiles_file)
    quantiles_all <- read.csv(quantiles_file, stringsAsFactors = FALSE)

    # Filter to only posterior rows if type column exists
    # (quantiles file may contain both prior and posterior rows for comparison)
    if ("type" %in% names(quantiles_all)) {
        types_found <- unique(quantiles_all$type)
        if (verbose) {
            message("  Types found in file: ", paste(types_found, collapse = ", "))
        }

        # Keep only posterior rows for fitting
        if ("posterior" %in% types_found) {
            quantiles <- quantiles_all[quantiles_all$type == "posterior", ]
            if (verbose) {
                message("  Filtered to posterior rows: ", nrow(quantiles), " of ", nrow(quantiles_all))
            }
        } else {
            # No posterior rows found, use all rows
            quantiles <- quantiles_all
            if (verbose) {
                message("  No 'posterior' type found, using all rows")
            }
        }
    } else {
        # No type column, use all rows
        quantiles <- quantiles_all
    }

    if (verbose) {
        message("  Total rows to process: ", nrow(quantiles))
    }

    if (nrow(quantiles) == 0) {
        stop("No rows found in quantiles file")
    }

    # Check for duplicated parameters
    if ("parameter" %in% names(quantiles)) {
        duplicated_params <- quantiles$parameter[duplicated(quantiles$parameter)]
        if (length(duplicated_params) > 0) {
            warning("Found duplicated parameters in quantiles file: ",
                   paste(unique(duplicated_params), collapse = ", "),
                   "\nLater occurrences will overwrite earlier ones.")
            if (verbose) {
                dup_summary <- table(quantiles$parameter[quantiles$parameter %in% duplicated_params])
                message("  Duplicate parameter counts:")
                for (param in names(dup_summary)) {
                    message("    ", param, ": ", dup_summary[param], " occurrences")
                }
            }
        }
    }

    # Load priors as template
    if (verbose) message("Loading priors template from: ", priors_file)
    priors <- jsonlite::read_json(priors_file)

    # Create posteriors object as copy of priors
    posteriors <- priors
    # The reported CFR's prior block (priors_default v16+) is not a sampled
    # parameter: it is integrated out of the deaths likelihood, and its calibrated
    # value is 3_results/posterior/cfr_posterior.csv. Copying it here would present
    # the prior as a posterior. Staged estimation keeps it, because
    # update_priors_from_posteriors() starts from the priors.
    posteriors$mu_jt <- NULL

    # Metadata of the posterior. The priors' own build metadata (version,
    # build window, seeding notes) describes the priors, not this posterior,
    # so it is kept under priors_metadata rather than mixed in (R20).
    posteriors$metadata <- list(
        description = "Posterior distributions fitted from calibration quantiles",
        date = Sys.Date(),
        source_priors = priors_file,
        source_quantiles = quantiles_file,
        priors_metadata = priors$metadata)

    # Track fitting results
    n_updated <- 0
    n_failed <- 0
    failed_params <- character()

    # Track which parameters actually appear in the quantiles file so that
    # parameters absent from the file (and thus unchanged copies of the prior)
    # can be removed from posteriors after the loop.
    quantiles_global_params   <- character()
    quantiles_location_params <- character()  # "param_base:location"

    if (verbose) {
        message("\nProcessing ", nrow(quantiles), " posterior parameters...")
        message("------------------------------------------------")
    }

    # Process each parameter in the quantiles table
    for (i in seq_len(nrow(quantiles))) {
        param_row <- quantiles[i, ]
        param_name <- param_row$parameter

        # Get distribution type for posterior fitting.
        # Use posterior_distribution when present (allows decoupling the posterior
        # family from the prior family for parameters with uniform priors).
        # Falls back to prior_distribution for backward compatibility with CSV
        # files written before posterior_distribution was added.
        dist_type <- if ("posterior_distribution" %in% names(param_row) &&
                         !is.na(param_row$posterior_distribution) &&
                         nchar(trimws(param_row$posterior_distribution)) > 0) {
            param_row$posterior_distribution
        } else {
            param_row$prior_distribution
        }

        param_scale <- if ("param_type" %in% names(param_row)) param_row$param_type else "unknown"

        # Columns outside the estimated_parameters template carry scale
        # "unknown" (calc_model_posterior_quantiles) and are intentionally not
        # written to posteriors.json: skip them without counting a failure.
        if ("param_type" %in% names(param_row) && identical(param_scale, "unknown")) {
            next
        }

        # Determine if location-specific
        location <- param_row$location
        if (is.na(location) || location == "") {
            location <- NULL
        }

        # Get the base parameter name (without location suffix)
        if (!is.null(location) && nchar(location) > 0) {
            param_base <- .mosaic_strip_location(param_name, location)
        } else {
            param_base <- param_name
        }

        # Get quantiles
        q_low <- param_row$q0.025
        q_med <- param_row$q0.5
        q_high <- param_row$q0.975

        # Get mode if available, otherwise use median as proxy
        # Note: With small sample sizes (n<30), median is more stable than KDE mode
        if ("mode" %in% names(param_row) && !is.na(param_row$mode)) {
            mode_val <- param_row$mode
            # Check if mode is reasonable (within CI); always warn -- this is a data quality signal
            if (mode_val < q_low || mode_val > q_high) {
                message("  Warning: Mode outside CI for ", param_name,
                        " (mode=", round(mode_val, 4), ", CI=[", round(q_low, 4), ",", round(q_high, 4), "]),",
                        " using median instead")
                mode_val <- q_med
            }
        } else {
            mode_val <- q_med
            if (verbose && i == 1) {
                message("  Note: Using median as proxy for mode (more stable with small samples)")
            }
        }

        # Track which parameters appear in the quantiles file
        if (param_scale == "global") {
            quantiles_global_params <- unique(c(quantiles_global_params, param_base))
        } else if (param_scale == "location" && !is.null(location)) {
            quantiles_location_params <- unique(c(quantiles_location_params,
                                                  paste0(param_base, ":", location)))
        }

        # Skip if quantiles are missing
        if (is.na(q_low) || is.na(q_med) || is.na(q_high)) {
            if (verbose) {
                message("  Skipping ", param_name, ": missing quantiles")
            }
            n_failed <- n_failed + 1
            failed_params <- c(failed_params, param_name)
            next
        }

        # Detect near-zero-variance parameters.
        # Two distinct cases:
        #   "frozen" -- sampling flag was FALSE (user deliberately froze it)
        #   "fixed"  -- sampling flag was TRUE but posterior converged to a point
        # update_priors_from_posteriors() restores original priors for "frozen"
        # and propagates "fixed" as-is.
        relative_range <- if (abs(q_med) > 1e-10) {
            abs(q_high - q_low) / abs(q_med)
        } else {
            abs(q_high - q_low)
        }
        if (relative_range < 1e-4) {
            # Determine frozen vs fixed
            is_frozen <- param_base %in% frozen_params
            marker_type <- if (is_frozen) "frozen" else "fixed"
            tag <- if (is_frozen) "FROZEN" else "FIXED"

            if (verbose) {
                message(sprintf("  [%s] %s - near-zero variance (q_low=%.6g, q_high=%.6g); storing as point value",
                                tag, param_name, q_low, q_high))
            }
            point_marker <- list(
                distribution = marker_type,
                parameters   = list(value = q_med)
            )
            if (param_scale == "global") {
                posteriors$parameters_global[[param_base]] <- point_marker
            } else if (param_scale == "location" && !is.null(location)) {
                posteriors$parameters_location[[param_base]]$location[[location]] <- point_marker
            }
            n_updated <- n_updated + 1
            next
        }

        # Apply bounds correction based on distribution type BEFORE fitting
        # This ensures values are in the valid range for each distribution
        if (dist_type == "beta") {
            # Beta requires (0, 1) -- use 1e-10 to preserve near-zero posteriors
            # (e.g. prop_E_initial, prop_I_initial with means ~0.0001%)
            mode_val <- max(1e-10, min(1 - 1e-10, mode_val))
            q_low <- max(1e-10, min(1 - 1e-10, q_low))
            q_high <- max(1e-10, min(1 - 1e-10, q_high))

            # Ensure ordering
            if (q_low >= q_high) {
                q_low <- mode_val - 0.1
                q_high <- mode_val + 0.1
                q_low <- max(1e-10, min(1 - 1e-10, q_low))
                q_high <- max(1e-10, min(1 - 1e-10, q_high))
            }
        } else if (dist_type %in% c("gamma", "lognormal")) {
            # Gamma and lognormal require positive values
            mode_val <- max(1e-6, mode_val)
            q_low <- max(1e-6, q_low)
            q_high <- max(1e-6, q_high)

            # Ensure ordering
            if (q_low >= q_high) {
                q_low <- mode_val * 0.5
                q_high <- mode_val * 1.5
                q_low <- max(1e-6, q_low)
                q_high <- max(q_low + 1e-6, q_high)
            }
        }

        # Fit distribution based on type
        fitted_dist <- NULL
        tryCatch({
            if (dist_type == "beta") {
                fitted_dist <- fit_beta_from_ci(
                    mode_val = mode_val,
                    ci_lower = q_low,
                    ci_upper = q_high,
                    verbose = FALSE
                )
            } else if (dist_type == "gamma") {
                fitted_dist <- fit_gamma_from_ci(
                    mode_val = mode_val,
                    ci_lower = q_low,
                    ci_upper = q_high,
                    verbose = FALSE
                )
            } else if (dist_type == "lognormal") {
                fitted_dist <- fit_lognormal_from_ci(
                    mode_val = mode_val,
                    ci_lower = q_low,
                    ci_upper = q_high,
                    verbose = FALSE
                )
            } else if (dist_type == "normal") {
                fitted_dist <- fit_normal_from_ci(
                    mode_val = mode_val,
                    ci_lower = q_low,
                    ci_upper = q_high,
                    verbose = FALSE
                )
            } else if (dist_type == "uniform") {
                fitted_dist <- fit_uniform_from_ci(
                    mode_val = mode_val,
                    ci_lower = q_low,
                    ci_upper = q_high,
                    verbose = FALSE
                )
            } else if (dist_type == "truncnorm") {
                # Read hard bounds from the prior template first.
                # This preserves biological constraints in the posterior fit --
                # e.g., psi_star_a >= 0 and psi_star_k <= 0.
                # posterior_lower/upper columns override when present
                # (e.g., delta_reporting_* integer support).
                #
                # v0.28.1: When the prior is uniform (has min/max rather than a/b),
                # fall back to min/max so that the inferred truncnorm posterior
                # preserves the uniform's original support. This closes the
                # pre-v0.28.1 loophole where uniform priors were fit as unbounded
                # lognormal/normal and drifted past their original support at
                # stage 2+.
                parse_bound <- function(x) {
                    if (is.null(x)) return(NULL)
                    if (is.character(x) && trimws(x) == "Inf")  return(Inf)
                    if (is.character(x) && trimws(x) == "-Inf") return(-Inf)
                    v <- suppressWarnings(as.numeric(x))
                    if (is.na(v)) NULL else v
                }
                prior_entry <- if (!is.null(location)) {
                    priors$parameters_location[[param_base]]$location[[location]]
                } else {
                    priors$parameters_global[[param_base]]
                }
                prior_a <- parse_bound(prior_entry$parameters$a)
                if (is.null(prior_a)) prior_a <- parse_bound(prior_entry$parameters$min)
                prior_b <- parse_bound(prior_entry$parameters$b)
                if (is.null(prior_b)) prior_b <- parse_bound(prior_entry$parameters$max)

                a_bound <- if ("posterior_lower" %in% names(param_row) &&
                               !is.na(param_row$posterior_lower))
                               as.numeric(param_row$posterior_lower) else prior_a
                b_bound <- if ("posterior_upper" %in% names(param_row) &&
                               !is.na(param_row$posterior_upper))
                               as.numeric(param_row$posterior_upper) else prior_b

                fitted_dist <- fit_truncnorm_from_ci(
                    mode_val = mode_val,
                    ci_lower = q_low,
                    ci_upper = q_high,
                    a = a_bound,
                    b = b_bound,
                    verbose = FALSE
                )
            } else if (dist_type == "gompertz") {
                fitted_dist <- fit_gompertz_from_ci(
                    mode_val = mode_val,
                    ci_lower = q_low,
                    ci_upper = q_high,
                    verbose = FALSE
                )
            } else {
                if (verbose) {
                    message("  Warning: Unknown distribution type '", dist_type, "' for ", param_name)
                }
            }
        }, error = function(e) {
            if (verbose) {
                message("  Error fitting ", dist_type, " for ", param_name, ": ", e$message)
            }
            fitted_dist <<- NULL
        })

        # Handle fitting failure by marking parameter with diagnostic information
        if (is.null(fitted_dist)) {

            # Create failed marker for posteriors.json
            failed_marker <- list(
                distribution = "failed",
                parameters = list(),
                metadata = list(
                    error = "Distribution fitting failed",
                    attempted_distribution = dist_type,
                    quantiles_used = list(
                        q_low = q_low,
                        q_med = q_med,
                        q_high = q_high
                    ),
                    timestamp = as.character(Sys.time())
                )
            )

            # Insert failed marker into posteriors structure.
            # Global: create the slot if it doesn't exist yet (derived params
            # have no prior slot).
            success_marker <- FALSE
            if (param_scale == "global") {
                posteriors$parameters_global[[param_base]] <- failed_marker
                success_marker <- TRUE
            } else if (param_scale == "location" && !is.null(location)) {
                if (!is.null(posteriors$parameters_location[[param_base]])) {
                    if (!is.null(posteriors$parameters_location[[param_base]]$location[[location]])) {
                        posteriors$parameters_location[[param_base]]$location[[location]] <- failed_marker
                        success_marker <- TRUE
                    }
                }
            }

            n_failed <- n_failed + 1
            failed_params <- c(failed_params, param_name)

            if (verbose) {
                if (success_marker) {
                    message(sprintf("  [FAILED] %s - marked in posteriors.json", param_name))
                } else {
                    message(sprintf("  [FAILED] %s - could not find in structure", param_name))
                }
            }
            next
        }

        # Validate fit quality: check that fitted CI approximately covers empirical CI
        if (!is.null(fitted_dist$fitted_ci) && length(fitted_dist$fitted_ci) == 2 &&
            is.finite(q_low) && is.finite(q_high) && q_low != 0 && q_high != 0) {
            ci_ratio_low  <- fitted_dist$fitted_ci[1] / q_low
            ci_ratio_high <- fitted_dist$fitted_ci[2] / q_high
            if (!is.finite(ci_ratio_low))  ci_ratio_low  <- 1
            if (!is.finite(ci_ratio_high)) ci_ratio_high <- 1
            if (ci_ratio_low < 0.5 || ci_ratio_low > 2.0 ||
                ci_ratio_high < 0.5 || ci_ratio_high > 2.0) {
                if (verbose) {
                    message(sprintf("  [POOR FIT] %s (%s): fitted CI [%.4g, %.4g] vs empirical [%.4g, %.4g]",
                                    param_name, dist_type,
                                    fitted_dist$fitted_ci[1], fitted_dist$fitted_ci[2],
                                    q_low, q_high))
                }
            }
        }

        # Update posteriors structure based on parameter type and location
        success <- FALSE

        # Create properly structured distribution object.
        # Strip fitted diagnostics (fitted_mode, fitted_ci, etc.) so that only
        # the canonical distribution parameters are persisted.  This keeps
        # posteriors.json clean for downstream use as priors in staged estimation.
        core_fields <- .dist_core_fields[[dist_type]]
        clean_params <- if (!is.null(core_fields)) {
            fitted_dist[intersect(names(fitted_dist), core_fields)]
        } else {
            fitted_dist
        }
        # A truncated lognormal prior (lower/upper, e.g. zeta_ratio >= 1) gets
        # a posterior fitted in the same truncated family: its draws are
        # truncated, so an untruncated fit carrying the bound would truncate
        # twice. The bounds are persisted so posteriors.json keeps the support.
        if (dist_type == "lognormal") {
            tmpl <- if (param_scale == "global") {
                priors$parameters_global[[param_base]]
            } else if (!is.null(location)) {
                priors$parameters_location[[param_base]]$location[[location]]
            }
            b_lo <- tmpl$parameters$lower
            b_hi <- tmpl$parameters$upper
            if (!is.null(b_lo) || !is.null(b_hi)) {
                tfit <- tryCatch(.fit_truncated_lognormal_ci(q_low, q_high, lower = b_lo,
                                                             upper = b_hi),
                                 error = function(e) NULL)
                if (!is.null(tfit)) {
                    clean_params$meanlog <- tfit$meanlog
                    clean_params$sdlog <- tfit$sdlog
                }
                if (!is.null(b_lo)) clean_params$lower <- b_lo
                if (!is.null(b_hi)) clean_params$upper <- b_hi
            }
        }
        structured_dist <- list(
            distribution = dist_type,
            parameters = clean_params
        )

        if (param_scale == "global") {
            # Update global parameter. If the slot does not exist in the
            # priors template (e.g. derived parameters like zeta_2 and
            # decay_days_long that have no independent prior), create it
            # dynamically -- the fitted posterior is a meaningful summary
            # computed from the derived sample values.
            posteriors$parameters_global[[param_base]] <- structured_dist
            success <- TRUE
        } else if (param_scale == "location" && !is.null(location)) {
            # Update location-specific parameter
            if (!is.null(posteriors$parameters_location[[param_base]])) {
                # Parameter structure exists - add or update location
                if (!is.null(posteriors$parameters_location[[param_base]]$location[[location]])) {
                    # Location exists - update it
                    posteriors$parameters_location[[param_base]]$location[[location]] <- structured_dist
                    success <- TRUE
                } else {
                    # Location doesn't exist in template -- add it
                    posteriors$parameters_location[[param_base]]$location[[location]] <- structured_dist
                    success <- TRUE
                }
            } else {
                # Parameter doesn't exist in priors template -- create dynamically
                if (verbose) {
                    message(sprintf("  Adding new parameter '%s' to posteriors structure", param_base))
                }

                # Initialize parameter structure with location slot
                posteriors$parameters_location[[param_base]] <- list(
                    location = list()
                )

                # Add the fitted distribution for this location
                posteriors$parameters_location[[param_base]]$location[[location]] <- structured_dist
                success <- TRUE
            }
        }

        if (success) {
            n_updated <- n_updated + 1
            if (verbose && (n_updated %% 10 == 0 || n_updated == 1)) {
                message("  Updated ", n_updated, " parameters...")
            }
        } else {
            n_failed <- n_failed + 1
            failed_params <- c(failed_params, param_name)
            if (verbose) {
                message("  Warning: Could not find ", param_name, " in posteriors structure")
            }
        }
    }

    # -------------------------------------------------------------------------
    # Remove parameters that were never in the quantiles file.
    # posteriors was initialised as a full copy of priors, so any parameter
    # absent from the quantiles CSV would otherwise appear in the output JSON
    # with its prior distribution unchanged, causing the distribution plot to
    # draw both a "prior" curve and an identical "posterior" curve.
    # -------------------------------------------------------------------------

    # Global parameters not in quantiles file
    for (param in setdiff(names(posteriors$parameters_global), quantiles_global_params)) {
        posteriors$parameters_global[[param]] <- NULL
    }

    # Location-specific parameters not in quantiles file
    for (pb in names(posteriors$parameters_location)) {
        locs_in_quantiles <- sub(paste0("^", pb, ":"), "",
                                 grep(paste0("^", pb, ":"), quantiles_location_params, value = TRUE))
        locs_to_remove <- setdiff(names(posteriors$parameters_location[[pb]]$location),
                                  locs_in_quantiles)
        for (loc in locs_to_remove) {
            posteriors$parameters_location[[pb]]$location[[loc]] <- NULL
        }
        if (length(posteriors$parameters_location[[pb]]$location) == 0) {
            posteriors$parameters_location[[pb]] <- NULL
        }
    }

    n_pruned <- length(setdiff(names(priors$parameters_global), names(posteriors$parameters_global)))
    if (verbose && n_pruned > 0) {
        message("  Removed ", n_pruned, " global parameters absent from quantiles file (not sampled)")
    }

    # Write posteriors to JSON
    output_file <- file.path(output_dir, "posteriors.json")
    if (verbose) {
        message("\n------------------------------------------------")
        message("Writing posteriors to: ", output_file)
    }

    # Post-process JSON with auto_unbox = TRUE to remove single-element arrays.
    # digits = NA preserves full numerical precision; fitted posterior shape
    # parameters can be very small (e.g. Beta(0.5, 99.5) for rare-event IC
    # compartments, or small sdlog for tight lognormal fits) and digits < NA
    # silently rounds them to 0. posteriors.json is consumed by
    # update_priors_from_posteriors, plot_model_posteriors_detail, and
    # plot_model_distributions, all of which require exact values.
    json_content <- jsonlite::toJSON(posteriors, auto_unbox = TRUE, pretty = TRUE, digits = NA)

    # Write JSON directly (already prettified)
    writeLines(json_content, output_file)

    # Summary
    if (verbose) {
        message("\n=== Summary ===")
        message("Parameters updated: ", n_updated)
        message("Parameters failed: ", n_failed)
        if (n_failed > 0) {
            message("Failed parameters: ", paste(failed_params, collapse = ", "))
        }
        message("Output file: ", output_file)
        message("\n\u2713 Posterior distributions calculation complete")
    }

    # Return results
    invisible(list(
        posteriors = posteriors,
        n_parameters_updated = n_updated,
        n_parameters_failed = n_failed,
        failed_parameters = failed_params,
        output_file = output_file
    ))
}
