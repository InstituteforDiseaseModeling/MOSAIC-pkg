#' Infer posterior fitting family from a uniform prior's bounds
#'
#' Uses the parameter domain encoded in min/max to select the natural
#' distributional family for posterior fitting when the prior is uniform.
#'
#' v0.28.1: The non-Beta branch returns \code{"truncnorm"} instead of
#' \code{"lognormal"} / \code{"normal"}. Truncnorm preserves the uniform's
#' `[min, max]` support through the posterior fit and across all subsequent
#' calibration stages (family-match guard in update_priors_from_posteriors.R).
#' Previously, uniform priors on non-`[0,1]` supports were fit as
#' unbounded Lognormal or Normal, silently erasing the prior's bounds in
#' stage-2+ posteriors.
#'
#' Bound plumbing: \code{calc_model_posterior_distributions.R} falls back to
#' \code{min}/\code{max} when the truncnorm \code{a}/\code{b} fields are absent
#' on the prior entry, so no changes are needed to the uniform priors
#' themselves.
#'
#' @param prior_entry A prior list with \code{$parameters$min} and \code{$parameters$max}.
#' @return Character string: \code{"beta"} (for proportion-valued priors) or
#'   \code{"truncnorm"} (for any other finite bounded support).
#' @keywords internal
.infer_posterior_family_uniform <- function(prior_entry) {
    p <- prior_entry$parameters
    # Defensive: uniform priors without min/max can't drive domain inference.
    # Fall back to truncnorm (which is always bound-preserving when bounds are
    # recoverable, and harmless when they aren't — fit_truncnorm_from_ci will
    # use NULL/Inf bounds and degenerate to normal-like behavior).
    if (is.null(p$min) || is.null(p$max)) return("truncnorm")
    lo <- suppressWarnings(as.numeric(p$min))
    hi <- suppressWarnings(as.numeric(p$max))
    if (length(lo) != 1L || length(hi) != 1L) return("truncnorm")
    if (is.finite(lo) && lo >= 0 && is.finite(hi) && hi <= 1) {
        "beta"
    } else {
        "truncnorm"
    }
}


#' Calculate Prior and Posterior Quantiles with KL Divergence
#'
#' Calculates quantiles for both prior (all simulations) and posterior (weighted best subset)
#' distributions, with the KL divergence of the posterior from the prior.
#'
#' @param results Data frame with calibration results containing parameter columns
#'   and index columns (is_finite, is_retained, is_best_subset)
#' @param probs Numeric vector of quantile probabilities (default: c(0.025, 0.25, 0.5, 0.75, 0.975))
#' @param output_dir Directory path to save results (default: "./results")
#' @param priors Optional priors list (as returned by \code{get_location_priors}).
#'   When provided, prior distribution families are read from this object instead of
#'   the static \code{estimated_parameters} lookup. This ensures posterior fitting
#'   uses the actual prior family, which is critical for staged estimation with
#'   country-specific priors. When NULL (default), falls back to the static lookup
#'   for backward compatibility.
#' @param subset_col Character name of the boolean subset-membership column to
#'   use when computing posterior quantiles. Defaults to \code{"is_best_subset"}
#'   (tier-selected subset). Pass \code{"is_best_subset_opt"} to drive the
#'   posterior from the optimizer-refined subset.
#' @param weight_col Character name of the per-row weight column paired with
#'   \code{subset_col}. Defaults to \code{"weight_best"}.
#' @param verbose Logical; print progress messages (default: TRUE)
#'
#' @return Data frame with both prior and posterior quantiles plus KL divergence
#'
#' @details
#' The function:
#' 1. Calculates unweighted quantiles from ALL finite simulations (prior)
#' 2. Calculates weighted quantiles from best subset (posterior)
#' 3. Computes the information gain KL(posterior || prior) (no cap) from a
#'    weighted kernel density estimate of the posterior and a KDE of the prior,
#'    integrated on a grid over the posterior's own support so that the
#'    estimate is not limited by grid resolution. Strictly positive parameters
#'    are evaluated on the log scale when that reduces the prior's skewness (KL
#'    is invariant to monotone reparameterisation). For a Uniform prior and a
#'    Gaussian posterior of standard deviation \eqn{s} relative to the prior
#'    range this is \eqn{-\frac{1}{2}\log(2\pi e s^2)}{-0.5 log(2 pi e s^2)}.
#'    The posterior KDE bandwidth biases it slightly low (about 0.03-0.1 nats
#'    at 100-plus draws)
#' 4. Returns both prior and posterior rows with a 'type' identifier
#' 5. KL divergence appears only in posterior rows
#'
#' @seealso \code{\link{weighted_quantiles}}, \code{\link{calc_model_ess}}
#' @export
calc_model_posterior_quantiles <- function(results,
                                         probs = c(0.025, 0.25, 0.5, 0.75, 0.975),
                                         output_dir = "./results",
                                         priors = NULL,
                                         subset_col = "is_best_subset",
                                         weight_col = "weight_best",
                                         verbose = TRUE) {

    if (verbose) message("Calculating prior and posterior parameter quantiles...")

    # Validate inputs
    if (!is.data.frame(results) || nrow(results) == 0) {
        stop("Results must be a non-empty data frame")
    }

    required_cols <- c("is_finite", "is_retained", subset_col, weight_col)
    missing_cols <- setdiff(required_cols, names(results))
    if (length(missing_cols) > 0) {
        stop("Missing required columns: ", paste(missing_cols, collapse = ", "))
    }

    # Create output directory if needed
    if (!dir.exists(output_dir)) {
        dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    }

    # Load estimated parameters template
    data(estimated_parameters, package = "MOSAIC", envir = environment())

    # -----------------------------------------------------------------------
    # Helper: look up actual prior entry from the priors object.
    # Returns NULL when priors is not provided (falls back to static lookup).
    # -----------------------------------------------------------------------
    .lookup_prior_entry <- function(param_base, iso = NULL) {
        if (is.null(priors)) return(NULL)
        if (is.null(iso) || iso == "") {
            priors$parameters_global[[param_base]]
        } else {
            priors$parameters_location[[param_base]]$location[[iso]]
        }
    }


    # Helper function to calculate mode from KDE
    calc_mode_kde <- function(samples, weights = NULL) {
        tryCatch({
            # Remove non-finite values
            samples <- samples[is.finite(samples)]

            if (length(samples) == 0) {
                return(NA_real_)
            }

            # Handle constant values
            if (length(unique(samples)) == 1) {
                return(unique(samples))
            }

            # Calculate KDE
            if (!is.null(weights) && length(weights) == length(samples)) {
                # Normalize weights
                weights <- weights / sum(weights)
                # Suppress expected warning about bandwidth not using weights (known R limitation)
                kde <- suppressWarnings(density(samples, weights = weights, n = 512))
            } else {
                kde <- density(samples, n = 512)
            }

            # Find the peak (mode)
            mode_idx <- which.max(kde$y)
            mode_val <- kde$x[mode_idx]

            # Clamp to observed data range: Gaussian kernel can bleed outside
            # [min, max] for boundary-concentrated distributions (e.g. discrete
            # integers piled at 0), producing an artifact like mode = -0.0012.
            mode_val <- max(min(samples), min(max(samples), mode_val))

            return(mode_val)

        }, error = function(e) {
            return(NA_real_)
        })
    }

    # Get parameter columns from results, excluding metadata columns
    exclude_cols <- c("sim", "iter", "seed_sim", "seed_iter", "likelihood", "aic", "delta_aic",
                     "weight_all", "weight_retained", "weight_best", "weight_best_opt",
                     "is_finite", "is_valid", "is_outlier", "is_retained",
                     "is_best_subset", "is_best_subset_opt", "is_best_model", "best_subset_B")

    # Also exclude columns that are not estimated parameters
    all_cols <- names(results)
    # ^ll_: per-location log-likelihood diagnostics (control$likelihood$save_ll_locations)
    non_param_patterns <- c("^N_j_initial", "^time", "^timestamp", "^retained", "^converged", "^ll_")
    additional_exclude <- all_cols[grepl(paste(non_param_patterns, collapse = "|"), all_cols)]
    exclude_cols <- c(exclude_cols, additional_exclude)

    # Convert initial condition counts to proportions
    initial_condition_patterns <- c("^S_j_initial", "^E_j_initial", "^I_j_initial", "^R_j_initial", "^V1_j_initial", "^V2_j_initial")
    initial_cols <- all_cols[grepl(paste(initial_condition_patterns, collapse = "|"), all_cols)]

    if (length(initial_cols) > 0) {
        if (verbose) {
            message("Converting initial condition counts to proportions for ", length(initial_cols), " variables")
        }

        for (col in initial_cols) {
            # Extract location suffix (e.g., "_ETH" from "S_j_initial_ETH")
            location_suffix <- gsub(".*(_[A-Z]{3})$", "\\1", col)
            n_col <- paste0("N_j_initial", location_suffix)

            if (n_col %in% all_cols) {
                # Create proportion column name
                # Handle both patterns: S_j_initial, V1_j_initial, etc.
                prop_col <- gsub("^([A-Z]+[0-9]*)_j_initial", "prop_\\1_initial", col)

                # Calculate proportions
                results[[prop_col]] <- results[[col]] / results[[n_col]]

                if (verbose && any(is.finite(results[[prop_col]]))) {
                    prop_range <- range(results[[prop_col]], na.rm = TRUE)
                    message("  ", col, " -> ", prop_col, " (range: ",
                           round(prop_range[1], 4), " - ", round(prop_range[2], 4), ")")
                }
            }
        }

        # Add proportion columns to parameter list and exclude original count columns
        prop_cols <- gsub("^([A-Z]+[0-9]*)_j_initial", "prop_\\1_initial", initial_cols)
        exclude_cols <- c(exclude_cols, initial_cols)  # Exclude original count columns

        # Update all_cols to include the new proportion columns
        all_cols <- names(results)
    }

    param_cols <- setdiff(all_cols, exclude_cols)

    if (length(param_cols) == 0) {
        stop("No parameter columns found in results")
    }

    # Identify location patterns for multi-location handling
    location_suffixes <- unique(gsub(".*_([A-Z]{3})$", "\\1", param_cols[grepl("_[A-Z]{3}$", param_cols)]))

    if (verbose) {
        message("Parameter columns identified: ", length(param_cols))
        if (length(location_suffixes) > 0) {
            message("Locations detected: ", paste(location_suffixes, collapse = ", "))
        }
    }

    # Initialize results structure
    quantile_names <- paste0("q", probs)

    # Create parameter inventory based on estimated_parameters template
    param_inventory <- data.frame(
        parameter = character(0),
        display_name = character(0),
        category = character(0),
        scale = character(0),
        location = character(0),
        distribution = character(0),
        posterior_distribution = character(0),
        posterior_lower = numeric(0),
        posterior_upper = numeric(0),
        stringsAsFactors = FALSE
    )

    # Build parameter inventory following estimated_parameters order.
    # Pre-allocate a list and combine once to avoid O(n^2) rbind copies.
    has_post_dist  <- "posterior_distribution" %in% names(estimated_parameters)
    has_post_lower <- "posterior_lower"        %in% names(estimated_parameters)
    has_post_upper <- "posterior_upper"        %in% names(estimated_parameters)

    max_rows      <- nrow(estimated_parameters) * max(length(location_suffixes), 1L)
    inventory_rows <- vector("list", max_rows)
    inv_idx <- 0L

    for (i in seq_len(nrow(estimated_parameters))) {
        param_base <- estimated_parameters$parameter_name[i]
        scale      <- estimated_parameters$scale[i]

        if (scale == "global") {
            if (param_base %in% param_cols) {
                inv_idx <- inv_idx + 1L

                # Use actual prior family when priors are provided (issue #64 fix).
                # Fall back to static estimated_parameters lookup for backward compat.
                prior_entry   <- .lookup_prior_entry(param_base)
                actual_family <- if (!is.null(prior_entry) && !is.null(prior_entry$distribution)) {
                    tolower(prior_entry$distribution)
                } else {
                    NULL
                }
                static_dist <- estimated_parameters$distribution[i]
                static_post <- if (has_post_dist) estimated_parameters$posterior_distribution[i] else static_dist

                prior_dist <- if (!is.null(actual_family)) actual_family else static_dist
                # Posterior fitting family:
                #   - Non-uniform informative priors: fit in the prior's own family
                #   - Uniform priors: infer family from parameter domain (bounds)
                #   - No priors object: fall back to static lookup
                post_dist <- if (!is.null(actual_family) && actual_family != "uniform") {
                    actual_family
                } else if (!is.null(prior_entry) && actual_family == "uniform") {
                    .infer_posterior_family_uniform(prior_entry)
                } else {
                    static_post
                }

                inventory_rows[[inv_idx]] <- data.frame(
                    parameter              = param_base,
                    display_name           = estimated_parameters$display_name[i],
                    category               = estimated_parameters$category[i],
                    scale                  = scale,
                    location               = "",
                    distribution           = prior_dist,
                    posterior_distribution  = post_dist,
                    posterior_lower        = if (has_post_lower) estimated_parameters$posterior_lower[i]        else NA_real_,
                    posterior_upper        = if (has_post_upper) estimated_parameters$posterior_upper[i]        else NA_real_,
                    stringsAsFactors = FALSE
                )
            }
        } else if (scale == "location") {
            for (iso in location_suffixes) {
                param_name_full <- paste0(param_base, "_", iso)
                if (param_name_full %in% param_cols) {
                    inv_idx <- inv_idx + 1L

                    prior_entry   <- .lookup_prior_entry(param_base, iso)
                    actual_family <- if (!is.null(prior_entry) && !is.null(prior_entry$distribution)) {
                        tolower(prior_entry$distribution)
                    } else {
                        NULL
                    }
                    static_dist <- estimated_parameters$distribution[i]
                    static_post <- if (has_post_dist) estimated_parameters$posterior_distribution[i] else static_dist

                    prior_dist <- if (!is.null(actual_family)) actual_family else static_dist
                    post_dist <- if (!is.null(actual_family) && actual_family != "uniform") {
                        actual_family
                    } else if (!is.null(prior_entry) && actual_family == "uniform") {
                        .infer_posterior_family_uniform(prior_entry)
                    } else {
                        static_post
                    }

                    inventory_rows[[inv_idx]] <- data.frame(
                        parameter              = param_name_full,
                        display_name           = paste(estimated_parameters$display_name[i], iso),
                        category               = estimated_parameters$category[i],
                        scale                  = scale,
                        location               = iso,
                        distribution           = prior_dist,
                        posterior_distribution  = post_dist,
                        posterior_lower        = if (has_post_lower) estimated_parameters$posterior_lower[i]        else NA_real_,
                        posterior_upper        = if (has_post_upper) estimated_parameters$posterior_upper[i]        else NA_real_,
                        stringsAsFactors = FALSE
                    )
                }
            }
        }
    }

    param_inventory <- if (inv_idx > 0L) {
        do.call(rbind, inventory_rows[seq_len(inv_idx)])
    } else {
        param_inventory  # return empty frame as initialised
    }

    # Add any remaining parameters not in estimated_parameters template.
    # These get scale = "unknown" and are intentionally excluded from posteriors.json.
    remaining_params <- setdiff(param_cols, param_inventory$parameter)
    if (length(remaining_params) > 0) {
        remaining_rows <- lapply(remaining_params, function(param) {
            data.frame(
                parameter              = param,
                display_name           = param,
                category               = "other",
                scale                  = "unknown",
                location               = "",
                distribution           = "unknown",
                posterior_distribution = NA_character_,
                posterior_lower        = NA_real_,
                posterior_upper        = NA_real_,
                stringsAsFactors       = FALSE
            )
        })
        param_inventory <- rbind(param_inventory, do.call(rbind, remaining_rows))
    }

    if (verbose) {
        message("Parameter inventory created: ", nrow(param_inventory), " parameters")
    }

    # Initialize results dataframe - will have 2x rows (prior + posterior for each param)
    total_rows <- nrow(param_inventory) * 2
    quantile_results <- data.frame(
        parameter = character(total_rows),
        display_name = character(total_rows),
        category = character(total_rows),
        scale = character(total_rows),
        iso_code = character(total_rows),
        distribution = character(total_rows),
        posterior_distribution = character(total_rows),
        posterior_lower = rep(NA_real_, total_rows),
        posterior_upper = rep(NA_real_, total_rows),
        type = character(total_rows),  # "prior" or "posterior"
        mean = numeric(total_rows),
        sd = numeric(total_rows),
        mode = numeric(total_rows),
        kl = numeric(total_rows),      # KL divergence (NA for prior rows)
        stringsAsFactors = FALSE
    )

    # Initialize quantile columns
    for (qname in quantile_names) {
        quantile_results[[qname]] <- NA_real_
    }

    # Get indices for different subsets
    all_finite_idx <- results$is_finite
    best_subset_idx <- as.logical(results[[subset_col]])
    best_subset_weights <- results[[weight_col]][best_subset_idx]

    # The weighted KDE behind the posterior KL needs a Kish n_eff >= 2 (its
    # bandwidth is undefined below that), so a near-degenerate posterior gives
    # KL = NA for every parameter. Say so once rather than leave a column of NAs.
    w_ok <- best_subset_weights[is.finite(best_subset_weights) & best_subset_weights >= 0]
    if (length(w_ok) && sum(w_ok) > 0) {
        w_ok <- w_ok / sum(w_ok)
        n_eff_post <- 1 / sum(w_ok^2)
        if (n_eff_post < 2) {
            warning(sprintf(paste0("calc_model_posterior_quantiles: posterior weights ('%s') ",
                                   "have Kish n_eff = %.2f < 2, so the weighted-KDE KL ",
                                   "divergence is NA for the posterior rows."),
                            weight_col, n_eff_post), call. = FALSE)
        }
    }

    if (verbose) {
        message("Computing prior and posterior quantiles for ", nrow(param_inventory), " parameters...")
        message("All finite simulations (prior): ", sum(all_finite_idx), " models")
        message("Best subset (posterior): ", sum(best_subset_idx), " models")
    }

    # Process each parameter
    row_idx <- 0
    for (i in seq_len(nrow(param_inventory))) {
        param_name <- param_inventory$parameter[i]

        if (!param_name %in% names(results)) {
            if (verbose) message("Warning: Parameter not found in results: ", param_name)
            # Still need to increment row index
            row_idx <- row_idx + 2
            next
        }

        # Get parameter values
        all_values <- results[[param_name]]

        # PRIOR: All finite simulations (unweighted)
        row_idx <- row_idx + 1
        prior_values <- all_values[all_finite_idx]
        prior_values <- prior_values[is.finite(prior_values)]

        if (length(prior_values) > 0) {
            # Fill in metadata
            quantile_results$parameter[row_idx] <- param_inventory$parameter[i]
            quantile_results$display_name[row_idx] <- param_inventory$display_name[i]
            quantile_results$category[row_idx] <- param_inventory$category[i]
            quantile_results$scale[row_idx] <- param_inventory$scale[i]
            quantile_results$iso_code[row_idx] <- param_inventory$location[i]
            quantile_results$distribution[row_idx] <- param_inventory$distribution[i]
            quantile_results$posterior_distribution[row_idx] <- param_inventory$posterior_distribution[i]
            quantile_results$posterior_lower[row_idx] <- param_inventory$posterior_lower[i]
            quantile_results$posterior_upper[row_idx] <- param_inventory$posterior_upper[i]
            quantile_results$type[row_idx] <- "prior"
            quantile_results$kl[row_idx] <- NA_real_  # No KL for prior row

            # Calculate unweighted statistics
            quantile_results$mean[row_idx] <- mean(prior_values)
            quantile_results$sd[row_idx] <- ifelse(length(prior_values) > 1, sd(prior_values), 0)
            quantile_results$mode[row_idx] <- calc_mode_kde(prior_values)

            # Calculate unweighted quantiles
            if (length(unique(prior_values)) <= 1) {
                # Constant parameter
                constant_value <- prior_values[1]
                for (qname in quantile_names) {
                    quantile_results[[qname]][row_idx] <- constant_value
                }
            } else {
                # Calculate quantiles
                quantiles <- quantile(prior_values, probs = probs)
                for (j in seq_along(probs)) {
                    quantile_results[[quantile_names[j]]][row_idx] <- quantiles[j]
                }
            }
        }

        # POSTERIOR: Best subset (weighted)
        row_idx <- row_idx + 1
        posterior_values <- all_values[best_subset_idx]
        posterior_weights <- best_subset_weights
        valid_idx <- is.finite(posterior_values) & is.finite(posterior_weights)

        if (sum(valid_idx) > 0) {
            posterior_values_valid <- posterior_values[valid_idx]
            weights_valid <- posterior_weights[valid_idx]

            # Fill in metadata
            quantile_results$parameter[row_idx] <- param_inventory$parameter[i]
            quantile_results$display_name[row_idx] <- param_inventory$display_name[i]
            quantile_results$category[row_idx] <- param_inventory$category[i]
            quantile_results$scale[row_idx] <- param_inventory$scale[i]
            quantile_results$iso_code[row_idx] <- param_inventory$location[i]
            quantile_results$distribution[row_idx] <- param_inventory$distribution[i]
            quantile_results$posterior_distribution[row_idx] <- param_inventory$posterior_distribution[i]
            quantile_results$posterior_lower[row_idx] <- param_inventory$posterior_lower[i]
            quantile_results$posterior_upper[row_idx] <- param_inventory$posterior_upper[i]
            quantile_results$type[row_idx] <- "posterior"

            # Calculate KL divergence if we have both prior and posterior
            if (length(prior_values) > 0 && length(posterior_values_valid) > 0) {
                kl_value <- .mosaic_posterior_kl(prior_values, posterior_values_valid, weights_valid)
                quantile_results$kl[row_idx] <- kl_value
            } else {
                quantile_results$kl[row_idx] <- NA_real_
            }

            # Calculate weighted statistics
            weighted_mean <- weighted.mean(posterior_values_valid, weights_valid)
            quantile_results$mean[row_idx] <- weighted_mean

            # Calculate weighted standard deviation
            if (length(posterior_values_valid) > 1 && length(unique(posterior_values_valid)) > 1) {
                weighted_var <- sum(weights_valid * (posterior_values_valid - weighted_mean)^2) / sum(weights_valid)
                weighted_sd <- sqrt(weighted_var)
                quantile_results$sd[row_idx] <- weighted_sd
            } else {
                quantile_results$sd[row_idx] <- 0
            }

            # Calculate mode from weighted KDE
            quantile_results$mode[row_idx] <- calc_mode_kde(posterior_values_valid, weights_valid)

            # Calculate weighted quantiles
            if (length(unique(posterior_values_valid)) <= 1) {
                # Constant parameter
                constant_value <- posterior_values_valid[1]
                for (qname in quantile_names) {
                    quantile_results[[qname]][row_idx] <- constant_value
                }
            } else {
                # Calculate weighted quantiles
                quantiles <- MOSAIC::weighted_quantiles(posterior_values_valid, weights_valid, probs)
                for (j in seq_along(probs)) {
                    quantile_results[[quantile_names[j]]][row_idx] <- quantiles[j]
                }
            }
        }
    }

    # Remove any empty rows (if parameters were missing)
    quantile_results <- quantile_results[quantile_results$parameter != "", ]

    # Rename columns for output consistency
    output_df <- quantile_results
    names(output_df)[names(output_df) == "scale"] <- "param_type"
    names(output_df)[names(output_df) == "iso_code"] <- "location"
    names(output_df)[names(output_df) == "distribution"] <- "prior_distribution"
    names(output_df)[names(output_df) == "display_name"] <- "description"
    # posterior_distribution, posterior_lower, posterior_upper pass through unchanged

    # Save quantiles as CSV
    output_file <- file.path(output_dir, "posterior_quantiles.csv")
    write.csv(output_df, output_file, row.names = FALSE)

    if (verbose) {
        n_params <- length(unique(output_df$parameter))
        n_prior <- sum(output_df$type == "prior")
        n_posterior <- sum(output_df$type == "posterior")
        mean_kl <- mean(output_df$kl[output_df$type == "posterior"], na.rm = TRUE)

        message("Results saved:")
        message("  File: ", basename(output_file))
        message("  Parameters: ", n_params)
        message("  Prior rows: ", n_prior)
        message("  Posterior rows: ", n_posterior)
        message("  Mean KL divergence: ", round(mean_kl, 3))
    }

    # Return results
    output_df
}

#' KL divergence of a weighted posterior sample from the prior sample
#'
#' Information gain KL(posterior || prior) = \eqn{\int p \log(p/q)} from a
#' weighted kernel density estimate \eqn{p} of the posterior draws and an
#' unweighted KDE \eqn{q} of the prior draws, computed by
#' \code{.kl_divergence_kde()} (the core of \code{calc_kl_divergence()}).
#'
#' The posterior bandwidth is the weighted Silverman rule on the weighted SD
#' and IQR with the Kish effective sample size \eqn{n_{eff} = 1/\sum w_i^2}.
#' An unweighted bandwidth takes the spread of the draws rather than of the
#' posterior, so importance weights concentrated on a few draws spread over
#' the prior were smoothed back towards the prior (point-mass weights on a
#' U(0,1) prior gave KL ~0.85). The integral is evaluated on a grid over the
#' posterior's own support, where the integrand is non-zero. Because KL is
#' invariant under a monotone reparameterisation, a strictly positive
#' parameter is evaluated on the log scale when that makes the prior draws
#' less skewed, which keeps a single KDE bandwidth appropriate for
#' heavy-tailed (lognormal, gamma) priors.
#'
#' Non-finite draws are dropped (with their weights). Returns \code{NA_real_}
#' when either sample has fewer than 10 finite draws, 0 for identical
#' constants, and \code{NA_real_} for different constants or when the
#' posterior weights have Kish effective sample size below 2.
#'
#' @param prior_samples Numeric prior draws (unweighted).
#' @param posterior_samples Numeric posterior draws.
#' @param posterior_weights Optional non-negative weights aligned with
#'   \code{posterior_samples}.
#' @param n_grid Integer minimum number of grid points over the posterior support.
#' @return Numeric scalar.
#' @keywords internal
#' @noRd
.mosaic_posterior_kl <- function(prior_samples, posterior_samples, posterior_weights = NULL,
                                 n_grid = 1024L) {
    prior_samples <- prior_samples[is.finite(prior_samples)]
    keep <- is.finite(posterior_samples)
    if (is.null(posterior_weights)) {
        posterior_weights <- rep(1, length(posterior_samples))
    } else if (length(posterior_weights) != length(posterior_samples)) {
        stop("posterior_weights must be aligned with posterior_samples")
    }
    keep <- keep & is.finite(posterior_weights) & posterior_weights >= 0
    posterior_samples <- posterior_samples[keep]
    posterior_weights <- posterior_weights[keep]

    if (length(prior_samples) < 10 || length(posterior_samples) < 10 ||
        sum(posterior_weights) <= 0) {
        return(NA_real_)
    }
    posterior_weights <- posterior_weights / sum(posterior_weights)

    prior_const <- length(unique(prior_samples)) == 1
    post_const  <- length(unique(posterior_samples)) == 1
    if (prior_const && post_const) {
        return(if (unique(prior_samples) == unique(posterior_samples)) 0 else NA_real_)
    }
    if (prior_const || post_const) return(NA_real_)

    skew <- function(x) {
        s <- stats::sd(x)
        if (!is.finite(s) || s == 0) return(Inf)
        abs(mean((x - mean(x))^3)) / s^3
    }
    if (min(prior_samples) > 0 && min(posterior_samples) > 0 &&
        skew(log(prior_samples)) < skew(prior_samples)) {
        prior_samples     <- log(prior_samples)
        posterior_samples <- log(posterior_samples)
    }

    tryCatch(.kl_divergence_kde(posterior_samples, posterior_weights,
                                prior_samples, rep(1, length(prior_samples)),
                                n_grid = n_grid),
             error = function(e) NA_real_)
}
