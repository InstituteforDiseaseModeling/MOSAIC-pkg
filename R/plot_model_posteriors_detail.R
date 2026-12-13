#' Plot Detailed Prior to Posterior Distributions
#'
#' Creates detailed multi-panel visualizations showing the progression from prior
#' to posterior distributions: all valid draws, the posterior over them (weight_all)
#' and the ensemble members, with ESS and KL metrics.
#'
#' @param quantiles_file Path to the posterior_quantiles.csv file from calc_model_posterior_quantiles
#' @param results_file Path to samples.parquet file containing all simulation results
#' @param priors_file Path to priors.json file
#' @param posteriors_file Path to posteriors.json file (optional, for theoretical distributions)
#' @param diagnostics_file Path to convergence_diagnostics.json file (optional, for ESS values)
#' @param output_dir Directory to save plots (default: "./results/plots")
#' @param subset_col Character name of the boolean subset-membership column used
#'   to select the "best subset" panel of the detailed posterior plot. Defaults
#'   to \code{"is_best_subset"}. Pass \code{"is_best_subset_opt"} to plot the
#'   optimizer-refined subset.
#' @param weight_col Character name of the per-row weight column paired with
#'   \code{subset_col}. Defaults to \code{"weight_best"}.
#' @param verbose Logical; print progress messages (default: TRUE)
#' @param locations Optional character vector of ISO codes selecting which
#'   outputs to draw: \code{NULL} (default) draws the global pages and every
#'   location, \code{character(0)} draws only the global pages, and a vector of
#'   codes draws only those locations. Lets a caller split the work across
#'   processes; see \code{\link{render_MOSAIC_figures}}.
#'
#' @return List of plot filenames created (invisible)
#'
#' @examples
#' \dontrun{
#' dir_output <- "~/MOSAIC/output/ETH_fixed"   # a run_MOSAIC() output directory
#' plot_model_posteriors_detail(
#'   quantiles_file = file.path(dir_output, "2_calibration", "posterior", "posterior_quantiles.csv"),
#'   results_file = file.path(dir_output, "2_calibration", "samples.parquet"),
#'   priors_file = file.path(dir_output, "1_inputs", "priors.json"),
#'   posteriors_file = file.path(dir_output, "2_calibration", "posterior", "posteriors.json"),
#'   output_dir = file.path(tempdir(), "posterior_detail")
#' )
#' }
#'
#' @export
plot_model_posteriors_detail <- function(quantiles_file,
                                 results_file,
                                 priors_file,
                                 posteriors_file = NULL,
                                 diagnostics_file = NULL,
                                 output_dir = "./results/plots",
                                 subset_col = "is_best_subset",
                                 weight_col = "weight_best",
                                 verbose = TRUE,
                                 locations = NULL) {

  # All required packages loaded via NAMESPACE

  # MOSAIC color palette
  prior_color <- "#4a4a4a"      # Dark gray
  posterior_color <- "#1f77b4"  # Blue (BFRS)

  # PLOT 2 below recomputes `locations` from the artifacts, so capture the
  # caller's request first. See the block that consumes render_locations.
  render_locations <- locations
  render_global    <- is.null(locations) || length(locations) == 0L

  if (verbose) cat("Loading data files...\n")

  # Load quantiles data
  if (!file.exists(quantiles_file)) {
    stop("Quantiles file not found: ", quantiles_file)
  }
  quantiles_df <- read.csv(quantiles_file, stringsAsFactors = FALSE)

  # Ensure kl column exists (safety check for older CSV files)
  if (!"kl" %in% names(quantiles_df)) {
    quantiles_df$kl <- NA_real_
    warning("'kl' column missing from quantiles file - added with NA values")
  }

  # Load results data
  if (!file.exists(results_file)) {
    stop("Results file not found: ", results_file)
  }
  results_full <- arrow::read_parquet(results_file)

  # Access different subsets
  if (!subset_col %in% names(results_full)) {
    stop(sprintf("subset_col '%s' not found in results.", subset_col))
  }
  if (!weight_col %in% names(results_full)) {
    stop(sprintf("weight_col '%s' not found in results.", weight_col))
  }
  # results_all is the UNFILTERED sample set and is read below as the prior
  # series (create_parameter_panels: `prior_samples <- results_all[[param_name]]`).
  # v0.80.0 deleted it as dead code on the strength of a grep whose pattern did
  # not actually contain "results_all" -- the line matched only because
  # `results_full` appears on its right-hand side. R CMD check caught the
  # dangling reference. Restored, along with the full frame it aliases: an alias
  # keeps the object alive, so the rm() that went with the deletion freed
  # nothing anyway.
  results_all <- results_full  # All simulations
  # Every valid draw: the coarsened posterior (weight_all) is defined over all of
  # them (the legacy Tukey-fence subset is not a posterior).
  valid_rows <- if ("is_finite" %in% names(results_full)) as.logical(results_full$is_finite) else
    is.finite(results_full$likelihood)
  results_retained <- results_full[valid_rows %in% TRUE, ]
  results_best <- results_full[as.logical(results_full[[subset_col]]), ]  # Best subset

  # Load priors
  if (!file.exists(priors_file)) {
    stop("Priors file not found: ", priors_file)
  }
  priors_object <- jsonlite::read_json(priors_file)

  # Load posteriors.json if provided (for theoretical distributions)
  posteriors_object <- NULL
  if (!is.null(posteriors_file)) {
    if (file.exists(posteriors_file)) {
      posteriors_object <- jsonlite::read_json(posteriors_file)
      if (verbose) cat("Loaded posteriors.json for theoretical distributions\n")
    } else {
      warning("Posteriors file specified but not found: ", posteriors_file)
    }
  } else {
    # Try to find posteriors.json in the same directory as quantiles
    posteriors_file_auto <- file.path(dirname(quantiles_file), "posteriors.json")
    if (file.exists(posteriors_file_auto)) {
      posteriors_object <- jsonlite::read_json(posteriors_file_auto)
      if (verbose) cat("Auto-detected posteriors.json for theoretical distributions\n")
    } else {
      if (verbose) cat("Note: posteriors.json not provided - theoretical distributions will not be shown\n")
    }
  }

  # Load convergence diagnostics if provided (for ESS values)
  diagnostics <- NULL
  ess_retained_global <- NULL
  ess_best_global <- NULL
  if (!is.null(diagnostics_file)) {
    if (file.exists(diagnostics_file)) {
      diagnostics <- jsonlite::read_json(diagnostics_file)
      # Extract ESS values from diagnostics
      if (!is.null(diagnostics$metrics$ess_retained$value)) {
        ess_retained_global <- diagnostics$metrics$ess_retained$value
      }
      if (!is.null(diagnostics$metrics$ess_best$value)) {
        ess_best_global <- diagnostics$metrics$ess_best$value
      } else if (!is.null(diagnostics$metrics$ess$value)) {
        # Fallback to 'ess' if 'ess_best' not available
        ess_best_global <- diagnostics$metrics$ess$value
      }
      if (verbose) cat("Loaded ESS values from convergence diagnostics\n")
    }
  } else {
    # Try to find diagnostics in the same directory as results
    diagnostics_file_auto <- file.path(dirname(results_file), "convergence_diagnostics.json")
    if (file.exists(diagnostics_file_auto)) {
      diagnostics <- jsonlite::read_json(diagnostics_file_auto)
      if (!is.null(diagnostics$metrics$ess_retained$value)) {
        ess_retained_global <- diagnostics$metrics$ess_retained$value
      }
      if (!is.null(diagnostics$metrics$ess_best$value)) {
        ess_best_global <- diagnostics$metrics$ess_best$value
      } else if (!is.null(diagnostics$metrics$ess$value)) {
        ess_best_global <- diagnostics$metrics$ess$value
      }
      if (verbose) cat("Auto-detected ESS values from convergence diagnostics\n")
    }
  }

  # Load estimated_parameters for ordering
  data(estimated_parameters, package = "MOSAIC", envir = environment())

  # Create output directory if needed
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }
  output_subdir <- output_dir

  # Every sampled parameter with a posterior row, chosen by type. Not by a
  # finite KL: KL is NA for every parameter when the posterior weights' Kish ESS
  # is below 20 (calc_model_posterior_quantiles()), which dropped every sampled
  # parameter, and 0 for a parameter the run did not sample, which has no
  # posterior to show (constant over the draws).
  posterior_types <- c("posterior", "bfrs")
  params_with_posteriors <- unique(quantiles_df$parameter[quantiles_df$type %in% posterior_types])
  is_sampled <- vapply(params_with_posteriors, function(p) {
    x <- results_all[[p]]
    is.numeric(x) && length(unique(x[is.finite(x)])) > 1L
  }, logical(1))
  params_with_posteriors <- params_with_posteriors[is_sampled]

  if (verbose) cat("Found", length(params_with_posteriors), "sampled parameters with posteriors\n")

  # Store all created files
  created_files <- c()

  # Base parameter and location of every column ("<base>_<location>"; any location names)
  param_split <- .mosaic_split_param_names(names(results_best))
  split_base <- function(nm) {
    i <- match(nm, param_split$parameter)
    if (is.na(i)) nm else param_split$base[i]
  }
  split_location <- function(nm) {
    i <- match(nm, param_split$parameter)
    if (is.na(i)) NA_character_ else param_split$location[i]
  }
  split_location_all <- function(nm) param_split$location[match(nm, param_split$parameter)]

  # =========================================================================
  # HELPER FUNCTIONS
  # =========================================================================

  # Unwrap values from arrays (handles priors.json array wrapping)
  unwrap_value <- function(x) {
    if (is.list(x) && length(x) == 1) {
      return(unwrap_value(x[[1]]))  # Recursive unwrapping
    }
    return(x)
  }

  # Get distribution object with proper unwrapping
  extract_distribution <- function(obj) {
    if (is.null(obj)) return(NULL)

    result <- list()
    result$distribution <- unwrap_value(obj$distribution)

    if (!is.null(obj$parameters)) {
      result$parameters <- list()
      for (param_name in names(obj$parameters)) {
        result$parameters[[param_name]] <- unwrap_value(obj$parameters[[param_name]])
      }
    }

    # Preserve other fields like description
    if (!is.null(obj$description)) {
      result$description <- unwrap_value(obj$description)
    }

    return(result)
  }

  # Calculate density for a distribution object
  calc_density_safe <- function(x_vals, dist_obj) {
    if (is.null(dist_obj) || is.null(dist_obj$distribution)) {
      return(rep(0, length(x_vals)))
    }

    dist_type <- tolower(dist_obj$distribution)
    params <- dist_obj$parameters

    if (is.null(params)) {
      return(rep(0, length(x_vals)))
    }

    tryCatch({
      switch(dist_type,
        "normal" = dnorm(x_vals,
                       mean = params$mean,
                       sd = params$sd),
        "gamma" = dgamma(x_vals,
                       shape = params$shape,
                       rate = params$rate),
        "beta" = dbeta(x_vals,
                     shape1 = params$shape1,
                     shape2 = params$shape2),
        "uniform" = dunif(x_vals,
                        min = params$min,
                        max = params$max),
        "lognormal" = {
          # Handle both parameter naming conventions
          meanlog_val <- params$meanlog %||%
                         (if(!is.null(params$mean) && !is.null(params$sd)) {
                           mu <- params$mean
                           sigma <- params$sd
                           log(mu^2 / sqrt(mu^2 + sigma^2))
                         } else NULL)

          sdlog_val <- params$sdlog %||%
                       (if(!is.null(params$mean) && !is.null(params$sd)) {
                         mu <- params$mean
                         sigma <- params$sd
                         sqrt(log(1 + sigma^2 / mu^2))
                       } else NULL)

          if (!is.null(meanlog_val) && !is.null(sdlog_val) &&
              is.finite(meanlog_val) && is.finite(sdlog_val)) {
            .dlnorm_trunc(x_vals, meanlog_val, sdlog_val, params$lower, params$upper)
          } else {
            rep(0, length(x_vals))
          }
        },
        "gompertz" = {
          b <- params$b
          eta <- params$eta
          b * eta * exp(b * x_vals) * exp(eta) * exp(-eta * exp(b * x_vals))
        },
        "truncnorm" = {
          # Bounds a/b default to infinite, as in plot_model_distributions().
          a <- if (!is.null(params$a)) as.numeric(params$a) else -Inf
          b <- if (!is.null(params$b)) as.numeric(params$b) else Inf
          m <- as.numeric(params$mean); s <- as.numeric(params$sd)
          if (length(m) == 1L && length(s) == 1L && is.finite(m) && is.finite(s) && s > 0 && b > a) {
            truncnorm::dtruncnorm(x_vals, a = a, b = b, mean = m, sd = s)
          } else {
            rep(0, length(x_vals))
          }
        },
        rep(0, length(x_vals)) # Default to zero if distribution not supported
      )
    }, error = function(e) {
      rep(0, length(x_vals))
    })
  }

  # =========================================================================
  # HELPER FUNCTION: Create panels for a single parameter
  # =========================================================================
  create_parameter_panels <- function(param_name, param_info, posteriors_obj = NULL) {

    # Check if parameter exists in results
    if (!param_name %in% names(results_best)) {
      return(NULL)
    }

    # Get prior object with proper unwrapping
    # Generate parameter name variants to handle naming inconsistencies
    param_variants <- c(param_name)

    # Add underscore variants for seasonality params (a1 -> a_1_j)
    if (grepl("^[ab]\\d$", param_name)) {
      base <- substr(param_name, 1, 1)
      num <- substr(param_name, 2, 2)
      param_variants <- c(param_variants, paste0(base, "_", num, "_j"))
    }

    # Add non-underscore variants (a_1_j -> a1)
    if (grepl("^[ab]_\\d_j$", param_name)) {
      param_variants <- c(param_variants,
                         gsub("_j$", "", gsub("_", "", param_name)))
    }

    prior_obj_raw <- NULL

    # Try global parameters first (with all variants)
    for (variant in param_variants) {
      if (!is.null(priors_object$parameters_global) &&
          variant %in% names(priors_object$parameters_global)) {
        prior_obj_raw <- priors_object$parameters_global[[variant]]
        break
      }
    }

    # Try location-specific parameters (with and without location suffix)
    if (is.null(prior_obj_raw)) {
      base_param <- split_base(param_name)

      # Generate variants for base parameter
      base_variants <- c(base_param)
      if (grepl("^[ab]\\d$", base_param)) {
        base <- substr(base_param, 1, 1)
        num <- substr(base_param, 2, 2)
        base_variants <- c(base_variants, paste0(base, "_", num, "_j"))
      }
      if (grepl("^[ab]_\\d_j$", base_param)) {
        base_variants <- c(base_variants,
                          gsub("_j$", "", gsub("_", "", base_param)))
      }

      if (!is.null(priors_object$parameters_location)) {
        for (variant in base_variants) {
          if (variant %in% names(priors_object$parameters_location)) {
            prior_obj_raw <- priors_object$parameters_location[[variant]]
            break
          }
        }
      }
    }

    if (is.null(prior_obj_raw)) {
      return(NULL)
    }

    # Get samples from different stages
    prior_samples <- results_all[[param_name]]
    retained_samples <- results_retained[[param_name]]
    best_samples <- results_best[[param_name]]

    # Use the weight column from results (resolved via weight_col argument)
    if (!weight_col %in% names(results_best)) {
      stop(sprintf("'%s' column not found in results. Check that convergence analysis was run.",
                   weight_col))
    }

    posterior_weights <- results_best[[weight_col]]

    # The posterior weights over every valid draw (weight_all)
    retained_weights <- NULL
    if ("weight_all" %in% names(results_retained)) {
      retained_weights <- results_retained$weight_all
    }

    # Basic validation only - weights should already be proper
    if (!is.numeric(posterior_weights)) {
      stop(sprintf("'%s' column is not numeric. Check the results data.", weight_col))
    }

    # Calculate ESS from weights
    n_retained <- length(retained_samples)
    n_best <- length(best_samples)

    # Calculate ESS for retained samples
    if (!is.null(retained_weights)) {
      ess_retained <- calc_model_ess(retained_weights, method = "kish")
    } else {
      ess_retained <- n_retained
    }

    # Calculate ESS for best subset
    if (!is.null(posterior_weights) && length(posterior_weights) > 0) {
      ess_best <- calc_model_ess(posterior_weights, method = "kish")
    } else {
      ess_best <- n_best
    }

    # Get quantiles and KL from the quantiles_df
    param_data <- quantiles_df %>% dplyr::filter(parameter == param_name)
    posterior_types <- c("posterior", "bfrs")
    posterior_data <- param_data %>% dplyr::filter(type %in% posterior_types)
    prior_data <- param_data %>% dplyr::filter(type == "prior")

    if (nrow(posterior_data) == 0 || nrow(prior_data) == 0) {
      return(NULL)
    }

    kl_divergence <- posterior_data$kl[1]
    param_description <- param_info$description

    # Determine x-axis limits (use only finite values to prevent Inf/-Inf in limits)
    all_samples <- c(prior_samples, retained_samples, best_samples)
    finite_samples <- all_samples[is.finite(all_samples)]
    x_range <- range(finite_samples)

    # Detect tiny values (e.g., E_initial, I_initial with means ~10^-7)
    # Use larger padding and scientific notation for better visualization
    is_tiny <- x_range[2] < 0.001

    if (is_tiny) {
      # Tighter limits with more padding for visibility of tiny values
      x_padding <- diff(x_range) * 0.30  # 30% padding for tiny values
      x_limits <- c(
        max(0, x_range[1] - x_padding),  # Don't go negative for proportions
        x_range[2] + x_padding
      )
    } else {
      # Normal padding for regular-scale values
      x_padding <- diff(x_range) * 0.10
      x_limits <- c(x_range[1] - x_padding, x_range[2] + x_padding)
    }

    # Create data frames (filter out invalid values AND values outside x_limits to prevent ggplot warnings)
    # Values outside x_limits will be invisible anyway, so filter them out to avoid warnings
    valid_prior_idx <- is.finite(prior_samples) &
                       prior_samples >= x_limits[1] &
                       prior_samples <= x_limits[2]
    df_prior <- data.frame(x = prior_samples[valid_prior_idx])

    valid_retained_idx_unweighted <- is.finite(retained_samples) &
                                      retained_samples >= x_limits[1] &
                                      retained_samples <= x_limits[2]
    df_retained <- data.frame(x = retained_samples[valid_retained_idx_unweighted])

    valid_best_idx_unweighted <- is.finite(best_samples) &
                                  best_samples >= x_limits[1] &
                                  best_samples <= x_limits[2]
    df_best <- data.frame(x = best_samples[valid_best_idx_unweighted])

    # Filter out invalid samples and weights (NA, zero, negative, infinite, or outside limits) to prevent ggplot warnings
    valid_best_idx <- is.finite(best_samples) &
                      is.finite(posterior_weights) &
                      posterior_weights > 0 &
                      best_samples >= x_limits[1] &
                      best_samples <= x_limits[2]
    df_best_weighted <- data.frame(
      x = best_samples[valid_best_idx],
      w = posterior_weights[valid_best_idx]
    )

    # Create retained weighted df if weights exist
    df_retained_weighted <- if (!is.null(retained_weights)) {
      valid_retained_idx <- is.finite(retained_samples) &
                            is.finite(retained_weights) &
                            retained_weights > 0 &
                            retained_samples >= x_limits[1] &
                            retained_samples <= x_limits[2]
      data.frame(
        x = retained_samples[valid_retained_idx],
        w = retained_weights[valid_retained_idx]
      )
    } else {
      NULL
    }

    # Panel 1: Unweighted Prior Samples
    p_prior <- ggplot2::ggplot() +
      ggplot2::geom_histogram(data = df_prior,
                    ggplot2::aes(x = x, y = ggplot2::after_stat(density)),
                    bins = 50, fill = prior_color, alpha = 0.6, color = "white") +
      ggplot2::labs(title = "Prior Samples",
           subtitle = paste("n =", length(prior_samples)),
           x = NULL, y = "Density") +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(size = 11, hjust = 0),
        plot.subtitle = ggplot2::element_text(size = 9, hjust = 0, color = "gray50"),
        panel.grid.minor = ggplot2::element_blank(),
        plot.margin = grid::unit(c(0.02, 0.1, 0.1, 0.1), "cm"),  # Reduced top margin
        axis.text.x = ggplot2::element_blank(),
        axis.title.y = ggplot2::element_text(size = 10)
      )

    # Add appropriate x-scale (scientific notation for tiny values)
    if (is_tiny) {
      p_prior <- p_prior + ggplot2::scale_x_continuous(
        limits = x_limits,
        labels = scales::scientific
      )
    } else {
      p_prior <- p_prior + ggplot2::scale_x_continuous(limits = x_limits)
    }

    # Panel 2: all valid draws, unweighted
    p_retained <- ggplot2::ggplot() +
      ggplot2::geom_histogram(data = df_retained,
                    ggplot2::aes(x = x, y = ggplot2::after_stat(density)),
                    bins = 50, fill = posterior_color, alpha = 0.4, color = "white") +
      ggplot2::labs(title = "All Valid Draws (Unweighted)",
           subtitle = paste("n =", length(retained_samples)),
           x = NULL, y = "Density") +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(size = 11, hjust = 0),
        plot.subtitle = ggplot2::element_text(size = 9, hjust = 0, color = "gray50"),
        panel.grid.minor = ggplot2::element_blank(),
        plot.margin = grid::unit(c(0.1, 0.1, 0.1, 0.1), "cm"),
        axis.text.x = ggplot2::element_blank(),
        axis.title.y = ggplot2::element_text(size = 10)
      )

    if (is_tiny) {
      p_retained <- p_retained + ggplot2::scale_x_continuous(
        limits = x_limits,
        labels = scales::scientific
      )
    } else {
      p_retained <- p_retained + ggplot2::scale_x_continuous(limits = x_limits)
    }

    # Panel 3: the posterior over all valid draws (weight_all), when present
    if (!is.null(df_retained_weighted)) {
      p_retained_weighted <- ggplot2::ggplot() +
        ggplot2::geom_histogram(data = df_retained_weighted,
                      ggplot2::aes(x = x, y = ggplot2::after_stat(density), weight = w),
                      bins = 50, fill = posterior_color, alpha = 0.5, color = "white") +
        ggplot2::geom_density(data = df_retained_weighted,
                    ggplot2::aes(x = x, weight = w),
                    color = posterior_color, linewidth = 1.0, alpha = 0.6) +
        ggplot2::labs(title = "Posterior, All Draws (weight_all)",
             subtitle = paste("Posterior ESS =", round(ess_retained, 1)),
             x = NULL, y = "Density")

      # Apply scale with scientific notation for tiny values
      if (is_tiny) {
        p_retained_weighted <- p_retained_weighted + ggplot2::scale_x_continuous(
          limits = x_limits,
          labels = scales::scientific
        )
      } else {
        p_retained_weighted <- p_retained_weighted + ggplot2::scale_x_continuous(limits = x_limits)
      }

      p_retained_weighted <- p_retained_weighted +
        ggplot2::theme_minimal() +
        ggplot2::theme(
          plot.title = ggplot2::element_text(size = 11, hjust = 0),
          plot.subtitle = ggplot2::element_text(size = 9, hjust = 0, color = "gray50"),
          panel.grid.minor = ggplot2::element_blank(),
          plot.margin = grid::unit(c(0.1, 0.1, 0.1, 0.1), "cm"),
          axis.text.x = ggplot2::element_blank(),
          axis.title.y = ggplot2::element_text(size = 10)
        )
    } else {
      # Create empty placeholder if no weights
      p_retained_weighted <- NULL
    }

    # Panel 4: Unweighted Best Subset Samples
    p_best_unweighted <- ggplot2::ggplot() +
      ggplot2::geom_histogram(data = df_best,
                    ggplot2::aes(x = x, y = ggplot2::after_stat(density)),
                    bins = 50, fill = posterior_color, alpha = 0.6, color = "white") +
      ggplot2::labs(title = "Ensemble Members (Unweighted)",
           subtitle = paste("n =", length(best_samples)),
           x = NULL, y = "Density")

    # Apply scale with scientific notation for tiny values
    if (is_tiny) {
      p_best_unweighted <- p_best_unweighted + ggplot2::scale_x_continuous(
        limits = x_limits,
        labels = scales::scientific
      )
    } else {
      p_best_unweighted <- p_best_unweighted + ggplot2::scale_x_continuous(limits = x_limits)
    }

    p_best_unweighted <- p_best_unweighted +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(size = 11, hjust = 0),
        plot.subtitle = ggplot2::element_text(size = 9, hjust = 0, color = "gray50"),
        panel.grid.minor = ggplot2::element_blank(),
        plot.margin = grid::unit(c(0.1, 0.1, 0.1, 0.1), "cm"),
        axis.text.x = ggplot2::element_blank(),
        axis.title.y = ggplot2::element_text(size = 10)
      )

    # Panel 5: Weighted Best Subset Samples
    p_best_weighted <- ggplot2::ggplot() +
      ggplot2::geom_histogram(data = df_best_weighted,
                    ggplot2::aes(x = x, y = ggplot2::after_stat(density), weight = w),
                    bins = 50, fill = posterior_color, alpha = 0.8, color = "white") +
      ggplot2::geom_density(data = df_best_weighted,
                  ggplot2::aes(x = x, weight = w),
                  color = posterior_color, linewidth = 1.2, alpha = 0.8) +
      ggplot2::labs(title = "Ensemble Members (Weighted)",
           subtitle = paste("Ensemble ESS =", round(ess_best, 1)),
           x = NULL, y = "Density")

    # Apply scale with scientific notation for tiny values
    if (is_tiny) {
      p_best_weighted <- p_best_weighted + ggplot2::scale_x_continuous(
        limits = x_limits,
        labels = scales::scientific
      )
    } else {
      p_best_weighted <- p_best_weighted + ggplot2::scale_x_continuous(limits = x_limits)
    }

    p_best_weighted <- p_best_weighted +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(size = 11, hjust = 0),
        plot.subtitle = ggplot2::element_text(size = 9, hjust = 0, color = "gray50"),
        panel.grid.minor = ggplot2::element_blank(),
        plot.margin = grid::unit(c(0.1, 0.1, 0.1, 0.1), "cm"),
        axis.text.x = ggplot2::element_blank(),
        axis.title.y = ggplot2::element_text(size = 10)
      )

    # Panel 6: Caterpillar plot
    # Handle missing columns gracefully
    get_quantile_safe <- function(data, col_name, default_val = NA) {
      if (nrow(data) == 0 || !col_name %in% names(data)) {
        return(default_val)
      }
      return(data[[col_name]][1])
    }

    caterpillar_data <- data.frame(
      distribution = c("Prior", "Posterior"),
      median = c(get_quantile_safe(prior_data, "q0.5"),
                 get_quantile_safe(posterior_data, "q0.5")),
      q25 = c(get_quantile_safe(prior_data, "q0.25"),
              get_quantile_safe(posterior_data, "q0.25")),
      q75 = c(get_quantile_safe(prior_data, "q0.75"),
              get_quantile_safe(posterior_data, "q0.75")),
      q2.75 = c(get_quantile_safe(prior_data, "q0.025"),
                get_quantile_safe(posterior_data, "q0.025")),
      q97.5 = c(get_quantile_safe(prior_data, "q0.975"),
                get_quantile_safe(posterior_data, "q0.975"))
    )

    p_caterpillar <- ggplot2::ggplot(caterpillar_data, ggplot2::aes(x = distribution, y = median)) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = q2.75, ymax = q97.5),
                    width = 0.15, linewidth = 0.6,
                    color = c(prior_color, posterior_color)) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = q25, ymax = q75),
                    width = 0.08, linewidth = 1.2,
                    color = c(prior_color, posterior_color)) +
      ggplot2::geom_point(size = 3, color = c(prior_color, posterior_color)) +
      ggplot2::labs(title = "Quantiles",
           x = NULL, y = NULL)

    # Apply scale with scientific notation for tiny values (y-axis for coord_flip)
    if (is_tiny) {
      p_caterpillar <- p_caterpillar + ggplot2::scale_y_continuous(
        limits = x_limits,
        labels = scales::scientific
      )
    } else {
      p_caterpillar <- p_caterpillar + ggplot2::scale_y_continuous(limits = x_limits)
    }

    p_caterpillar <- p_caterpillar +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(size = 11, hjust = 0),
        panel.grid.minor = ggplot2::element_blank(),
        plot.margin = grid::unit(c(0.1, 0.1, 0.1, 0.1), "cm"),
        axis.text.y = ggplot2::element_text(size = 10),
        axis.text.x = ggplot2::element_blank()
      ) +
      ggplot2::coord_flip()

    # Panel 7: Probability distributions (empirical)
    p_distributions <- ggplot2::ggplot() +
      ggplot2::geom_density(data = df_prior,
                  ggplot2::aes(x = x),
                  fill = prior_color, color = prior_color,
                  alpha = 0.3, linewidth = 0.8) +
      ggplot2::geom_density(data = df_best_weighted,
                  ggplot2::aes(x = x, weight = w),
                  fill = posterior_color, color = posterior_color,
                  alpha = 0.3, linewidth = 1.0) +
      ggplot2::labs(title = "Prior vs Posterior (Empirical)",
           subtitle = .mosaic_detail_kl_subtitle(kl_divergence, ess_best),
           x = "Value", y = "Density")

    # Apply scale with scientific notation for tiny values
    if (is_tiny) {
      p_distributions <- p_distributions + ggplot2::scale_x_continuous(
        limits = x_limits,
        labels = scales::scientific
      )
    } else {
      p_distributions <- p_distributions + ggplot2::scale_x_continuous(limits = x_limits)
    }

    p_distributions <- p_distributions +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(size = 11, hjust = 0),
        plot.subtitle = ggplot2::element_text(size = 9, hjust = 0, color = "gray50"),
        panel.grid.minor = ggplot2::element_blank(),
        plot.margin = grid::unit(c(0.1, 0.1, 0.2, 0.1), "cm"),
        axis.title = ggplot2::element_text(size = 10),
        axis.text = ggplot2::element_text(size = 9)
      )

    # Panel 8: Theoretical distributions from posteriors.json
    # Extract distributions with proper handling of nested structures
    posterior_obj_raw <- NULL
    if (!is.null(posteriors_obj)) {
      if (param_name %in% names(posteriors_obj$parameters_global)) {
        posterior_obj_raw <- posteriors_obj$parameters_global[[param_name]]
      } else {
        # For location parameters, check base name without suffix
        base_param <- split_base(param_name)
        if (!is.null(posteriors_obj$parameters_location) && base_param %in% names(posteriors_obj$parameters_location)) {
          posterior_obj_raw <- posteriors_obj$parameters_location[[base_param]]
        }
      }
    }

    # Extract location-specific distributions for theoretical plotting
    prior_dist_obj <- NULL
    posterior_dist_obj <- NULL

    # For location parameters, extract the specific location's distribution
    if (!is.null(prior_obj_raw)) {
      if (!is.null(prior_obj_raw$location)) {
        # Location of this parameter
        location_code <- split_location(param_name)
        if (!is.na(location_code) && location_code %in% names(prior_obj_raw$location)) {
          prior_dist_obj <- extract_distribution(prior_obj_raw$location[[location_code]])
        }
      } else {
        # Global parameter - use directly
        prior_dist_obj <- extract_distribution(prior_obj_raw)
      }
    }

    if (!is.null(posterior_obj_raw)) {
      if (!is.null(posterior_obj_raw$location)) {
        # Location of this parameter
        location_code <- split_location(param_name)
        if (!is.na(location_code) && location_code %in% names(posterior_obj_raw$location)) {
          # Posteriors don't need unwrapping
          posterior_dist_obj <- posterior_obj_raw$location[[location_code]]
        }
      } else {
        # Global parameter - posteriors don't need unwrapping
        posterior_dist_obj <- posterior_obj_raw
      }
    }

    # Create theoretical plot if both prior and posterior distributions available
    if (!is.null(posterior_dist_obj) && !is.null(prior_dist_obj)) {
      if (verbose) {
        cat(sprintf("  Creating theoretical distribution plot for %s\n", param_name))
        cat(sprintf("    Prior distribution: %s\n", prior_dist_obj$distribution))
        cat(sprintf("    Posterior distribution: %s\n", posterior_dist_obj$distribution))
      }

      # Calculate densities using safe function
      x_seq <- seq(x_limits[1], x_limits[2], length.out = 400)
      prior_dens <- calc_density_safe(x_seq, prior_dist_obj)
      post_dens <- calc_density_safe(x_seq, posterior_dist_obj)

      if (verbose && (all(prior_dens == 0) || all(post_dens == 0))) {
        cat(sprintf("    WARNING: Zero densities detected (prior: %s, posterior: %s)\n",
                    all(prior_dens == 0), all(post_dens == 0)))
      }

      # Create separate data frames for cleaner plotting
      prior_data <- data.frame(x = x_seq, density = prior_dens)
      post_data <- data.frame(x = x_seq, density = post_dens)

      p_theoretical <- ggplot2::ggplot() +
        # Prior distribution
        ggplot2::geom_area(data = prior_data, ggplot2::aes(x = x, y = density),
                  fill = prior_color, alpha = 0.3) +
        ggplot2::geom_line(data = prior_data, ggplot2::aes(x = x, y = density),
                  color = prior_color, linewidth = 0.8) +
        # Posterior distribution
        ggplot2::geom_area(data = post_data, ggplot2::aes(x = x, y = density),
                  fill = posterior_color, alpha = 0.3) +
        ggplot2::geom_line(data = post_data, ggplot2::aes(x = x, y = density),
                  color = posterior_color, linewidth = 1.0) +
        ggplot2::labs(title = "Prior vs Posterior (Theoretical)",
             subtitle = paste("Distribution:",
                              if (!is.null(posterior_dist_obj$distribution)) {
                                tools::toTitleCase(as.character(posterior_dist_obj$distribution))
                              } else {
                                "Unknown"
                              }),
             x = "Value", y = "Density")

      # Apply scale with scientific notation for tiny values
      if (is_tiny) {
        p_theoretical <- p_theoretical + ggplot2::scale_x_continuous(
          limits = x_limits,
          labels = scales::scientific
        )
      } else {
        p_theoretical <- p_theoretical + ggplot2::scale_x_continuous(limits = x_limits)
      }

      p_theoretical <- p_theoretical +
        ggplot2::theme_minimal() +
        ggplot2::theme(
          plot.title = ggplot2::element_text(size = 11, hjust = 0),
          plot.subtitle = ggplot2::element_text(size = 9, hjust = 0, color = "gray50"),
          panel.grid.minor = ggplot2::element_blank(),
          plot.margin = grid::unit(c(0.1, 0.1, 0.2, 0.1), "cm"),
          axis.title = ggplot2::element_text(size = 10),
          axis.text = ggplot2::element_text(size = 9),
          legend.position = "none"
        )
    } else {
      # Placeholder when no theoretical distributions available
      if (verbose) {
        cat(sprintf("  Theoretical distributions not available for %s\n", param_name))
        cat(sprintf("    Prior dist obj: %s\n", !is.null(prior_dist_obj)))
        cat(sprintf("    Posterior dist obj: %s\n", !is.null(posterior_dist_obj)))
        if (!is.null(posteriors_obj)) {
          cat(sprintf("    Posteriors object loaded: TRUE\n"))
        } else {
          cat(sprintf("    Posteriors object loaded: FALSE\n"))
        }
      }

      p_theoretical <- ggplot2::ggplot() +
        ggplot2::theme_void() +
        ggplot2::labs(title = "Prior vs Posterior (Theoretical)",
             subtitle = "Not available") +
        ggplot2::theme(
          plot.title = ggplot2::element_text(size = 11, hjust = 0.5, color = "gray50"),
          plot.subtitle = ggplot2::element_text(size = 9, hjust = 0.5, color = "gray50"),
          plot.margin = grid::unit(c(0.1, 0.1, 0.2, 0.1), "cm")
        )
    }

    # Create column title with wrapped subtitle
    # Wrap long descriptions
    wrapped_description <- if (!is.null(param_description) && nchar(param_description) > 50) {
      paste(strwrap(param_description, width = 50), collapse = "\n")
    } else {
      param_description
    }

    col_title <- ggplot2::ggplot() +
      ggplot2::theme_void() +
      ggplot2::labs(title = param_name,
           subtitle = wrapped_description) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(size = 14, face = "bold", hjust = 0.5),
        plot.subtitle = ggplot2::element_text(size = 10, hjust = 0.5, color = "gray50", lineheight = 0.9),
        plot.margin = grid::unit(c(0.05, 0.2, -0.05, 0.2), "cm")  # Reduced top/bottom margins
      )

    # Combine panels vertically
    # Use wrap_plots instead of `/` operator to avoid S7 class conflicts
    if (!is.null(p_retained_weighted)) {
      panels_only <- patchwork::wrap_plots(
        p_prior, p_retained, p_retained_weighted, p_best_unweighted,
        p_best_weighted, p_caterpillar, p_distributions, p_theoretical,
        ncol = 1
      ) + patchwork::plot_layout(heights = c(1, 1, 1, 1, 1, 0.5, 1.2, 1.2))
    } else {
      # Original layout without retained weighted
      panels_only <- patchwork::wrap_plots(
        p_prior, p_retained, p_best_unweighted, p_best_weighted,
        p_caterpillar, p_distributions, p_theoretical,
        ncol = 1
      ) + patchwork::plot_layout(heights = c(1, 1, 1, 1, 0.5, 1.2, 1.2))
    }

    # Adjust title height based on description length
    title_height <- if (!is.null(param_description) && nchar(param_description) > 50) {
      0.07  # More space for wrapped text (reduced from 0.08)
    } else {
      0.05  # Standard height (reduced from 0.06)
    }

    combined_panels <- patchwork::wrap_plots(
      col_title, panels_only,
      ncol = 1
    ) + patchwork::plot_layout(heights = c(title_height, 1 - title_height))

    return(combined_panels)
  }

  # =========================================================================
  # PLOT 1: Global Parameters
  # =========================================================================
  if (render_global) {
  if (verbose) cat("\nCreating global parameter plots...\n")

  # Get global parameters ordered by estimated_parameters
  global_params_info <- estimated_parameters %>%
    dplyr::filter(scale == "global") %>%
    dplyr::arrange(order)

  # Filter for global parameters with posteriors
  global_params <- intersect(global_params_info$parameter_name, params_with_posteriors)

  if (length(global_params) > 0) {
    # Group by category
    for (cat in unique(global_params_info$category)) {
      cat_params_info <- global_params_info %>%
        dplyr::filter(category == cat, parameter_name %in% global_params)

      if (nrow(cat_params_info) > 0) {
        if (verbose) cat("  Processing category:", cat, "\n")

        # Create panels for each parameter in category
        cat_panels <- list()
        for (i in seq_len(nrow(cat_params_info))) {
          param_name <- cat_params_info$parameter_name[i]
          panels <- create_parameter_panels(param_name, cat_params_info[i,], posteriors_object)
          if (!is.null(panels)) {
            cat_panels[[param_name]] <- panels
          }
        }

        if (length(cat_panels) > 0) {
          # Combine panels horizontally
          n_params <- length(cat_panels)
          combined_panels <- patchwork::wrap_plots(cat_panels, ncol = n_params)

          # Add overall title
          title_plot <- ggplot2::ggplot() +
            ggplot2::theme_void() +
            ggplot2::labs(title = paste("Global Parameters -", tools::toTitleCase(gsub("_", " ", cat)))) +
            ggplot2::theme(
              plot.title = ggplot2::element_text(size = 16, face = "bold", hjust = 0.5),
              plot.margin = grid::unit(c(0.2, 0, 0.1, 0), "cm")
            )

          # Add legend
          legend_data <- data.frame(
            x = c(1, 2),
            y = c(1, 1),
            dist = factor(c("Prior", "Posterior"), levels = c("Prior", "Posterior"))
          )

          p_legend <- ggplot2::ggplot(legend_data, ggplot2::aes(x = x, y = y, fill = dist)) +
            ggplot2::geom_point(size = 5, shape = 22, stroke = 0.7) +
            ggplot2::scale_fill_manual(values = c("Prior" = prior_color, "Posterior" = posterior_color),
                              name = NULL) +
            ggplot2::theme_void() +
            ggplot2::theme(
              legend.position = "top",
              legend.direction = "horizontal",
              legend.text = ggplot2::element_text(size = 11),
              legend.spacing.x = grid::unit(0.5, "cm")
            )

          legend_grob <- cowplot::get_legend(p_legend)
          legend_wrapper <- ggplot2::ggplot() +
            ggplot2::theme_void() +
            ggplot2::annotation_custom(legend_grob, xmin = 0.4, xmax = 0.6, ymin = 0.5, ymax = 1)

          # Final combination
          final_plot <- cowplot::plot_grid(
            title_plot,
            combined_panels,
            legend_wrapper,
            ncol = 1,
            rel_heights = c(0.04, 0.91, 0.05)
          )

          # Save plot
          filename <- paste0("posterior_distributions_detail_global_", cat, ".pdf")
          plot_width <- 4 * n_params + 2
          plot_height <- 18  # Increased for additional retained weighted panel

          ggplot2::ggsave(file.path(output_subdir, filename), final_plot,
                 width = min(plot_width, 20), height = plot_height, limitsize = FALSE)
          created_files <- c(created_files, filename)
          if (verbose) cat("    Saved:", filename, "\n")
        }
      }
    }
  }

  }  # end render_global

  # =========================================================================
  # PLOT 2: Location-Specific Parameters
  # =========================================================================

  # Get locations
  locations <- unique(quantiles_df$location[!is.na(quantiles_df$location) & quantiles_df$location != ""])
  locs_of_params <- param_split$location[match(params_with_posteriors, param_split$parameter)]
  locations_from_params <- unique(locs_of_params[!is.na(locs_of_params)])
  locations <- unique(c(locations, locations_from_params))

  # `locations` argument splits this function's outputs so a caller can render
  # them on separate workers (see render_MOSAIC_figures()):
  #   NULL          -- global pages + every location  (default, unchanged)
  #   character(0)  -- global pages only
  #   c("AGO", ...) -- those locations only
  if (!is.null(render_locations)) {
    locations <- intersect(locations, render_locations)
  }

  for (iso in locations) {
    if (verbose) cat("\nCreating plots for location:", iso, "\n")

    # Get location-specific parameters
    location_params_info <- estimated_parameters %>%
      dplyr::filter(scale == "location") %>%
      dplyr::arrange(order)

    # Find parameters for this location
    location_params <- params_with_posteriors[
      split_location_all(params_with_posteriors) %in% iso |
      (params_with_posteriors %in% location_params_info$parameter_name &
       paste0(params_with_posteriors, "_", iso) %in% names(results_best))
    ]

    if (length(location_params) > 0) {
      # Group by category
      for (cat in unique(location_params_info$category)) {
        # Get base parameter names for this category
        cat_params_base <- location_params_info %>%
          dplyr::filter(category == cat) %>%
          dplyr::pull(parameter_name)

        # Find matching parameters for this location
        cat_params <- c()
        for (param_base in cat_params_base) {
          # Check with suffix
          param_with_suffix <- paste0(param_base, "_", iso)
          if (param_with_suffix %in% location_params) {
            cat_params <- c(cat_params, param_with_suffix)
          } else if (param_base %in% location_params) {
            cat_params <- c(cat_params, param_base)
          }
        }

        if (length(cat_params) > 0) {
          if (verbose) cat("  Processing category:", cat, "\n")

          # Create panels for each parameter
          cat_panels <- list()
          for (param_name in cat_params) {
            # Get parameter info
            base_name <- .mosaic_strip_location(param_name, iso)
            param_info <- location_params_info %>%
              dplyr::filter(parameter_name == base_name) %>%
              dplyr::slice(1)

            if (nrow(param_info) == 0) {
              param_info <- data.frame(
                parameter_name = param_name,
                description = paste(tools::toTitleCase(gsub("_", " ", base_name)), iso),
                stringsAsFactors = FALSE
              )
            } else {
              param_info$description <- paste(param_info$description, iso)
            }

            panels <- create_parameter_panels(param_name, param_info, posteriors_object)
            if (!is.null(panels)) {
              cat_panels[[param_name]] <- panels
            }
          }

          if (length(cat_panels) > 0) {
            # Combine panels
            n_params <- length(cat_panels)
            combined_panels <- patchwork::wrap_plots(cat_panels, ncol = n_params)

            # Add title
            title_plot <- ggplot2::ggplot() +
              ggplot2::theme_void() +
              ggplot2::labs(title = paste(iso, "-", tools::toTitleCase(gsub("_", " ", cat)))) +
              ggplot2::theme(
                plot.title = ggplot2::element_text(size = 16, face = "bold", hjust = 0.5),
                plot.margin = grid::unit(c(0.2, 0, 0.1, 0), "cm")
              )

            # Add legend
            legend_data <- data.frame(
              x = c(1, 2),
              y = c(1, 1),
              dist = factor(c("Prior", "Posterior"), levels = c("Prior", "Posterior"))
            )

            p_legend <- ggplot2::ggplot(legend_data, ggplot2::aes(x = x, y = y, fill = dist)) +
              ggplot2::geom_point(size = 5, shape = 22, stroke = 0.7) +
              ggplot2::scale_fill_manual(values = c("Prior" = prior_color, "Posterior" = posterior_color),
                                name = NULL) +
              ggplot2::theme_void() +
              ggplot2::theme(
                legend.position = "top",
                legend.direction = "horizontal",
                legend.text = ggplot2::element_text(size = 11),
                legend.spacing.x = grid::unit(0.5, "cm")
              )

            legend_grob <- cowplot::get_legend(p_legend)
            legend_wrapper <- ggplot2::ggplot() +
              ggplot2::theme_void() +
              ggplot2::annotation_custom(legend_grob, xmin = 0.4, xmax = 0.6, ymin = 0.5, ymax = 1)

            # Final combination
            final_plot <- cowplot::plot_grid(
              title_plot,
              combined_panels,
              legend_wrapper,
              ncol = 1,
              rel_heights = c(0.04, 0.91, 0.05)
            )

            # Save plot
            filename <- paste0("posterior_distributions_detail_", iso, "_", cat, ".pdf")
            plot_width <- 4 * n_params + 2
            plot_height <- 18  # Increased for additional retained weighted panel

            ggplot2::ggsave(file.path(output_subdir, filename), final_plot,
                   width = min(plot_width, 20), height = plot_height, limitsize = FALSE)
            created_files <- c(created_files, filename)
            if (verbose) cat("    Saved:", filename, "\n")
          }
        }
      }
    }
  }

  if (verbose) {
    cat("\n\u2713 Successfully created detailed posterior distribution plots\n")
    cat("  Output directory:", output_subdir, "\n")
  }

  invisible(created_files)
}

# Subtitle of a detail figure's prior-vs-posterior panel: the KL, or why there is
# none. calc_model_posterior_quantiles() leaves the KL NA when the posterior
# weights' Kish ESS is below 20 (the percentile-scale KL needs 20 bins).
.mosaic_detail_kl_subtitle <- function(kl, ess) {
  if (length(kl) == 1L && is.finite(kl)) return(paste("Kullback-Leibler divergence =", round(kl, 3)))
  if (length(ess) == 1L && is.finite(ess) && .mosaic_kl_ess_short(ess, 20))
    return(sprintf("Kullback-Leibler divergence unavailable: Kish ESS of the posterior weights %.1f < 20", ess))
  "Kullback-Leibler divergence unavailable"
}
