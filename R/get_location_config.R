#' Get Location-Specific Configuration
#'
#' Extracts configuration for specific location(s) from a config object.
#' Systematically subsets all location-specific parameters to only include
#' the requested location(s).
#'
#' @param iso Character vector of ISO3 country codes to extract (e.g., "ETH" or c("ETH", "KEN")).
#' @param config A configuration list object in the format of MOSAIC::config_default.
#'   If NULL, will use MOSAIC::config_default.
#' @param external_pressure Logical (default \code{FALSE}). When \code{TRUE},
#'   the locations that are dropped become an external source of infection for
#'   the kept ones: their observed \code{reported_cases} are turned into
#'   \code{external_pressure_jt} for the kept locations by
#'   \code{\link{calc_external_pressure}()}, using the FULL config's
#'   coordinates, \code{N_j_initial}, \code{tau_i}, \code{mobility_omega},
#'   \code{mobility_gamma}, \code{rho}, \code{sigma} and \code{chi_epidemic}.
#'   Any \code{external_pressure_jt} the config already carries (pressure from
#'   locations outside it) is subset and added to. The dropped locations' cases
#'   are not kept in the returned config, so they are never scored. The engine
#'   uses the pressure only where \code{iota_imp_j > 0} (see
#'   \code{sample_iota_imp} in \code{\link{sample_parameters}()}).
#' @param ... Passed to \code{calc_external_pressure()} when
#'   \code{external_pressure = TRUE}, to override \code{lag_days} (default 2)
#'   or the reporting scale (\code{rho}, \code{sigma}, \code{chi}).
#'
#' @return A config list object with the same structure as the input, but with
#'   all location-specific parameters subset to only the requested locations.
#'
#' @details
#' This function systematically identifies and subsets all location-specific
#' parameters in the config object. Location-specific parameters are identified
#' as vectors with length matching the number of locations in the original config.
#'
#' For single location extractions, vector parameters are converted to scalars
#' to maintain consistency with single-location configurations.
#'
#' Node-level parameters (N, S, V1, V2, E, I, R) are also properly subset based
#' on the cumulative node indices for each location.
#'
#' The optional importation fields are subset too: \code{iota_imp_j} by
#' position and \code{external_pressure_jt} by row, like every \code{_jt}
#' matrix.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Extract config for Ethiopia
#' eth_config <- get_location_config(iso = "ETH")
#'
#' # Extract config for multiple countries
#' east_africa_config <- get_location_config(
#'   config = MOSAIC::config_default,
#'   iso = c("ETH", "KEN", "UGA", "TZA")
#' )
#'
#' # Use with sampled parameters
#' config_sampled <- sample_parameters(seed = 123)
#' config_eth <- get_location_config(config_sampled, iso = "ETH")
#'
#' # Single-location fit driven by the observed cases of every other location
#' config_ken <- get_location_config(iso = "KEN", config = MOSAIC::config_default,
#'                                   external_pressure = TRUE)
#' dim(config_ken$external_pressure_jt)   # 1 x n_days
#' }
get_location_config <- function(iso, config = NULL, external_pressure = FALSE, ...) {

     # ============================================================================
     # Input validation
     # ============================================================================

     if (missing(iso) || is.null(iso)) {
          stop("iso argument is required")
     }

     if (!is.character(iso)) {
          stop("iso must be a character vector")
     }

     if (length(iso) == 0) {
          stop("iso must contain at least one location")
     }

     # Load default config if not provided
     if (is.null(config)) {
          if (!requireNamespace("MOSAIC", quietly = TRUE)) {
               stop("MOSAIC package not found. Please provide config object explicitly.")
          }
          config <- MOSAIC::config_default
     }

     if (!is.list(config)) {
          stop("config must be a list object")
     }

     if (is.null(config$location_name)) {
          stop("config must contain 'location_name' field")
     }

     # ============================================================================
     # Identify location indices
     # ============================================================================

     # Get original locations
     original_locations <- config$location_name
     n_original_locations <- length(original_locations)

     # Ensure ISO codes are uppercase
     iso <- toupper(iso)

     # Check that all requested locations exist
     missing_locations <- setdiff(iso, original_locations)
     if (length(missing_locations) > 0) {
          stop(paste0(
               "The following location(s) not found in config: ",
               paste(missing_locations, collapse = ", "),
               "\nAvailable locations: ",
               paste(sort(original_locations), collapse = ", ")
          ))
     }

     sel <- which(config$location_name %in% iso)

     if (!is.logical(external_pressure) || length(external_pressure) != 1L ||
         is.na(external_pressure)) {
          stop("external_pressure must be TRUE or FALSE")
     }
     # Built from the FULL config before anything is subset: it needs the dropped
     # locations' cases, coordinates and populations.
     pressure_new <- if (isTRUE(external_pressure)) {
          .mosaic_external_pressure_from_config(config, sel, ...)
     } else NULL

     # ============================================================================
     # Start with full config and systematically update it
     # ============================================================================

     out <- config
     out$location_name <- out$location_name[sel]

     location_params <- c(
          names(out)[grep( '_initial', names(out))],
          "longitude", "latitude",
          "tau_i", "theta_j",
          "beta_j0_hum", "beta_j0_env",
          "beta_j0_tot", "p_beta",
          "a_1_j", "a_2_j", "b_1_j", "b_2_j",
          # CFR_target / mu_j_baseline / mu_j_epidemic_factor exist only in
          # pre-v0.96.0 configs; subsetting them keeps such a config consistent
          # for the engine's legacy conversion (see .sim_mu_jt()).
          "CFR_target",
          "mu_j_baseline", "mu_j_epidemic_factor",
          "epidemic_threshold",
          "psi_star_a", "psi_star_b", "psi_star_z", "psi_star_k",
          # Optional importation rate (MOSAIC-Kenya plan section 0.3)
          "iota_imp_j"
     )

     location_params <- intersect(location_params, names(out))

     for (l in location_params) {

          # A scalar in a multi-location config is a global value the engine
          # broadcasts (epidemic_threshold and iota_imp_j may be either):
          # indexing it by [sel] would return NA for any sel > 1. Keep it as is,
          # as alpha_1 is kept below.
          if (length(out[[l]]) == 1L && n_original_locations > 1L) next

          out[[l]] <- out[[l]][sel]

     }

     # alpha_1 is DUAL-MODE (config_default v4.7 / priors_default v15.16): a
     # length-nL per-location vector OR a global scalar. Subset it by position
     # ONLY when it is a full-length per-location vector (length == the FULL
     # config location count); leave a scalar (or any non-full-length value,
     # e.g. legacy configs) untouched so the engine broadcasts it. Subsetting a
     # scalar with [sel] for nL>1 would produce NAs. (alpha_2 stays a global
     # scalar and is never subset.)
     if (!is.null(out$alpha_1) &&
         length(out$alpha_1) == length(config$location_name)) {
          out$alpha_1 <- out$alpha_1[sel]
     }


     # Match only true location x time matrices ending in "_jt" — anchored
     # to exclude e.g. nu_jt_sources, a 1D character vector of compartment
     # names that happens to contain the "_jt" substring.
     # Row-subset all location x time matrices: the "_jt" matrices plus the
     # reported fit matrices, their per-observation confidence-weight matrices and
     # the surveillance trust tiers (reported_tier, read by the dispersion
     # estimate). These must stay row-aligned with reported_cases/deaths or a
     # subset/single-location fit would mismatch dimensions. intersect() keeps this
     # robust to older configs that lack them.
     location_params <- c(
          names(out)[grep('_jt$', names(out))],
          intersect(c("reported_cases", "reported_deaths",
                      "reported_cases_weight", "reported_deaths_weight",
                      "reported_tier"),
                    names(out))
     )

     for (l in location_params) {
          # Use drop=FALSE to maintain matrix structure even for single location
          out[[l]] <- out[[l]][sel, , drop = FALSE]
     }

     if (!is.null(pressure_new)) {
          out$external_pressure_jt <- if (is.null(out$external_pressure_jt)) {
               pressure_new
          } else {
               out$external_pressure_jt + pressure_new
          }
     }

     # Filter epidemic_peaks to the selected ISO codes. laser-cholera v0.13+
     # asserts every iso_code in epidemic_peaks appears in location_name.
     if (!is.null(out$epidemic_peaks) && nrow(out$epidemic_peaks) > 0L) {
          out$epidemic_peaks <- .filter_epidemic_peaks(
               peaks          = out$epidemic_peaks,
               date_start     = out$date_start,
               date_stop      = out$date_stop,
               location_names = out$location_name
          )
     }

     # Drop an empty (0-row) epidemic_peaks. A 0-row frame -- e.g. a no-peak
     # location, or a filter that matched nothing -- JSON-round-trips to a
     # worker WITHOUT its iso_code column, crashing laser-cholera params.py:303
     # (`.iso_code` on a column-less DataFrame, "object has no attribute
     # 'iso_code'"). Nulling it makes the engine skip the epidemic_peaks block.
     if (!is.null(out$epidemic_peaks) && NROW(out$epidemic_peaks) == 0L) {
          out$epidemic_peaks <- NULL
     }

     return(out)
}


# external_pressure_jt for the kept locations `sel` of `config`, from the
# observed reported_cases of every other location. A config that already holds
# all locations (nothing dropped) gets an all-zero matrix.
.mosaic_external_pressure_from_config <- function(config, sel, ...) {

     nL <- length(config$location_name)
     drop_idx <- setdiff(seq_len(nL), sel)

     need <- c("reported_cases", "N_j_initial", "longitude", "latitude", "tau_i",
               "mobility_omega", "mobility_gamma", "rho", "sigma", "chi_epidemic")
     missing_f <- need[vapply(need, function(f) is.null(config[[f]]), logical(1))]
     if (length(missing_f)) {
          stop("external_pressure = TRUE needs config field(s): ",
               paste(missing_f, collapse = ", "))
     }

     rc <- config$reported_cases
     if (!is.matrix(rc)) rc <- matrix(as.numeric(rc), nrow = nL)
     if (nrow(rc) != nL) {
          stop("reported_cases must have one row per location to build external_pressure_jt")
     }
     loc_vec <- function(x) if (length(x) == 1L) rep(as.numeric(x), nL) else as.numeric(x)
     N   <- loc_vec(config$N_j_initial)
     lon <- loc_vec(config$longitude)
     lat <- loc_vec(config$latitude)
     tau <- loc_vec(config$tau_i)

     if (!length(drop_idx)) {
          return(matrix(0, nrow = length(sel), ncol = ncol(rc)))
     }

     args <- list(
          cases_source   = rc[drop_idx, , drop = FALSE],
          N_source       = N[drop_idx],
          lon_source     = lon[drop_idx],
          lat_source     = lat[drop_idx],
          lon_target     = lon[sel],
          lat_target     = lat[sel],
          N_target       = N[sel],
          mobility_omega = as.numeric(config$mobility_omega),
          mobility_gamma = as.numeric(config$mobility_gamma),
          tau            = tau[drop_idx],
          lag_days       = 2L,
          rho            = as.numeric(config$rho),
          sigma          = as.numeric(config$sigma),
          chi            = as.numeric(config$chi_epidemic)
     )
     extra <- list(...)
     if (length(extra)) {
          allowed <- c("lag_days", "rho", "sigma", "chi")
          bad <- setdiff(names(extra), allowed)
          if (is.null(names(extra)) || any(!nzchar(names(extra))) || length(bad)) {
               stop("Arguments in ... must be named and one of: ",
                    paste(allowed, collapse = ", "))
          }
          args[names(extra)] <- extra
     }
     p <- do.call(calc_external_pressure, args)
     dimnames(p) <- NULL
     p
}
