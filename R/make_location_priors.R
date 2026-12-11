#' Build a priors object for a custom set of locations
#'
#' @description
#' The per-location steps of \code{data-raw/make_priors_default.R}, parameterised
#' by location set instead of \code{MOSAIC::iso_codes_mosaic}. Given a config
#' (its \code{location_name}, \code{N_j_initial} and \code{date_start}), a
#' \code{PATHS} list pointing at that config's data, and a base priors object,
#' it returns a priors object whose \code{parameters_location} entries cover
#' exactly \code{config$location_name}: sub-national units (for example the 47
#' Kenya counties) and national locations can be mixed. Global parameters are
#' copied from the base priors unchanged.
#'
#' @details
#' Each location-level parameter starts from an inherited entry, in this order:
#' an entry in \code{overrides}; the location's own entry in \code{priors_base}
#' (a location MOSAIC already has, such as a neighbouring country); otherwise
#' the \code{template} location's entry. The data-driven steps then overwrite the
#' locations in \code{derive}, mirroring \code{make_priors_default.R} (line
#' references are to that script at priors v18.1):
#' \itemize{
#'   \item \code{beta_j0_tot}, \code{p_beta}, \code{alpha_1}: inherited only
#'     (L128-149, L771-890 hold no data-derived rule that transfers to a new
#'     location: the per-country \code{beta_j0_tot} centres come from fits to
#'     each country's own surveillance).
#'   \item \code{tau_i} (L904-1025): lognormal from \code{tau} (median and 95%
#'     interval, or \code{meanlog}/\code{sdlog}); otherwise from
#'     \code{PATHS$MODEL_INPUT/param_tau_departure_overland.csv} when it covers
#'     every derived location; otherwise inherited.
#'   \item \code{theta_j} (L1031-1091): Beta fitted by
#'     \code{\link{fit_beta_from_ci}} to the \code{param_theta_WASH.csv} value
#'     +/- 0.05 (a location missing from the file gets the file mean +/- 0.0625).
#'   \item \code{a_1_j}, \code{a_2_j}, \code{b_1_j}, \code{b_2_j} (L1096-1222):
#'     Normal(mean, se / sqrt(0.5)) from the \code{cases} rows of
#'     \code{param_seasonal_dynamics.csv} (a location missing from the file gets
#'     Normal(0, 0.5 / sqrt(0.5))); stops if the prior means give a non-positive
#'     transmission envelope 1 + f(t).
#'   \item Initial conditions (L1238-1713) at \code{t0}: V1/V2 from
#'     \code{\link{est_initial_V1_V2}} (with \code{events} when given), E/I from
#'     \code{\link{est_initial_E_I}} (28-day window straddling \code{t0},
#'     quiet-start seeding Beta(1, 1e5), variance inflation 10), R from
#'     \code{\link{est_initial_R}} (with the prop_R median guard), S from
#'     \code{\link{est_initial_S}}. Initial conditions are estimated for every
#'     derived location, including base locations, because they belong to
#'     \code{t0}.
#'   \item \code{epidemic_threshold} (L1782-1918): the median weekly reported
#'     incidence per 100k over outbreak weeks (non-AI rows of
#'     \code{cholera_surveillance_weekly_combined.csv}), converted to
#'     symptomatic prevalence with the config's \code{rho}, \code{chi_endemic}
#'     and \code{gamma_1}; fewer than 10 outbreak weeks use the Zheng et al.
#'     (2022) 0.7/100k/week reference. Truncnorm(m, 0.65 m, m / 10,
#'     min(0.01, 10 m)).
#'   \item \code{psi_star_a/b/z/k} (L1945-2071): the generic priors for derived
#'     locations that are not in \code{priors_base}; base locations keep theirs.
#'   \item \code{mu_jt} block (L1717-1774): \code{.mosaic_mu_jt_prior()} from
#'     \code{cfr_estimates} for the locations it covers; locations it does not
#'     cover keep their \code{priors_base$mu_jt} entry. \code{sd_year} and
#'     \code{tau} come from \code{cfr_summary}.
#'   \item \code{iota_imp_j}: importation rate (see below).
#' }
#'
#' \strong{Importation rate prior.} The engine adds \code{iota_imp_j *
#' external_pressure_jt} to the per-susceptible force of infection, where the
#' pressure (\code{\link{calc_external_pressure}}) is the gravity-weighted
#' per-capita density of infected visitors built from daily INCIDENCE. An
#' infectious visitor present for a person-day contributes \eqn{R/D} infections
#' per day at frequency-dependent mixing, and one incident infection carries
#' \eqn{D} infectious days, so \code{iota_imp_j} is on the scale of a
#' reproduction number: the local infections caused per imported infection.
#' The default lognormal has median 1 (\code{iota_imp_median}), the reproduction
#' scale of endemic cholera, and \code{sdlog = 1} (\code{iota_imp_sdlog}; 95%
#' range 0.14-7.1): wide enough for the human-to-human share alone (p_beta,
#' mean ~0.35, so R_h ~0.4-1) at the low end and for explosive onsets (R 2-4;
#' Mukandavire et al. 2011 PNAS, Zimbabwe 1.1-2.7) with a factor ~2 for the
#' fixed reporting scale and gravity kernel of the pressure at the high end.
#' Locations in \code{iota_imp_off} are pinned at 0 (\code{fixed}).
#'
#' @param config A config list with at least \code{location_name},
#'   \code{N_j_initial} and \code{date_start} (and \code{date_stop}, used by the
#'   quiet-start rule of \code{est_initial_E_I()}). \code{rho},
#'   \code{chi_endemic} and \code{gamma_1}, when present, drive the
#'   \code{epidemic_threshold} conversion; otherwise those of
#'   \code{MOSAIC::config_default} are used.
#' @param PATHS Paths list (as \code{\link{get_paths}}) pointing at this
#'   config's data: \code{MODEL_INPUT}, \code{DATA_PROCESSED},
#'   \code{DATA_CHOLERA_DAILY}, \code{DATA_DEMOGRAPHICS} (see Details).
#' @param priors_base Base priors object (default \code{MOSAIC::priors_default}):
#'   source of the global parameters, of the template entries, and of the
#'   entries of locations it already contains.
#' @param template Location code whose entries a new location inherits
#'   (default \code{"KEN"}).
#' @param overrides Optional named list: \code{overrides[[param]]} is either a
#'   single prior entry (\code{list(distribution =, parameters =)}) applied to
#'   every location, or a named list of entries by location code. Applied before
#'   the data-driven steps, so a derived location's data-driven value replaces it
#'   unless the location is left out of \code{derive}.
#' @param derive Locations whose data-driven priors are rebuilt (default
#'   \code{NULL}: all of \code{config$location_name}).
#' @param tau Optional data frame of departure-probability priors with a
#'   \code{location_name} (or \code{iso_code}) column and either \code{meanlog}
#'   and \code{sdlog} or \code{median}, \code{ci_lo} and \code{ci_hi} (95%).
#' @param initial_conditions Logical; estimate the initial-condition priors
#'   (default TRUE).
#' @param t0 Initial-condition epoch (default \code{config$date_start}).
#' @param events Optional OCV events table passed to
#'   \code{est_initial_V1_V2(events = )}; \code{NULL} uses that function's
#'   default source (the GTFCC country request log). A supplied table replaces
#'   that log for EVERY location, so it must also carry the rows of any national
#'   location (e.g. a neighbouring country) whose OCV history should count.
#' @param ic_n_samples Named integer vector of Monte Carlo sizes for
#'   \code{E_I}, \code{R} and \code{S} (defaults 1000, 100, 100, as in
#'   \code{make_priors_default.R}).
#' @param variance_inflation_E_I Scalar variance inflation of the E/I Beta
#'   priors (default 10; derivation in \code{make_priors_default.R} L1386-1413).
#' @param variance_inflation_R Named numeric vector (by location) or scalar for
#'   \code{est_initial_R()}; default: the template's value in
#'   \code{make_priors_default.R} (KEN 5) for every location.
#' @param epidemic_threshold Logical; derive \code{epidemic_threshold}
#'   (default TRUE).
#' @param cfr_estimates,cfr_summary CFR estimates (columns of
#'   \code{cfr_hierarchical_estimates.csv}) and model summary (needs
#'   \code{sigma}, \code{tau}); default: read from \code{PATHS$MODEL_INPUT}
#'   when present. With neither, the \code{mu_jt} block is copied from
#'   \code{priors_base} for the locations it has.
#' @param mu_jt_sd_product Residual SD of the CFR centre (default 0.3, as
#'   \code{make_priors_default.R}).
#' @param mu_jt_year_min First year kept in the \code{mu_jt} block (default the
#'   earlier of 2010 and the year of \code{date_start}).
#' @param iota_imp_median,iota_imp_sdlog Lognormal importation-rate prior
#'   (defaults 1 and 1; see Details).
#' @param iota_imp_off Locations whose \code{iota_imp_j} is pinned at 0.
#' @param parallel Logical; passed to \code{est_initial_E_I()} and
#'   \code{est_initial_R()} (default FALSE).
#' @param seed Integer seed of the initial-condition Monte Carlo (default
#'   \code{20260930L}, the \code{make_priors_default.R} value).
#' @param verbose Logical; print progress (default TRUE).
#'
#' @return A priors list in the format of \code{MOSAIC::priors_default}:
#'   \code{metadata}, \code{parameters_global} (from \code{priors_base}),
#'   \code{parameters_location} (every entry over exactly
#'   \code{config$location_name}, plus \code{iota_imp_j}) and \code{mu_jt}.
#'
#' @seealso \code{\link{get_location_priors}}, \code{\link{sample_parameters}}
#' @examples
#' \dontrun{
#' priors <- make_location_priors(config_kenya, PATHS_kenya, template = "KEN",
#'                                events = ocv_events, iota_imp_off = c("UGA", "TZA"))
#' }
#' @export
make_location_priors <- function(config,
                                 PATHS,
                                 priors_base = NULL,
                                 template = "KEN",
                                 overrides = NULL,
                                 derive = NULL,
                                 tau = NULL,
                                 initial_conditions = TRUE,
                                 t0 = NULL,
                                 events = NULL,
                                 ic_n_samples = c(E_I = 1000L, R = 100L, S = 100L),
                                 variance_inflation_E_I = 10,
                                 variance_inflation_R = NULL,
                                 epidemic_threshold = TRUE,
                                 cfr_estimates = NULL,
                                 cfr_summary = NULL,
                                 mu_jt_sd_product = 0.3,
                                 mu_jt_year_min = NULL,
                                 iota_imp_median = 1,
                                 iota_imp_sdlog = 1,
                                 iota_imp_off = character(0),
                                 parallel = FALSE,
                                 seed = 20260930L,
                                 verbose = TRUE) {

     say <- function(...) if (isTRUE(verbose)) message(...)

     # ---- inputs --------------------------------------------------------------
     if (is.null(priors_base)) priors_base <- MOSAIC::priors_default
     locs <- as.character(config$location_name)
     if (!length(locs) || anyNA(locs) || anyDuplicated(locs))
          stop("config$location_name must be a non-empty vector of unique location codes.")
     if (length(config$N_j_initial) != length(locs) || any(!is.finite(config$N_j_initial)) ||
         any(config$N_j_initial <= 0))
          stop("config$N_j_initial must give a positive population for every location.")
     if (is.null(config$date_start)) stop("config$date_start is required.")
     date_start <- as.Date(config$date_start)
     t0 <- if (is.null(t0)) date_start else as.Date(t0)
     derive <- if (is.null(derive)) locs else intersect(as.character(derive), locs)
     new_locs <- setdiff(locs, names(priors_base$parameters_location$beta_j0_tot$location))
     for (nm in c("E_I", "R", "S")) if (is.na(ic_n_samples[nm])) ic_n_samples[nm] <- c(E_I = 1000L, R = 100L, S = 100L)[[nm]]
     N <- stats::setNames(as.numeric(config$N_j_initial), locs)

     out <- list(
          metadata = list(
               version = "location-1.0",
               date = Sys.Date(),
               build_date_start = as.character(date_start),
               ic_t0 = as.character(t0),
               template = template,
               base_version = priors_base$metadata$version,
               derived_locations = derive,
               description = paste0(
                    "Location priors from make_location_priors() (the per-location steps of ",
                    "data-raw/make_priors_default.R over a custom location set) on base priors v",
                    priors_base$metadata$version, ", template ", template, ", t0 ", format(t0), ".")
          ),
          parameters_global = priors_base$parameters_global,
          parameters_location = list()
     )

     # ---- 1. inherited entries (override > own base entry > template) ----------
     for (p in names(priors_base$parameters_location)) {
          bp <- priors_base$parameters_location[[p]]
          ov <- overrides[[p]]
          out$parameters_location[[p]] <- list(description = bp$description, location = list())
          for (loc in locs) {
               e <- NULL
               if (!is.null(ov)) e <- if (!is.null(ov$distribution)) ov else ov[[loc]]
               if (is.null(e)) e <- bp$location[[loc]]
               if (is.null(e)) e <- bp$location[[template]]
               if (is.null(e)) stop("No prior for ", p, " in location ", loc, ": template '", template,
                                    "' has no entry; pass it in `overrides`.")
               out$parameters_location[[p]]$location[[loc]] <- e
          }
     }
     setloc <- function(p, loc, entry) out$parameters_location[[p]]$location[[loc]] <<- entry

     # ---- 2. tau_i (make_priors_default.R L904-1025) ---------------------------
     tau_tab <- NULL
     if (!is.null(tau)) {
          tau_tab <- as.data.frame(tau, stringsAsFactors = FALSE)
          if (is.null(tau_tab$location_name)) tau_tab$location_name <- tau_tab$iso_code
          if (is.null(tau_tab$meanlog)) {
               if (!all(c("median", "ci_lo", "ci_hi") %in% names(tau_tab)))
                    stop("`tau` needs meanlog/sdlog or median/ci_lo/ci_hi columns.")
               tau_tab$meanlog <- log(tau_tab$median)
               tau_tab$sdlog   <- (log(tau_tab$ci_hi) - log(tau_tab$ci_lo)) / (2 * stats::qnorm(0.975))
          }
     } else {
          f <- file.path(PATHS$MODEL_INPUT, "param_tau_departure_overland.csv")
          if (!is.null(PATHS$MODEL_INPUT) && file.exists(f)) {
               tv <- utils::read.csv(f, stringsAsFactors = FALSE)
               if (all(c("iso_code", "meanlog", "sdlog") %in% names(tv)) && all(derive %in% tv$iso_code)) {
                    tv$location_name <- tv$iso_code
                    tau_tab <- tv
               }
          }
     }
     if (!is.null(tau_tab)) {
          for (loc in intersect(derive, tau_tab$location_name)) {
               r <- tau_tab[tau_tab$location_name == loc, , drop = FALSE][1, ]
               if (is.finite(r$meanlog) && is.finite(r$sdlog) && r$sdlog > 0)
                    setloc("tau_i", loc, list(distribution = "lognormal",
                                              parameters = list(meanlog = r$meanlog, sdlog = r$sdlog)))
          }
          say(sprintf("tau_i: lognormal prior for %d of %d derived locations",
                      length(intersect(derive, tau_tab$location_name)), length(derive)))
     } else say("tau_i: no tau table; inherited")

     # ---- 3. theta_j (L1031-1091) ----------------------------------------------
     wash_file <- file.path(PATHS$MODEL_INPUT, "param_theta_WASH.csv")
     if (!is.null(PATHS$MODEL_INPUT) && file.exists(wash_file)) {
          wash <- utils::read.csv(wash_file, stringsAsFactors = FALSE)
          half <- 0.05   # theta_uncertainty_one_sided
          for (loc in derive) {
               v <- wash$parameter_value[wash$j == loc]
               if (length(v) > 0) {
                    v <- v[1]; lo <- pmax(0.001, v - half); hi <- pmin(0.999, v + half)
               } else {
                    v <- mean(wash$parameter_value, na.rm = TRUE)
                    lo <- pmax(0.001, v - half * 1.25); hi <- pmin(0.999, v + half * 1.25)
               }
               fb <- fit_beta_from_ci(mode_val = v, ci_lower = lo, ci_upper = hi)
               setloc("theta_j", loc, list(distribution = "beta",
                                           parameters = list(shape1 = fb$shape1, shape2 = fb$shape2)))
          }
          say("theta_j: from ", wash_file)
     } else warning("make_location_priors: param_theta_WASH.csv not found; theta_j inherited.", call. = FALSE)

     # ---- 4. seasonality a/b (L1096-1222) --------------------------------------
     seas_keys <- c(a_1_j = "a_1", a_2_j = "a_2", b_1_j = "b_1", b_2_j = "b_2")
     seas_file <- file.path(PATHS$MODEL_INPUT, "param_seasonal_dynamics.csv")
     uf <- 0.5   # seasonality_uncertainty_factor
     if (!is.null(PATHS$MODEL_INPUT) && file.exists(seas_file)) {
          ps <- utils::read.csv(seas_file, stringsAsFactors = FALSE)
          ps <- ps[ps$response == "cases", , drop = FALSE]
          for (k in names(seas_keys)) for (loc in derive) {
               r <- ps[ps$country_iso_code == loc & ps$parameter == seas_keys[[k]], , drop = FALSE]
               if (nrow(r) > 0) {
                    e <- list(distribution = "normal", parameters = list(mean = r$mean[1], sd = r$se[1] / sqrt(uf)))
               } else {
                    warning("Seasonal parameter ", k, " not found for ", loc, " - using defaults", call. = FALSE)
                    e <- list(distribution = "normal", parameters = list(mean = 0, sd = 0.5 / sqrt(uf)))
               }
               setloc(k, loc, e)
          }
          say("a/b seasonal: from ", seas_file)
     } else warning("make_location_priors: param_seasonal_dynamics.csv not found; seasonal priors inherited.",
                    call. = FALSE)
     tt <- seq_len(365L)
     env_min <- vapply(derive, function(loc) {
          cf <- vapply(names(seas_keys), function(k)
               out$parameters_location[[k]]$location[[loc]]$parameters$mean, numeric(1))
          1 + min(cf[["a_1_j"]] * cos(2 * pi * tt / 365) + cf[["b_1_j"]] * sin(2 * pi * tt / 365) +
                       cf[["a_2_j"]] * cos(4 * pi * tt / 365) + cf[["b_2_j"]] * sin(4 * pi * tt / 365))
     }, numeric(1))
     if (any(env_min <= 0))
          stop("Seasonal prior means give a non-positive transmission envelope min(1 + f(t)) for: ",
               paste(sprintf("%s (%.2f)", derive[env_min <= 0], env_min[env_min <= 0]), collapse = ", "),
               ". Re-run est_seasonal_dynamics() (>= v0.100.0) for these locations.")

     # ---- 5. initial conditions (L1238-1713) -----------------------------------
     if (isTRUE(initial_conditions)) {
          cfg_ic <- config
          cfg_ic$location_name <- locs
          cfg_ic$N_j_initial <- unname(N)
          upd <- function(p, est_locs) {
               n <- 0L
               for (loc in intersect(derive, names(est_locs))) {
                    e <- est_locs[[loc]]
                    s1 <- if (!is.null(e$shape1)) e$shape1 else e$parameters$shape1
                    s2 <- if (!is.null(e$shape2)) e$shape2 else e$parameters$shape2
                    if (!is.null(s1) && !is.na(s1)) {
                         setloc(p, loc, list(distribution = "beta", parameters = list(shape1 = s1, shape2 = s2)))
                         n <- n + 1L
                    }
               }
               n
          }
          # Fallback templates first (L1238-1376); I from 100 infected at N_j
          # (L1300-1349; the config population stands in for the UN WPP lookup).
          for (loc in derive) {
               setloc("prop_V1_initial", loc, list(distribution = "beta", parameters = list(shape1 = 0.5, shape2 = 49.5)))
               setloc("prop_V2_initial", loc, list(distribution = "beta", parameters = list(shape1 = 0.5, shape2 = 99.5)))
               setloc("prop_E_initial", loc, list(distribution = "beta", parameters = list(shape1 = 0.01, shape2 = 99999.99)))
               setloc("prop_I_initial", loc, list(distribution = "beta",
                                                  parameters = list(shape1 = 1, shape2 = max(2, N[[loc]] / 100 - 1))))
               setloc("prop_R_initial", loc, list(distribution = "beta", parameters = list(shape1 = 3.5, shape2 = 14)))
          }
          # V1/V2 from OCV history (L1264-1279)
          v_args <- list(PATHS = PATHS, config = cfg_ic, date_start = t0, verbose = FALSE)
          if (!is.null(events)) {
               if (!"events" %in% names(formals(est_initial_V1_V2)))
                    stop("`events` was given but est_initial_V1_V2() has no `events` argument in this MOSAIC build.")
               v_args$events <- events
          }
          ocv <- do.call(est_initial_V1_V2, v_args)
          upd("prop_V1_initial", ocv$parameters_location$prop_V1_initial$location)
          upd("prop_V2_initial", ocv$parameters_location$prop_V2_initial$location)
          # E/I (L1386-1515)
          ei <- est_initial_E_I(PATHS = PATHS, priors = out, config = cfg_ic,
                                n_samples = ic_n_samples[["E_I"]], t0 = t0,
                                lookback_days = 14, lookahead_days = 14,
                                quiet_start = "seed", quiet_seed_shape1 = 1, quiet_seed_shape2 = 1e5,
                                variance_inflation = variance_inflation_E_I,
                                verbose = FALSE, parallel = parallel, seed = seed)
          n_ei <- upd("prop_E_initial", ei$parameters_location$prop_E_initial$parameters$location)
          upd("prop_I_initial", ei$parameters_location$prop_I_initial$parameters$location)
          out$metadata$quiet_start_seeded <- intersect(ei$metadata$quiet_start_seeded, derive)
          out$metadata$imputed_window_fallback <- intersect(ei$metadata$imputed_window_fallback, derive)
          # R (L1535-1651); template KEN's variance inflation (5, L1572) by default
          if (is.null(variance_inflation_R)) variance_inflation_R <- 5
          if (length(variance_inflation_R) > 1L) {
               miss <- setdiff(locs, names(variance_inflation_R))
               variance_inflation_R <- c(variance_inflation_R, stats::setNames(rep(variance_inflation_R[[1]], length(miss)), miss))
          }
          ir <- est_initial_R(PATHS = PATHS, priors = out, config = cfg_ic,
                              n_samples = ic_n_samples[["R"]], t0 = t0, disaggregate = TRUE,
                              variance_inflation = variance_inflation_R,
                              verbose = FALSE, parallel = parallel, seed = seed)
          r_locs <- ir$parameters_location$prop_R_initial$parameters$location
          bad <- vapply(intersect(derive, names(r_locs)), function(loc) {
               a <- r_locs[[loc]]$shape1; b <- r_locs[[loc]]$shape2
               if (is.null(a) || is.null(b) || !is.finite(a) || !is.finite(b)) return(FALSE)
               stats::qbeta(0.5, a, b) < 0.1 * a / (a + b)
          }, logical(1))
          if (any(bad)) stop("prop_R_initial prior median < 0.1 x mean for: ",
                             paste(names(bad)[bad], collapse = ", "),
                             " -- re-derive variance_inflation_R.", call. = FALSE)
          n_r <- upd("prop_R_initial", r_locs)
          # S (L1654-1713): inert in sampling (S is the simplex residual)
          ic_s <- est_initial_S(PATHS = PATHS, priors = out, config = cfg_ic,
                              n_samples = ic_n_samples[["S"]], t0 = t0, variance_inflation = 1,
                              verbose = FALSE, min_S_proportion = 0.001, seed = seed)
          upd("prop_S_initial", ic_s$parameters_location$prop_S_initial$parameters$location)
          say(sprintf("Initial conditions at %s: E/I estimated for %d, R for %d of %d derived locations; quiet start: %s",
                      format(t0), n_ei, n_r, length(derive),
                      if (length(out$metadata$quiet_start_seeded)) paste(out$metadata$quiet_start_seeded, collapse = " ") else "none"))
     }

     # ---- 6. epidemic_threshold (L1782-1918) -----------------------------------
     if (isTRUE(epidemic_threshold)) {
          sw_file <- file.path(PATHS$DATA_PROCESSED, "cholera/weekly/cholera_surveillance_weekly_combined.csv")
          da_file <- file.path(PATHS$DATA_DEMOGRAPHICS, "UN_world_population_prospects_annual.csv")
          if (!file.exists(sw_file) || !file.exists(da_file))
               stop("epidemic_threshold needs ", sw_file, " and ", da_file, " (or epidemic_threshold = FALSE).")
          sw <- utils::read.csv(sw_file, stringsAsFactors = FALSE)
          da <- utils::read.csv(da_file, stringsAsFactors = FALSE)
          da$population <- da$total_population
          cd <- MOSAIC::config_default
          rho_v <- if (!is.null(config$rho)) config$rho else cd$rho
          chi_v <- if (!is.null(config$chi_endemic)) config$chi_endemic else cd$chi_endemic
          g1_v  <- if (!is.null(config$gamma_1)) config$gamma_1 else cd$gamma_1
          conv <- function(per100k) (per100k / 1e5) * (chi_v / rho_v) / (7 * g1_v)
          src_ok <- if ("source" %in% names(sw)) is.na(sw$source) | sw$source != "AI" else TRUE
          ob <- sw[sw$iso_code %in% derive & src_ok & !is.na(sw$cases) & sw$cases > 0, , drop = FALSE]
          ob$dem_year <- pmin(ob$year, max(da$year))
          ob <- merge(ob, da[, c("iso_code", "year", "population")], by.x = c("iso_code", "dem_year"),
                      by.y = c("iso_code", "year"), all.x = TRUE)
          ob$inc <- ob$cases / ob$population * 1e5
          n_fb <- 0L
          for (loc in derive) {
               x <- ob$inc[ob$iso_code == loc & !is.na(ob$inc)]
               fb <- length(x) < 10L   # MIN_OUTBREAK_WEEKS_FOR_DATA_PRIOR
               pm <- conv(if (fb) 0.7 else stats::median(x))   # Zheng et al. 2022 IJID fallback
               n_fb <- n_fb + fb
               setloc("epidemic_threshold", loc, list(distribution = "truncnorm", parameters = list(
                    mean = pm, sd = pm * 0.65, a = pm / 10, b = min(0.01, pm * 10))))
          }
          say(sprintf("epidemic_threshold: %d data-derived, %d Zheng fallback", length(derive) - n_fb, n_fb))
     }

     # ---- 7. psi_star generic priors for new locations (L1945-2071) -------------
     for (loc in intersect(derive, new_locs)) {
          setloc("psi_star_a", loc, list(distribution = "truncnorm", parameters = list(mean = 1, sd = 1, a = 0, b = Inf)))
          setloc("psi_star_b", loc, list(distribution = "normal", parameters = list(mean = 1.0, sd = 2.5)))
          setloc("psi_star_z", loc, list(distribution = "beta", parameters = list(shape1 = 2, shape2 = 1)))
          setloc("psi_star_k", loc, list(distribution = "truncnorm", parameters = list(mean = 0, sd = 25, a = -90, b = 90)))
     }

     # ---- 8. iota_imp_j ------------------------------------------------------------
     if (!is.numeric(iota_imp_median) || iota_imp_median <= 0 || !is.numeric(iota_imp_sdlog) || iota_imp_sdlog <= 0)
          stop("iota_imp_median and iota_imp_sdlog must be positive.")
     out$parameters_location$iota_imp_j <- list(
          description = paste0("Importation rate: local infections per imported infection (multiplies ",
                               "external_pressure_jt in the force of infection); lognormal, median ",
                               format(iota_imp_median), ", sdlog ", format(iota_imp_sdlog),
                               "; fixed 0 where importation is off."),
          location = list())
     for (loc in locs) {
          setloc("iota_imp_j", loc, if (loc %in% iota_imp_off)
               list(distribution = "fixed", parameters = list(value = 0))
               else list(distribution = "lognormal",
                         parameters = list(meanlog = log(iota_imp_median), sdlog = iota_imp_sdlog)))
     }

     # ---- 9. mu_jt block (L1717-1774) --------------------------------------------
     if (is.null(cfr_estimates) && !is.null(PATHS$MODEL_INPUT)) {
          f <- file.path(PATHS$MODEL_INPUT, "cfr_hierarchical_estimates.csv")
          if (file.exists(f)) cfr_estimates <- utils::read.csv(f, stringsAsFactors = FALSE)
     }
     if (is.null(cfr_summary) && !is.null(PATHS$MODEL_INPUT)) {
          f <- file.path(PATHS$MODEL_INPUT, "cfr_model_summary.rds")
          if (file.exists(f)) cfr_summary <- readRDS(f)
     }
     base_mu <- priors_base$mu_jt
     cfr_locs <- if (is.null(cfr_estimates)) character(0) else intersect(locs, cfr_estimates$iso_code)
     if (length(cfr_locs)) {
          if (is.null(cfr_summary$sigma) || !is.finite(cfr_summary$sigma) || cfr_summary$sigma <= 0)
               stop("cfr_summary must carry a positive country-year SD (sigma).")
          if (is.null(mu_jt_year_min)) mu_jt_year_min <- min(2010L, as.integer(format(date_start, "%Y")))
          mu <- .mosaic_mu_jt_prior(cfr_estimates, location_name = cfr_locs, sd_year = cfr_summary$sigma,
                                    tau = if (is.null(cfr_summary$tau)) NA_real_ else cfr_summary$tau,
                                    sd_product = mu_jt_sd_product, year_min = mu_jt_year_min)
     } else {
          if (is.null(base_mu)) stop("No CFR estimates and no mu_jt block in priors_base.")
          mu <- base_mu; mu$location <- list()
     }
     rest <- setdiff(locs, cfr_locs)
     miss <- setdiff(rest, names(base_mu$location))
     if (length(miss)) stop("No mu_jt prior for: ", paste(miss, collapse = ", "),
                            " (not in cfr_estimates nor in priors_base$mu_jt).")
     for (loc in rest) mu$location[[loc]] <- base_mu$location[[loc]]
     mu$location <- mu$location[locs]
     out$mu_jt <- mu
     say(sprintf("mu_jt: %d locations from cfr_estimates, %d from priors_base", length(cfr_locs), length(rest)))

     out
}
