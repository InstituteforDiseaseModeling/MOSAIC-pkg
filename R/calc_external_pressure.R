#' External infection pressure from observed cases in locations that are not simulated
#'
#' Builds the \code{external_pressure_jt} matrix that drives the engine's
#' optional importation term. For each target location \eqn{j} and day \eqn{t}
#' it returns the per-capita density of infectious visitors that the observed
#' epidemics in the source locations \eqn{k} deliver to \eqn{j}, through the
#' same gravity kernel the engine uses for between-location mixing
#' (\code{sim_pi_ij()}):
#'
#' \deqn{P_{jt} = \frac{1}{N_j} \sum_k \tau_k \, \pi_{kj} \, I_k(t - L),
#'   \qquad I_k(t) = \frac{\chi}{\rho \, \sigma} \, C_k(t),}
#'
#' where \eqn{C_k(t)} is the reported daily cases of source \eqn{k},
#' \eqn{\pi_{kj}} the row-stochastic gravity weight of destination \eqn{j} for
#' travellers leaving \eqn{k}, \eqn{\tau_k} the source's departure probability
#' and \eqn{L} the lag. Equivalently \eqn{P_{jt} = \sum_k w_{jk} I_k(t-L)/N_k}
#' with \eqn{w_{jk} = \tau_k \pi_{kj} N_k / N_j}: a gravity-weighted source
#' prevalence.
#'
#' The engine adds \code{iota_imp_j * external_pressure_jt[j, t]} to the
#' per-susceptible human force of infection. With this pressure that is exactly
#' the immigrating term of the engine's human-to-human force of infection
#' (\code{beta * (tau_k * I_k * pi_kj) / N_j}, at \code{alpha_1 = alpha_2 = 1})
#' with \code{iota_imp_j} in the place of \code{beta_jt_hum[j]} -- so
#' \code{iota_imp_j} is on the scale of \code{beta_j0_hum}, scaled by how far
#' daily infection incidence understates the infectious stock (roughly the
#' infectious period, which the parameter absorbs).
#'
#' @section The gravity kernel:
#' \eqn{\pi} is computed over the union of targets and sources, with the
#' targets first, exactly as \code{sim_pi_ij()} computes it for a config
#' containing all of them: a source's travellers are shared among every other
#' location, sources included. When the targets and sources together are the
#' locations of one full config (the single-location use in
#' \code{get_location_config(external_pressure = TRUE)}), \eqn{\pi} is the
#' full config's own \code{pi_ij}.
#'
#' @section Reporting scale:
#' The engine reports \code{round(Binomial(new symptomatic, rho) / chi)}, so the
#' observed cases are inverted to infections as \code{cases * chi / (rho *
#' sigma)}: dividing by \code{rho} undoes care-seeking, by \code{sigma} adds the
#' asymptomatic infections, and multiplying by \code{chi} removes the
#' non-cholera suspected cases. The scale is fixed when the pressure is built;
#' it is not re-derived for each sampled parameter set, and \code{iota_imp_j}
#' absorbs any mismatch.
#'
#' @section Missing data and the lag:
#' An \code{NA} observation contributes nothing (it is read as 0), as do the
#' first \code{lag_days} days, which have no lagged observation. Surveillance
#' gaps therefore read as no external pressure, not as unknown pressure; fill
#' them before calling if that is wrong for the application.
#'
#' @param cases_source Numeric matrix \code{[n_source, n_time]} of observed
#'   daily reported cases in the source locations (\code{NA} allowed). A
#'   vector is taken as a single source.
#' @param N_source Population of each source location (length \code{n_source}).
#' @param lon_source,lat_source Source centroids, decimal degrees.
#' @param lon_target,lat_target Target centroids, decimal degrees.
#' @param N_target Population of each target location.
#' @param mobility_omega,mobility_gamma Gravity exponents on destination
#'   population and distance (as \code{config$mobility_omega},
#'   \code{config$mobility_gamma}).
#' @param tau Departure probability of each source (length 1 or
#'   \code{n_source}), as \code{config$tau_i}.
#' @param lag_days Whole number of days between an observed case and the
#'   pressure it exerts (default 2, about one incubation period).
#' @param rho,sigma,chi Reporting scale: care-seeking probability, symptomatic
#'   fraction and positive predictive value of a suspected case (see Reporting
#'   scale). \code{config$rho}, \code{config$sigma} and
#'   \code{config$chi_epidemic} are the usual choices.
#'
#' @return Numeric matrix \code{[n_target, n_time]}, finite and \code{>= 0},
#'   with row names \code{names(N_target)} when \code{N_target} is named.
#'
#' @seealso \code{\link{get_location_config}} (\code{external_pressure = TRUE})
#'   builds it from a config.
#'
#' @examples
#' cases <- matrix(c(0, 10, 50, 80, 40, 10, 0), nrow = 1)
#' calc_external_pressure(cases, N_source = 1e6,
#'                        lon_source = 42, lat_source = 2,
#'                        lon_target = 40, lat_target = 1, N_target = 5e5,
#'                        mobility_omega = 0.5, mobility_gamma = 1.5,
#'                        tau = 0.001, lag_days = 2,
#'                        rho = 0.5, sigma = 0.25, chi = 0.8)
#' @export
calc_external_pressure <- function(cases_source,
                                   N_source,
                                   lon_source, lat_source,
                                   lon_target, lat_target,
                                   N_target,
                                   mobility_omega, mobility_gamma,
                                   tau,
                                   lag_days = 2L,
                                   rho, sigma, chi) {

     if (is.data.frame(cases_source)) cases_source <- as.matrix(cases_source)
     if (!is.matrix(cases_source)) cases_source <- matrix(cases_source, nrow = 1L)
     if (!is.numeric(cases_source)) stop("cases_source must be numeric.", call. = FALSE)

     n_src <- nrow(cases_source)
     n_t   <- ncol(cases_source)
     n_tgt <- length(N_target)

     chk_len <- function(x, n, nm) {
          if (!is.numeric(x) || length(x) != n || any(!is.finite(x))) {
               stop(sprintf("%s must be a finite numeric vector of length %d.", nm, n),
                    call. = FALSE)
          }
     }
     chk_len(N_source, n_src, "N_source")
     chk_len(lon_source, n_src, "lon_source")
     chk_len(lat_source, n_src, "lat_source")
     if (n_tgt < 1L) stop("N_target must have at least one location.", call. = FALSE)
     chk_len(N_target, n_tgt, "N_target")
     chk_len(lon_target, n_tgt, "lon_target")
     chk_len(lat_target, n_tgt, "lat_target")
     if (any(N_source <= 0) || any(N_target <= 0)) {
          stop("N_source and N_target must be positive.", call. = FALSE)
     }
     if (length(tau) == 1L) tau <- rep(tau, n_src)
     chk_len(tau, n_src, "tau")
     if (any(tau < 0 | tau > 1)) stop("tau must lie in [0, 1].", call. = FALSE)
     for (nm in c("mobility_omega", "mobility_gamma", "rho", "sigma", "chi", "lag_days")) {
          v <- get(nm)
          if (!is.numeric(v) || length(v) != 1L || !is.finite(v)) {
               stop(sprintf("%s must be a single finite number.", nm), call. = FALSE)
          }
     }
     if (lag_days < 0 || lag_days != trunc(lag_days)) {
          stop("lag_days must be a non-negative whole number.", call. = FALSE)
     }
     if (rho <= 0 || rho > 1 || sigma <= 0 || sigma > 1 || chi <= 0 || chi > 1) {
          stop("rho, sigma and chi must lie in (0, 1].", call. = FALSE)
     }

     out <- matrix(0, nrow = n_tgt, ncol = n_t)
     if (!is.null(names(N_target))) rownames(out) <- names(N_target)
     if (n_src == 0L || n_t == 0L) return(out)

     # Gravity kernel over targets + sources, targets first: the engine's own
     # sim_pi_ij() on the combined location set. pi[k, j] is the share of k's
     # travellers that go to j.
     N_all <- c(as.numeric(N_target), as.numeric(N_source))
     d <- sim_distance_matrix(c(lat_target, lat_source), c(lon_target, lon_source))
     pi_all <- sim_pi_ij(N_all, d, mobility_omega, mobility_gamma)
     pi_src_tgt <- pi_all[n_tgt + seq_len(n_src), seq_len(n_tgt), drop = FALSE]

     # Inferred infections in the sources, NA -> 0, then lagged.
     inf <- cases_source * (chi / (rho * sigma))
     inf[!is.finite(inf)] <- 0
     if (any(inf < 0)) stop("cases_source must be >= 0.", call. = FALSE)
     lag_days <- as.integer(lag_days)
     if (lag_days >= n_t) return(out)
     keep <- seq_len(n_t - lag_days)
     lagged <- matrix(0, nrow = n_src, ncol = n_t)
     lagged[, lag_days + keep] <- inf[, keep, drop = FALSE]

     # [n_tgt, n_src] weight tau_k * pi_kj / N_j, then one matrix product.
     w <- t(pi_src_tgt * tau) / as.numeric(N_target)
     out[] <- w %*% lagged
     out[out < 0] <- 0
     out
}
