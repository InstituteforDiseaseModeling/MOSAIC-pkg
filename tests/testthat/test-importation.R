# =============================================================================
# Exogenous importation (MOSAIC-Kenya plan section 0.3)
#
# iota_imp_j x external_pressure_jt is added to the per-susceptible human force
# of infection. Absent, zero, or without a pressure, the engine must be exactly
# the engine without it: every national config is in that state, and the
# replay parity harness (test-sim_engine_replay.R) covers it draw for draw.
# These tests cover the production ("rng") behaviour, which replay cannot.
# =============================================================================

.imp_cfg <- function() MOSAIC::config_simulation_epidemic   # FOO, BAR, BAZ; 366 days

# One closed patch with no infection anywhere at t = 0. With beta set to 0 the
# only possible source of infection is importation.
.imp_closed <- function(no_transmission = TRUE) {
  one <- MOSAIC::get_location_config(iso = "BAR", config = .imp_cfg())
  one$I_j_initial <- 0L
  one$E_j_initial <- 0L
  one$S_j_initial <- as.integer(one$N_j_initial - one$R_j_initial -
                                  one$V1_j_initial - one$V2_j_initial)
  if (no_transmission) {
    one$beta_j0_hum <- 0
    one$beta_j0_env <- 0
  }
  one
}

.run_res <- function(cfg, seed = 7L) {
  MOSAIC::run_simulation(cfg, seed = seed, quiet = TRUE)$results
}

# -----------------------------------------------------------------------------
# Off means off
# -----------------------------------------------------------------------------

test_that("absent, zero or unpaired importation fields leave every channel bit-identical", {
  cfg <- .imp_cfg()
  nT <- ncol(cfg$reported_cases)
  ref <- .run_res(cfg)

  zero_iota <- cfg
  zero_iota$iota_imp_j <- c(0, 0, 0)
  zero_iota$external_pressure_jt <- matrix(1e-3, 3, nT)
  expect_identical(.run_res(zero_iota), ref)

  zero_p <- cfg
  zero_p$iota_imp_j <- c(0.5, 0.2, 0.1)
  zero_p$external_pressure_jt <- matrix(0, 3, nT)
  expect_identical(.run_res(zero_p), ref)

  only_p <- cfg
  only_p$external_pressure_jt <- matrix(1e-3, 3, nT)
  expect_identical(.run_res(only_p), ref)

  # iota without any pressure is a likely misconfiguration: off, with a warning.
  only_iota <- cfg
  only_iota$iota_imp_j <- c(0.5, 0.2, 0.1)
  rm(list = ls(MOSAIC:::.mosaic_once), envir = MOSAIC:::.mosaic_once)
  expect_warning(r <- .run_res(only_iota), "no `external_pressure_jt`")
  expect_identical(r, ref)

  # Off draws nothing extra either.
  cov_ref <- attr(MOSAIC::run_simulation(cfg, seed = 7L), "sim_coverage")
  cov_off <- attr(MOSAIC::run_simulation(zero_iota, seed = 7L), "sim_coverage")
  expect_identical(cov_off, cov_ref)
})

test_that("switching importation on changes probabilities, never the number of draws", {
  cfg <- .imp_cfg()
  on <- cfg
  on$iota_imp_j <- c(0.3, 0.3, 0.3)
  on$external_pressure_jt <- matrix(1e-3, 3, ncol(cfg$reported_cases))
  cov_ref <- attr(MOSAIC::run_simulation(cfg, seed = 7L), "sim_coverage")
  cov_on  <- attr(MOSAIC::run_simulation(on,  seed = 7L), "sim_coverage")
  expect_identical(cov_on, cov_ref)
  expect_false(identical(.run_res(on), .run_res(cfg)))
})

# -----------------------------------------------------------------------------
# On: the mechanism
# -----------------------------------------------------------------------------

test_that("a closed patch with no infection stays clean without importation", {
  r <- .run_res(.imp_closed(no_transmission = FALSE))
  expect_identical(sum(r$incidence), 0L)
  expect_identical(sum(r$reported_cases), 0L)
})

test_that("pressure in a closed, uninfected patch produces infections", {
  one <- .imp_closed(no_transmission = FALSE)
  one$iota_imp_j <- 0.2
  one$external_pressure_jt <- matrix(1e-3, 1, ncol(one$reported_cases))
  r <- .run_res(one)
  expect_gt(sum(r$incidence), 0L)
  # Imported infections are human-origin: counted in incidence_human.
  expect_gt(sum(r$incidence_human), 0L)
  expect_identical(r$incidence, r$incidence_human + r$incidence_env)
})

test_that("the added hazard is exactly iota_imp_j x external_pressure_jt", {
  one <- .imp_closed()
  nT <- ncol(one$reported_cases)
  p <- matrix(seq(0, 2e-3, length.out = nT), nrow = 1)
  one$iota_imp_j <- 0.25
  one$external_pressure_jt <- p
  r <- .run_res(one)
  # With beta = 0 the human rate is 0, so Lambda is the importation hazard
  # alone. Lambda (TRIM_FIRST) column c is written during tick c - 1, which
  # reads pressure column c.
  expect_equal(as.numeric(r$Lambda), 0.25 * as.numeric(p), tolerance = 1e-12)
})

test_that("imported infections scale with iota_imp_j", {
  one <- .imp_closed()
  nT <- ncol(one$reported_cases)
  one$external_pressure_jt <- matrix(1e-3, 1, nT)
  tot <- function(iota) {
    one$iota_imp_j <- iota
    sum(vapply(1:6, function(s) sum(.run_res(one, seed = s)$incidence), numeric(1)))
  }
  lo <- tot(0.05)
  hi <- tot(0.2)
  expect_gt(lo, 0)
  # S barely depletes (a few hundred infections in thousands), so the
  # expected count is linear in iota: a 4x rate gives ~4x the infections.
  expect_equal(hi / lo, 4, tolerance = 0.2)
  # And it matches the expected count sum_t local_S * (1 - exp(-iota * P)).
  s0 <- round((1 - one$tau_i) * one$S_j_initial)
  expect_equal(hi / 6, nT * s0 * -expm1(-0.2 * 1e-3), tolerance = 0.15)
})

test_that("importation is per location", {
  cfg <- .imp_cfg()
  nT <- ncol(cfg$reported_cases)
  cfg$I_j_initial[] <- 0L; cfg$E_j_initial[] <- 0L
  cfg$S_j_initial <- as.integer(cfg$N_j_initial - cfg$R_j_initial - cfg$V1_j_initial - cfg$V2_j_initial)
  cfg$beta_j0_hum[] <- 0; cfg$beta_j0_env[] <- 0
  cfg$iota_imp_j <- c(0, 0.3, 0)
  cfg$external_pressure_jt <- matrix(1e-3, 3, nT)
  r <- .run_res(cfg)
  expect_identical(sum(r$incidence[c(1, 3), ]), 0L)
  expect_gt(sum(r$incidence[2, ]), 0L)
})

test_that("a [1 x nT] pressure read back from JSON as a vector is accepted", {
  one <- .imp_closed()
  nT <- ncol(one$reported_cases)
  one$iota_imp_j <- 0.2
  one$external_pressure_jt <- matrix(1e-3, 1, nT)
  as_vec <- one
  as_vec$external_pressure_jt <- rep(1e-3, nT)
  expect_identical(.run_res(as_vec), .run_res(one))
})

# -----------------------------------------------------------------------------
# Validation
# -----------------------------------------------------------------------------

test_that("the engine validates the importation fields", {
  cfg <- .imp_cfg()
  nT <- ncol(cfg$reported_cases)
  bad <- cfg
  bad$iota_imp_j <- c(0.1, 0.1, 0.1)
  bad$external_pressure_jt <- matrix(1e-3, 3, nT)
  bad$external_pressure_jt[2, 5] <- -1
  expect_error(.run_res(bad), "must be >= 0")
  bad$external_pressure_jt <- matrix(1e-3, 2, nT)
  expect_error(.run_res(bad), "external_pressure_jt")
  bad$external_pressure_jt <- matrix(1e-3, 3, nT)
  bad$external_pressure_jt[1, 1] <- NA
  expect_error(.run_res(bad), "non-finite")
  bad$external_pressure_jt <- matrix(1e-3, 3, nT)
  bad$iota_imp_j <- c(0.1, -0.1, 0.1)
  expect_error(.run_res(bad), "iota_imp_j")
  bad$iota_imp_j <- c(0.1, 0.1)
  expect_error(.run_res(bad), "iota_imp_j")
})

test_that("replay mode refuses an active importation term", {
  fx <- sim_read_fixture(test_path("fixtures", "replay_single_location.rds"))
  cfg <- fx$meta$config_list
  cfg$iota_imp_j <- 0.1
  cfg$external_pressure_jt <- 1e-3
  expect_error(
    MOSAIC::run_simulation(config = cfg, seed = fx$meta$seed,
                           components = as.character(fx$meta$components),
                           rng = "replay", record = fx),
    "cannot run in replay mode")
})

test_that("make_simulation_config accepts the importation fields without requiring them", {
  base <- MOSAIC::config_simulation_epidemic
  args <- base[intersect(names(base), names(formals(MOSAIC::make_simulation_config)))]
  args$output_file_path <- NULL
  nT <- ncol(base$reported_cases)
  off <- suppressMessages(do.call(MOSAIC::make_simulation_config, args))
  expect_null(off$iota_imp_j)
  expect_null(off$external_pressure_jt)

  args$iota_imp_j <- 0.2
  args$external_pressure_jt <- matrix(1e-4, 3, nT)
  on <- suppressMessages(do.call(MOSAIC::make_simulation_config, args))
  expect_identical(on$iota_imp_j, c(0.2, 0.2, 0.2))
  expect_identical(dim(on$external_pressure_jt), c(3L, nT))

  bad <- args; bad$external_pressure_jt <- matrix(1e-4, 3, nT - 1L)
  expect_error(suppressMessages(do.call(MOSAIC::make_simulation_config, bad)), "external_pressure_jt")
  bad <- args; bad$external_pressure_jt[1, 1] <- -1
  expect_error(suppressMessages(do.call(MOSAIC::make_simulation_config, bad)), "external_pressure_jt")
  bad <- args; bad$iota_imp_j <- c(0.1, -1, 0.1)
  expect_error(suppressMessages(do.call(MOSAIC::make_simulation_config, bad)), "iota_imp_j")
})

# -----------------------------------------------------------------------------
# calc_external_pressure()
# -----------------------------------------------------------------------------

test_that("calc_external_pressure matches a hand computation with the engine's kernel", {
  cases <- rbind(c(0, 10, 20, NA, 40, 0),
                 c(5,  5,  5,  5,  5, 5))
  Ns <- c(1e6, 2e6); Nt <- c(5e5, 3e5)
  lon_s <- c(42, 30); lat_s <- c(2, 3); lon_t <- c(38, 36); lat_t <- c(0, 1)
  om <- 0.6; ga <- 1.7; tau <- c(1e-3, 5e-4)
  rho <- 0.5; sigma <- 0.25; chi <- 0.8; L <- 2L
  p <- MOSAIC::calc_external_pressure(cases, Ns, lon_s, lat_s, lon_t, lat_t, Nt,
                                      om, ga, tau, lag_days = L,
                                      rho = rho, sigma = sigma, chi = chi)
  expect_identical(dim(p), c(2L, 6L))

  d  <- MOSAIC:::sim_distance_matrix(c(lat_t, lat_s), c(lon_t, lon_s))
  pi <- MOSAIC:::sim_pi_ij(c(Nt, Ns), d, om, ga)
  inf <- cases * chi / (rho * sigma); inf[is.na(inf)] <- 0
  expected <- matrix(0, 2, 6)
  for (j in 1:2) for (t in (L + 1):6) {
    expected[j, t] <- sum(tau * pi[2 + (1:2), j] * inf[, t - L]) / Nt[j]
  }
  expect_equal(p, expected, tolerance = 1e-12)
  # NA -> 0 contribution, and the first lag_days columns are 0.
  expect_true(all(p[, 1:L] == 0))
  expect_true(all(is.finite(p)) && all(p >= 0))
})

test_that("calc_external_pressure scales linearly and rejects bad input", {
  cases <- matrix(c(0, 10, 20, 30), nrow = 1)
  f <- function(cs, ...) MOSAIC::calc_external_pressure(
    cs, 1e6, 40, 0, 38, 1, 5e5, 0.5, 1.5, 1e-3, rho = 0.5, sigma = 0.25, chi = 0.8, ...)
  expect_equal(f(2 * cases), 2 * f(cases))
  expect_true(all(f(cases, lag_days = 10L) == 0))
  expect_error(f(cases, lag_days = 1.5), "lag_days")
  expect_error(f(-cases), ">= 0")
  expect_error(MOSAIC::calc_external_pressure(cases, c(1, 2), 40, 0, 38, 1, 5e5, 0.5, 1.5,
                                              1e-3, rho = 0.5, sigma = 0.25, chi = 0.8),
               "N_source")
})

# -----------------------------------------------------------------------------
# get_location_config()
# -----------------------------------------------------------------------------

test_that("get_location_config subsets the importation fields", {
  cfg <- .imp_cfg()
  nT <- ncol(cfg$reported_cases)
  cfg$iota_imp_j <- c(0.1, 0.2, 0.3)
  cfg$external_pressure_jt <- rbind(rep(1, nT), rep(2, nT), rep(3, nT))
  two <- MOSAIC::get_location_config(iso = c("FOO", "BAZ"), config = cfg)
  expect_identical(two$iota_imp_j, c(0.1, 0.3))
  expect_identical(two$external_pressure_jt, cfg$external_pressure_jt[c(1, 3), , drop = FALSE])
  one <- MOSAIC::get_location_config(iso = "BAR", config = cfg)
  expect_identical(one$iota_imp_j, 0.2)
  expect_identical(dim(one$external_pressure_jt), c(1L, nT))
  # A scalar iota_imp_j (or epidemic_threshold) is global and is not indexed.
  cfg$iota_imp_j <- 0.4
  expect_identical(MOSAIC::get_location_config(iso = "BAZ", config = cfg)$iota_imp_j, 0.4)
})

test_that("external_pressure = TRUE builds the pressure from the dropped locations", {
  cfg <- .imp_cfg()
  nT <- ncol(cfg$reported_cases)
  one <- MOSAIC::get_location_config(iso = "BAR", config = cfg, external_pressure = TRUE)
  expect_identical(dim(one$external_pressure_jt), c(1L, nT))
  expect_true(all(is.finite(one$external_pressure_jt)) && all(one$external_pressure_jt >= 0))
  expect_gt(sum(one$external_pressure_jt), 0)

  src <- c(1L, 3L)
  manual <- MOSAIC::calc_external_pressure(
    cases_source = cfg$reported_cases[src, , drop = FALSE],
    N_source = cfg$N_j_initial[src], lon_source = cfg$longitude[src],
    lat_source = cfg$latitude[src], lon_target = cfg$longitude[2],
    lat_target = cfg$latitude[2], N_target = cfg$N_j_initial[2],
    mobility_omega = cfg$mobility_omega, mobility_gamma = cfg$mobility_gamma,
    tau = cfg$tau_i[src], lag_days = 2L,
    rho = cfg$rho, sigma = cfg$sigma, chi = cfg$chi_epidemic)
  expect_equal(one$external_pressure_jt, manual, tolerance = 1e-12)

  # Two kept locations: [2 x nT]; ... reaches calc_external_pressure().
  two <- MOSAIC::get_location_config(iso = c("FOO", "BAR"), config = cfg,
                                     external_pressure = TRUE, lag_days = 0L)
  expect_identical(dim(two$external_pressure_jt), c(2L, nT))
  expect_error(MOSAIC::get_location_config(iso = "BAR", config = cfg,
                                           external_pressure = TRUE, bogus = 1),
               "must be named and one of")

  # Pressure the config already carries (from locations outside it) is added to.
  cfg$external_pressure_jt <- matrix(1e-6, 3, nT)
  one2 <- MOSAIC::get_location_config(iso = "BAR", config = cfg, external_pressure = TRUE)
  expect_equal(one2$external_pressure_jt, one$external_pressure_jt + 1e-6, tolerance = 1e-12)

  # Default: no pressure is built.
  expect_null(MOSAIC::get_location_config(iso = "BAR", config = .imp_cfg())$external_pressure_jt)
})

test_that("the dropped locations' cases are never scored", {
  cfg <- .imp_cfg()
  one <- MOSAIC::get_location_config(iso = "BAR", config = cfg, external_pressure = TRUE)
  # The only observations left in the config are the kept location's own.
  expect_identical(dim(one$reported_cases), c(1L, ncol(cfg$reported_cases)))
  expect_identical(one$reported_cases, cfg$reported_cases[2, , drop = FALSE])

  # The likelihood does not read the pressure: the score is the same with it,
  # without it, and with it scaled up.
  one$iota_imp_j <- 0.2
  sim <- MOSAIC::run_simulation(one, seed = 3L, quiet = TRUE)$results
  ll <- function(cf) suppressWarnings(MOSAIC::calc_model_likelihood(
    obs_cases = one$reported_cases, est_cases = sim$reported_cases,
    obs_deaths = one$reported_deaths, est_deaths = sim$reported_deaths,
    config = cf, nb_k_cases = 1, nb_k_deaths = 1))
  no_p <- one; no_p$external_pressure_jt <- NULL; no_p$iota_imp_j <- NULL
  big_p <- one; big_p$external_pressure_jt <- one$external_pressure_jt * 1000
  expect_identical(ll(one), ll(no_p))
  expect_identical(ll(one), ll(big_p))
})

# -----------------------------------------------------------------------------
# Sampling: sample_iota_imp
# -----------------------------------------------------------------------------

.imp_sampling_inputs <- function() {
  iso <- c("ETH", "KEN")
  list(config = MOSAIC::get_location_config(iso = iso, config = MOSAIC::config_default),
       priors = MOSAIC::get_location_priors(iso = iso, priors = MOSAIC::priors_default))
}

.lnorm <- function(meanlog, sdlog) list(distribution = "lognormal",
                                         parameters = list(meanlog = meanlog, sdlog = sdlog))

.strip_iota <- function(cf) { cf$iota_imp_j <- NULL; cf }

test_that("sample_iota_imp defaults to FALSE and leaves every draw unchanged", {
  expect_false(MOSAIC:::.mosaic_default_sample_args()$sample_iota_imp)
  expect_false(MOSAIC::mosaic_control_defaults()$sampling$sample_iota_imp)

  inp <- .imp_sampling_inputs()
  ref <- MOSAIC::sample_parameters(config = inp$config, priors = inp$priors, seed = 11,
                                   verbose = FALSE, validate = FALSE, PATHS = list())
  # A prior for iota_imp_j alone must not be sampled while the flag is off --
  # not by the global loop, not by the location loop.
  pr <- inp$priors
  pr$parameters_global$iota_imp_j <- .lnorm(-3, 1)
  pr$parameters_location$iota_imp_j <- list(location = list(ETH = .lnorm(-2, 0.5)))
  got <- MOSAIC::sample_parameters(config = inp$config, priors = pr, seed = 11,
                                   verbose = FALSE, validate = FALSE, PATHS = list())
  expect_identical(got, ref)
  expect_null(got$iota_imp_j)
})

test_that("sample_iota_imp = TRUE draws per location, falls back to the global prior, else errors", {
  inp <- .imp_sampling_inputs()
  pr <- inp$priors
  pr$parameters_location$iota_imp_j <- list(location = list(ETH = .lnorm(-2, 0.5)))
  pr$parameters_global$iota_imp_j <- .lnorm(-6, 0.1)
  sa <- list(sample_iota_imp = TRUE)
  got <- MOSAIC::sample_parameters(config = inp$config, priors = pr, seed = 11, sample_args = sa,
                                   verbose = FALSE, validate = FALSE, PATHS = list())
  expect_length(got$iota_imp_j, 2L)
  expect_true(all(got$iota_imp_j > 0))
  # KEN has no location prior, so it takes the tight global one (~exp(-6)).
  expect_lt(abs(log(got$iota_imp_j[2]) + 6), 0.6)

  # Every other parameter's draw is untouched by turning the flag on.
  ref <- MOSAIC::sample_parameters(config = inp$config, priors = pr, seed = 11,
                                   verbose = FALSE, validate = FALSE, PATHS = list())
  expect_identical(.strip_iota(got), .strip_iota(ref))

  # A location prior fixed at 0 pins that location off.
  pr0 <- pr
  pr0$parameters_location$iota_imp_j$location$ETH <-
    list(distribution = "fixed", parameters = list(value = 0))
  got0 <- MOSAIC::sample_parameters(config = inp$config, priors = pr0, seed = 11, sample_args = sa,
                                    verbose = FALSE, validate = FALSE, PATHS = list())
  expect_identical(got0$iota_imp_j[1], 0)

  # No location prior and no global fallback: a clear error.
  pr_none <- pr
  pr_none$parameters_global$iota_imp_j <- NULL
  expect_error(MOSAIC::sample_parameters(config = inp$config, priors = pr_none, seed = 11,
                                         sample_args = sa, verbose = FALSE, validate = FALSE,
                                         PATHS = list()),
               "no prior for iota_imp_j in location KEN")
})

test_that("iota_imp_j_<CODE> flows through run_MOSAIC's parameter lookup", {
  locs <- c("KAA", "KAB", "UGA")
  nms <- c("gamma_1", paste0("iota_imp_j_", locs), "tau_i_KAB")
  lk <- MOSAIC:::.mosaic_build_param_lookup(nms, locs)
  expect_identical(lk[[2]], list(key = "iota_imp_j", idx = 1L))
  expect_identical(lk[[4]], list(key = "iota_imp_j", idx = 3L))
  cf <- list(gamma_1 = 0.2, iota_imp_j = c(0.01, 0.02, 0.03), tau_i = c(1, 2, 3))
  expect_identical(MOSAIC:::.mosaic_extract_param_row(cf, lk, length(nms)),
                   c(0.2, 0.01, 0.02, 0.03, 2))
})
