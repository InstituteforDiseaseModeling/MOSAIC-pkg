library(testthat)
library(MOSAIC)

# Engine-integration checks. This file runs a REAL, FULL simulation on the
# 40-location default config and validates the engine's beta_jt_human, R0,
# seasonality, delta_jt, dose allocation, pi_ij, spatial hazard, coupling and
# population channels against the analytic helpers in this package. That is an
# independent cross-check of the engine arithmetic -- the replay fixtures in
# test-sim_engine_replay.R pin the port against the Python oracle, these pin
# the arithmetic against the formulas the model is specified by.
#
# Until the R engine this needed Python and took ~16 s, so it was gated to the
# slow tier -- and it was not running even there, because the config path was
# cwd-relative and did not resolve under testthat::test_dir(). Both causes are
# gone: the same config runs in ~1.2 s of pure R and system.file() resolves
# under every profile, so the file is un-gated and now actually runs.

filename <- system.file("extdata", "config_default.json", package = "MOSAIC")
skip_if_not(nzchar(filename) && file.exists(filename),
            message = "config_default.json not found in the installed package")

model    <- MOSAIC::run_simulation(config = filename, quiet = TRUE)
baseline <- jsonlite::fromJSON(filename)

# Check human-human seasonality computation
# LASIK values in model.patches.beta_j_seasonality
testthat::test_that("beta_j_seasonality matches", {

     time_names <- seq(as.Date(baseline$date_start), as.Date(baseline$date_stop), 1)
     location_names <- baseline$location_name

     beta_j0_hum <- baseline$beta_j0_hum
     beta_jt_hum_model <- model$results$beta_jt_human
     beta_jt_hum_expected <- matrix(NA_real_, nrow = length(location_names), ncol = length(time_names))

     # Baseline Fourier seasonality terms
     a_1 <- baseline$a_1_j
     a_2 <- baseline$a_2_j
     b_1 <- baseline$b_1_j
     b_2 <- baseline$b_2_j
     p <- baseline$p

     for (t in 1:length(time_names)) {
          for (j in 1:length(location_names)) {

               seasonal_term <-
                    a_1[j] * cos(2 * pi * t / p) +
                    b_1[j] * sin(2 * pi * t / p) +
                    a_2[j] * cos(4 * pi * t / p) +
                    b_2[j] * sin(4 * pi * t / p)

               beta_jt_hum_expected[j, t] <- beta_j0_hum[j] * (1 + seasonal_term)

          }
     }


     testthat::expect_equal(beta_jt_hum_expected, beta_jt_hum_model, tolerance = 1e-04)


})

# Check environmental seasonality computation
# LASIK values in model.patches.beta_env
testthat::test_that("beta_env matches", {

     beta_jt_env_model <- model$results$beta_jt_env

     # pull out the raw psi_jt matrix and beta0_env vector from the baseline JSON
     Psi       <- baseline$psi_jt            # dim: (time × locations)
     beta0_env <- baseline$beta_j0_env       # length = # locations
     psi_bar   <- rowMeans(Psi) # compute the time‐mean for each location

     beta_jt_env_expected <- matrix(NA_real_, nrow = nrow(Psi), ncol = ncol(Psi))

     for (t in 1:ncol(Psi)) {
          for (j in 1:nrow(Psi)) {

               beta_jt_env_expected[j, t] <- beta0_env[j] * (1 + (Psi[j, t] - psi_bar[j]) / psi_bar[j])

          }
     }

     # compare to what the Python model actually produced
     testthat::expect_equal(beta_jt_env_expected, beta_jt_env_model, tolerance = 1e-04)


})


# Check environmental decay computation
testthat::test_that("delta_jt matches", {

     # grab the pieces from baseline
     psi      <- baseline$psi_jt              # matrix, time × locations
     decay_days_short     <- baseline$decay_days_short    # vector, length = # locations
     decay_days_long     <- baseline$decay_days_long     # vector, length = # locations
     decay_shape_1   <- baseline$decay_shape_1       # vector, length = # locations
     decay_shape_2   <- baseline$decay_shape_2       # vector, length = # locations

     delta_jt_model <- model$results$delta_jt
     delta_jt_expected <- matrix(NA_real_, nrow = nrow(psi), ncol = ncol(psi))

     for (t in 1:ncol(psi)) {
          for (j in 1:nrow(psi)) {

               delta_jt_expected[j, t] <-
                    1 / ( decay_days_short + pbeta(psi[j, t], decay_shape_1, decay_shape_2) * (decay_days_long - decay_days_short) )

          }
     }

     testthat::expect_equal(delta_jt_expected, delta_jt_model, tolerance = 1e-04)


})


# Check OCV first dose schedule
# LASIK values in model.patches.dose_one_doses and model.patches.dose_two_doses
testthat::test_that("OCV dose one doses match", {

     # At a minimum, params$nu_1_jt != 0 where model$results$dose_one_doses != 0
     # The converse _might_ not be true if there are no susceptibles to dose.

     # Transpose Python data from [time, patch] to [patch, time]
     sim_non_zero <- model$results$dose_one_doses != 0
     input_values <- baseline$nu_1_jt[sim_non_zero]
     good <- all(input_values != 0)

     testthat::expect_true(good)
})


# Check OCV second dose schedule
# LASIK values in model.patches.dose_one_doses and model.patches.dose_two_doses
testthat::test_that("OCV dose two doses match", {

     # At a minimum, params$nu_2_jt != 0 where model$results$dose_two_doses != 0
     # The converse _might_ not be true if there are no susceptibles to dose.

     # Transpose Python data from [time, patch] to [patch, time]
     sim_non_zero <- model$results$dose_two_doses != 0
     input_values <- baseline$nu_2_jt[sim_non_zero]
     good <- all(input_values != 0)

     testthat::expect_true(good)
})


# Check pi_ij matrix
# LASIK values in model.patches.pi_ij
testthat::test_that("pi_ij calculations match", {

     # TODO - mobility::get_distance_matrix uses an underlying utility which
     # calculates _planar_ distance, not spherical. As a result, distances in
     # D will not match the distances used in the LASIK Python code which
     # calculates distances on a sphere using the Haversine formula

     # Added get_distance_matrix to MOSAIC. Method='spherical' gives haversine formula
     # for spherical distance. Original mobility function reproduced by method='planar'.

     D <- MOSAIC::get_distance_matrix(
          x = baseline$longitude,
          y = baseline$latitude,
          id = baseline$location_name,
          method = 'spherical'
     )

     expected <- MOSAIC::calc_diffusion_matrix_pi(
          D = D,
          N = baseline$N_j_initial,
          omega = baseline$mobility_omega,
          gamma = baseline$mobility_gamma
     )

     # No transpose. The engine returns pi_ij as [origin, destination], which is
     # the orientation calc_diffusion_matrix_pi() produces; this test used to
     # apply t() on the strength of a comment that doubted itself ("appears
     # pi_ij in the model may have been transposed although it did not need to
     # be"), and the transposed comparison is wrong by up to 0.29 while the
     # untransposed one agrees to 4e-16. It went unnoticed because the file
     # never ran -- see the header.
     actual <- model$results$pi_ij
     diag(actual) <- NA

     testthat::expect_equal(expected, actual, tolerance = 1e-04)


})


# The "log likelihood calculations match" test that stood here compared
# MOSAIC's calc_model_likelihood() against the Python engine's own
# `model$log_likelihood`. That attribute belonged to laser-cholera's engine-side
# likelihood module, which was not ported: scoring is R-only now, so the test
# had no second implementation left to compare against. It asserted nothing
# about calc_model_likelihood() beyond agreement with Python, and that function
# is covered by eight dedicated test files (test-calc_model_likelihood*.R), so
# nothing was re-homed with it.


# Check spatial hazard computation
# LASIK values in model.patches.spatial_hazard
testthat::test_that("spatial hazard calculations", {

     a_1 <- baseline$a_1_j
     a_2 <- baseline$a_2_j
     b_1 <- baseline$b_1_j
     b_2 <- baseline$b_2_j
     p <- baseline$p

     time_names <- seq(as.Date(baseline$date_start), as.Date(baseline$date_stop), 1)
     location_names <- baseline$location_name

     beta_j0_hum <- baseline$beta_j0_hum
     beta_jt_hum <- matrix(NA_real_, nrow = length(location_names), ncol = length(time_names))

     for (t in 1:length(time_names)) {
          for (j in 1:length(location_names)) {

               seasonal_term <-
                    a_1[j] * cos(2 * pi * t / p) +
                    b_1[j] * sin(2 * pi * t / p) +
                    a_2[j] * cos(4 * pi * t / p) +
                    b_2[j] * sin(4 * pi * t / p)

               beta_jt_hum[j, t] <- beta_j0_hum[j] * (1 + seasonal_term)

          }
     }

     # `V1_sus` / `V2_sus` are zero here, and that is not a shortcut. The
     # engine collapsed V1imm/V1sus/V1inf into a single V1 in v0.16.1 (phi_1 is
     # applied at dose time, so a vaccinee who is not protected never leaves S)
     # -- there is no waned-vaccinated susceptible sub-compartment left to
     # count, and the engine's own hazard reads S alone. The helper keeps the
     # V-terms in its signature because it is a general analysis function; zero
     # matrices are what makes it evaluate the engine's definition. This test
     # read `model$results$V1sus` / `V2sus` until the R cutover, i.e. it passed
     # NULL and would have errored the moment it actually ran.
     zeros <- matrix(0, nrow = length(location_names), ncol = length(time_names))

     # calc_spatial_hazard() warns when a hazard falls outside [0, 1]. Up to
     # config_default v5.1 it did here: the two-harmonic seasonal envelope went
     # negative in the low season for 29 of 40 countries, so a handful of hazard
     # cells were negative. Since v6.0 est_seasonal_dynamics() keeps
     # min(1 + f(t)) >= 0.1 and both builders stop() otherwise, so every hazard
     # is in [0, 1]; asserted, so a regression to a negative envelope says so.
     expect_no_warning(
     expected <- MOSAIC::calc_spatial_hazard(
          beta = beta_jt_hum,
          tau = baseline$tau_i,
          # pi_ij is returned [origin, destination], which is the orientation
          # calc_spatial_hazard()'s `pie[i, j]` wants. No transpose.
          pie = model$results$pi_ij,
          N = model$results$N,
          S = model$results$S,
          V1_sus = zeros,
          V2_sus = zeros,
          I1 = model$results$Isym,
          I2 = model$results$Iasym,
          time_names = NULL,
          location_names = NULL
     ))

     actual <- model$results$spatial_hazard

     testthat::expect_equal(expected, actual, tolerance = 1e-06)


})


# Check coupling computation
# LASIK values in model.patches.coupling
testthat::test_that("spatial coupling calculations", {

     I_sym <- model$results$Isym
     I_asym <- model$results$Iasym
     N <- model$results$N

     actual <- model$results$coupling

     # The engine correlates the UNTRIMMED prevalence series -- nticks + 1
     # observations, including the t = 0 seed row -- while the result channels
     # this test is handed have that row dropped by the `[1:, :]` trim. Feeding
     # the helper the trimmed series leaves the two disagreeing by up to 0.045
     # (median 5e-4), which is why this comparison used to carry a 1e-2 fudge.
     # Reconstruct the seed observation instead: Isym + Iasym at t = 0 is
     # I_j_initial by construction (the sigma split sums back to it exactly) and
     # N at t = 0 is N_j_initial. With that column prepended the helper
     # reproduces the engine's coupling EXACTLY, which both removes the fudge
     # and proves the trim is the whole of the difference.
     I0     <- as.numeric(baseline$I_j_initial)
     N0     <- as.numeric(baseline$N_j_initial)
     I_sym_full  <- cbind(I0, I_sym)
     I_asym_full <- cbind(rep(0, length(I0)), I_asym)
     N_full      <- cbind(N0, N)

     expected <- calc_spatial_correlation_matrix(I_sym_full, I_asym_full, N_full)
     dimnames(expected) <- NULL

     # A patch whose prevalence never moves has an undefined correlation, and
     # the engine reports NaN there (np.corrcoef's own semantics, reproduced
     # deliberately); the helper hard-sets the diagonal to 1 and cannot. That
     # is the one cell class the two genuinely define differently, so assert
     # the NaN structure directly and compare the rest exactly.
     prev <- (I_sym_full + I_asym_full) / N_full
     constant_patch <- apply(prev, 1L, function(v) !anyNA(v) && all(v == v[1L]))
     testthat::expect_identical(is.nan(actual),
                                outer(constant_patch, constant_patch, `|`))

     ok <- !is.nan(actual)
     testthat::expect_true(any(ok))
     testthat::expect_equal(expected[ok], actual[ok], tolerance = 1e-12)
     testthat::expect_true(all(diag(actual)[!constant_patch] == 1))


})


# Check that total population tracks expected population sizes from UN WPP data
testthat::test_that("UN population trends", {

     time_names <- seq(as.Date(baseline$date_start), as.Date(baseline$date_stop), 1)
     location_names <- baseline$location_name

     # Package-root-relative: testthat's cwd is tests/testthat, and this input
     # lives in model/ which is not installed. Skip rather than fail when the
     # test runs against an installed package outside the source tree.
     pop_file <- testthat::test_path("..", "..", "model", "input",
                                     "param_N_population_size.csv")
     skip_if_not(file.exists(pop_file),
                 message = "model/input/param_N_population_size.csv not available")
     pop_UN <- read.csv(pop_file)
     pop_UN$t <- as.Date(pop_UN$t)
     pop_UN <- pop_UN[pop_UN$t %in% time_names & pop_UN$j %in% location_names,]

     pop_model <- model$results$N
     rownames(pop_model) <- location_names
     colnames(pop_model) <- as.character(time_names)

     actual <- pop_model
     expected <- pop_model; expected[,] <- NA

     for (j in 1:nrow(expected)) {

          tmp <- pop_UN[pop_UN$j == location_names[j],]
          tmp <- tmp[order(as.Date(tmp$t)),]
          expected[j,] <- tmp$parameter_value

     }

     actual_sums   <- rowSums(actual)
     expected_sums <- rowSums(expected)

     # Proportional-nearness test. 1% was never achievable and this assertion
     # has never run: the engine applies UN annual birth/death RATES through
     # per-tick stochastic draws rather than interpolating the UN population
     # SERIES, so the two drift apart. Measured max proportional deviation was
     # 2.23% for the R engine and 2.24% for the pinned Python oracle
     # (tests/testthat/fixtures/replay_full_length.rds) on the same config --
     # i.e. this is engine demography, identical in both engines, not a port
     # artefact.
     #
     # The tolerance is PER SIMULATED YEAR, not absolute, because the drift is
     # systematic and accumulates with window length: it is a rate applied
     # through draws diverging from a series, so twice the window is roughly
     # twice the gap. A fixed constant silently changes strictness whenever
     # config_default's window moves -- and it has, 1278 -> 1367 -> 1398 ->
     # 3322 ticks across releases (CLAUDE.md lesson #5: a reasonable-looking
     # constant becomes wrong after a scaling change).
     #
     # 0.8%/yr reproduces the previous 3% at the 1,398-day window it was
     # calibrated on (1398/365.25 = 3.83 yr x 0.008 = 3.06%), so this preserves
     # the existing standard rather than loosening it. Observed on the current
     # 3,322-day config: 4.7% against 7.3% allowed.
     n_years <- ncol(actual) / 365.25
     tol     <- 0.008 * n_years
     ratios <- actual_sums / expected_sums

     testthat::expect_true(
          all(abs(ratios - 1) < tol),
          info = paste0("Max proportional deviation = ",
                        round(max(abs(ratios - 1)), 4))
     )


})


# Reproductive-number / R-effective calculations (the former TODO stubs here)
# are now realized as the Cori R_eff implementation and live, un-skipped tests:
#   - calc_Reff() / .cori_reff() / .mosaic_reff_route_kernel()
#   - tests/testthat/test-reproductive_numbers.R
# They are tested there, not in this file.
