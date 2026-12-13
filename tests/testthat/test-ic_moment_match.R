# =============================================================================
# test-ic_moment_match.R — Tests for ic_moment_match in sample_parameters()
#
# Covers:
#   1. Control infrastructure (flag registration, validation, defaults)
#   2. Deterministic math (.moment_match_E_I formula and normalization)
#   3. Guard clauses (zero obs, near-zero sigma*rho, 10% cap)
#   4. Integration with sample_parameters() and sample_initial_conditions
# =============================================================================

# ---------------------------------------------------------------------------
# Helper: build a minimal config for testing (avoids loading real data)
# ---------------------------------------------------------------------------
make_test_config <- function(N = 1000000L,
                             reported_cases = NULL,
                             sigma = 0.5,
                             rho = 0.2,
                             chi_endemic = 0.5,
                             iota = 0.5,
                             gamma_1 = 0.5,
                             gamma_2 = 0.5) {
  if (is.null(reported_cases)) {
    # 100 days, first 10 are zero, then 10 cases/day for a week
    reported_cases <- c(rep(0, 10), rep(10, 7), rep(5, 83))
  }
  # gamma_1 and gamma_2 are required by .moment_match_E_I's flow-balance
  # stocks; without them the function falls back to prior ICs.
  list(
    N_j_initial     = N,
    reported_cases  = reported_cases,
    sigma           = sigma,
    rho             = rho,
    chi_endemic     = chi_endemic,
    iota            = iota,
    gamma_1         = gamma_1,
    gamma_2         = gamma_2,
    location_name   = "TST"
  )
}

# Helper: the engine's flow-balance E and I stocks for a constant reported rate
# (daily per-tick probabilities -expm1(-rate), as in sim_params())
flow_balance <- function(obs, sigma, rho, chi_endemic, iota, gamma_1, gamma_2) {
  onsets <- obs * chi_endemic / (rho * sigma)
  list(E = onsets / -expm1(-iota),
       I = onsets * (sigma / -expm1(-gamma_1) + (1 - sigma) / -expm1(-gamma_2)))
}

# Helper: build a sampled_props matrix (single location)
make_test_props <- function(S = 0.80, V1 = 0.03, V2 = 0.01,
                            E = 0.001, I = 0.001, R = 0.158) {
  m <- matrix(c(S, V1, V2, E, I, R), nrow = 1)
  colnames(m) <- c("S", "V1", "V2", "E", "I", "R")
  rownames(m) <- "TST"
  m
}


# ===========================================================================
# 1. CONTROL INFRASTRUCTURE
# ===========================================================================

test_that("ic_moment_match is registered in mosaic_control_defaults", {
  ctrl <- MOSAIC::mosaic_control_defaults()
  expect_true("ic_moment_match" %in% names(ctrl$sampling))
  expect_false(ctrl$sampling$ic_moment_match)
})

test_that("ic_moment_match is accepted by sample_parameters sample_args", {
  # Should not warn about unknown parameter
  expect_no_warning({
    # Use a minimal call that exercises the arg-parsing path
    # We can't run the full function without priors/config, so test
    # via the internal default_sample_args mechanism
    ctrl <- MOSAIC::mosaic_control_defaults()
    ctrl$sampling$ic_moment_match <- TRUE
    # Validation should pass (it's logical)
    MOSAIC:::.mosaic_validate_sampling_args(ctrl$sampling)
  })
})

test_that("ic_moment_match defaults to FALSE in sample_parameters", {
  ctrl <- MOSAIC::mosaic_control_defaults()
  expect_identical(ctrl$sampling$ic_moment_match, FALSE)
})

test_that(".mosaic_validate_sampling_args accepts ic_moment_match as logical", {
  args <- list(sample_initial_conditions = TRUE, ic_moment_match = TRUE)
  # Should not warn
  expect_no_warning(MOSAIC:::.mosaic_validate_sampling_args(args))
})

test_that(".mosaic_validate_sampling_args warns if ic_moment_match is non-logical", {
  args <- list(ic_moment_match = "moment_match")
  expect_warning(
    MOSAIC:::.mosaic_validate_sampling_args(args),
    "Non-logical"
  )
})


# ===========================================================================
# 2. DETERMINISTIC MATH (.moment_match_E_I)
# ===========================================================================

test_that(".moment_match_E_I sets E and total I to the engine's flow-balance stocks", {
  # Before MOSAIC 1.9.2: E = new_sym/(sigma*iota) (continuous rate, 0.71x the
  # engine's stock at iota 0.714) and I = new_sym/gamma_1, the symptomatic stock
  # only, which the engine then split by sigma as if it were the total.
  cfg <- make_test_config(
    N = 1000000L,
    reported_cases = c(rep(0, 5), rep(100, 7), rep(50, 88)),
    sigma = 0.5,
    rho = 0.2,
    chi_endemic = 0.4,
    iota = 0.3,
    gamma_1 = 0.5,
    gamma_2 = 0.8
  )
  props <- make_test_props()

  result <- MOSAIC:::.moment_match_E_I(cfg, props, "TST", verbose = FALSE)

  # First 7 positive days are all 100: onsets = 100 * 0.4 / (0.2 * 0.5) = 400/day
  fb <- flow_balance(100, sigma = 0.5, rho = 0.2, chi_endemic = 0.4, iota = 0.3,
                     gamma_1 = 0.5, gamma_2 = 0.8)
  expect_equal(result[1, "E"] * 1e6, fb$E, tolerance = 1e-10)
  expect_equal(result[1, "I"] * 1e6, fb$I, tolerance = 1e-10)
  expect_equal(fb$E, 400 / -expm1(-0.3))
  expect_equal(fb$I, 400 * (0.5 / -expm1(-0.5) + 0.5 / -expm1(-0.8)))
})

test_that(".moment_match_E_I E and I hold the engine's flow balance in a run_simulation() tick", {
  # Engine check (expected mode, no transmission, deaths or vaccination): the
  # seeded E produces the target onsets in the first tick, and with
  # gamma_1 = gamma_2 (so the engine's sigma split of I_j_initial cannot matter)
  # the seeded I loses as many to recovery as the onsets add.
  sim <- MOSAIC::config_simulation_epidemic
  sim$gamma_2 <- sim$gamma_1
  obs <- 10
  n_loc <- length(sim$location_name)
  N <- sim$N_j_initial
  cfg <- list(N_j_initial = N, location_name = sim$location_name,
              reported_cases = matrix(obs, nrow = n_loc, ncol = 30),
              sigma = sim$sigma, rho = sim$rho, chi_endemic = sim$chi_endemic,
              iota = sim$iota, gamma_1 = sim$gamma_1, gamma_2 = sim$gamma_2)
  props <- cbind(S = 1 - 3e-4, V1 = 0, V2 = 0, E = 1e-4, I = 1e-4, R = 1e-4)[rep(1, n_loc), , drop = FALSE]
  rownames(props) <- sim$location_name
  mm <- MOSAIC:::.moment_match_E_I(cfg, props, sim$location_name, verbose = FALSE)

  fb <- flow_balance(obs, sim$sigma, sim$rho, sim$chi_endemic, sim$iota, sim$gamma_1, sim$gamma_2)
  E0 <- round(mm[, "E"] * N)
  I0 <- round(mm[, "I"] * N)
  expect_true(all(abs(E0 - fb$E) <= 1))
  expect_true(all(abs(I0 - fb$I) <= 1))

  sim$beta_j0_hum[] <- 0; sim$beta_j0_env[] <- 0
  sim$nu_1_jt[] <- 0; sim$nu_2_jt[] <- 0; sim$mu_jt[] <- 0
  sim$b_jt[] <- 0; sim$d_jt[] <- 0
  sim$V1_j_initial[] <- 0L; sim$V2_j_initial[] <- 0L; sim$R_j_initial[] <- 0L
  sim$E_j_initial <- as.integer(E0); sim$I_j_initial <- as.integer(I0)
  sim$S_j_initial <- as.integer(N - E0 - I0)
  r <- run_simulation(sim, seed = 1L, quiet = TRUE, rng = "expected")$results
  I1 <- r$Isym[, 1] + r$Iasym[, 1]
  onsets_tick0 <- I1 - I0 * exp(-sim$gamma_1)
  expect_true(all(abs(onsets_tick0 - fb$E * -expm1(-sim$iota)) <= 1))
  expect_true(all(abs(I1 - I0) <= 1))
})

test_that(".moment_match_E_I normalizes compartments to sum to 1", {
  cfg <- make_test_config(reported_cases = c(rep(0, 3), rep(50, 7), rep(20, 90)))
  props <- make_test_props()

  result <- MOSAIC:::.moment_match_E_I(cfg, props, "TST", verbose = FALSE)

  expect_equal(sum(result[1, ]), 1.0, tolerance = 1e-12)
  expect_true(all(result[1, ] >= 0))
})

test_that(".moment_match_E_I does not modify V1, V2, R", {
  cfg <- make_test_config(reported_cases = c(rep(0, 3), rep(50, 7), rep(20, 90)))
  props <- make_test_props(V1 = 0.03, V2 = 0.01, R = 0.15)

  result <- MOSAIC:::.moment_match_E_I(cfg, props, "TST", verbose = FALSE)

  # V1, V2, R should be unchanged (only E, I, S are modified)
  expect_equal(result[1, "V1"], 0.03)
  expect_equal(result[1, "V2"], 0.01)
  expect_equal(result[1, "R"], 0.15)
})

test_that(".moment_match_E_I adjusts S as residual", {
  cfg <- make_test_config(reported_cases = c(rep(0, 3), rep(50, 7), rep(20, 90)))
  props <- make_test_props(V1 = 0.03, V2 = 0.01, R = 0.15)

  result <- MOSAIC:::.moment_match_E_I(cfg, props, "TST", verbose = FALSE)

  # S should equal 1 - (V1 + V2 + E + I + R)
  expected_S <- 1 - result[1, "V1"] - result[1, "V2"] - result[1, "E"] -
                result[1, "I"] - result[1, "R"]
  expect_equal(result[1, "S"], expected_S, tolerance = 1e-12)
})

test_that(".moment_match_E_I uses the first positive week within the first 28 days", {
  # 20 leading zeros, then cases start at day 21
  cases <- c(rep(0, 20), rep(200, 7), rep(100, 73))
  cfg <- make_test_config(
    reported_cases = cases,
    sigma = 0.25,
    rho = 0.4,
    chi_endemic = 0.5,
    iota = 0.2
  )
  props <- make_test_props()

  result <- MOSAIC:::.moment_match_E_I(cfg, props, "TST", verbose = FALSE)

  # obs_week1 is 200 (the first 7 positive days)
  fb <- flow_balance(200, sigma = 0.25, rho = 0.4, chi_endemic = 0.5, iota = 0.2,
                     gamma_1 = 0.5, gamma_2 = 0.5)
  expect_equal(result[1, "I"] * 1e6, fb$I, tolerance = 1e-10)
  expect_equal(result[1, "E"] * 1e6, fb$E, tolerance = 1e-10)
})

test_that(".moment_match_E_I keeps the prior E/I when the first case comes after 28 days", {
  # Before MOSAIC 1.9.2 the first positive anywhere in the series anchored the
  # match, so a location quiet at t0 was seeded from an outbreak months later.
  cases <- c(rep(0, 59), rep(200, 7), rep(100, 34))   # first positive on day 60
  cfg <- make_test_config(reported_cases = cases)
  props <- make_test_props(E = 0.001, I = 0.002)

  result <- MOSAIC:::.moment_match_E_I(cfg, props, "TST", verbose = FALSE)

  expect_identical(result[1, "E"], props[1, "E"])
  expect_identical(result[1, "I"], props[1, "I"])
  expect_identical(result, props)
})

test_that(".moment_match_E_I handles partial first week (< 7 positive days)", {
  # Only 3 days of data after the first positive observation
  cases <- c(rep(0, 10), 80, 100, 120)
  cfg <- make_test_config(
    N = 1000000L,
    reported_cases = cases,
    sigma = 0.5,
    rho = 0.2,
    chi_endemic = 0.5,
    iota = 0.5
  )
  props <- make_test_props()

  result <- MOSAIC:::.moment_match_E_I(cfg, props, "TST", verbose = FALSE)

  # obs_week1 = mean(80, 100, 120) = 100
  fb <- flow_balance(100, sigma = 0.5, rho = 0.2, chi_endemic = 0.5, iota = 0.5,
                     gamma_1 = 0.5, gamma_2 = 0.5)
  expect_equal(result[1, "I"] * 1e6, fb$I, tolerance = 1e-10)
})

test_that(".moment_match_E_I reproduces the engine's reporting identity", {
  # The engine reports rho * new_symptomatic / chi, and new_symptomatic is the
  # sigma share of E's daily progression E * -expm1(-iota), so the seeded E
  # reports at the observed rate.
  cfg <- make_test_config(
    N = 10000000L,
    reported_cases = c(rep(0, 5), rep(500, 7), rep(200, 88)),
    sigma = 0.3,
    rho = 0.15,
    chi_endemic = 0.6,
    iota = 0.4,
    gamma_1 = 0.5
  )
  props <- make_test_props()

  result <- MOSAIC:::.moment_match_E_I(cfg, props, "TST", verbose = FALSE)

  # Reconstruct the reported rate from the seeded E stock.
  E_count <- result[1, "E"] * 10000000
  est_t1  <- (0.3 * E_count * -expm1(-0.4)) * 0.15 / 0.6
  obs_week1 <- 500  # all 7 positive days are 500

  expect_equal(est_t1, obs_week1, tolerance = 1e-10)
})


# ===========================================================================
# 3. GUARD CLAUSES
# ===========================================================================

test_that(".moment_match_E_I falls back when all obs are zero", {
  cfg <- make_test_config(reported_cases = rep(0, 100))
  props <- make_test_props(E = 0.001, I = 0.002)
  original_E <- props[1, "E"]
  original_I <- props[1, "I"]

  result <- MOSAIC:::.moment_match_E_I(cfg, props, "TST", verbose = FALSE)

  # E and I should be unchanged (fallback to prior)
  expect_equal(result[1, "E"], original_E)
  expect_equal(result[1, "I"], original_I)
})

test_that(".moment_match_E_I falls back when all obs are NA", {
  cfg <- make_test_config(reported_cases = rep(NA, 100))
  props <- make_test_props(E = 0.001, I = 0.002)
  original_E <- props[1, "E"]
  original_I <- props[1, "I"]

  result <- MOSAIC:::.moment_match_E_I(cfg, props, "TST", verbose = FALSE)

  expect_equal(result[1, "E"], original_E)
  expect_equal(result[1, "I"], original_I)
})

test_that(".moment_match_E_I falls back when sigma*rho near zero", {
  cfg <- make_test_config(
    reported_cases = c(rep(0, 5), rep(100, 7), rep(50, 88)),
    sigma = 1e-12,
    rho = 1e-12
  )
  props <- make_test_props(E = 0.001, I = 0.002)
  original_E <- props[1, "E"]
  original_I <- props[1, "I"]

  result <- MOSAIC:::.moment_match_E_I(cfg, props, "TST", verbose = FALSE)

  expect_equal(result[1, "E"], original_E)
  expect_equal(result[1, "I"], original_I)
})

test_that(".moment_match_E_I caps E+I at 10% of population", {
  # Very high obs relative to small reporting product → uncapped would exceed 10%
  cfg <- make_test_config(
    N = 100000L,
    reported_cases = c(rep(0, 3), rep(10000, 7), rep(5000, 90)),
    sigma = 0.01,
    rho = 0.01,
    chi_endemic = 0.5,
    iota = 1.0
  )
  props <- make_test_props()

  result <- MOSAIC:::.moment_match_E_I(cfg, props, "TST", verbose = FALSE)

  # E + I should not exceed 10%
  EI_sum <- result[1, "E"] + result[1, "I"]
  expect_lte(EI_sum, 0.10 + 1e-12)

  # And proportions should still sum to 1
  expect_equal(sum(result[1, ]), 1.0, tolerance = 1e-12)
})

test_that(".moment_match_E_I preserves E/I ratio when cap triggers", {
  cfg <- make_test_config(
    N = 100000L,
    reported_cases = c(rep(0, 3), rep(10000, 7), rep(5000, 90)),
    sigma = 0.01,
    rho = 0.01,
    chi_endemic = 0.5,
    iota = 0.4,
    gamma_1 = 0.5
  )
  props <- make_test_props()

  result <- MOSAIC:::.moment_match_E_I(cfg, props, "TST", verbose = FALSE)

  # Flow-balance E/I ratio, preserved when the 10% cap scales both down
  fb <- flow_balance(10000, sigma = 0.01, rho = 0.01, chi_endemic = 0.5, iota = 0.4,
                     gamma_1 = 0.5, gamma_2 = 0.5)
  expected_ratio <- fb$E / fb$I
  ratio <- result[1, "E"] / result[1, "I"]
  expect_equal(ratio, expected_ratio, tolerance = 1e-6)
})

test_that(".moment_match_E_I ensures at least 1 person in E and I", {
  # Very tiny obs_week1 with large population → counts would round to 0
  cfg <- make_test_config(
    N = 100000000L,  # 100 million
    reported_cases = c(rep(0, 10), 0.001, rep(0, 89)),
    sigma = 0.5,
    rho = 0.5,
    chi_endemic = 0.5,
    iota = 0.5
  )
  props <- make_test_props()

  result <- MOSAIC:::.moment_match_E_I(cfg, props, "TST", verbose = FALSE)

  # Proportions should be at least 1/N
  expect_gte(result[1, "E"], 1 / 100000000)
  expect_gte(result[1, "I"], 1 / 100000000)
})

