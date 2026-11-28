# =============================================================================
# test-sim_expected_mode.R
#
# run_simulation(rng = "expected") (v1.8.0): the deterministic expected-value
# version of the engine. Every binomial transition takes n * p and every Poisson
# draw lambda, and the integer roundings are skipped, so compartments and counts
# are continuous. The equations are those of "rng" mode; no random number is drawn.
# Pinned here: determinism and RNG isolation, continuous non-negative state with
# the population balance, agreement with the mean of stochastic runs where counts
# are large, vaccination without rounding, and that "rng" mode is unaffected.
# =============================================================================

.exp_cfg <- function(scale = 1, ...) {
  cfg <- MOSAIC::config_simulation_epidemic
  if (scale != 1) for (f in c("N_j_initial", "S_j_initial", "E_j_initial", "I_j_initial", "R_j_initial", "V1_j_initial", "V2_j_initial"))
    cfg[[f]] <- as.integer(round(cfg[[f]] * scale))
  mods <- list(...); for (nm in names(mods)) cfg[[nm]] <- mods[[nm]]
  cfg
}
.exp_run <- function(cfg, seed = 1L) MOSAIC::run_simulation(cfg, rng = "expected", seed = seed, quiet = TRUE)$results
COMP_EXP <- c("S", "E", "Isym", "Iasym", "R", "V1", "V2")

test_that("expected mode is deterministic, ignores the seed and draws no random numbers", {
  cfg <- .exp_cfg()
  set.seed(42); before <- .Random.seed
  a <- .exp_run(cfg, seed = 1L)
  b <- .exp_run(cfg, seed = 999L)
  expect_identical(a, b)
  expect_identical(.Random.seed, before)
})

test_that("expected mode keeps continuous, non-negative compartments and balances the population", {
  r <- .exp_run(.exp_cfg())
  expect_type(r$S, "double")
  expect_type(r$reported_cases, "double")
  expect_false(all(r$Isym == round(r$Isym)))                 # fractional people: no rounding anywhere
  for (nm in COMP_EXP) expect_gte(min(r[[nm]]), 0)
  tot <- Reduce(`+`, lapply(COMP_EXP, function(nm) r[[nm]]))
  expect_lt(max(abs(tot - r$N) / r$N), 1e-9)
  nT <- ncol(r$N); cc <- 3:(nT - 1L)
  bal <- (r$N[, cc] - r$N[, cc - 1L]) - (r$births[, cc] - r$non_disease_deaths[, cc] - r$disease_deaths[, cc + 1L])
  expect_lt(max(abs(bal)), 1e-6 * max(r$N))
})

test_that("expected mode equals the mean of stochastic runs where counts are large", {
  cfg <- .exp_cfg(scale = 1000)
  e <- .exp_run(cfg)
  s <- vapply(1:20, function(k) { r <- MOSAIC::run_simulation(cfg, seed = k, quiet = TRUE)$results
    c(sum(r$incidence), sum(r$reported_cases), sum(r$reported_deaths)) }, numeric(3))
  expect_lt(abs(sum(e$incidence) / mean(s[1, ]) - 1), 0.01)
  expect_lt(abs(sum(e$reported_cases) / mean(s[2, ]) - 1), 0.01)          # rho / chi path
  expect_lt(abs(sum(e$reported_deaths) / mean(s[3, ]) - 1), 0.02)         # fatal onsets and reported deaths
})

test_that("expected mode delivers vaccine doses without rounding", {
  cfg <- .exp_cfg(scale = 1000)
  nu <- cfg$nu_1_jt; nu[] <- 0; nu[, 30:39] <- 1234.5   # half doses, 10 days, every location
  cfg$nu_1_jt <- nu
  r <- .exp_run(cfg)
  expect_equal(sum(r$dose_one_doses), sum(nu), tolerance = 1e-9)
  base <- .exp_run(.exp_cfg(scale = 1000))
  expect_true(all(r$V1[, 41] > base$V1[, 41]))                      # the campaign raised V1 in every location
  expect_false(all(r$V1[, 41] == round(r$V1[, 41])))                # fractional: phi_1 x half doses, not rounded
})

test_that("rng mode is unaffected: integer counts and the 1.7.0 result for a seed", {
  cfg <- .exp_cfg()
  a <- MOSAIC::run_simulation(cfg, seed = 3L, quiet = TRUE)$results
  b <- MOSAIC::run_simulation(cfg, seed = 3L, quiet = TRUE)$results
  expect_identical(a, b)
  expect_type(a$S, "integer")
  expect_type(a$reported_cases, "integer")
  # Golden sums recorded from MOSAIC 1.7.0 (2d72ecdbd) on this config at seed 3. Change only for an intentional
  # change to the rng-mode engine.
  expect_identical(c(sum(as.numeric(a$S)), sum(as.numeric(a$Isym)), sum(as.numeric(a$incidence)), sum(as.numeric(a$reported_cases))),
                   c(2926745, 20794, 16338, 2711))
  expect_equal(sum(a$W), 20908824.499999903, tolerance = 1e-12)
})

test_that("expected mode counts every draw site it exercises", {
  out <- MOSAIC::run_simulation(.exp_cfg(), rng = "expected", quiet = TRUE)
  cov <- attr(out, "sim_coverage")
  expect_true(is.data.frame(cov))
  expect_true("n_calls" %in% names(cov))
  sites <- setdiff(MOSAIC:::.SIM_DRAW_SITES, MOSAIC:::.SIM_REPLAY_ONLY_SITES)
  expect_true(all(cov$n_calls[match(sites, cov$site)] > 0), info = paste(sites[cov$n_calls[match(sites, cov$site)] == 0], collapse = ", "))
  expect_identical(cov$n_calls[cov$site == "infectious/disease_deaths"], 0L)   # the replay-only hazard
})

test_that("expected mode survives a campaign that exhausts the donors at phi_1 = 1", {
  # doses1 == available makes doses1 * pop / available round one ulp above pop;
  # at phi_1 = 1 that left S negative and the invariant check stopped the run.
  cfg <- .exp_cfg(phi_1 = 1)
  nu <- cfg$nu_1_jt; nu[] <- 0; nu[, 30:31] <- 1e9
  cfg$nu_1_jt <- nu
  r <- .exp_run(cfg)
  for (nm in COMP_EXP) expect_gte(min(r[[nm]]), 0)
  expect_lt(max(r$S[, 31]), 1e-6 * max(r$N[, 31]))       # every donor vaccinated
})

test_that("expected mode delivers doses to fewer than one remaining donor", {
  # The integer modes floor the pro-rata denominator at 1; with continuous
  # donors that withheld doses wherever 0 < available < 1.
  state <- MOSAIC:::sim_alloc_state(2L, 1L)
  rn <- state$rows[[2L]]
  rn$S <- 0.3; rn$E <- 0.1; rn$Isym <- 0; rn$Iasym <- 0; rn$R <- 0.1
  par <- list(non_disease_death_prob_jt = matrix(0, 2, 1), omega_1_prob = 0, omega_2_prob = 0,
              nu_1_jt = matrix(10, 2, 1), nu_2_jt = matrix(0, 2, 1), phi_1 = 1, phi_2 = 1,
              nu_jt_sources = c("S", "E", "Isym", "Iasym", "R"))
  ctl <- MOSAIC:::sim_draws("expected")
  MOSAIC:::sim_phase_vaccinated(state, par, ctl, tick = 0L)
  expect_equal(state$rows[[1L]]$dose_one_doses, 0.5)
  expect_equal(c(rn$S, rn$E, rn$R), c(0, 0, 0))
  expect_equal(rn$V1, 0.5)
})

test_that("one tick in expected mode: each transition is its closed-form mean, with no rounding", {
  # Pins the sites a single restored rounding would otherwise slip past (review F2): births N b, the local
  # susceptible share (1 - tau) S in both forces of infection, and second doses nu2, all fractional here.
  cfg <- .exp_cfg(scale = 1000)
  cfg$tau_i <- c(0.0137, 0.0219, 0.0071)
  cfg$b_jt[] <- 3.713e-5                                             # N b fractional at N = 5e6, 1e7, 2e7
  cfg$V1_j_initial <- c(1000L, 2000L, 3000L); cfg$S_j_initial <- cfg$S_j_initial - cfg$V1_j_initial
  nu2 <- cfg$nu_2_jt; nu2[] <- 0; nu2[, 1] <- 10.5; cfg$nu_2_jt <- nu2
  par <- MOSAIC:::sim_params(cfg, mode = "expected"); ctl <- MOSAIC:::sim_draws("expected")
  st <- MOSAIC:::sim_alloc_state(par$nticks, par$npatches); st <- MOSAIC:::sim_seed_state(st, par, ctl); st <- MOSAIC:::.sim_seed_census(st, par, ctl)
  rh <- st$rows[[1L]]; rn <- st$rows[[2L]]
  for (nm in MOSAIC:::SIM_PIPELINE) {
    if (nm == "HumanToHuman") S_h <- rn$S
    if (nm == "EnvToHuman") S_e <- rn$S
    st <- MOSAIC:::.SIM_PHASE_FUNCTIONS[[nm]](st, par, ctl, 0L)
  }
  expect_equal(rh$births, rh$N * par$b_jt[1, ], tolerance = 1e-12)
  expect_false(all(rh$births == round(rh$births)))
  expect_equal(rn$incidence_human, par$local_frac * S_h * -expm1(-rn$Lambda), tolerance = 1e-12)
  expect_equal(rn$incidence_env, par$local_frac * S_e * -expm1(-rn$Psi), tolerance = 1e-12)
  expect_false(all(par$local_frac * S_e == round(par$local_frac * S_e)))
  expect_equal(rh$dose_two_doses, rep(10.5, 3))
})

test_that("beta_jt_multiplier scales both transmission rates, and 1 changes nothing", {
  cfg <- .exp_cfg()
  nT <- ncol(cfg$psi_jt); U <- length(cfg$location_name)
  base <- MOSAIC::run_simulation(cfg, seed = 4L, quiet = TRUE)$results
  one <- cfg; one$beta_jt_multiplier <- matrix(1, U, nT)
  expect_identical(MOSAIC::run_simulation(one, seed = 4L, quiet = TRUE)$results, base)        # rng mode, bit for bit
  two <- cfg; two$beta_jt_multiplier <- matrix(2, U, nT)
  dbl <- cfg; dbl$beta_j0_hum <- 2 * cfg$beta_j0_hum; dbl$beta_j0_env <- 2 * cfg$beta_j0_env
  expect_equal(.exp_run(two), .exp_run(dbl), tolerance = 1e-12)                                # = doubling beta_j0
  vary <- cfg; m <- matrix(1, U, nT); m[2, 100:200] <- 0; vary$beta_jt_multiplier <- m
  rv <- MOSAIC::run_simulation(vary, rng = "expected", quiet = TRUE)$results
  expect_true(all(rv$beta_jt_human[2, 100:200] == 0) && all(rv$beta_jt_env[2, 100:200] == 0))
  expect_equal(rv$beta_jt_human[1, ], .exp_run(cfg)$beta_jt_human[1, ])                        # other patches untouched
  bad <- cfg; bad$beta_jt_multiplier <- matrix(-1, U, nT)
  expect_error(MOSAIC::run_simulation(bad, rng = "expected", quiet = TRUE), "non-negative")
  bad$beta_jt_multiplier <- matrix(1, U + 1L, nT)
  expect_error(MOSAIC::run_simulation(bad, rng = "expected", quiet = TRUE), "beta_jt_multiplier")
})

test_that("expected mode returns every count channel as double, with or without doses", {
  # A channel nothing writes to keeps its allocation; the dose channels of a
  # config without doses used to come back integer in expected mode.
  cfg <- .exp_cfg()
  cfg$nu_1_jt[] <- 0; cfg$nu_2_jt[] <- 0
  r <- .exp_run(cfg)
  ints <- intersect(MOSAIC:::SIM_CHANNELS_INTEGER, names(r))
  expect_true(all(vapply(r[ints], is.double, logical(1))), info = paste(ints[!vapply(r[ints], is.double, logical(1))], collapse = ", "))
  expect_identical(sum(r$dose_one_doses), 0)
  rr <- MOSAIC::run_simulation(cfg, seed = 1L, quiet = TRUE)$results          # rng storage unchanged
  expect_type(rr$dose_one_doses, "integer")
})
