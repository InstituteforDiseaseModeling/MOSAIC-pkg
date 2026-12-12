# =============================================================================
# test-review-spatial-orientation.R
#
# Issue #15 asked whether pi_ij is used transposed. In the model description
# ("Spatial dynamics") pi_ij is the probability that a traveller leaving origin
# i goes to destination j: rows are origins and sum to 1, and destination j
# receives sum_{i != j} tau_i pi_ij (I1_i + I2_i), i.e. COLUMN j of pi. The
# engine (sim_pi_ij(), the HumanToHuman force of infection, the DerivedValues
# spatial hazard), calc_diffusion_matrix_pi() and calc_spatial_hazard() all use
# that orientation. These tests pin it with an asymmetric three-location
# example whose values are worked out by hand, so a transposed pi_ij anywhere
# in the chain fails them.
#
# The example: three locations on the equator at longitudes 0, 1 and 3 degrees,
# so the great-circle distances are 1, 3 and 2 units (d12, d13, d23);
# populations 120,000, 300,000 and 600,000; mobility_omega = mobility_gamma = 1.
# Then pi_ij is proportional to N_j / d_ij over j != i:
#   row 1: 300000/1, 600000/3            -> 3/5,  2/5
#   row 2: 120000/1, 600000/2            -> 2/7,  5/7
#   row 3: 120000/3, 300000/2            -> 4/19, 15/19
# Every pair is asymmetric (pi_12 = 3/5 but pi_21 = 2/7, and so on).
# =============================================================================

.orient_pi <- rbind(c(0,    3 / 5,   2 / 5),
                    c(2 / 7, 0,      5 / 7),
                    c(4 / 19, 15 / 19, 0))
.orient_N <- c(120000, 300000, 600000)
.orient_tau <- c(0.01, 0.02, 0.03)
.orient_beta <- c(0.2, 0.3, 0.4)

test_that("pi_ij is built [origin, destination] (hand-computed 3-location gravity)", {
  d <- rbind(c(0, 1, 3), c(1, 0, 2), c(3, 2, 0))
  expect_equal(MOSAIC:::sim_pi_ij(.orient_N, d, omega = 1, gamma = 1), .orient_pi,
               tolerance = 1e-14)
  # The analysis helper has an NA diagonal and the same off-diagonal values.
  ref <- .orient_pi; diag(ref) <- NA
  expect_equal(unname(MOSAIC::calc_diffusion_matrix_pi(d, .orient_N, omega = 1, gamma = 1)),
               ref, tolerance = 1e-14)
})

test_that("calc_spatial_hazard() takes pi_ij as origin x destination (hand-computed)", {
  # One time step; only location 1 is infected, so each destination's
  # imported prevalence is tau_1 * pi_1j * I_1 / sum(N).
  I1 <- matrix(c(1000, 0, 0), 3, 1)
  N <- matrix(.orient_N, 3, 1)
  S <- N - I1
  zeros <- matrix(0, 3, 1)
  beta <- matrix(.orient_beta, 3, 1)
  H <- MOSAIC::calc_spatial_hazard(beta, .orient_tau, .orient_pi, N, S, zeros, zeros,
                                   I1, zeros)
  s_star <- (1 - .orient_tau) * c(119000, 300000, 600000)
  y_bar <- c(0.99 * 1000,                 # location 1: its own stay-at-home infections
             0.01 * (3 / 5) * 1000,       # location 2: tau_1 * pi_12 * I_1
             0.01 * (2 / 5) * 1000) /     # location 3: tau_1 * pi_13 * I_1
    sum(.orient_N)
  hand <- .orient_beta * s_star * (1 - exp(-(s_star / .orient_N) * y_bar)) /
    (1 + .orient_beta * s_star)
  expect_equal(as.numeric(H), hand, tolerance = 1e-12)
  # The transposed matrix would import pi_21 = 2/7 and pi_31 = 4/19 instead.
  H_t <- MOSAIC::calc_spatial_hazard(beta, .orient_tau, t(.orient_pi), N, S, zeros,
                                     zeros, I1, zeros)
  expect_gt(abs(H_t[2, 1] / H[2, 1] - 1), 0.4)
  expect_gt(abs(H_t[3, 1] / H[3, 1] - 1), 0.4)
})

test_that("the engine couples locations through column j of pi_ij (hand-computed)", {
  cfg <- MOSAIC::config_simulation_epidemic
  cfg$latitude <- c(0, 0, 0)
  cfg$longitude <- c(0, 1, 3)
  cfg$mobility_omega <- 1
  cfg$mobility_gamma <- 1
  cfg$N_j_initial <- as.integer(.orient_N)
  cfg$I_j_initial <- c(1000L, 0L, 0L)
  for (nm in c("E_j_initial", "R_j_initial", "V1_j_initial", "V2_j_initial"))
    cfg[[nm]] <- rep(0L, 3)
  cfg$S_j_initial <- cfg$N_j_initial - cfg$I_j_initial
  cfg$tau_i <- .orient_tau
  cfg$beta_j0_hum <- .orient_beta
  for (nm in c("a_1_j", "a_2_j", "b_1_j", "b_2_j")) cfg[[nm]] <- rep(0, 3)   # no seasonality
  cfg$alpha_1 <- 1
  cfg$alpha_2 <- 1
  r <- MOSAIC::run_simulation(cfg, rng = "expected", quiet = TRUE)$results

  expect_equal(r$pi_ij, .orient_pi, tolerance = 1e-12)

  # Human force of infection of the first tick, from the initial state:
  # Lambda_j = beta_j [(1 - tau_j) I_j + sum_i tau_i pi_ij I_i] / N_j.
  hand_lambda <- c(0.2 * 0.99 * 1000 / 120000,          # 1.65e-3
                   0.3 * 0.01 * (3 / 5) * 1000 / 300000, # 6e-6
                   0.4 * 0.01 * (2 / 5) * 1000 / 600000) # 2.67e-6
  # 1e-7: the engine holds 1 - tau in single precision.
  expect_rel_equal(r$Lambda[, 1], hand_lambda, 1e-7)
  transposed <- c(hand_lambda[1], 0.3 * 0.01 * (2 / 7) * 1000 / 300000,
                  0.4 * 0.01 * (4 / 19) * 1000 / 600000)
  expect_gt(min(abs(r$Lambda[2:3, 1] / transposed[2:3] - 1)), 0.4)

  # Spatial hazard of the first tick, from the state at the end of that tick
  # (the first result column) and the hand-computed pi_ij.
  S <- r$S[, 1]; N <- r$N[, 1]; I <- r$Isym[, 1] + r$Iasym[, 1]
  s_star <- (1 - .orient_tau) * S
  y_bar <- ((1 - .orient_tau) * I +
              c(.orient_tau[2] * (2 / 7) * I[2] + .orient_tau[3] * (4 / 19) * I[3],
                .orient_tau[1] * (3 / 5) * I[1] + .orient_tau[3] * (15 / 19) * I[3],
                .orient_tau[1] * (2 / 5) * I[1] + .orient_tau[2] * (5 / 7) * I[2])) / sum(N)
  hand_h <- .orient_beta * s_star * (1 - exp(-(s_star / N) * y_bar)) /
    (1 + .orient_beta * s_star)
  expect_rel_equal(r$spatial_hazard[, 1], hand_h, 1e-9)
})
