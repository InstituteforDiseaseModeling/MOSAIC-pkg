# =============================================================================
# test-sim_beta_human_floor.R
#
# The human transmission rate a run exports (.SIM_RNG_ONLY_CORRECTIONS entry
# "humantohuman/beta_floor"). A prior draw of the seasonal coefficients can take
# the envelope beta_j0_hum * (1 + f(t)) below zero for part of the year (about a
# third of draws from priors_default). HumanToHuman clamps the resulting force
# of infection at zero, so the rate the engine applies is
# max(beta_jt_human, 0). Outside replay the `beta_jt_human` result channel and
# the spatial hazard carry that rate; before, they carried the raw negative
# envelope, and the hazard left [0, 1]. Replay keeps the oracle's raw values,
# which Tier B pins against laser-cholera (test-sim_engine_replay.R).
# =============================================================================

# config_simulation_epidemic with its first harmonic stretched 8-fold and moved
# 60 days earlier, so the envelope is below zero for 68 days in each patch,
# 35 to 68 of them while people are infectious (seed 42).
.floor_cfg <- function() {
  cfg <- MOSAIC::config_simulation_epidemic
  amp <- 8 * sqrt(cfg$a_1_j^2 + cfg$b_1_j^2)
  phase <- atan2(cfg$b_1_j, cfg$a_1_j) - 2 * pi * 60 / 365
  cfg$a_1_j <- amp * cos(phase)
  cfg$b_1_j <- amp * sin(phase)
  cfg
}

# The raw envelope as the engine builds it, [npatches, nticks].
.raw_beta <- function(cfg) t(MOSAIC:::sim_beta_jt_human(MOSAIC:::sim_params(cfg)))

# The infectious people a patch's force of infection sees at result column c:
# its own stayers plus the arrivals, read from the previous tick (column c - 1)
# as sim_phase_human_to_human() reads them. Column 1 has no previous column.
.effective_i <- function(r, par) {
  out <- matrix(NA_real_, nrow(r$Isym), ncol(r$Isym))
  for (c in seq.int(2L, ncol(r$Isym))) {
    total_i <- r$Isym[, c - 1L] + r$Iasym[, c - 1L]
    out[, c] <- par$local_frac * total_i + colSums((par$tau_i * total_i) * par$pi_ij)
  }
  out
}

# Lambda[, c] = beta[, c] * effective_i^alpha_1 / N[, c - 1]^alpha_2, the
# engine's force of infection rebuilt from the exported rate.
.lambda_from_export <- function(r, par) {
  N_prev <- cbind(NA_real_, r$N[, -ncol(r$N), drop = FALSE])
  r$beta_jt_human * .effective_i(r, par)^par$alpha_1 / N_prev^par$alpha_2
}

test_that("the test config's envelope dips below zero while people are infectious", {
  cfg <- .floor_cfg()
  raw <- .raw_beta(cfg)
  r <- MOSAIC::run_simulation(cfg, seed = 42L, quiet = TRUE)$results
  expect_gt(sum(raw < 0), 100L)
  # Not vacuous: on many of those days the force of infection sees infectious
  # people, so the raw rate gives a negative force of infection that the
  # engine clamps.
  eff <- .effective_i(r, MOSAIC:::sim_params(cfg))
  expect_gt(sum(raw < 0 & eff > 0, na.rm = TRUE), 100L)
  expect_true("humantohuman/beta_floor" %in% MOSAIC:::.SIM_RNG_ONLY_CORRECTIONS)
})

for (mode in c("rng", "expected")) {
  test_that(sprintf("%s mode exports the human rate the engine applied", mode), {
    cfg <- .floor_cfg()
    raw <- .raw_beta(cfg)
    r <- MOSAIC::run_simulation(cfg, seed = 42L, rng = mode, quiet = TRUE)$results

    # The raw envelope floored at zero; non-negative cells unchanged, bit for bit.
    expect_identical(r$beta_jt_human, pmax(raw, 0))
    expect_gte(min(r$beta_jt_human), 0)

    # It is the rate behind the force of infection: Lambda rebuilt from the
    # exported rate matches the engine's. The raw envelope gives a negative
    # Lambda wherever it is negative and someone is infectious.
    par <- MOSAIC:::sim_params(cfg, mode = mode)
    rebuilt <- .lambda_from_export(r, par)
    cc <- seq.int(2L, ncol(r$Lambda))
    expect_lte(max(abs(rebuilt[, cc] - r$Lambda[, cc])), 1e-12 * max(r$Lambda))

    # The spatial hazard is a probability, as the spec defines it, and zero
    # wherever the human rate is. With the raw rate it was negative, or, where
    # beta * S* < -1, spuriously positive.
    expect_true(all(r$spatial_hazard >= 0 & r$spatial_hazard <= 1))
    expect_true(all(r$spatial_hazard[raw < 0] == 0))
  })
}

test_that("replay keeps the oracle's raw envelope", {
  fx <- readRDS(test_path("fixtures", "replay_full_pipeline.rds"))
  raw <- suppressWarnings(.raw_beta(fx$meta$config_list))
  expect_true(any(raw < 0))
  out <- run_simulation(config = fx$meta$config_list, seed = fx$meta$seed, quiet = TRUE,
                        rng = "replay", record = fx)
  expect_identical(out$results$beta_jt_human, raw)
  expect_true(any(out$results$spatial_hazard < 0))
})

test_that(".sim_beta_human_applied() floors negatives outside replay and passes replay through", {
  b <- matrix(c(-2e-6, 0, 3e-6, 1e-5, -1e-9, 2.5e-7), 2L)
  expect_identical(MOSAIC:::.sim_beta_human_applied(b, "rng"), pmax(b, 0))
  expect_identical(MOSAIC:::.sim_beta_human_applied(b, "expected"), pmax(b, 0))
  expect_identical(MOSAIC:::.sim_beta_human_applied(b, "replay"), b)
  pos <- b >= 0
  expect_identical(MOSAIC:::.sim_beta_human_applied(b, "rng")[pos], b[pos])
  expect_identical(dim(MOSAIC:::.sim_beta_human_applied(b, "rng")), dim(b))
})
