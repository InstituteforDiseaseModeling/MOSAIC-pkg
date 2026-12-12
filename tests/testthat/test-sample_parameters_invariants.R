# Invariant coverage for sample_parameters() and its initial-conditions core
# (review Batch 4 / B2-10: sample_parameters had only beta/zeta/rho sub-tests,
# no test of the IC sum-to-population invariant or seed determinism).
library(testthat)
library(MOSAIC)

# Set root directory (required for the end-to-end sample_parameters() tests,
# which read default priors/data). The .props_to_counts unit tests below need
# no data and always run.
local_test_root()  # scoped to this file; see helper-skips.R

props_to_counts <- getFromNamespace(".props_to_counts", "MOSAIC")
.IC <- c("S", "V1", "V2", "E", "I", "R")

# ---------------------------------------------------------------------------
# .props_to_counts — Hamilton apportionment: integer counts that sum EXACTLY
# to the population N per location, for any proportion vector (incl. drift).
# CI-safe (pure R, no data).
# ---------------------------------------------------------------------------
test_that(".props_to_counts yields non-negative integer counts summing exactly to N", {
  set.seed(1)
  for (N in c(1L, 2L, 3L, 7L, 101L, 1000003L)) {
    for (trial in seq_len(40)) {
      raw <- runif(length(.IC), 0, 1)
      sp  <- matrix(raw / sum(raw), nrow = 1, dimnames = list(NULL, .IC))  # sums to 1
      out <- props_to_counts(list(N_j_initial = N), sp, locations = "X", verbose = FALSE)
      counts <- vapply(.IC, function(c) out[[paste0(c, "_j_initial")]], numeric(1))
      expect_true(all(counts >= 0),            info = paste("N =", N))
      expect_true(all(counts == floor(counts)), info = paste("N =", N))   # whole numbers
      expect_equal(sum(counts), N)                                        # exact sum-to-N
    }
  }
  # the function returns integer-typed count vectors
  out1 <- props_to_counts(list(N_j_initial = 100L),
                          matrix(rep(1 / 6, 6), 1, dimnames = list(NULL, .IC)),
                          locations = "X", verbose = FALSE)
  expect_true(is.integer(out1$S_j_initial))
})

test_that(".props_to_counts holds across locations and tolerates proportion drift", {
  N  <- c(100L, 357L, 9L, 5L)
  sp <- rbind(
    c(0.80, 0.010, 0.005, 1e-7, 1e-7, 0.180),   # sums < 1 (deficit > 0 path)
    c(0.70, 0.020, 0.010, 0.001, 0.001, 0.270), # sums ~ 1
    c(0.90, 0.100, 0.100, 0.010, 0.010, 0.100), # sums > 1 (deficit < 0 shrink path)
    c(0.50, 0.100, 0.100, 0.050, 0.050, 0.200)
  )
  colnames(sp) <- .IC
  out    <- props_to_counts(list(N_j_initial = N), sp, locations = LETTERS[1:4], verbose = FALSE)
  counts <- sapply(.IC, function(c) out[[paste0(c, "_j_initial")]])   # [n_loc x 6]
  expect_equal(rowSums(counts), N)            # each location sums to its own N
  expect_true(all(counts >= 0))
  expect_true(all(counts == floor(counts)))
})

# ---------------------------------------------------------------------------
# sample_parameters() end-to-end (data-gated): the IC invariant must survive
# the full sampling pipeline, and a fixed seed must be deterministic.
# ---------------------------------------------------------------------------
test_that("sample_parameters: initial-condition counts sum to population per location", {
  skip_if(is.null(getOption("root_directory")), "MOSAIC root directory not set")
  # Structural invariant (holds for any seed) -> memoized fixture.
  cfg    <- .cached_sampled_config(42L)
  counts <- sapply(.IC, function(c) cfg[[paste0(c, "_j_initial")]])   # [n_loc x 6]
  expect_equal(rowSums(counts), cfg$N_j_initial)
  expect_true(all(counts >= 0))
  expect_true(all(counts == floor(counts)))
})

test_that("sample_parameters: alpha_1 is sampled PER-LOCATION when enabled (length-nL, range (0,1])", {
  skip_if(is.null(getOption("root_directory")), "MOSAIC root directory not set")
  # As of priors_default v15.16 / config_default v4.7, alpha_1's prior lives in
  # parameters_location (shared Beta(28.4, 71.6) per ISO). alpha_1 is PINNED by
  # default (test-alpha1-pinned-default.R), so opt in to sampling here: a draw
  # must then produce a length-nL alpha_1 vector with every value cleanly inside
  # the engine (0, 1] range invariant. alpha_2 must remain a single global scalar.
  cfg <- .cached_sampled_config(42L, sample_args = list(sample_alpha_1 = TRUE))
  nL  <- length(cfg$location_name)
  expect_equal(length(cfg$alpha_1), nL)
  expect_true(all(cfg$alpha_1 > 0 & cfg$alpha_1 <= 1))
  expect_true(all(is.finite(cfg$alpha_1)))
  # Per-location draws should not be a single repeated value (independent ISOs)
  expect_gt(length(unique(cfg$alpha_1)), 1L)
  # alpha_2 stays a global scalar
  expect_equal(length(cfg$alpha_2), 1L)
  expect_true(cfg$alpha_2 >= 0 && cfg$alpha_2 <= 1)
})

test_that("sample_parameters is deterministic for a fixed seed", {
  skip_if(is.null(getOption("root_directory")), "MOSAIC root directory not set")
  a <- sample_parameters(seed = 7, verbose = FALSE)
  b <- sample_parameters(seed = 7, verbose = FALSE)
  for (f in c("beta_j0_tot", "p_beta", "tau_i",
              "S_j_initial", "E_j_initial", "I_j_initial", "epidemic_threshold")) {
    expect_equal(a[[f]], b[[f]], info = f)
  }
  # A different seed should differ somewhere (sanity: sampling is actually seeded)
  d <- sample_parameters(seed = 8, verbose = FALSE)
  expect_false(isTRUE(all.equal(a$beta_j0_tot, d$beta_j0_tot)))
})

# sample_parameters() called get_paths() and never used the result, so it
# stopped wherever no MOSAIC root was set (shelf review 2026-12, E-4).
test_that("sample_parameters needs no MOSAIC root directory", {
  withr::local_options(root_directory = NULL)
  expect_error(get_paths())
  cfg <- get_location_config(iso = "MOZ")
  pri <- get_location_priors(iso = "MOZ")
  a <- sample_parameters(config = cfg, priors = pri, seed = 11, verbose = FALSE)
  # The PATHS argument is still accepted, and changes nothing.
  b <- sample_parameters(PATHS = list(), config = cfg, priors = pri, seed = 11, verbose = FALSE)
  expect_identical(a, b)
  expect_identical(a$location_name, "MOZ")
})
