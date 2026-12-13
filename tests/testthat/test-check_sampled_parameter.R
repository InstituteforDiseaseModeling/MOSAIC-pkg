# check_sampled_parameter() reports expected_mean as the mean of the prior that
# sample_from_prior() draws from. Up to MOSAIC 1.9.1 it was NA for lognormal priors
# given as (mean, sd), for every location lognormal prior and for every truncnorm
# prior, global or location.

truncnorm_mean <- function(mean, sd, a, b) {
  al <- (a - mean) / sd
  be <- (b - mean) / sd
  mean + sd * (dnorm(al) - dnorm(be)) / (pnorm(be) - pnorm(al))
}

one_prior <- function(distribution, ...) {
  list(parameters_global = list(x = list(distribution = distribution,
                                         parameters = list(...))),
       parameters_location = list())
}

test_that("a lognormal (mean, sd) prior reports its mean, truncation included", {
  pri <- priors_default
  eps <- pri$parameters_global$epsilon$parameters
  expect_null(eps$meanlog)
  chk <- check_sampled_parameter(list(epsilon = 3e-4), pri, "epsilon")
  expect_identical(chk$distribution, "lognormal")
  expect_identical(chk$sampled_value, 3e-4)
  expect_rel_equal(chk$expected_mean, eps$mean, 1e-12)

  # (mean, sd) with an upper bound: the parent lognormal has the stated mean and sd
  sdlog <- sqrt(log(1 + 0.5^2))
  meanlog <- log(2) - sdlog^2 / 2
  zh <- (log(3) - meanlog) / sdlog
  chk_tr <- check_sampled_parameter(list(x = 1), one_prior("lognormal", mean = 2, sd = 1, upper = 3), "x")
  expect_rel_equal(chk_tr$expected_mean, 2 * pnorm(zh - sdlog) / pnorm(zh), 1e-12)
})

test_that("location priors report their expected mean (lognormal, truncnorm, beta)", {
  pri <- priors_default
  cfg <- get_location_config(iso = "MOZ")
  loc <- function(p) pri$parameters_location[[p]]$location$MOZ

  for (p in c("beta_j0_tot", "tau_i")) {
    chk <- check_sampled_parameter(cfg, pri, p, location = "MOZ")
    expect_identical(chk$location, "MOZ")
    expect_identical(chk$distribution, "lognormal")
    expect_identical(chk$sampled_value, cfg[[p]])
    pp <- loc(p)$parameters
    expect_rel_equal(chk$expected_mean, exp(pp$meanlog + pp$sdlog^2 / 2), 1e-12)
  }

  for (p in c("epidemic_threshold", "psi_star_a", "psi_star_k")) {
    chk <- check_sampled_parameter(cfg, pri, p, location = "MOZ")
    expect_identical(chk$distribution, "truncnorm")
    pp <- loc(p)$parameters
    expect_rel_equal(chk$expected_mean, truncnorm_mean(pp$mean, pp$sd, pp$a, pp$b), 1e-10)
  }

  chk <- check_sampled_parameter(cfg, pri, "theta_j", location = "MOZ")
  pp <- loc("theta_j")$parameters
  expect_rel_equal(chk$expected_mean, pp$shape1 / (pp$shape1 + pp$shape2), 1e-12)
})

test_that("global truncnorm priors report their truncated mean", {
  pri <- priors_default
  tn <- names(Filter(function(x) identical(x$distribution, "truncnorm"), pri$parameters_global))
  expect_gt(length(tn), 0)
  for (p in tn) {
    pp <- pri$parameters_global[[p]]$parameters
    chk <- check_sampled_parameter(list(), pri, p)
    expect_equal(chk$expected_mean, truncnorm_mean(pp$mean, pp$sd, pp$a, pp$b),
                 tolerance = 1e-10, info = p)
  }
})

test_that("expected_mean matches the mean of sample_from_prior() draws", {
  pri <- priors_default
  cfg <- get_location_config(iso = "MOZ")
  n <- 2e5
  check_mc <- function(prior, expected, info) {
    set.seed(17)
    x <- sample_from_prior(n, prior)
    se <- stats::sd(x) / sqrt(n)
    expect_lt(abs(expected - mean(x)), 5 * se, label = info)
  }
  check_mc(pri$parameters_global$epsilon,
           check_sampled_parameter(list(), pri, "epsilon")$expected_mean, "epsilon")
  for (p in c("beta_j0_tot", "tau_i", "epidemic_threshold", "psi_star_k")) {
    check_mc(pri$parameters_location[[p]]$location$MOZ,
             check_sampled_parameter(cfg, pri, p, location = "MOZ")$expected_mean, p)
  }
  # A truncation window 10 sd from the mean, where the mass of a lower-tail
  # difference cancels to zero
  far <- one_prior("truncnorm", mean = 0, sd = 1, a = 10, b = 11)
  check_mc(far$parameters_global$x, check_sampled_parameter(list(), far, "x")$expected_mean,
           "truncnorm [10, 11]")
})

test_that("NA or missing hyperparameters give NA, not an error", {
  expect_true(is.na(check_sampled_parameter(
    list(), one_prior("truncnorm", mean = 1, sd = 1, a = NA_real_, b = 2), "x")$expected_mean))
  expect_true(is.na(check_sampled_parameter(
    list(), one_prior("truncnorm", mean = 1, sd = 1, a = 0), "x")$expected_mean))
  expect_true(is.na(check_sampled_parameter(
    list(), one_prior("lognormal", mean = NA_real_, sd = 1), "x")$expected_mean))
  expect_true(is.na(check_sampled_parameter(
    list(), one_prior("gompertz", b = 0.1, eta = 1), "x")$expected_mean))
})
