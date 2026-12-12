# =============================================================================
# test-review-ess-sites.R
#
# Issue #81: the Kish and perplexity effective sample sizes go through
# calc_model_ess(). The inline 1 / sum(w^2) in calc_kl_divergence(),
# .mosaic_function_specific_ess() (calc_model_ess_parameter()), the KL warning
# of calc_model_posterior_quantiles() and .mosaic_posterior_kl(), and the inline
# perplexity of calc_model_weights_gibbs(verbose = TRUE), were the same
# quantities computed by hand. On real weights (171 weight vectors from 46 runs)
# the two forms agree to 3e-11 relative and no threshold decision changes. The
# prefix ESS of the best-fit selection stays inline on purpose (running sums
# give every prefix in one pass).
# =============================================================================

test_that("the ESS sites call calc_model_ess() and keep no inline 1 / sum(w^2)", {
  src <- function(f) gsub("[[:space:]]", "", paste(deparse(f), collapse = ""))
  fns <- list(calc_kl_divergence = MOSAIC::calc_kl_divergence,
              function_specific_ess = MOSAIC:::.mosaic_function_specific_ess,
              calc_model_posterior_quantiles = MOSAIC::calc_model_posterior_quantiles,
              posterior_kl = MOSAIC:::.mosaic_posterior_kl,
              calc_model_weights_gibbs = MOSAIC::calc_model_weights_gibbs)
  for (nm in names(fns)) {
    s <- src(fns[[nm]])
    expect_true(grepl("calc_model_ess(", s, fixed = TRUE), label = paste(nm, "calls calc_model_ess()"))
    expect_false(grepl("1/sum\\([^()]*\\^2\\)", s), label = paste(nm, "has an inline 1 / sum(w^2)"))
  }
})

test_that("the KL guards read the Kish ESS of the posterior weights (hand-computed)", {
  # 25 posterior draws. 10 weighted 3 and 15 weighted 1: Kish (sum w)^2 / sum(w^2)
  # = 45^2 / 105 = 19.29, below the 20 bins. 5 weighted 2 and 20 weighted 1:
  # 30^2 / 40 = 22.5.
  w_lo <- c(rep(3, 10), rep(1, 15))
  w_hi <- c(rep(2, 5), rep(1, 20))
  expect_equal(calc_model_ess(w_lo), 2025 / 105, tolerance = 1e-14)
  expect_equal(calc_model_ess(w_hi), 22.5, tolerance = 1e-14)
  x <- seq_len(25) / 26
  prior <- (seq_len(400) - 0.5) / 400

  expect_true(is.na(MOSAIC:::.mosaic_posterior_kl(prior, x, w_lo)))
  expect_true(is.finite(MOSAIC:::.mosaic_posterior_kl(prior, x, w_hi)))
  expect_warning(kl <- calc_kl_divergence(x, w_lo, prior, NULL),
                 "Kish ESS of weights1 is 19.3, below n_bins = 20")
  expect_true(is.na(kl))
  expect_true(is.finite(calc_kl_divergence(x, w_hi, prior, NULL)))

  # The once-per-run warning of calc_model_posterior_quantiles() reports the same number.
  n <- 40
  results <- data.frame(sim = seq_len(n), iter = 1L, seed_sim = seq_len(n), seed_iter = 1L,
                        likelihood = -seq_len(n), tau_i = seq_len(n) / (n + 1),
                        is_finite = TRUE, is_retained = TRUE,
                        is_best_subset = seq_len(n) <= 25,
                        weight_best = c(w_lo / sum(w_lo), rep(0, n - 25)))
  out <- tempfile("ess_sites_"); dir.create(out)
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  expect_warning(calc_model_posterior_quantiles(results, output_dir = out, verbose = FALSE),
                 "Kish n_eff = 19.29 < 20")
})

test_that("calc_model_ess_parameter() bounds by the Kish ESS of the weights (hand-computed)", {
  # Uniform weights on three draws: the variance ratio is 3 and the Kish ESS is 3.
  expect_equal(MOSAIC:::.mosaic_function_specific_ess(c(0, 1, 5), c(1, 1, 1)), 3, tolerance = 1e-14)
  # Weights 0.6 / 0.2 / 0.2 on 0, 1, 2: weighted mean 0.6, variance 0.64, delta-method
  # variance 0.36 * 0.36 + 0.04 * 0.16 + 0.04 * 1.96 = 0.2144 -> ratio 2.985; Kish
  # 1 / (0.36 + 0.04 + 0.04) = 2.273, which binds.
  expect_equal(MOSAIC:::.mosaic_function_specific_ess(c(0, 1, 2), c(0.6, 0.2, 0.2)), 1 / 0.44,
               tolerance = 1e-14)
})
