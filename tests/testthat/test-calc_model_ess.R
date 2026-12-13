# calc_model_ess(): pins the values quoted in its @examples so the
# documentation cannot drift from the code again (the perplexity example once
# said ~1.5; the true value is exp(entropy) = 1.7425).

test_that("calc_model_ess matches its documented example values", {
  w_uniform <- rep(1 / 10, 10)
  expect_equal(calc_model_ess(w_uniform, method = "kish"), 10)
  expect_equal(calc_model_ess(w_uniform, method = "perplexity"), 10)

  w_conc <- c(0.9, rep(0.01, 10))
  # Kish: 1 / sum(w^2) = 1 / (0.81 + 10 * 1e-4) = 1.2330
  expect_equal(calc_model_ess(w_conc, method = "kish"), 1 / (0.81 + 10 * 1e-4))
  expect_equal(round(calc_model_ess(w_conc, method = "kish"), 2), 1.23)
  # Perplexity: exp(-sum(w log w)) = 1.7425
  expect_equal(calc_model_ess(w_conc, method = "perplexity"),
               exp(-(0.9 * log(0.9) + 10 * 0.01 * log(0.01))))
  expect_equal(round(calc_model_ess(w_conc, method = "perplexity"), 2), 1.74)
})

test_that("calc_model_ess is scale-free for very large and very small weights", {
  # Both methods are invariant to the scale of w, and the weights are divided by
  # their maximum first. Before, the Kish sums overflowed to NaN at 1e200 and
  # sum(w^2) underflowed to 0 at 1e-200 (an error), and the perplexity was NaN
  # when sum(w) overflowed or a normalised weight underflowed to 0.
  expect_identical(calc_model_ess(c(1e200, 1e200)), 2)
  expect_identical(calc_model_ess(c(1e-200, 1e-200)), 2)
  expect_equal(calc_model_ess(c(1e308, 1e308), method = "perplexity"), 2, tolerance = 1e-14)
  expect_equal(calc_model_ess(c(1, 1, 5e-324), method = "perplexity"), 2, tolerance = 1e-14)

  # Weights 3, 1, 1 at any scale: Kish 5^2 / 11 = 25 / 11 = 2.2727; perplexity
  # exp(-(0.6 log 0.6 + 2 * 0.2 log 0.2)) = 2.5864.
  for (s in c(1e-300, 1e-170, 1, 1e150, 1e300)) {
    expect_equal(calc_model_ess(c(3, 1, 1) * s), 25 / 11, tolerance = 1e-14)
    expect_equal(calc_model_ess(c(3, 1, 1) * s, method = "perplexity"),
                 exp(-(0.6 * log(0.6) + 0.4 * log(0.2))), tolerance = 1e-14)
  }

  # 20 equal weights give exactly 20 however they are written (1 / 20 each gave
  # 19.999999999999996).
  for (s in c(1, 1 / 20, 0.1, 1 / 3, 7, 1e-250, 1e250)) expect_identical(calc_model_ess(rep(s, 20)), 20)
})

test_that("calc_model_ess with na_rm = FALSE propagates a missing or infinite weight", {
  expect_true(is.na(calc_model_ess(c(1, NA, 2), na_rm = FALSE)))
  expect_true(is.na(calc_model_ess(c(1, NA, 2), method = "perplexity", na_rm = FALSE)))
  expect_true(is.na(calc_model_ess(c(1, Inf, 2), na_rm = FALSE)))
  expect_true(is.na(calc_model_ess(c(1, Inf, 2), method = "perplexity", na_rm = FALSE)))
  # -Inf is dropped like any non-positive weight: Kish of (1, 2) is 3^2 / 5.
  expect_equal(calc_model_ess(c(1, -Inf, 2), na_rm = FALSE), 9 / 5, tolerance = 1e-14)
})
