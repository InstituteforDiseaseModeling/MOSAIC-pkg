# calc_model_parameter_sensitivity(): the posterior-weighted draws behind the
# HSIC indices and their p-values.

test_that("weighted HSIC draws about ESS distinct rows, so independent parameters are not flagged", {
  skip_if_not_installed("sensitivity")
  skip_if_not_installed("arrow")
  # 30 parameters independent of the log-likelihood; 1,000 ensemble members
  # whose weights (Kish ESS ~265) follow the likelihood, as weight_best does.
  # Resampling 1,000 rows with replacement repeated each member ~4 times, and
  # HSIC read the repeats as dependence: most null parameters had p < 0.05.
  set.seed(11)
  n <- 3000L; p <- 30L; n_mem <- 1000L
  ll <- stats::rnorm(n)
  X <- matrix(stats::runif(n * p), n, p, dimnames = list(NULL, sprintf("par_%02d", seq_len(p))))
  smp <- data.frame(sim = seq_len(n), iter = 1L, seed_sim = seq_len(n), seed_iter = 1L,
                    likelihood = ll, is_finite = TRUE, is_valid = TRUE, X)
  mem <- order(-ll)[seq_len(n_mem)]
  w <- numeric(n)
  w[mem] <- exp(1.5 * (ll[mem] - max(ll)))
  w <- w / sum(w)
  smp$is_best_subset <- seq_len(n) %in% mem
  smp$weight_best <- w
  ess <- 1 / sum(w^2)
  d <- withr::local_tempdir()
  f <- file.path(d, "samples.parquet")
  arrow::write_parquet(smp, f)

  set.seed(3)
  res <- calc_model_parameter_sensitivity(f, output_dir = d, n_samples = 1000, verbose = FALSE)
  expect_identical(res$subset_label, "ensemble members, weighted by weight_best")
  expect_lte(res$n_used, ceiling(ess))
  expect_gte(res$n_used, floor(ess) - 1)
  expect_identical(nrow(res$sens_df), p)
  expect_lte(mean(res$sens_df$p_value < 0.05), 0.2)

  csv <- utils::read.csv(file.path(d, "parameter_sensitivity.csv"), stringsAsFactors = FALSE)
  expect_identical(names(csv), c("parameter", "hsic_r2", "p_value", "sig", "description", "weighting", "n_used"))
  expect_true(all(csv$n_used == res$n_used))
})

test_that("the weighted draws are distinct and capped by the requested n and the positive weights", {
  skip_if_not_installed("sensitivity")
  skip_if_not_installed("arrow")
  set.seed(4)
  n <- 400L
  smp <- data.frame(sim = seq_len(n), iter = 1L, seed_sim = seq_len(n), seed_iter = 1L,
                    a = stats::runif(n), b = stats::runif(n))
  smp$likelihood <- -40 * (smp$a - 0.5)^2 + stats::rnorm(n, sd = 0.1)
  smp$is_finite <- TRUE; smp$is_valid <- TRUE
  smp$weight_all <- rep(1 / n, n)            # uniform: Kish ESS = n, a few ulp below
  f <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(smp, f)
  # the requested n binds
  expect_identical(calc_model_parameter_sensitivity(f, n_samples = 150, verbose = FALSE)$n_used, 150L)
  # ESS = n binds above the requested n: every draw once, not n - 1
  expect_identical(calc_model_parameter_sensitivity(f, n_samples = 1000, verbose = FALSE)$n_used, n)
  # 60 members of equal weight: each drawn exactly once
  smp$is_best_subset <- seq_len(n) <= 60L
  smp$weight_best <- ifelse(smp$is_best_subset, 1 / 60, 0)
  arrow::write_parquet(smp, f)
  expect_identical(calc_model_parameter_sensitivity(f, n_samples = 1000, verbose = FALSE)$n_used, 60L)
})
