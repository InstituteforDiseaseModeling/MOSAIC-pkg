# plot_model_posteriors_detail(): which parameters get a detail figure, and what
# the prior-vs-posterior panel says about the KL.

test_that("the KL subtitle gives the divergence, or why there is none", {
  expect_identical(MOSAIC:::.mosaic_detail_kl_subtitle(0.12345, 250), "Kullback-Leibler divergence = 0.123")
  expect_identical(MOSAIC:::.mosaic_detail_kl_subtitle(0, 4.93), "Kullback-Leibler divergence = 0")
  expect_identical(MOSAIC:::.mosaic_detail_kl_subtitle(NA_real_, 4.93),
                   "Kullback-Leibler divergence unavailable: Kish ESS of the posterior weights 4.9 < 20")
  expect_identical(MOSAIC:::.mosaic_detail_kl_subtitle(NA_real_, 150), "Kullback-Leibler divergence unavailable")
  expect_identical(MOSAIC:::.mosaic_detail_kl_subtitle(NA_real_, NA_real_), "Kullback-Leibler divergence unavailable")
})

test_that("every sampled parameter gets a detail figure, also when its KL could not be computed", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  local_test_root()
  d <- withr::local_tempdir()
  .stub_run_mosaic(d, mode = "fixed")
  qf <- file.path(d, "2_calibration", "posterior", "posterior_quantiles.csv")
  sf <- file.path(d, "2_calibration", "samples.parquet")
  q <- utils::read.csv(qf, stringsAsFactors = FALSE)
  smp <- as.data.frame(arrow::read_parquet(sf))
  post <- q$parameter[q$type == "posterior"]
  sampled <- post[vapply(post, function(p) length(unique(smp[[p]][is.finite(smp[[p]])])) > 1L, logical(1))]
  fixed <- setdiff(post, sampled)
  expect_true(all(c("alpha_2", "kappa", "rho_deaths") %in% fixed))
  # A near-degenerate posterior, as in a run whose ensemble Kish ESS is below 20:
  # the members' weights decay geometrically, and calc_model_posterior_quantiles()
  # then writes KL = NA for every sampled parameter (0 for a fixed one).
  m <- which(as.logical(smp$is_best_subset))
  w <- 0.6^(seq_along(m) - 1)
  smp$weight_best[m] <- w / sum(w)
  arrow::write_parquet(smp, sf)
  q$kl[q$type == "posterior" & q$parameter %in% sampled] <- NA_real_
  utils::write.csv(q, qf, row.names = FALSE)
  # The global pages only; every figure is captured instead of written.
  saved <- character(0)
  testthat::local_mocked_bindings(ggsave = function(filename, plot, ...) {
    saved <<- c(saved, basename(filename))
    invisible(filename)
  }, .package = "ggplot2")
  ep <- MOSAIC::estimated_parameters
  glob <- ep[ep$scale == "global", c("parameter_name", "category")]
  want <- unique(glob$category[glob$parameter_name %in% sampled])
  run_detail <- function() suppressWarnings(plot_model_posteriors_detail(
    quantiles_file = qf, results_file = sf, priors_file = file.path(d, "1_inputs", "priors.json"),
    output_dir = withr::local_tempdir(.local_envir = parent.frame()), verbose = FALSE, locations = character(0)))
  run_detail()
  # one page per category of sampled global parameters; none for a category of
  # parameters the run did not sample (alpha_2 is the only global transmission one)
  expect_setequal(saved, paste0("posterior_distributions_detail_global_", want, ".pdf"))
  expect_false("posterior_distributions_detail_global_transmission.pdf" %in% saved)
  # each sampled global parameter's panel says why its KL is missing
  real <- MOSAIC:::.mosaic_detail_kl_subtitle
  calls <- list()
  testthat::local_mocked_bindings(.mosaic_detail_kl_subtitle = function(kl, ess) {
    calls[[length(calls) + 1L]] <<- c(kl = kl, ess = ess)
    real(kl, ess)
  })
  run_detail()
  kl_ess <- do.call(rbind, calls)
  # (decay_days_long is derived from short + spread: no prior of its own, no panel)
  pri <- names(jsonlite::read_json(file.path(d, "1_inputs", "priors.json"))$parameters_global)
  expect_identical(nrow(kl_ess), sum(glob$parameter_name %in% intersect(sampled, pri)))
  expect_true(all(is.na(kl_ess[, "kl"])))
  expect_true(all(kl_ess[, "ess"] < 20))
  expect_match(real(kl_ess[1, "kl"], kl_ess[1, "ess"]), "unavailable: Kish ESS of the posterior weights")
})

test_that("a detail column's x scale spans its values and the histogram bins tile it", {
  xs <- MOSAIC:::.mosaic_detail_x_scale
  # A parameter whose values are all negative (a_2_j of MOZ). Its largest value
  # is below 0.001, which used to mark it as tiny: the lower limit was then
  # clamped to 0, above the upper one, and every panel of the column was empty.
  s <- xs(c(-0.69, -0.5, -0.36))
  expect_equal(s$limits, c(-0.69 - 0.033, -0.36 + 0.033))
  expect_false(s$tiny)
  # Tiny non-negative values (E_initial): 30% padding, stopping at 0.
  s <- xs(c(1e-7, 3e-7, 5e-7, NA, Inf))
  expect_true(s$tiny)
  expect_equal(s$limits, c(0, 5e-7 + 1.2e-7))
  # Tiny values of either sign are not clamped.
  s <- xs(c(-5e-4, -1e-4))
  expect_true(s$tiny)
  expect_equal(s$limits, c(-5e-4 - 1.2e-4, -1e-4 + 1.2e-4))
  # One value, or none.
  expect_equal(xs(c(0.5, 0.5))$limits, c(0.45, 0.55))
  expect_equal(xs(0)$limits, c(0, 1))
  expect_equal(xs(-2)$limits, c(-2.2, -1.8))
  expect_null(xs(c(NA, NaN, -Inf)))
  expect_null(xs(numeric(0)))
  # 50 bins between the limits, none beyond them
  s <- xs(stats::rnorm(100))
  expect_length(s$breaks, 51L)
  expect_identical(range(s$breaks), s$limits)
  expect_true(all(diff(s$breaks) > 0))
})

test_that("a location's detail pages draw every panel without dropping rows", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  local_test_root()
  d <- withr::local_tempdir()
  .stub_run_mosaic(d, mode = "fixed")
  sf <- file.path(d, "2_calibration", "samples.parquet")
  smp <- as.data.frame(arrow::read_parquet(sf))
  loc_cols <- grep("_MOZ$", names(smp), value = TRUE)
  negative <- loc_cols[vapply(loc_cols, function(p) {
    v <- smp[[p]][is.finite(smp[[p]])]
    length(unique(v)) > 1L && all(v < 0)
  }, logical(1))]
  # the run samples at least one location parameter whose values are all negative
  expect_gt(length(negative), 0L)
  saved <- character(0)
  testthat::local_mocked_bindings(ggsave = function(filename, plot, ...) {
    saved <<- c(saved, basename(filename))
    invisible(filename)
  }, .package = "ggplot2")
  # The panels are drawn when the page is assembled, so a histogram bin past the
  # scale, or a quantile outside it, would warn here.
  expect_no_warning(plot_model_posteriors_detail(
    quantiles_file = file.path(d, "2_calibration", "posterior", "posterior_quantiles.csv"),
    results_file = sf, priors_file = file.path(d, "1_inputs", "priors.json"),
    posteriors_file = file.path(d, "2_calibration", "posterior", "posteriors.json"),
    output_dir = withr::local_tempdir(), verbose = FALSE, locations = "MOZ"))
  expect_true(length(saved) > 0L)
  expect_true(all(grepl("^posterior_distributions_detail_MOZ_", saved)))
})
