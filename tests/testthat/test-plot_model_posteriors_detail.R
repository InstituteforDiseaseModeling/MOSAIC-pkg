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
