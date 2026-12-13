# Regenerate the calibration-report test fixtures.
#
# Usage, from the package root (needs pkgload, testthat, withr and arrow):
#
#   Rscript dev/fixtures/make_calibration_report_fixtures.R <output_dir>
#
# Writes three files into <output_dir>, the ones tests/testthat/fixtures holds
# for test-plot_model_calibration_report.R and test-calibration_report_contract.R.
# Review the diff, then copy them over the committed ones.
#
#   calibration_diagnostics_MOZ.json    the calibration_diagnostics.json of a
#       stubbed run_MOSAIC() (tests/testthat/helper-stub-run.R): fixed mode, 300
#       draws, surveillance tiers kept, on the frozen golden inputs
#       (.stub_golden_inputs(): config_default v7.1, priors_default v18.1).
#   calibration_diagnostics_multi.json  the same writer on calc_weight_health()
#       for 3,000 synthetic draws: 10 locations, adaptive, red, budget cap
#       reached, ESS growth stalled.
#   calibration_diagnostics_edge.json   9,200 synthetic draws: flat likelihood,
#       fixed budget, no deaths, two-point ESS paths.
#
# Each file records run.mosaic_version (DESCRIPTION) and run.glossary_version
# (inst/extdata/metric_glossary.yml) of the tree it runs in, so regenerate on a
# tree whose DESCRIPTION carries the release's version. Everything else is
# deterministic. calibration_diagnostics_edge_pre151.json is a file written by
# the 1.5.0 writer and is not regenerated.

main <- function(out) {
  if (!file.exists("DESCRIPTION") ||
      !identical(unname(read.dcf("DESCRIPTION", fields = "Package")[1, 1]), "MOSAIC"))
    stop("run this from the MOSAIC package root")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  out <- normalizePath(out, mustWork = TRUE)

  # The stub run and its inputs are the test helpers: load them with the package.
  suppressPackageStartupMessages(library(testthat))
  pkgload::load_all(".", helpers = TRUE, quiet = TRUE)
  local_test_root()

  # ---- MOZ: a real stubbed run ------------------------------------------------
  d <- tempfile("fixture_moz")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  .stub_run_mosaic(d, mode = "fixed", n_sims = 300L, keep_tier = TRUE,
                   inputs = .stub_golden_inputs())
  stopifnot(file.copy(file.path(d, "3_results", "calibration_diagnostics.json"),
                      file.path(out, "calibration_diagnostics_MOZ.json"), overwrite = TRUE))

  # ---- multi and edge: synthetic draws through the same writer ---------------
  pred_table <- function(locs, start, n_days, deaths = TRUE, seed = 1) {
    set.seed(seed)
    dates <- seq(as.Date(start), by = "day", length.out = n_days)
    do.call(rbind, lapply(locs, function(l) do.call(rbind, lapply(c("cases", if (deaths) "deaths"), function(m) {
      base <- if (m == "cases") 40 else 0.8
      mu <- base * (1 + 0.8 * sin(seq_along(dates) / 40 + nchar(l)))
      obs <- stats::rpois(n_days, mu)
      data.frame(location = l, date = dates, metric = m, observed = obs, predicted_central = mu * 1.05,
                 predicted_median = mu, ci_50_lower = stats::qpois(0.25, mu),
                 ci_50_upper = stats::qpois(0.75, mu), ci_95_lower = stats::qpois(0.025, mu),
                 ci_95_upper = stats::qpois(0.975, mu))
    }))))
  }
  quantiles <- function(pn, locs, fams, seed) {
    set.seed(seed)
    loc <- vapply(pn, function(p) { m <- locs[endsWith(p, paste0("_", locs))]; if (length(m)) m else "" }, "")
    f <- tempfile(fileext = ".csv")
    utils::write.csv(data.frame(parameter = pn, type = "posterior", location = loc,
                                prior_distribution = rep_len(fams, length(pn)),
                                kl = stats::rexp(length(pn), 4)), f, row.names = FALSE)
    f
  }
  write_variant <- function(id, wh, mode, locs, start, stop, pt, rp, q) {
    ctl <- MOSAIC:::.mosaic_validate_and_merge_control(mosaic_control_defaults(
      likelihood = list(burn_in_days = 21L), predictions = list(n_iter_ensemble = 10L)))
    # multi reached its budget: the cap is the draws it ran (the report shows N / N_cap)
    if (identical(id, "multi")) ctl$calibration$max_simulations_total <- 3000L
    # A time axis, so the scored window (run.score_start) ends the 21-day burn-in.
    n_t <- as.integer(as.Date(stop) - as.Date(start)) + 1L
    cfg <- list(location_name = locs, date_start = start, date_stop = stop,
                reported_cases = matrix(0, length(locs), n_t))
    cd <- MOSAIC:::.mosaic_calibration_diagnostics(wh, list(mode = mode, converged = FALSE), cfg, ctl,
                                                   wh$coarsened$n_obs, rp, q, prediction_table = pt,
                                                   is_diag_all = list(ess_is = 412.3))
    MOSAIC:::.mosaic_write_calibration_diagnostics(
      cd, file.path(out, sprintf("calibration_diagnostics_%s.json", id)))
  }

  # multi: 10 locations, a sharp likelihood on few draws (red), budget cap, stalled slope
  locs10 <- c("AGO", "BDI", "CMR", "COD", "ETH", "KEN", "MOZ", "MWI", "TZA", "ZMB")
  set.seed(11)
  pn <- c(paste0("beta_j0_tot_", locs10), paste0("tau_i_", locs10), "gamma_1", "rho", "sigma", "iota")
  n <- 3000
  P <- as.data.frame(matrix(stats::runif(n * length(pn)), n, dimnames = list(NULL, pn)))
  ll <- -2e4 * rowSums((as.matrix(P[, 1:5]) - 0.5)^2) - 1e5 * (P$gamma_1 - 0.3)^2
  wh_m <- calc_weight_health(ll, params = P, n_obs = 9120, sim = seq_len(n), slope = 0.45,
                             budget_exhausted = TRUE, n_attempted = n, n_locations = 10L)
  rp_m <- MOSAIC:::.mosaic_ess_replay(ll, seq_len(n), 10 / 9120)
  write_variant("multi", wh_m, "auto", locs10, "2024-01-01", "2024-06-30",
                pred_table(locs10, "2024-01-01", 182), rp_m,
                quantiles(pn, locs10, c("lognormal", "beta", "gamma", "truncnorm"), 12))

  # edge: flat likelihood, fixed budget, no deaths, two-point paths
  set.seed(21)
  pe <- c("beta_j0_tot_MOZ", "gamma_1", "rho")
  n <- 9200
  Pe <- as.data.frame(matrix(stats::runif(n * 3), n, dimnames = list(NULL, pe)))
  lle <- -1e-3 * Pe$rho
  wh_e <- calc_weight_health(lle, params = Pe, n_obs = 1500, sim = seq_len(n), fixed_mode = TRUE,
                             n_attempted = n, n_locations = 1L)
  rp_e <- MOSAIC:::.mosaic_ess_replay(lle, seq_len(n), 10 / 1500, n_points = 2L)
  write_variant("edge", wh_e, "fixed", "MOZ", "2024-01-01", "2024-06-30",
                pred_table("MOZ", "2024-01-01", 366, deaths = FALSE), rp_e,
                quantiles(pe, "MOZ", c("lognormal", "beta"), 22))

  files <- file.path(out, sprintf("calibration_diagnostics_%s.json", c("MOZ", "multi", "edge")))
  message(paste(sprintf("wrote %s (%d bytes)", files, file.size(files)), collapse = "\n"))
  invisible(files)
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L)
  stop("usage: Rscript dev/fixtures/make_calibration_report_fixtures.R <output_dir>")
main(args[[1]])
