# =============================================================================
# test-review-runmosaic-stale-artifacts.R
#
# A default (non-resume, clean_output = FALSE) re-run into an existing
# dir_output must not reuse the previous run's files:
#   * ensemble_optimized.rds was only written when absent, so run 1's posterior
#     survived run 2 and was what render_MOSAIC_figures()/MOSAIC-OCV read;
#   * sim_*.parquet shards from an interrupted run were pooled into run 2.
# =============================================================================

.stale_dirs <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  MOSAIC:::.mosaic_ensure_dir_tree(root, clean_output = FALSE)
}

test_that("post-calibration artifacts from an earlier run are removed before rebuild", {
  dirs <- .stale_dirs()
  files <- c(file.path(dirs$calibration, c("ensemble_candidate.rds", "ensemble_optimized.rds",
                                           "subset_opt.rds", "medoid_ensemble.rds",
                                           "trajectories_ensemble.rds", "pi_ij_ensemble.rds")),
             file.path(dirs$cal_best_model, "config_medoid.json"))
  keep <- file.path(dirs$calibration, c("samples.parquet", "deaths_integration.rds"))
  for (f in c(files, keep)) writeLines("old", f)
  removed <- MOSAIC:::.mosaic_clear_posterior_artifacts(dirs)
  expect_setequal(removed, files)
  expect_false(any(file.exists(files)))
  expect_true(all(file.exists(keep)))
})

test_that("per-location prediction CSVs and 3_results tables from an earlier run are removed", {
  dirs <- .stale_dirs()
  for (d in c(dirs$res_predictions, dirs$res_fig_diag, dirs$res_posterior))
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  # Run 1 had three locations; run 2 has two, so AGO's CSVs would otherwise be
  # pooled into run 2's predictions_*_all.csv by the combine glob.
  preds <- file.path(dirs$res_predictions,
                     c(sprintf("predictions_ensemble_%s.csv", c("MOZ", "AGO", "ETH")),
                       sprintf("predictions_medoid_%s.csv", c("MOZ", "AGO", "ETH")),
                       "predictions_ensemble_all.csv", "predictions_medoid_all.csv",
                       sprintf("trajectories_%s.csv", c("MOZ", "AGO", "ETH"))))
  tables <- c(file.path(dirs$res_fig_diag, c("model_fit_windows.csv",
                                             "optimization_diagnostics.csv",
                                             "parameter_sensitivity.csv")),
              file.path(dirs$res_posterior, c("cfr_posterior.csv",
                                              "reproductive_numbers.csv",
                                              "reproductive_numbers.rds")),
              file.path(dirs$results, "summary.json"))
  keep <- c(file.path(dirs$res_posterior, "parameter_estimates.csv"),
            file.path(dirs$res_predictions, "notes.csv"))
  for (f in c(preds, tables, keep)) writeLines("old", f)
  removed <- MOSAIC:::.mosaic_clear_posterior_artifacts(dirs)
  expect_setequal(removed, c(preds, tables))
  expect_true(all(file.exists(keep)))
  expect_length(list.files(dirs$res_predictions, pattern = "^(predictions|trajectories)_"), 0L)
})

test_that("an earlier run's summary.json does not set this run's central line", {
  # Release red team CM-01: the renderer reads summary.json's central_method
  # first, and run_MOSAIC() writes summary.json only after the in-run render, so
  # a re-run into a finished directory drew the earlier run's central line.
  dirs <- .stale_dirs()
  jsonlite::write_json(list(central_method_cases = "mean", central_method_deaths = "mean"),
                       file.path(dirs$results, "summary.json"), auto_unbox = TRUE)
  ctl <- MOSAIC:::.mosaic_validate_and_merge_control(list())
  jsonlite::write_json(list(control = MOSAIC:::.mosaic_control_for_json(ctl)),
                       file.path(dirs$inputs, "control.json"), auto_unbox = TRUE)
  run_cm <- function() MOSAIC:::.mosaic_run_central_method(
    dirs$inputs, results_dir = dirs$results, calibration_dir = dirs$calibration)
  expect_equal(run_cm(), c(cases = "mean", deaths = "mean"))       # the stale file wins
  MOSAIC:::.mosaic_clear_posterior_artifacts(dirs)
  expect_false(file.exists(file.path(dirs$results, "summary.json")))
  expect_equal(run_cm(), c(cases = "median", deaths = "mean"))     # this run's control
})

test_that("the in-run render draws the central method run_MOSAIC passes, whatever is on disk", {
  root <- withr::local_tempdir()
  dirs <- MOSAIC:::.mosaic_ensure_dir_tree(root, clean_output = FALSE)
  ens  <- MOSAIC:::.mosaic_stamp_artifact(structure(list(), class = "mosaic_ensemble"))
  saveRDS(ens, file.path(dirs$calibration, "ensemble_candidate.rds"))
  saveRDS(ens, file.path(dirs$calibration, "medoid_ensemble.rds"))
  jsonlite::write_json(list(central_method_cases = "mean", central_method_deaths = "mean"),
                       file.path(dirs$results, "summary.json"), auto_unbox = TRUE)
  seen <- list()
  testthat::local_mocked_bindings(
    plot_model_ensemble = function(...) {
      seen[[length(seen) + 1L]] <<- list(...)$central_method
      invisible(NULL)
    })
  MOSAIC:::.mosaic_render_figures(root, which = "predictions", verbose = FALSE,
                                  central_method = c(cases = "median", deaths = "mean"))
  expect_length(seen, 2L)
  for (cm in seen) expect_identical(cm, c(cases = "median", deaths = "mean"))
  # A post-hoc render (no method passed) reads the run directory.
  seen <- list()
  render_MOSAIC_figures(root, which = "predictions", verbose = FALSE)
  for (cm in seen) expect_identical(cm, c(cases = "mean", deaths = "mean"))
  # run_MOSAIC's in-run render passes its resolved method.
  src <- gsub("[[:space:]]", "", paste(deparse(MOSAIC::run_MOSAIC), collapse = ""))
  expect_true(grepl(".mosaic_render_figures(dir_output=dir_output,", src, fixed = TRUE))
  expect_true(grepl("central_method=central_method),error=function(e){log_warn(\"render_MOSAIC_figuresfailed", src,
                    fixed = TRUE))
})

test_that("run_MOSAIC's ensemble_optimized.rds fallback is not keyed on file.exists()", {
  body_txt <- paste(deparse(body(MOSAIC::run_MOSAIC)), collapse = "\n")
  expect_false(grepl("!file.exists(ensemble_opt_path)", body_txt, fixed = TRUE))
  expect_true(grepl(".mosaic_clear_posterior_artifacts(", body_txt, fixed = TRUE))
  expect_true(grepl(".mosaic_quarantine_stale_shards(", body_txt, fixed = TRUE))
})

test_that("a fresh run moves shards from an earlier run aside instead of pooling them", {
  dirs <- .stale_dirs()
  shards <- file.path(dirs$cal_samples, c("sim_0000001.parquet", "sim_0000002-0000100.parquet"))
  for (f in shards) writeLines("old", f)
  writeLines("other", file.path(dirs$cal_samples, "notes.txt"))
  msgs <- character()
  qdir <- MOSAIC:::.mosaic_quarantine_stale_shards(
    dirs, function(msg, ...) msgs <<- c(msgs, sprintf(msg, ...)))
  expect_length(list.files(dirs$cal_samples, pattern = "^sim_.*\\.parquet$"), 0L)
  expect_true(file.exists(file.path(dirs$cal_samples, "notes.txt")))
  expect_setequal(list.files(qdir), basename(shards))
  expect_identical(dirname(qdir), dirs$calibration)
  expect_length(msgs, 1L)
  expect_match(msgs, "moved 2 shard")
  # A second quarantine in the same second gets its own directory.
  writeLines("old", shards[1])
  qdir2 <- MOSAIC:::.mosaic_quarantine_stale_shards(dirs)
  expect_false(identical(qdir, qdir2))
  expect_identical(list.files(qdir2), basename(shards[1]))
})

test_that("an empty samples directory is left alone", {
  dirs <- .stale_dirs()
  expect_null(MOSAIC:::.mosaic_quarantine_stale_shards(dirs))
  expect_length(list.files(dirs$calibration, pattern = "^samples_stale_"), 0L)
})

test_that("an earlier run's samples.parquet is moved aside with its shards", {
  dirs <- .stale_dirs()
  writeLines("old", file.path(dirs$calibration, "samples.parquet"))
  writeLines("old", file.path(dirs$cal_samples, "sim_0000001.parquet"))
  msgs <- character()
  qdir <- MOSAIC:::.mosaic_quarantine_stale_shards(
    dirs, function(msg, ...) msgs <<- c(msgs, sprintf(msg, ...)))
  expect_false(file.exists(file.path(dirs$calibration, "samples.parquet")))
  expect_setequal(list.files(qdir), c("samples.parquet", "sim_0000001.parquet"))
  expect_match(msgs, "moved 1 shard\\(s\\) from 2_calibration/samples and 2_calibration/samples.parquet")
  # samples.parquet alone is moved as well
  writeLines("old", file.path(dirs$calibration, "samples.parquet"))
  qdir2 <- MOSAIC:::.mosaic_quarantine_stale_shards(dirs)
  expect_identical(list.files(qdir2), "samples.parquet")
})

test_that("a fresh run into a finished directory clears the earlier run before it samples", {
  # A fresh run (resume = FALSE, clean_output = FALSE) left the earlier run's
  # summary.json, samples.parquet and ensembles in place until its own sampling
  # ended. Killed in that window, the directory read as the earlier, finished
  # run, and resume = TRUE refused to replace the larger, earlier
  # samples.parquet with the new run's shards (2026-12 shelf review, SWE-4).
  skip_on_cran()
  skip_if_not_installed("arrow")
  local_test_root()
  d <- withr::local_tempdir()
  .stub_run_mosaic(d, mode = "fixed", n_sims = 80L)
  expect_true(file.exists(file.path(d, "3_results", "summary.json")))

  kill <- function(...) stop(structure(class = c("mosaic_test_kill", "condition"),
                                       list(message = "test kill", call = NULL)))
  killed <- tryCatch(
    testthat::with_mocked_bindings(
      .stub_run_mosaic(d, mode = "fixed", n_sims = 40L, clean_output = FALSE),
      .mosaic_save_checkpoint = kill, .package = "MOSAIC"),
    mosaic_test_kill = function(c) c)
  expect_s3_class(killed, "mosaic_test_kill")    # killed after sampling, before the combine
  for (f in c("3_results/summary.json", "3_results/calibration_diagnostics.json",
              "2_calibration/samples.parquet", "2_calibration/ensemble_candidate.rds"))
    expect_false(file.exists(file.path(d, f)), info = f)
  qdir <- list.files(file.path(d, "2_calibration"), pattern = "^samples_stale_", full.names = TRUE)
  expect_length(qdir, 1L)
  expect_true(file.exists(file.path(qdir, "samples.parquet")))

  # The new run resumes to its own 40 draws.
  .stub_run_mosaic(d, mode = "fixed", n_sims = 40L, resume = TRUE)
  expect_equal(arrow::open_dataset(file.path(d, "2_calibration", "samples.parquet"))$num_rows, 40)
  sm <- jsonlite::read_json(file.path(d, "3_results", "summary.json"))
  expect_true(isTRUE(sm$resumed))
})

test_that("a fresh run removes an interrupted run's resume checkpoint before it samples", {
  # A fresh run (resume = FALSE, clean_output = FALSE) into a directory left by
  # an interrupted auto-mode run kept that run's resume_checkpoint.rds and
  # run_state.json until it saved its own, after its first batch. Killed before
  # then, a resume restored the earlier run's batch count and convergence
  # history over the new run's draws: one check counted twice and every later
  # batch numbered one too high (2026-12 shelf review, follow-up 2).
  skip_on_cran()
  skip_if_not_installed("arrow")
  local_test_root()
  calib <- list(max_simulations_total = 180L)   # three batches of 60
  kill <- function(...) stop(structure(class = c("mosaic_test_kill", "condition"),
                                       list(message = "test kill", call = NULL)))
  d <- withr::local_tempdir()
  state_dir <- file.path(d, "2_calibration", "state")

  # An earlier run, killed once its second batch was checked and saved.
  save_checkpoint <- MOSAIC:::.mosaic_save_checkpoint
  n_saved <- 0L
  killed <- tryCatch(
    testthat::with_mocked_bindings(
      .stub_run_mosaic(d, mode = "auto", calib_extra = calib),
      .mosaic_save_checkpoint = function(state, checkpoint_file) {
        save_checkpoint(state, checkpoint_file)
        n_saved <<- n_saved + 1L
        if (n_saved == 2L) kill()
        invisible(checkpoint_file)
      }, .package = "MOSAIC"),
    mosaic_test_kill = function(c) c)
  expect_s3_class(killed, "mosaic_test_kill")
  expect_true(file.exists(file.path(state_dir, "resume_checkpoint.rds")))

  # A fresh run into the same directory, killed in its first batch, before it
  # saves any state of its own.
  killed <- tryCatch(
    testthat::with_mocked_bindings(
      .stub_run_mosaic(d, mode = "auto", calib_extra = calib, clean_output = FALSE),
      .mosaic_save_state = kill, .package = "MOSAIC"),
    mosaic_test_kill = function(c) c)
  expect_s3_class(killed, "mosaic_test_kill")
  expect_false(file.exists(file.path(state_dir, "resume_checkpoint.rds")))
  expect_false(file.exists(file.path(state_dir, "run_state.json")))

  # Resumed, it checks each of its own batches once, numbered from 1. It is
  # stopped again where sampling ends, when run_state.json holds the whole
  # sampling history.
  killed <- tryCatch(
    testthat::with_mocked_bindings(
      .stub_run_mosaic(d, mode = "auto", calib_extra = calib, resume = TRUE),
      .mosaic_write_sampling_marker = kill, .package = "MOSAIC"),
    mosaic_test_kill = function(c) c)
  expect_s3_class(killed, "mosaic_test_kill")
  hist <- jsonlite::read_json(file.path(state_dir, "run_state.json"))$convergence_history
  expect_identical(vapply(hist, function(e) as.integer(e$batch), 1L), 1:3)
  expect_identical(vapply(hist, function(e) as.numeric(e$n), 1), c(60, 120, 180))
})
