# =============================================================================
# test-review-runmosaic-worker-errors.R
#
#   * An R-level error in a parallel calibration task came back as a
#     'snow-try-error' string and crashed the tally sum(unlist(...)); it is now
#     recorded as FALSE with a warning.
#   * A failed shard write in the per-sim worker now returns FALSE instead of
#     raising.
#   * The gather idle timeout scales with the engine runs per task.
#   * The worker installer no longer serialises the run_MOSAIC frame.
#   * A written row whose likelihood is not finite is counted on the task's
#     result, so the batch log line no longer calls it successful.
# =============================================================================

.skip_if_no_psock_we <- function() {
  skip_if_testthat_parallel()
  ok <- tryCatch({
    cl <- parallel::makeCluster(1L, type = "PSOCK"); parallel::stopCluster(cl); TRUE
  }, error = function(e) FALSE)
  if (!isTRUE(ok)) testthat::skip("PSOCK cluster unavailable in this environment")
}

test_that("an R-level error in a parallel task is counted as a failed sim", {
  .skip_if_no_psock_we()
  cl <- parallel::makeCluster(2L, type = "PSOCK")
  .wpids <- cluster_worker_pids(cl)
  on.exit(stop_cluster_hard(cl, .wpids), add = TRUE)
  parallel::clusterCall(cl, function() {
    assign(".run_sim_worker", function(sim_id) if (sim_id == 2L) stop("disk full") else TRUE,
           envir = .GlobalEnv)
    NULL
  })
  expect_warning(
    out <- MOSAIC:::.mosaic_run_batch(1:3, function(sim_id) .run_sim_worker(sim_id),
                                      cl = cl, show_progress = FALSE),
    "disk full")
  expect_identical(unlist(out), c(TRUE, FALSE, TRUE))
  expect_identical(sum(unlist(out)), 2L)
  expect_identical(MOSAIC:::.mosaic_batch_first_failure(out), "disk full")
})

test_that("the first failure a task signals reaches the batch result on both paths (SWE-3)", {
  # A PSOCK worker's warnings are discarded, so when every simulation failed
  # the run could not say why (2026-12 shelf review, SWE-3).
  # Simulation 4 also wrote a row with a non-finite likelihood, counted on its
  # result (round 2): the count must survive the PSOCK gather too.
  fail <- function(sim_id) {
    if (sim_id >= 2L)
      warning(structure(class = c("mosaic_sim_failure", "warning", "condition"),
                        list(message = sprintf("engine failed for %d", sim_id), call = NULL)))
    if (sim_id == 4L) structure(TRUE, mosaic_nonfinite = 1L) else TRUE
  }
  msgs <- character()
  seq_out <- withCallingHandlers(
    MOSAIC:::.mosaic_run_batch(1:4, fail, cl = NULL, show_progress = FALSE),
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  expect_identical(msgs, sprintf("engine failed for %d", 2:4))   # still warned, not muffled
  expect_identical(unlist(seq_out), rep(TRUE, 4L))
  expect_null(attr(seq_out[[1]], "mosaic_error"))
  expect_identical(attr(seq_out[[3]], "mosaic_error"), "engine failed for 3")
  expect_identical(MOSAIC:::.mosaic_batch_first_failure(seq_out), "engine failed for 2")
  expect_null(MOSAIC:::.mosaic_batch_first_failure(list(TRUE, FALSE)))
  expect_identical(MOSAIC:::.mosaic_batch_tally(seq_out, 4L)[c("finite", "nonfinite")],
                   list(finite = 3L, nonfinite = 1L))

  .skip_if_no_psock_we()
  cl <- parallel::makeCluster(2L, type = "PSOCK")
  .wpids <- cluster_worker_pids(cl)
  on.exit(stop_cluster_hard(cl, .wpids), add = TRUE)
  parallel::clusterCall(cl, function(f) {
    environment(f) <- globalenv()
    assign(".run_sim_worker", f, envir = .GlobalEnv)
    NULL
  }, fail)
  par_out <- MOSAIC:::.mosaic_run_batch(1:4, function(sim_id) .run_sim_worker(sim_id),
                                        cl = cl, show_progress = FALSE)
  expect_identical(unlist(par_out), rep(TRUE, 4L))
  expect_identical(MOSAIC:::.mosaic_batch_first_failure(par_out), "engine failed for 2")
  expect_identical(MOSAIC:::.mosaic_batch_tally(par_out, 4L)[c("finite", "nonfinite")],
                   list(finite = 3L, nonfinite = 1L))
})

test_that("the calibration idle timeout scales with the engine runs per task", {
  withr::local_options(MOSAIC.ensemble_worker_timeout_sec = NULL,
                       MOSAIC.calibration_sec_per_engine_run = NULL)
  expect_identical(MOSAIC:::.mosaic_calibration_idle_timeout(3L), 1800)
  expect_identical(MOSAIC:::.mosaic_calibration_idle_timeout(100L * 10L), 30000)
  withr::local_options(MOSAIC.calibration_sec_per_engine_run = 2)
  expect_identical(MOSAIC:::.mosaic_calibration_idle_timeout(100L * 10L), 2000)
  expect_identical(MOSAIC:::.mosaic_calibration_idle_timeout(NA), 1800)
})

test_that("a failed shard write makes the per-sim worker return FALSE, not error", {
  cfg <- MOSAIC::get_location_config(MOSAIC::config_default, iso = "MOZ")
  for (f in c("reported_cases_weight", "reported_deaths_weight")) cfg[[f]] <- NULL
  oc <- cfg$reported_cases; oc[!is.finite(oc)] <- 0
  od <- cfg$reported_deaths; od[!is.finite(od)] <- 0
  cfg$reported_cases <- oc; cfg$reported_deaths <- od
  ls <- list(weight_cases = 1, weight_deaths = 1, eps_rel_cases = 0.02, eps_rel_deaths = 0.25,
             .nb_k_cases_resolved = 0.5, .nb_k_deaths_resolved = 1, weights_location = 1,
             weight_peak_timing = 0, weight_peak_magnitude = 0, weight_cumulative_total = 0,
             weight_wis = 0, sigma_peak_time = 1, sigma_peak_log = 0.5)
  local_mocked_bindings(
    sample_parameters = function(...) cfg,
    run_simulation = function(config, seed = NULL, quiet = TRUE, ...)
      list(results = list(reported_cases = oc + 1, reported_deaths = od + 1)),
    .mosaic_write_parquet = function(...) stop("disk full"),
    .package = "MOSAIC")
  expect_warning(
    ok <- MOSAIC:::.mosaic_run_simulation_worker(
      sim_id = 1L, n_iterations = 1L, priors = NULL, config = cfg, PATHS = NULL,
      dir_cal_samples = withr::local_tempdir(), param_names_all = "gamma_1",
      param_lookup = MOSAIC:::.mosaic_build_param_lookup("gamma_1", cfg$location_name),
      sampling_args = list(), io = mosaic_control_defaults()$io,
      likelihood_settings = ls, write_shard = TRUE),
    "shard write failed for sim 1")
  expect_identical(ok, FALSE)
})

test_that("the per-sim worker marks a written row whose likelihood is not finite", {
  # The row of a simulation whose engine runs all failed is written with an NA
  # likelihood; the batch line counted it as successful (2026-12 shelf review,
  # round 2).
  skip_if_not_installed("arrow")
  cfg <- MOSAIC::get_location_config(MOSAIC::config_default, iso = "MOZ")
  for (f in c("reported_cases_weight", "reported_deaths_weight")) cfg[[f]] <- NULL
  oc <- cfg$reported_cases; oc[!is.finite(oc)] <- 0
  od <- cfg$reported_deaths; od[!is.finite(od)] <- 0
  cfg$reported_cases <- oc; cfg$reported_deaths <- od
  ls <- list(weight_cases = 1, weight_deaths = 1, eps_rel_cases = 0.02, eps_rel_deaths = 0.25,
             .nb_k_cases_resolved = 0.5, .nb_k_deaths_resolved = 1, weights_location = 1,
             weight_peak_timing = 0, weight_peak_magnitude = 0, weight_cumulative_total = 0,
             weight_wis = 0, sigma_peak_time = 1, sigma_peak_log = 0.5)
  d <- withr::local_tempdir()
  run_worker <- function(sim_id) MOSAIC:::.mosaic_run_simulation_worker(
    sim_id = sim_id, n_iterations = 1L, priors = NULL, config = cfg, PATHS = NULL,
    dir_cal_samples = d, param_names_all = "gamma_1",
    param_lookup = MOSAIC:::.mosaic_build_param_lookup("gamma_1", cfg$location_name),
    sampling_args = list(), io = mosaic_control_defaults()$io,
    likelihood_settings = ls, write_shard = TRUE)

  local_mocked_bindings(
    sample_parameters = function(...) cfg,
    run_simulation = function(...) stop("engine down"),
    .package = "MOSAIC")
  expect_warning(ok <- run_worker(1L), "model run failed: engine down", class = "mosaic_sim_failure")
  expect_identical(ok, structure(TRUE, mosaic_nonfinite = 1L))
  expect_true(is.na(arrow::read_parquet(file.path(d, "sim_0000001.parquet"))$likelihood))

  local_mocked_bindings(
    run_simulation = function(config, seed = NULL, quiet = TRUE, ...)
      list(results = list(reported_cases = oc + 1, reported_deaths = od + 1)),
    .package = "MOSAIC")
  expect_identical(run_worker(2L), TRUE)
})

test_that("the worker installer does not carry the calling frame", {
  big <- runif(2e6)   # would be serialised with a closure created in this frame
  f <- MOSAIC:::.mosaic_worker_installer()
  expect_identical(environment(f), globalenv())
  # The run frame held ~10 MB per worker at 40 locations; `big` is 16 MB.
  expect_lt(length(serialize(f, NULL)), 2e6)
  g <- function() NULL   # a closure made in this frame does carry it
  expect_gt(length(serialize(g, NULL)), 1.5e7)
})

test_that("the installed workers resolve the clusterExport'ed globals", {
  .skip_if_no_psock_we()
  cl <- parallel::makeCluster(1L, type = "PSOCK")
  .wpids <- cluster_worker_pids(cl)
  on.exit(stop_cluster_hard(cl, .wpids), add = TRUE)
  parallel::clusterCall(cl, MOSAIC:::.mosaic_worker_installer())
  got <- parallel::clusterCall(cl, function() {
    c(exists(".run_sim_worker", envir = .GlobalEnv),
      exists(".run_sim_worker_chunk", envir = .GlobalEnv),
      identical(parent.env(environment(.run_sim_worker)), globalenv()))
  })[[1]]
  expect_identical(got, c(TRUE, TRUE, TRUE))
})

test_that("a supplied cluster whose worker has died is used without that worker", {
  # A cluster passed as run_MOSAIC(cluster = ) outlives each run. When one of
  # its workers had died, the next run's setup exported its data to every
  # worker, the dead one included, and stopped ("error reading from
  # connection", or "ignoring SIGPIPE signal" once that worker had been written
  # to before) (2026-12 shelf review, follow-up 3).
  .skip_if_no_psock_we()
  skip_on_os("windows")   # tools::pskill(SIGKILL) semantics differ on Windows
  skip_if_not_installed("arrow")
  local_test_root()
  cl <- parallel::makeCluster(2L, type = "PSOCK")
  .wpids <- cluster_worker_pids(cl)
  on.exit(stop_cluster_hard(cl, .wpids), add = TRUE)
  tools::pskill(.wpids[2], tools::SIGKILL)
  expect_true(wait_for(function() !isTRUE(tools::pskill(.wpids[2], 0L))))

  # The run is stopped where it would send its first batch (the workers have
  # no stub engine): what matters is that its setup got there, and with which
  # workers.
  used <- NULL
  killed <- tryCatch(
    testthat::with_mocked_bindings(
      .stub_run_mosaic(withr::local_tempdir(), mode = "fixed", n_sims = 4L, cluster = cl),
      .mosaic_run_batch = function(..., cl) {
        used <<- cl
        stop(structure(class = c("mosaic_test_kill", "condition"),
                       list(message = "test kill", call = NULL)))
      }, .package = "MOSAIC"),
    mosaic_test_kill = function(c) c)
  expect_s3_class(killed, "mosaic_test_kill")
  expect_length(used, 1L)
  expect_identical(used[[1]]$con, cl[[1]]$con)   # the live worker
  # It holds this run's exports and worker functions.
  expect_true(parallel::clusterEvalQ(used, exists("config") && exists(".run_sim_worker"))[[1]])
  expect_length(cl, 2L)                            # the caller's cluster object is unchanged

  # With every worker dead, the run stops with an error that says so.
  tools::pskill(.wpids[1], tools::SIGKILL)
  expect_true(wait_for(function() !isTRUE(tools::pskill(.wpids[1], 0L))))
  expect_error(.stub_run_mosaic(withr::local_tempdir(), mode = "fixed", n_sims = 4L, cluster = cl),
               "All 2 worker\\(s\\) of the supplied cluster have died")
})
