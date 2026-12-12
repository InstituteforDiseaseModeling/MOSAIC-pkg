# run.log over the post-calibration phase (shelf review 2026-12, DOC-3, DOC-4):
# the warnings raised there reach run.log as [WARN] lines and still reach the
# console, a figure the render could not draw is named there, and the logged
# runtime covers the whole run, as summary.json's wall time does.

test_that("the post-calibration warning handler copies each warning into run.log once, without muffling it", {
  log_file <- withr::local_tempfile(fileext = ".log")
  file.create(log_file)
  withr::local_options(MOSAIC.log_file = log_file)
  f <- function() warning("first problem\n  on two lines")
  w <- testthat::capture_warnings(withCallingHandlers({
    f()
    f()
    warning("raised in the body")
  }, warning = MOSAIC:::.mosaic_warning_logger()))
  # Every warning goes on to the next handler: none is muffled.
  expect_identical(w, c("first problem\n  on two lines", "first problem\n  on two lines",
                        "raised in the body"))
  lines <- readLines(log_file)
  expect_length(lines, 2L)
  ts <- "^\\[[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9:]{8}[+-][0-9]{4}\\] "
  expect_match(lines[1], paste0(ts, "\\[WARN\\] first problem on two lines \\(in f\\(\\)\\)$"))
  expect_match(lines[2], paste0(ts, "\\[WARN\\] raised in the body$"))

  # No log file configured: nothing is written and the warning still propagates.
  withr::local_options(MOSAIC.log_file = NULL)
  expect_warning(withCallingHandlers(f(), warning = MOSAIC:::.mosaic_warning_logger()),
                 "first problem")
  expect_length(readLines(log_file), 2L)
})

test_that("post-calibration warnings and figure failures reach run.log, and the runtime covers the whole run", {
  skip_if_not_installed("arrow")
  local_test_root()
  d <- withr::local_tempdir()
  real_q <- MOSAIC:::calc_model_posterior_quantiles
  testthat::local_mocked_bindings(
    calc_model_posterior_quantiles = function(...) {
      warning("injected post-calibration warning")
      real_q(...)
    },
    # The render's own failure: raised as a warning and returned in "failures".
    # The pause makes the post-calibration time large enough that a runtime
    # taken before it differs from the wall time at the logged precision.
    .mosaic_render_figures = function(...) {
      Sys.sleep(1.5)
      .mosaic_render_failure("PPC plot failed: ppc broke")
      structure(c(ppc = TRUE),
                failures = data.frame(group = "ppc", message = "PPC plot failed: ppc broke",
                                      stringsAsFactors = FALSE))
    },
    .package = "MOSAIC"
  )
  out <- .stub_run_mosaic(d, mode = "fixed", plots = TRUE)
  res <- attr(out, "result")
  log <- readLines(file.path(d, "run.log"))

  expect_true(any(grepl("[WARN] injected post-calibration warning (in calc_model_posterior_quantiles())",
                        log, fixed = TRUE)))
  expect_true(any(grepl("[WARN] PPC plot failed: ppc broke", log, fixed = TRUE)))
  expect_true(any(grepl("[WARN] Figures: 1 could not be drawn, in group ppc", log, fixed = TRUE)))

  # One runtime: run.log's "Calibration complete", the [RUN_SUMMARY] line, the
  # returned runtime_min and summary.json's wall_time_seconds (rounded to 0.1 s).
  s <- jsonlite::read_json(file.path(d, "3_results", "summary.json"))
  rt <- res$summary$runtime_min
  expect_lt(abs(rt * 60 - s$wall_time_seconds), 0.051)
  expect_true(any(grepl(sprintf("Calibration complete: .* %.2f min$", rt), log)))
  expect_true(any(grepl(sprintf("[RUN_SUMMARY] .*runtime_min=%.2f ", rt), log)))
  # The runtime is taken after the figures, so the completion line follows them.
  expect_gt(grep("Calibration complete", log)[1], grep("Figures: 1 could not be drawn", log)[1])
})
