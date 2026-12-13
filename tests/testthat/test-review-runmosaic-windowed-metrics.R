# =============================================================================
# test-review-runmosaic-windowed-metrics.R
#
# model_fit_windows.csv was computed on location-interleaved flattened vectors
# indexed against an n_time date vector: multi-location runs got NA dates and
# "last_<w>obs" windows spanning ~w/n_loc days. Windows are now over time.
# =============================================================================

.wm_series <- function(n_loc, n_t, seed = 1) {
  set.seed(seed)
  obs <- matrix(stats::rpois(n_loc * n_t, 50), n_loc, n_t)
  est <- obs * stats::runif(n_loc * n_t, 0.8, 1.2)
  list(obs = obs, est = est,
       dates = seq.Date(as.Date("2023-01-01"), by = "day", length.out = n_t))
}

test_that("multi-location windows are dated and span w time steps", {
  s <- .wm_series(3L, 400L)
  wm <- MOSAIC:::.mosaic_compute_windowed_metrics(s$obs, s$est, s$obs, s$est, s$dates,
                                                  windows = c(365, 30))
  expect_identical(wm$window, c("full", "last_365obs", "last_30obs"))
  expect_false(anyNA(wm$date_start)); expect_false(anyNA(wm$date_end))
  expect_identical(wm$date_end, rep("2024-02-04", 3))
  expect_identical(wm$date_start[3], as.character(s$dates[371]))
  expect_identical(wm$n_obs, c(1200L, 1095L, 90L))
  # The 30-step window pools all three locations over the last 30 days.
  sel <- 371:400
  expect_equal(wm$r2_cases[3],
               round(calc_model_R2(as.numeric(s$obs[, sel]), as.numeric(s$est[, sel])), 4))
})

test_that("a single location matches the last-w-observation definition", {
  s <- .wm_series(1L, 200L, seed = 2)
  obs <- s$obs; obs[1, c(190, 195)] <- NA
  wm <- MOSAIC:::.mosaic_compute_windowed_metrics(as.numeric(obs), as.numeric(s$est),
                                                  as.numeric(obs), as.numeric(s$est),
                                                  s$dates, windows = 30)
  idx <- utils::tail(which(is.finite(obs[1, ])), 30)
  expect_identical(wm$n_obs[2], 30L)
  expect_identical(wm$date_start[2], as.character(s$dates[min(idx)]))
  expect_equal(wm$r2_cases[2], round(calc_model_R2(obs[1, idx], s$est[1, idx]), 4))
})

test_that("cells whose estimate is masked are not counted as scored", {
  s <- .wm_series(2L, 100L, seed = 3)
  est <- s$est; est[, 1:10] <- NA   # scoring-masked head
  wm <- MOSAIC:::.mosaic_compute_windowed_metrics(s$obs, est, s$obs, est, s$dates,
                                                  windows = integer(0))
  expect_identical(wm$n_obs, 180L)
  expect_identical(wm$date_start, as.character(s$dates[11]))
})

# model_fit_windows.png: the R2 and bias labels sat on each other where a bar
# top and a bias point met, and a window whose R2 is undefined (no observed
# deaths in the last 60 days) was a blank gap with a "Removed rows" warning
# (shelf review 2026-12, DOC-8).
test_that("the windowed fit panel puts R2 on the axis and explains undefined windows", {
  skip_if_not_installed("ggplot2")
  local_null_device()
  wm <- data.frame(window = c("full", "last_365obs", "last_60obs"), n_obs = c(600L, 365L, 60L),
                   r2_deaths = c(0.84, 0.05, NA), bias_deaths = c(0.97, 0.82, NA))
  wm$window_label <- factor(c("Full\n(n=600)", "365d\n(n=365)", "60d\n(n=60)"),
                            levels = c("Full\n(n=600)", "365d\n(n=365)", "60d\n(n=60)"))
  p <- MOSAIC:::.mosaic_windowed_metrics_panel(wm, "r2_deaths", "bias_deaths", "red", "Deaths")
  expect_no_warning(b <- ggplot2::ggplot_build(p))
  expect_identical(as.vector(b$layout$panel_params[[1]]$x$get_labels()),
                   c("Full\n(n=600)\nR² 0.840", "365d\n(n=365)\nR² 0.050",
                     "60d\n(n=60)\nR² n/a"))
  # The only text in the panel is the bias labels, one per defined window.
  txt <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomText"), logical(1)))
  expect_length(txt, 1L)
  expect_identical(b$data[[txt]]$label, c("0.97", "0.82"))
  expect_match(p$labels$caption, "^n/a: not defined")

  wm$r2_deaths[3] <- 0.1; wm$bias_deaths[3] <- 1.1
  p <- MOSAIC:::.mosaic_windowed_metrics_panel(wm, "r2_deaths", "bias_deaths", "red", "Deaths")
  expect_null(p$labels$caption)
})
