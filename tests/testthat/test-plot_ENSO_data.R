# plot_ENSO_data(): the figure of the compiled ENSO and IOD series.

test_that("plot_ENSO_data draws the present-day line on the date axis without a warning", {
  data_dir <- withr::local_tempdir()
  fig_dir <- withr::local_tempdir()
  dates <- seq(as.Date("2024-01-01"), by = "week", length.out = 60)
  vars <- c("IOD", "ENSO3", "ENSO34", "ENSO4")
  enso <- data.frame(date_start = rep(dates, length(vars)),
                     variable = rep(vars, each = length(dates)),
                     value = sin(seq_len(length(dates) * length(vars)) / 7))
  utils::write.csv(enso, file.path(data_dir, "enso_weekly.csv"), row.names = FALSE)
  # plot_ENSO_data() prints the figure: draw it on a null device, not Rplots.pdf
  grDevices::pdf(NULL)
  dev <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(dev), add = TRUE)
  expect_no_warning(suppressMessages(
    plot_ENSO_data(list(DATA_ENSO = data_dir, DOCS_FIGURES = fig_dir), frequency = "weekly")))
  expect_true(file.exists(file.path(fig_dir, "climate_data_ENSO_weekly.png")))
})
