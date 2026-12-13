# =============================================================================
# test-removed_api.R
#
# Removed and renamed API surface must fail LOUDLY, never silently.
#
# NAMESPACE is exportPattern("^[[:alpha:]]+"), so every one of these was public
# API. They are deleted rather than deprecated -- the user base is this team and
# each had zero callers outside the package -- but deletion is only safe if the
# old call shape errors. A deleted function does ("could not find function"); an
# argument that is accepted and ignored does not, which is the exact failure
# mode of CLAUDE.md lesson #13, where a back-compat shim silently reverted user
# settings to defaults for fifteen minor versions because nothing validated
# unknown keys.
#
# These tests are the "unknown key validator" that was missing then.
# =============================================================================

test_that("the Dask/Coiled helpers are gone entirely", {
  # v0.67.0 replaced them with stop() stubs "for one minor version after the
  # engine cutover". The cutover was v0.68.0, so v0.70.0 is when that expires
  # and the names go for real -- otherwise the stubs outlive their own charter
  # and become permanent furniture.
  expect_false(exists("check_coiled_workspace", where = asNamespace("MOSAIC"),
                      inherits = FALSE))
  expect_false(exists("mosaic_dask_presets", where = asNamespace("MOSAIC"),
                      inherits = FALSE))
})

test_that("functions removed outright are gone from the namespace", {
  # Deleted after MOSAIC 1.10.0 with no caller left in the package or any
  # sibling repository: the 1.4.0 deprecations, unused utilities, plot_shedding_rate()
  # (it always errored), the four stubs that only said "renamed", and the two
  # oracle-dump converters, whose only input came from development scripts that
  # were not kept (the frozen replay fixtures are documented in
  # fixtures/ORACLE.md). A name here coming back means a merge resurrected a
  # deleted file.
  gone <- c(
    "calc_model_convergence_status", "plot_model_convergence_status",
    "calc_bookend_batch_size", "calculate_kl_divergence", "plot_model_parameters",
    "load_or_install_packages", "batch_clean_json",
    "detect_sampled_parameters_from_configs", "store_sampling_metadata",
    "extract_sampling_metadata", "pgompertz", "make_lagged_data",
    "generate_country_grid_dist", "read_hdf5_to_list", "read_yaml_to_list",
    "inv_logit", "get_greek_unicode", "plot_effective_range",
    "get_effective_aic_range", "plot_shedding_rate",
    "run_LASER", "run_laser", "make_LASER_config", "get_default_LASER_config",
    "sim_convert_oracle_dump", "sim_convert_tier_a_dump",
    # their internal helpers
    ".mosaic_convergence_status_table", ".mosaic_status_table_finish",
    ".mosaic_status_table_v2", ".mosaic_format_status_value",
    ".mosaic_ess_growth_fit", ".mosaic_renamed_stop", ".MOSAIC_RENAMED_FUNS")
  ns <- asNamespace("MOSAIC")
  present <- gone[vapply(gone, exists, logical(1), envir = ns, inherits = FALSE)]
  expect_identical(present, character(0))
})

test_that("lock_python_env() errors and says what to call instead", {
  expect_error(lock_python_env(), "has been removed")
  expect_error(lock_python_env(), "attach_mosaic_env\\(\\)")
  expect_error(lock_python_env(), "check_dependencies\\(\\)")
  expect_true(is.function(attach_mosaic_env))
  expect_true(is.function(check_dependencies))
})

test_that("make_mosaic_cluster() is NOT removed", {
  # It builds the local PSOCK cluster the surviving backend runs on, and
  # run_MOSAIC() calls it directly. Deleting it alongside the Dask helpers --
  # which an early draft of the migration plan proposed, on the strength of its
  # Dask-era documentation -- would have broken every local run.
  expect_true(is.function(make_mosaic_cluster))
  expect_true("n_cores" %in% names(formals(make_mosaic_cluster)))
})

test_that("run_MOSAIC() rejects dask_spec instead of ignoring it", {
  # The arguments are checked before the config is read, so a stub config
  # raises no config warning on the way to the error.
  expect_no_warning(expect_error(
    run_MOSAIC(config = list(location_name = "ETH"), priors = list(a = 1),
               dir_output = tempfile(), dask_spec = list(type = "coiled")),
    "dask_spec` has been removed"
  ))
  # ... and before the config's own checks
  expect_error(
    run_MOSAIC(config = list(a = 1), priors = list(a = 1),
               dir_output = tempfile(), dask_spec = list(type = "coiled")),
    "dask_spec` has been removed"
  )
})

test_that("run_MOSAIC() rejects unknown arguments", {
  # Absent this check, a typo'd or stale argument vanishes into `...` and the
  # run silently proceeds on defaults.
  expect_no_warning(expect_error(
    run_MOSAIC(config = list(location_name = "ETH"), priors = list(a = 1),
               dir_output = tempfile(), n_wrokers = 4L),
    "unknown argument"
  ))
})

test_that("the removed-argument registry covers every deleted argument", {
  expect_setequal(
    names(MOSAIC:::.MOSAIC_REMOVED_ARGS),
    c("dask_spec", "py_module", "visualize", "pdf", "outdir")
  )
  # Every entry must carry an actionable message, not a bare "removed".
  for (nm in names(MOSAIC:::.MOSAIC_REMOVED_ARGS)) {
    expect_gt(nchar(MOSAIC:::.MOSAIC_REMOVED_ARGS[[nm]]), 40L)
  }
})

test_that(".mosaic_reject_removed_args passes clean when nothing was supplied", {
  expect_true(MOSAIC:::.mosaic_reject_removed_args(list(), "fn"))
})

test_that(".mosaic_reject_removed_args refuses unnamed pass-through", {
  expect_error(MOSAIC:::.mosaic_reject_removed_args(list(1), "fn"), "unnamed")
})
