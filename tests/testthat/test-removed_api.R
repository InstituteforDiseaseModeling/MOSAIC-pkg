# =============================================================================
# test-removed_api.R
#
# Removed and renamed API surface must fail LOUDLY, never silently.
#
# NAMESPACE is exportPattern("^[[:alpha:]]+"), so every one of these was public
# API. They are deleted rather than deprecated -- the user base is this team and
# each had zero callers outside the package -- but deletion is only safe if the
# old call shape errors. An argument that is accepted and ignored is the exact
# failure mode of CLAUDE.md lesson #13, where a back-compat shim silently
# reverted user settings to defaults for fifteen minor versions because nothing
# validated unknown keys.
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

test_that("LASER-named functions error with a pointer to the new name", {
  # Renamed, not aliased: an alias that silently forwards is how a dead name
  # survives for years. These must say the new name out loud.
  expect_error(run_LASER(config = list()), "run_simulation")
  expect_error(run_laser(config = list()), "run_simulation")
  expect_error(make_LASER_config(), "make_simulation_config")
  expect_error(get_default_LASER_config(), "get_default_config")
  # ... and say WHY, so the reader is not left guessing whether behaviour moved.
  expect_error(run_LASER(config = list()), "renamed")
})

test_that("every renamed stub points at a function that actually exists", {
  # The failure this catches: renaming the stub's target later and leaving the
  # error message pointing at a name the package no longer has.
  for (new in unname(MOSAIC:::.MOSAIC_RENAMED_FUNS)) {
    expect_true(is.function(get(new, envir = asNamespace("MOSAIC"))),
                info = new)
  }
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
