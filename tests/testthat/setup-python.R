# =============================================================================
# setup-python.R -- one-time, per-process test environment setup.
#
# testthat auto-sources every setup-*.R ONCE per worker process (serial run:
# once; parallel run: once per PSOCK worker) BEFORE any test file.
#
# It pins threads, which must happen before anything -- BLAS, Arrow, or a
# TensorFlow import from a suitability test -- can start a thread pool. This is
# the CLAUDE.md BLAS deadlock landmine: parallel test workers must not
# oversubscribe CPU. .mosaic_set_blas_threads() delegates to
# .mosaic_set_all_thread_env(1L), which sets all six CLAUDE.md thread vars plus
# ARROW_NUM_THREADS, all to "1". It starts no Python: the suite's one Python
# probe (tensorflow, for the suitability tests) is lazy, in helper-skips.R.
# =============================================================================

suppressWarnings(try(MOSAIC:::.mosaic_set_blas_threads(1L), silent = TRUE))
