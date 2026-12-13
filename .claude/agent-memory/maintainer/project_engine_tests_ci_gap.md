---
name: engine-tests-ci-gap
description: HISTORICAL (Python-engine era) - engine-backed tests skipped in CI because CI never installed laser-cholera; the engine is pure R since v0.69.0. Live rule - a test that push/PR CI skips must not be the sole guard of a production-path fix
metadata:
  type: project
---

**HISTORICAL (before v0.69.0).** The R-CMD-check workflow never installed laser-cholera, so
`skip_if_no_python_likelihood()` skipped every engine-backed parity/regression test in CI (the v0.48.0
Dask score-window parity guard, the python-parity suite, the run_simulation smokes). They ran only on
the laptop and the VMs. Since v0.69.0 the engine is pure R, so engine tests need no Python; the skip
helper and the Dask parity test are gone.

**How to apply (still live):** flag any PR whose SOLE guard for a production-path fix is a test that
push/PR CI skips: one gated on `MOSAIC_RUN_SLOW_TESTS` or `MOSAIC_RUN_INTEGRATION` (set only by a
manual dispatch of R-CMD-check.yaml; there is no nightly run since 2.0.0) or on
`MOSAIC_RUN_KERAS_TESTS` (set in no workflow step). See [[test-suite-audit-traps]].
