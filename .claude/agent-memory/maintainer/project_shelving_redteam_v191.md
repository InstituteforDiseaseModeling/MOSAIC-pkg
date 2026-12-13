---
name: shelving-redteam-v191
description: 2026-12-11 shelving red team at v1.9.1 (b0d3fa5e7) - check baseline (1 NOTE, PDF manual fixed), test traps (closure-env PSOCK timing, macOS worker leak, waldo tracer, data-dependent skips), and which MAINT items were still open at 2.0.0
metadata:
  type: project
---

Review-only package-health pass before MOSAIC was shelved. Its fixes went into 2.0.0
(the fix/shelf-* and fix/shelf2-* branches; the first round was labelled 1.10.0 on the
integration branch, which was never released).

**Check baseline at v1.9.1** (git-archive export; `R CMD check --no-manual --ignore-vignettes
--no-tests`, 2:44): 0E/0W/1N. NOTE = `:::` own namespace, 15 names (4 needless top-level ones in
compile_suitability_data.R; 11 deliberate worker-closure ones). Rd2pdf exits 0 (406 pp): the v0.103.0
LaTeX failure in [[rcmdcheck-baseline-v048]] is fixed. Undeclared test deps only show with
`_R_CHECK_PACKAGES_USED_IN_TESTS_USE_SUBDIRS_=true` (found rprojroot). In-tree `R CMD build` and
`devtools::install()` fail on the owner's laptop (its gitignored `claude/` is 33 GB with dangling
symlinks, and build copies the tree before applying .Rbuildignore), so build from `git archive`.

**Test traps** (extend [[test-suite-isolation-traps]]):
- A closure defined in `test_that()` under test_local/check chains to the MOSAIC namespace, so shipping
  it to a fresh PSOCK worker loads MOSAIC + ~55 Imports first (3.9 s local, ~20 s on a 3-core macOS
  runner; 0.15 s detached). An `expect_lt(elapsed, ...)` around a cluster call needs
  `environment(f) <- globalenv()` or a bound far above that cost. Reproduce only with
  `test_file(package = "MOSAIC", load_package = "installed")`; a bare test_file() has a globalenv
  parent and hides it.
- `.mosaic_stop_cluster()` SIGKILLs only via /proc (Linux), so on macOS a stalled worker survives
  teardown and holds the caller's stdout pipe (the Bash call hangs). Kill only PIDs you started.
- Tolerance-vacuity audit: trace `waldo:::num_equal`, not `testthat::expect_equal`. 2026-12-11: 47 files,
  295 non-identical comparisons, 0 absolute-regime hits.
- Data-dependent skips (`skip_if(<property of config_default>)`) fire forever after a rebuild and leave
  the guard untested; mask the fixture instead of skipping.

**Still open at 2.0.0** (checked 2026-12-12 on integrate/shelf-review 5a3dc0ff4):
- MAINT-3: the in-tree build failure above (a laptop workaround, not a repo fix).
- MAINT-6: `data-raw/make_priors_default.R:106` still writes a home-directory path into a description
  string; the two sites the review named are fixed.
- MAINT-9: `nb_k_cases = Inf, nb_k_deaths = Inf` in test-calc_model_likelihood*.R silences the Poisson
  warning with identical numbers.
- MAINT-11: the custom-locations branch (now tag `archive/feat-custom-locations`) has no decision record.
- GitHub issues the review would close, all still open on 2026-12-12: #113 #110 #107 #103 #98 #71 #60
  #43 #40 #38 #36 #33 #32 #24, and #81, #15 and #124, which 2.0.0 commits address. #49 is open only in
  MOSAIC-docs.

Landed: MAINT-1 (VM details out of the public repo), MAINT-2 (the cluster timing test now allows 60 s),
MAINT-4 (fixture masked instead of skipped), MAINT-5 and MAINT-13 (the unused exports, the 1.4.0
deprecations and the `remotes` import, all removed in 2.0.0).

**Why:** the package is shelved; a cold pickup should start here instead of re-auditing.
**How to apply:** grep each cited symbol or line; if it is still present the item is open.
