---
name: sim-expected-mode-review-v180
description: v1.8.0 run_simulation(rng="expected") review — integer-site inventory, ulp-negative pro-rata trap, vacuous coverage test, mean-field atto-fox 69x on config_default
metadata:
  type: project
---

Reviewed 2026-11-28 (feature/sim-expected-mode, worktree MOSAIC-pkg-expected). Author edited the tree MID-REVIEW — capture md5s of R/sim_*.R before/after checks and re-run measurements on the final tree.

- Integer sites on the rng path (the complete sibling set any continuous mode must skip): births as.integer, reported_cases round(drawn/chi), doses2/immunized2, doses1 + clamp + pro-rata split, local S round in BOTH h2h and env FOI, t0 sigma split. Initial conditions still `integral = TRUE` in sim_params.
- Continuous-mode float trap: `doses1 * pop/available` with doses1==available lands 1 ulp above pop; at phi_1=1 the strict negativity check aborts (18/30 runs), and with check_invariants=FALSE negative I^alpha_1 => NaN everywhere. Safe form `pop * (doses1/available)`. All other subtractions are x - fl(x*p), p<=1 => monotone-safe.
- Test smell: `attr(out,"sim_coverage")` column is `n_calls`; `cov$calls` is NULL and `all(NULL>0)` is TRUE (vacuous). Rounding-skip mutants (births, h2h/env local, doses2) survived the expected-mode test file.
- Mean-field vs stochastic: config_default expected 125k vs 1.8k stochastic mean (SSD 1156x: infectious dips to 0.21 then regrows); bias always upward (Jensen on alpha_1, concave dose-response, no extinction).
- No rng-mode golden output exists in tests/ (only replay fixtures); bit-identity check recipe: git archive base into scratch, load_all both, identical() on config_simulation_epidemic + config_default x 2 seeds.

**How to apply:** reuse the site inventory and the ulp/monotonicity argument for any future deterministic/continuous engine variant; always check coverage-attr column names in tests. See [[reviewer-checklist]].
