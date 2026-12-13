# Parity tests for the Tier-2 performance refactor (weighted_quantiles_presorted,
# merge-0.5, sort-once-per-cell) and the R-7 presort-memory refactor.
#
# Provenance & what each test actually guards (review B2-9):
#  * Tests #2a and #1 are INDEPENDENT correctness oracles: they recompute the
#    presorted weighted quantiles from scratch via the naive per-N
#    weighted_quantiles() and assert agreement (tolerance = 0). They validate the
#    sort-once / presorted math WITHOUT any stored snapshot, so correctness does
#    not rest on the fixture.
#  * Tests #1+#2b and #2b compare optimize_ensemble_subset() / calc_model_ensemble()
#    against the golden fixture (fixtures/parity_tier2.rds). The fixture was captured
#    via devtools::load_all() of the package (by a one-off script that is not in
#    the repository), so it
#    reflects the code AT CAPTURE TIME and cannot independently prove a pre-refactor
#    snapshot. It is therefore a REGRESSION guard against drift from a
#    continuously-verified baseline, not proof of the original bit-identical claim.
#  * That baseline is kept verified: the optimized-ensemble MEAN fields were
#    surgically refreshed with all other fields asserted bit-identical in v0.36.2
#    (R-5, by a one-off script not in the repository) when optimize_ensemble_subset() began
#    renormalizing the mean over surviving sims (a ~1e-14 divide-by-sum(w) change on
#    this no-failed-sim fixture; the NA behavior is covered by
#    test-optimize_ensemble_subset.R), and the optimize path was re-confirmed
#    bit-identical at tolerance = 0 after the v0.36.9 (R-7) presort-memory refactor.
#  * Re-baselined in v0.71.1 for the weighted_quantiles() plotting-position fix
#    (by a one-off script not in the repository). That fix moved the interpolation
#    from each observation's upper weight-block edge to its midpoint, so every
#    quantile-derived reference field legitimately changed; the INPUTS (ens, lls,
#    seeds, ce_inputs) were asserted byte-identical and only the reference
#    outputs were rewritten. Three things make this a re-baseline rather than a
#    covered-up break: (i) the independent oracles #2a and #1 pass untouched at
#    tolerance = 0, so the presorted/naive equivalence this file exists to guard
#    is unaffected; (ii) calc_model_ensemble()'s weighted MEANS came back
#    bit-identical (max rel 4.4e-16) and the means for the two objectives whose
#    optimal subset did not change likewise (~6e-16) -- a quantile fix must not
#    touch a mean, and the re-baseline script aborted if one moved; (iii) every
#    changed cell moved UP and none moved down (cases_median 8 up / 0 down;
#    ci_bounds 47 up / 0 down), which is the only direction correcting a
#    downward bias can produce. The `mae` objective's optimal subset changed
#    (optimal_n 7 -> 12) because the objective surface is computed from the
#    corrected medians; that is a real behavioural change, recorded in NEWS.
#  * The optimize_ensemble_subset() references moved to
#    fixtures/parity_tier2_opt.rds when the optimizer's per-N weights were
#    switched from the range-scaled exp(-2*delta/range(delta)) to the production
#    weight_best scheme exp(-0.5*min(delta, 4)) (review finding
#    weighting-posterior-04). The INPUTS (ens, lls, seeds) are still read from
#    parity_tier2.rds; its stale `opt` element was dropped. Before the
#    new references were written, every objective's optimal_weights was checked
#    against a hand computation of the saturated weights (tolerance 1e-14).
#    optimal_n: mae 12 -> 12, r2_bias 12 -> 12, wis 4 -> 12.
#  * Re-baselined in 2.0.0 when a missing artifact_mask stopped meaning
#    laser-cholera output: .mosaic_mask_central_for_scoring() now falls back to
#    what calc_model_ensemble() records (cases warm-up 2, final deaths step
#    kept) instead of masking the final deaths step. The fixture ensemble has no
#    artifact_mask and real final-step deaths, so the deaths metrics now score
#    that step. Only evaluation_table's r2_deaths, bias_deaths, mae_deaths and
#    score, and optimal_score and diagnostics_score, were rewritten. Before
#    writing: passing the old fallback explicitly (artifact_mask =
#    list(cases_warmup = 2L, deaths_final = TRUE)) reproduced every field of the
#    old reference with identical(); the NULL-mask result was identical() to an
#    explicit deaths_final = FALSE; optimal_n (12 for all three objectives), the
#    seeds, the weights and every ensemble field this file checks were unchanged.
#    The inputs (parity_tier2.rds) are untouched.
#  * Cross-platform tolerance (v0.36.13): the #1+#2b and #2b fixture comparisons
#    use testthat::testthat_tolerance() (~1.5e-8), not tolerance = 0. The
#    fixture was baked on the author's local machine; a Linux x86_64 + OpenBLAS
#    CI runner (measured on the since-retired docker worker image) diverges by O(10^3) ULPs (~1e-13) — a length-N float-reduction noise floor
#    that depends on SIMD lane width and BLAS reduction order, not on code
#    correctness. The bit-identical guarantee is preserved by the INDEPENDENT
#    oracles (#2a and #1, which recompute the math from scratch with no fixture
#    and stay at tolerance = 0). Integer-typed fields (optimal_n, optimal_seeds)
#    also remain expect_identical.

test_that("#2a: weighted_quantiles_presorted == weighted_quantiles on sorted input", {
  set.seed(99)
  probs <- c(0, 0.025, 0.25, 0.5, 0.75, 0.975, 1)
  for (trial in seq_len(60)) {
    n <- sample(2:40, 1)
    x <- rnorm(n, 10, 5); w <- runif(n, 1e-6, 1)
    ord <- order(x)
    expect_equal(weighted_quantiles_presorted(x[ord], w[ord], probs),
                 weighted_quantiles(x, w, probs), tolerance = 0)
  }
  # edge cases
  expect_equal(weighted_quantiles_presorted(5, 1, c(0.25, 0.5)), c(5, 5))
  expect_true(all(is.na(weighted_quantiles_presorted(numeric(0), numeric(0), c(0.5)))))
  expect_equal(weighted_quantiles_presorted(c(3, 3, 3), c(.2, .3, .5), 0.5), 3)
})

test_that("#1: sort-once-per-cell reproduces naive per-N weighted medians (incl. NAs)", {
  # Directly compares the sort-once/mask/presorted transform against the naive
  # per-N weighted_quantiles (param-fastest values, `times` weights), including
  # scattered failed sims (NA) and several subset sizes.
  set.seed(11)
  max_n <- 8L; n_stoch <- 3L
  vals <- rnorm(max_n * n_stoch, 20, 6)
  vals[c(2L, 9L, 15L)] <- NA_real_                 # failed sims
  pid  <- rep(seq_len(max_n), times = n_stoch)     # param id, param-fastest
  fin  <- is.finite(vals); o <- order(vals[fin])
  xs <- vals[fin][o]; pids <- pid[fin][o]          # sort-once table
  probs <- c(0.025, 0.25, 0.5, 0.75, 0.975)
  for (n in 3:max_n) {
    w_n <- runif(n, 0.1, 1)
    # naive (fixed alignment): top-n param-fastest block + `times` weights
    vals_n  <- as.vector(matrix(vals, nrow = max_n)[1:n, ])
    naive   <- weighted_quantiles(vals_n, rep(w_n, times = n_stoch) / n_stoch, probs)
    # sort-once: mask to param<=n, weight each value by its param
    kc      <- pids <= n
    fast    <- weighted_quantiles_presorted(xs[kc], (w_n / n_stoch)[pids[kc]], probs)
    expect_equal(fast, naive, tolerance = 0, info = paste("n =", n))
  }
})

test_that("#1+#2b: optimize_ensemble_subset is bit-identical to the fixed reference", {
  fx  <- readRDS(test_path("fixtures", "parity_tier2.rds"))
  opt <- readRDS(test_path("fixtures", "parity_tier2_opt.rds"))
  for (o in c("mae", "r2_bias", "wis")) {
    new <- optimize_ensemble_subset(fx$ens, fx$lls, seeds = fx$seeds,
                                    min_n = 4L, objective = o, verbose = FALSE)
    ref <- opt[[o]]
    expect_identical(new$optimal_n, ref$optimal_n, info = o)
    expect_identical(new$optimal_seeds, ref$optimal_seeds, info = o)
    expect_equal(new$optimal_weights, ref$optimal_weights, tolerance = testthat::testthat_tolerance(), info = o)
    expect_equal(new$evaluation_table, ref$evaluation_table, tolerance = testthat::testthat_tolerance(), info = o)
    eo <- new$ensemble_optimized; er <- ref$ensemble_optimized
    expect_equal(eo$cases_median,  er$cases_median,  tolerance = testthat::testthat_tolerance(), info = o)
    expect_equal(eo$deaths_median, er$deaths_median, tolerance = testthat::testthat_tolerance(), info = o)
    expect_equal(eo$cases_mean,    er$cases_mean,    tolerance = testthat::testthat_tolerance(), info = o)
    expect_equal(eo$deaths_mean,   er$deaths_mean,   tolerance = testthat::testthat_tolerance(), info = o)
    expect_equal(eo$ci_bounds,     er$ci_bounds,     tolerance = testthat::testthat_tolerance(), info = o)
  }
})

test_that("#2b: calc_model_ensemble is bit-identical to the fixed reference", {
  fx <- readRDS(test_path("fixtures", "parity_tier2.rds"))
  ci <- fx$ce_inputs
  # The fixture's canned engine output used to be injected via
  # precomputed_results=; that argument went with the Dask backend (v0.67.0), so
  # it is now served through the mocked per-task worker. The aggregation math the
  # fixture pins is untouched, so the golden values still apply.
  local_mocked_ensemble_sims(ci$precomputed)
  new <- calc_model_ensemble(config = ci$config, configs = ci$configs,
            parameter_weights = ci$parameter_weights, n_simulations_per_config = ci$n_stoch,
            envelope_quantiles = ci$envelope,
            verbose = FALSE)
  expect_equal(new$cases_median,  fx$ce$cases_median,  tolerance = testthat::testthat_tolerance())
  expect_equal(new$deaths_median, fx$ce$deaths_median, tolerance = testthat::testthat_tolerance())
  expect_equal(new$cases_mean,    fx$ce$cases_mean,    tolerance = testthat::testthat_tolerance())
  expect_equal(new$deaths_mean,   fx$ce$deaths_mean,   tolerance = testthat::testthat_tolerance())
  expect_equal(new$ci_bounds,     fx$ce$ci_bounds,     tolerance = testthat::testthat_tolerance())
})
