# .cfr_beta_from_ci() fits the Beta by Nelder-Mead at reltol 1e-12. For some
# large deaths/cases pairs the simplex collapses at the optimum and optim()
# reports degeneracy (code 10) on macOS; Ubuntu CI stopped the same way for
# 24000 deaths in 1.2e6 cases (the AFRO row of test-review-cfr-cv-cfr.R). The
# fit then warned and fell back to the Jeffreys posterior, about 30x further
# from the targets. The first three pairs below stop with code 10 on macOS.

test_that(".cfr_beta_from_ci converges where Nelder-Mead stops without converging", {
  q <- c(0.025, 0.5, 0.975)
  misfit <- function(s1, s2, p) {
    sum((stats::qlogis(stats::qbeta(q, s1, s2)) - stats::qlogis(p))^2)
  }
  for (dn in list(c(20000, 1e6), c(10000, 5e5), c(36000, 1.2e6), c(24000, 1.2e6))) {
    d <- dn[1]
    n <- dn[2]
    ci <- stats::binom.test(d, n)$conf.int
    p <- c(ci[1], d / n, ci[2])
    expect_no_warning(prm <- .cfr_beta_from_ci(d, n, q, p))
    expect_lt(misfit(prm$shape1, prm$shape2, p),
              0.1 * misfit(d + 0.5, n - d + 0.5, p))
  }
})
