# Tests for make_location_priors(): the per-location steps of
# make_priors_default.R over a custom location set, on a tiny synthetic PATHS.

# Two new sub-national codes (AAA, AAB) and one base location (UGA).
.mlp_fixture <- function(root) {
     t0 <- as.Date("2023-01-01")
     locs <- c("AAA", "AAB", "UGA")
     pops <- c(AAA = 2e6, AAB = 5e5, UGA = 4.6e7)
     dirs <- list(MODEL_INPUT = file.path(root, "model_input"),
                  DATA_PROCESSED = file.path(root, "processed"),
                  DATA_CHOLERA_DAILY = file.path(root, "processed/cholera/daily"),
                  DATA_DEMOGRAPHICS = file.path(root, "processed/demographics"),
                  ROOT = root)
     for (d in c(dirs[1:4], file.path(root, "processed/cholera/weekly"), file.path(root, "processed/WHO/annual")))
          dir.create(d, recursive = TRUE, showWarnings = FALSE)

     # Daily surveillance: AAA has cases around t0; AAB none in the window but an
     # outbreak later (quiet start); UGA a few cases in the window.
     dates <- seq(as.Date("2022-01-03"), as.Date("2023-12-31"), by = "day")
     cases_aaa <- ifelse(abs(as.numeric(dates - t0)) <= 20, 12, ifelse(dates < t0 - 200, 3, 0))
     cases_aab <- ifelse(dates >= as.Date("2023-06-01") & dates <= as.Date("2023-07-15"), 5, 0)
     cases_uga <- ifelse(abs(as.numeric(dates - t0)) <= 10, 2, 0)
     daily <- data.frame(date = rep(dates, 3), iso_code = rep(locs, each = length(dates)),
                         cases = c(cases_aaa, cases_aab, cases_uga), deaths = 0,
                         source = "WHO", disaggregation_method = "observed", confidence_weight = 1)
     utils::write.csv(daily, file.path(dirs$DATA_CHOLERA_DAILY, "cholera_surveillance_daily_combined.csv"),
                      row.names = FALSE)
     # Weekly: AAA 20 outbreak weeks (median 70 cases/wk), AAB 3 weeks (fallback), AI row ignored.
     wk <- rbind(data.frame(iso_code = "AAA", year = 2022, week = 1:20, cases = c(rep(70, 19), 5000), source = "WHO"),
                 data.frame(iso_code = "AAB", year = 2023, week = 23:25, cases = 35, source = "WHO"),
                 data.frame(iso_code = "AAB", year = 2023, week = 30:45, cases = 99, source = "AI"))
     utils::write.csv(wk, file.path(root, "processed/cholera/weekly/cholera_surveillance_weekly_combined.csv"),
                      row.names = FALSE)
     # WHO-style annual cases for est_initial_R().
     who <- data.frame(country = rep(locs, each = 3), iso_code = rep(locs, each = 3), year = rep(2020:2022, 3),
                       cases_total = c(500, 2000, 800, 0, 0, 30, 100, 400, 50), deaths_total = 0)
     utils::write.csv(who, file.path(root, "processed/WHO/annual/who_afro_annual.csv"), row.names = FALSE)
     # Populations (daily and annual).
     pd <- seq(as.Date("2015-01-01"), as.Date("2025-12-31"), by = "month")
     utils::write.csv(data.frame(iso_code = rep(locs, each = length(pd)), date = rep(pd, 3),
                                 year = as.integer(format(rep(pd, 3), "%Y")),
                                 total_population = rep(pops, each = length(pd))),
                      file.path(dirs$DATA_DEMOGRAPHICS, "UN_world_population_prospects_daily.csv"), row.names = FALSE)
     utils::write.csv(data.frame(iso_code = rep(locs, each = 11), year = rep(2015:2025, 3),
                                 total_population = rep(pops, each = 11)),
                      file.path(dirs$DATA_DEMOGRAPHICS, "UN_world_population_prospects_annual.csv"), row.names = FALSE)
     # WASH: AAA only (AAB falls back to the file mean).
     utils::write.csv(data.frame(variable_name = "theta", j = c("AAA", "ZZZ"), parameter_name = "mean",
                                 parameter_value = c(0.40, 0.60)),
                      file.path(dirs$MODEL_INPUT, "param_theta_WASH.csv"), row.names = FALSE)
     # Seasonality: AAA only (AAB gets the N(0, 0.5/sqrt(0.5)) default, with a warning).
     utils::write.csv(data.frame(country_iso_code = "AAA", response = "cases",
                                 parameter = c("a_1", "a_2", "b_1", "b_2"),
                                 mean = c(0.3, -0.1, 0.2, 0.05), se = c(0.05, 0.04, 0.05, 0.03)),
                      file.path(dirs$MODEL_INPUT, "param_seasonal_dynamics.csv"), row.names = FALSE)
     # CFR estimates for the two new locations only (UGA keeps its base mu_jt).
     cfr <- expand.grid(iso_code = c("AAA", "AAB"), year = 2008:2025, stringsAsFactors = FALSE)
     cfr$logit_mean <- stats::qlogis(ifelse(cfr$iso_code == "AAA", 0.015, 0.02)); cfr$cfr_se <- 0.2
     utils::write.csv(cfr, file.path(dirs$MODEL_INPUT, "cfr_hierarchical_estimates.csv"), row.names = FALSE)
     saveRDS(list(sigma = 0.9, tau = 0.3), file.path(dirs$MODEL_INPUT, "cfr_model_summary.rds"))

     config <- list(location_name = locs, N_j_initial = unname(pops), date_start = t0,
                    date_stop = as.Date("2023-12-31"), rho = 0.42, chi_endemic = 0.5, gamma_1 = 0.1)
     events <- data.frame(iso_code = "AAA", req_id = "R1", round_id = "C01-R01", event_type = "Round",
                          event_date = "2022-06-01", doses = 400000, vaccine = "Euvichol-S")
     list(PATHS = dirs, config = config, events = events, t0 = t0)
}

test_that("make_location_priors covers exactly the config locations and mirrors the builder rules", {
     skip_if_not_installed("withr")
     root <- withr::local_tempdir()
     fx <- .mlp_fixture(root)
     pb <- MOSAIC::priors_default
     pr <- suppressWarnings(make_location_priors(
          fx$config, fx$PATHS, priors_base = pb, template = "KEN", events = fx$events,
          ic_n_samples = c(E_I = 60L, R = 20L, S = 20L), iota_imp_off = "UGA", verbose = FALSE))

     locs <- fx$config$location_name
     # Every location-level parameter over exactly the config locations, in order.
     for (p in names(pr$parameters_location))
          expect_identical(names(pr$parameters_location[[p]]$location), locs, info = p)
     expect_true(all(names(pb$parameters_location) %in% names(pr$parameters_location)))
     expect_identical(pr$parameters_global, pb$parameters_global)
     expect_identical(names(pr$mu_jt$location), locs)

     L <- pr$parameters_location
     # Inheritance: new locations take the template, base locations keep their own entry.
     expect_identical(L$beta_j0_tot$location$AAA, pb$parameters_location$beta_j0_tot$location$KEN)
     expect_identical(L$beta_j0_tot$location$UGA, pb$parameters_location$beta_j0_tot$location$UGA)
     expect_identical(L$tau_i$location$AAB, pb$parameters_location$tau_i$location$KEN)

     # theta_j: mode at the WASH value; AAB (absent) at the file mean.
     th_mode <- function(e) (e$parameters$shape1 - 1) / (e$parameters$shape1 + e$parameters$shape2 - 2)
     expect_equal(th_mode(L$theta_j$location$AAA), 0.40, tolerance = 0.02)
     expect_equal(th_mode(L$theta_j$location$AAB), 0.50, tolerance = 0.02)

     # Seasonality: Normal(mean, se / sqrt(0.5)); missing -> N(0, 0.5 / sqrt(0.5)).
     expect_equal(L$a_1_j$location$AAA$parameters$mean, 0.3)
     expect_equal(L$a_1_j$location$AAA$parameters$sd, 0.05 / sqrt(0.5))
     expect_equal(L$b_2_j$location$AAB$parameters, list(mean = 0, sd = 0.5 / sqrt(0.5)))

     # epidemic_threshold: AAA from its outbreak-week median (AI rows excluded), AAB Zheng fallback.
     conv <- function(x) (x / 1e5) * (0.5 / 0.42) / (7 * 0.1)
     expect_equal(L$epidemic_threshold$location$AAA$parameters$mean, conv(70 / 2e6 * 1e5))
     expect_equal(L$epidemic_threshold$location$AAB$parameters$mean, conv(0.7))
     et <- L$epidemic_threshold$location$AAA$parameters
     expect_equal(c(et$sd, et$a, et$b), c(0.65, 0.1, 10) * et$mean)

     # psi_star generic for new locations; base locations unchanged.
     expect_equal(L$psi_star_b$location$AAA$parameters, list(mean = 1.0, sd = 2.5))
     expect_identical(L$psi_star_k$location$UGA, pb$parameters_location$psi_star_k$location$UGA)

     # iota_imp_j: lognormal median 1 / sdlog 1; pinned 0 where off.
     expect_equal(L$iota_imp_j$location$AAA, list(distribution = "lognormal",
                                                  parameters = list(meanlog = 0, sdlog = 1)))
     expect_equal(L$iota_imp_j$location$UGA, list(distribution = "fixed", parameters = list(value = 0)))

     # mu_jt: new locations from the CFR estimates, UGA from the base block.
     expect_equal(pr$mu_jt$location$AAA$logit_mean[1], stats::qlogis(0.015))
     expect_equal(min(pr$mu_jt$location$AAA$year), 2010L)
     expect_identical(pr$mu_jt$location$UGA, pb$mu_jt$location$UGA)
     expect_equal(pr$mu_jt$sd_year, 0.9)

     # Initial conditions: AAA's pre-t0 campaign raises V1 above the fallback
     # Beta(0.5, 49.5); AAA's E is estimated from its window (not the near-zero
     # template); AAB is a quiet start.
     bmean <- function(e) e$parameters$shape1 / (e$parameters$shape1 + e$parameters$shape2)
     expect_gt(bmean(L$prop_V1_initial$location$AAA), 0.05)
     expect_equal(L$prop_V1_initial$location$AAB$parameters, list(shape1 = 0.5, shape2 = 49.5))
     expect_gt(bmean(L$prop_E_initial$location$AAA), 1e-6)
     expect_true("AAB" %in% pr$metadata$quiet_start_seeded)

     # Every entry samples a finite value.
     for (p in names(L)) for (loc in locs) {
          v <- sample_from_prior(n = 1, prior = L[[p]]$location[[loc]], verbose = FALSE)
          expect_true(is.finite(v), info = paste(p, loc))
     }
})

test_that("make_location_priors applies overrides and fails clearly without a template entry", {
     skip_if_not_installed("withr")
     root <- withr::local_tempdir()
     fx <- .mlp_fixture(root)
     ov <- list(beta_j0_tot = list(AAA = list(distribution = "lognormal",
                                              parameters = list(meanlog = log(5e-6), sdlog = 1))),
                p_beta = list(distribution = "beta", parameters = list(shape1 = 2, shape2 = 4)))
     pr <- suppressWarnings(make_location_priors(fx$config, fx$PATHS, overrides = ov,
                                                 initial_conditions = FALSE, verbose = FALSE))
     expect_equal(pr$parameters_location$beta_j0_tot$location$AAA$parameters$meanlog, log(5e-6))
     for (loc in fx$config$location_name)
          expect_identical(pr$parameters_location$p_beta$location[[loc]], ov$p_beta)
     # Without initial conditions the IC entries are inherited (template / base).
     expect_identical(pr$parameters_location$prop_R_initial$location$AAA,
                      MOSAIC::priors_default$parameters_location$prop_R_initial$location$KEN)

     expect_error(suppressWarnings(make_location_priors(fx$config, fx$PATHS, template = "XYZ",
                                                        initial_conditions = FALSE, verbose = FALSE)),
                  "template 'XYZ' has no entry")
     bad <- fx$config; bad$N_j_initial <- bad$N_j_initial[-1]
     expect_error(make_location_priors(bad, fx$PATHS, verbose = FALSE), "N_j_initial")
})

test_that("make_location_priors takes tau from a median/CI table", {
     skip_if_not_installed("withr")
     root <- withr::local_tempdir()
     fx <- .mlp_fixture(root)
     tau <- data.frame(location_name = c("AAA", "AAB"), median = c(0.002, 0.004),
                       ci_lo = c(0.0005, 0.001), ci_hi = c(0.008, 0.016))
     pr <- suppressWarnings(make_location_priors(fx$config, fx$PATHS, tau = tau, initial_conditions = FALSE,
                                                 epidemic_threshold = FALSE, verbose = FALSE))
     e <- pr$parameters_location$tau_i$location$AAB
     expect_equal(e$distribution, "lognormal")
     expect_equal(e$parameters$meanlog, log(0.004))
     expect_equal(e$parameters$sdlog, log(16) / (2 * stats::qnorm(0.975)))
     expect_identical(pr$parameters_location$tau_i$location$UGA,
                      MOSAIC::priors_default$parameters_location$tau_i$location$UGA)
})
