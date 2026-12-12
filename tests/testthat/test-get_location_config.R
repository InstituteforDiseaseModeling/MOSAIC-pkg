library(MOSAIC)

test_that("get_location_config works with default config and single location", {
     # Extract config for single location
     eth_config <- get_location_config(iso = "ETH")
     
     # Check it returns a list
     expect_type(eth_config, "list")
     
     # Check location_name is correctly subset
     expect_equal(eth_config$location_name, "ETH")
     
     # Check that location-specific parameters are subset
     expect_equal(length(eth_config$location_name), 1)
     
     # Check that scalar parameters are preserved
     if (!is.null(config_default$seed)) {
          expect_equal(eth_config$seed, config_default$seed)
     }
     
     # Check that initial compartment values are subset
     if (!is.null(config_default$N_j_initial)) {
          eth_idx <- which(config_default$location_name == "ETH")
          expect_equal(eth_config$N_j_initial, config_default$N_j_initial[eth_idx])
     }
})

test_that("get_location_config works with multiple locations", {
     # Extract config for multiple locations
     multi_config <- get_location_config(iso = c("ETH", "KEN", "UGA"))
     
     # Check structure
     expect_type(multi_config, "list")
     
     # Check location_name contains all requested locations
     expect_setequal(multi_config$location_name, c("ETH", "KEN", "UGA"))
     
     # Check length of location-specific parameters
     expect_equal(length(multi_config$location_name), 3)
     
     # Check initial compartments have correct length
     if (!is.null(multi_config$N_j_initial)) {
          expect_equal(length(multi_config$N_j_initial), 3)
     }
})

test_that("get_location_config handles missing iso argument", {
     expect_error(get_location_config(), "iso argument is required")
     expect_error(get_location_config(iso = NULL), "iso argument is required")
})

test_that("get_location_config handles invalid iso types", {
     expect_error(get_location_config(iso = 123), "iso must be a character vector")
     expect_error(get_location_config(iso = list("ETH")), "iso must be a character vector")
})

test_that("get_location_config handles empty iso vector", {
     expect_error(get_location_config(iso = character(0)), "iso must contain at least one location")
})

test_that("get_location_config handles non-existent locations", {
     expect_error(
          get_location_config(iso = "XXX"),
          "location\\(s\\) not found in config"
     )
     
     # Test with mix of valid and invalid
     expect_error(
          get_location_config(iso = c("ETH", "XXX")),
          "location\\(s\\) not found in config.*XXX"
     )
})

test_that("get_location_config handles case sensitivity", {
     # Should work with lowercase (converted to uppercase internally)
     eth_lower <- get_location_config(iso = "eth")
     eth_upper <- get_location_config(iso = "ETH")
     
     # Should produce identical results
     expect_equal(eth_lower$location_name, "ETH")
     expect_equal(eth_upper$location_name, "ETH")
})

test_that("get_location_config works with custom config object", {
     # Use default config as custom config
     custom_config <- config_default
     
     # Extract with custom config
     eth_config <- get_location_config(config = custom_config, iso = "ETH")
     
     # Check it works correctly
     expect_type(eth_config, "list")
     expect_equal(eth_config$location_name, "ETH")
})

test_that("get_location_config handles invalid config structure", {
     # Test with non-list config
     expect_error(
          get_location_config(config = "not a list", iso = "ETH"),
          "config must be a list"
     )
     
     # Test with missing location_name
     bad_config <- list(seed = 123, phi_1 = 0.5)
     expect_error(
          get_location_config(config = bad_config, iso = "ETH"),
          "config must contain 'location_name'"
     )
})

test_that("get_location_config preserves parameter structure", {
     eth_config <- get_location_config(iso = "ETH")

     # Check that global parameters are preserved. NOTE: alpha_1 is now PER-LOCATION
     # (config_default v4.7 stores a length-nL alpha_1), so it is subset, NOT
     # preserved whole — it is exercised separately below. alpha_2 stays global.
     global_params <- c("seed", "phi_1", "phi_2", "omega_1", "omega_2",
                       "gamma_1", "gamma_2", "epsilon", "rho", "sigma",
                       "alpha_2", "zeta_1", "zeta_ratio", "kappa",
                       "mobility_omega", "mobility_gamma", "iota",
                       "decay_days_short", "decay_days_long",
                       "decay_shape_1", "decay_shape_2")

     for (param in global_params) {
          if (!is.null(config_default[[param]])) {
               expect_equal(eth_config[[param]], config_default[[param]],
                          info = paste("Global parameter", param, "should be preserved"))
          }
     }
})

test_that("get_location_config subsets a per-location (length-nL) alpha_1 by position", {
     # alpha_1 is dual-mode (config_default v4.7): a length-nL vector subset by
     # position to the requested ISOs; a scalar alpha_1 is left untouched
     # (engine broadcast). alpha_2 always stays a global scalar.
     skip_if(length(config_default$alpha_1) != length(config_default$location_name),
             "installed config_default has a scalar alpha_1 (pre-v4.7)")

     idx_ek <- which(config_default$location_name %in% c("ETH", "KEN"))
     ek <- get_location_config(iso = c("ETH", "KEN"))
     expect_equal(length(ek$alpha_1), 2L)
     expect_equal(ek$alpha_1, config_default$alpha_1[idx_ek])
     # alpha_2 untouched (global scalar)
     expect_equal(ek$alpha_2, config_default$alpha_2)

     # Single-ISO subset -> length-1 alpha_1
     eth <- get_location_config(iso = "ETH")
     expect_equal(length(eth$alpha_1), 1L)
     expect_equal(eth$alpha_1, config_default$alpha_1[which(config_default$location_name == "ETH")])
})

test_that("get_location_config leaves a SCALAR alpha_1 untouched (back-compat broadcast)", {
     # A legacy/scalar alpha_1 must NOT be position-subset (that would turn a
     # scalar into NAs for nL>1); the engine broadcasts it.
     cfg <- config_default
     cfg$alpha_1 <- 0.27   # scalar
     out <- get_location_config(iso = c("ETH", "KEN"), config = cfg)
     expect_equal(length(out$alpha_1), 1L)
     expect_equal(out$alpha_1, 0.27)
})

test_that("get_location_config correctly subsets location parameters", {
     # Get indices for ETH and KEN
     eth_ken_config <- get_location_config(iso = c("ETH", "KEN"))
     
     # Find original indices
     orig_idx <- which(config_default$location_name %in% c("ETH", "KEN"))
     
     # Check location-specific parameters
     location_params <- c("N_j_initial", "S_j_initial", "E_j_initial", 
                         "I_j_initial", "R_j_initial", "V1_j_initial", "V2_j_initial",
                         "longitude", "latitude", "tau_i", "beta_j0_hum", "beta_j0_env",
                         "a_1_j", "a_2_j", "b_1_j", "b_2_j")
     
     for (param in location_params) {
          if (!is.null(config_default[[param]])) {
               expect_equal(eth_ken_config[[param]], config_default[[param]][orig_idx],
                          info = paste("Location parameter", param, "should be correctly subset"))
          }
     }
})

test_that("get_location_config correctly subsets time-varying parameters", {
     eth_config <- get_location_config(iso = "ETH")
     
     # Find ETH index
     eth_idx <- which(config_default$location_name == "ETH")
     
     # Check time-varying parameters (matrices)
     # mu_jt is the reported CFR by location and day (config_default v5.0).
     expect_true(is.matrix(config_default$mu_jt))
     time_params <- c("b_jt", "d_jt", "nu_1_jt", "nu_2_jt", "psi_jt", "mu_jt",
                     "reported_cases", "reported_deaths")
     
     for (param in time_params) {
          if (!is.null(config_default[[param]]) && is.matrix(config_default[[param]])) {
               # Single-location subsetting may return a 1-row matrix; compare values
               if (nrow(config_default[[param]]) > 0) {
                    expect_equal(as.numeric(eth_config[[param]]),
                              as.numeric(config_default[[param]][eth_idx,]),
                              info = paste("Time-varying parameter", param, "should be correctly subset"))
               }
          }
     }
})

test_that("get_location_config returns locations in original config order", {
     # Request locations in specific order different from original
     ordered_config <- get_location_config(iso = c("ZWE", "AGO", "KEN"))
     
     # Check that locations are returned in the order they appear in the original config
     # (not necessarily the order requested)
     expect_setequal(ordered_config$location_name, c("ZWE", "AGO", "KEN"))
     
     # Find the original order of these locations
     orig_indices <- which(config_default$location_name %in% c("ZWE", "AGO", "KEN"))
     expected_order <- config_default$location_name[orig_indices]
     
     # Verify they match the original order
     expect_equal(ordered_config$location_name, expected_order)
})

test_that("get_location_config works with sampled parameters", {
     skip_if_not(exists("sample_parameters"))
     
     # Create sampled config
     local_test_root()
     suppressMessages({
          PATHS <- get_paths()
          config_sampled <- sample_parameters(PATHS, seed = 123)
     })
     
     # Extract location from sampled config
     eth_sampled <- get_location_config(config = config_sampled, iso = "ETH")
     
     # Check it works correctly
     expect_type(eth_sampled, "list")
     expect_equal(eth_sampled$location_name, "ETH")
     
     # Check sampled values are preserved
     eth_idx <- which(config_sampled$location_name == "ETH")
     expect_equal(eth_sampled$beta_j0_env, config_sampled$beta_j0_env[eth_idx])
})

test_that("get_location_config never returns an empty (0-row) epidemic_peaks", {
     # Regression: a 0-row epidemic_peaks (no-peak location, or filter matched
     # nothing) JSON-round-trips WITHOUT its iso_code column and
     # crashes laser-cholera params.py:303 (.iso_code on a column-less DataFrame). The
     # fix nulls an empty result; the invariant is "NULL or nrow > 0", never 0-row.
     for (iso in c("ETH", "KEN", "BFA", "LBR", "NAM", "ZAF")) {
          cfg <- get_location_config(iso = iso)
          ep  <- cfg$epidemic_peaks
          expect_true(is.null(ep) || NROW(ep) > 0L,
                      info = sprintf("epidemic_peaks for %s must be NULL or non-empty", iso))
     }
})
test_that("get_location_config matches location names exactly before upper-casing them", {
     # Upper-casing every requested name turned a non-ISO location into one the
     # config does not hold ("MOZ_Cabo_Delgado" -> "MOZ_CABO_DELGADO"), so a
     # subnational or district config could not be subset at all. Names are now
     # matched exactly first; an ISO3 code in any case still resolves.
     cfg <- MOSAIC::config_simulation_epidemic
     cfg$location_name <- c("MOZ_Cabo_Delgado", "Lusaka-1", "ETH")

     one <- get_location_config(iso = "MOZ_Cabo_Delgado", config = cfg)
     expect_identical(one$location_name, "MOZ_Cabo_Delgado")
     expect_identical(one$N_j_initial, cfg$N_j_initial[1])
     expect_identical(one$psi_jt, cfg$psi_jt[1, , drop = FALSE])

     two <- get_location_config(iso = c("Lusaka-1", "MOZ_Cabo_Delgado"), config = cfg)
     expect_identical(two$location_name, c("MOZ_Cabo_Delgado", "Lusaka-1"))   # config order
     expect_identical(two$S_j_initial, cfg$S_j_initial[1:2])
     expect_identical(two$psi_jt, cfg$psi_jt[1:2, , drop = FALSE])

     expect_identical(get_location_config(iso = "eth", config = cfg)$location_name, "ETH")
     expect_error(get_location_config(iso = "Lusaka-2", config = cfg),
                  "not found in config: LUSAKA-2")
})

test_that("get_location_config keeps a scalar location parameter a scalar", {
     # A location parameter may be a single value the engine applies to every
     # location: make_simulation_config() accepts epidemic_threshold as a scalar
     # and the engine broadcasts it (.sim_patch_vector()). Indexed by the selected
     # positions, a scalar became NA at every selected location but the first,
     # and run_simulation() refused the subset config.
     cfg <- MOSAIC::config_simulation_epidemic
     expect_length(cfg$epidemic_threshold, 1L)
     for (keep in list(cfg$location_name[2:3], cfg$location_name[2])) {
          sub <- get_location_config(iso = keep, config = cfg)
          expect_identical(sub$epidemic_threshold, cfg$epidemic_threshold, info = toString(keep))
          expect_no_error(MOSAIC::run_simulation(sub, rng = "expected", quiet = TRUE))
     }
     # A per-location vector is still subset.
     cfg$epidemic_threshold <- c(1e-4, 2e-4, 3e-4)
     expect_identical(get_location_config(iso = cfg$location_name[2:3], config = cfg)$epidemic_threshold,
                      c(2e-4, 3e-4))
})

test_that("get_location_config subsets beta_jt_multiplier in every shape the engine accepts", {
     # beta_jt_multiplier (v1.8.0) does not end in "_jt", so it was never subset:
     # a 2-location subset kept the full 3-row matrix and run_simulation() then
     # rejected its dimensions.
     cfg <- MOSAIC::config_simulation_epidemic
     U <- length(cfg$location_name); nT <- ncol(cfg$psi_jt)
     keep <- cfg$location_name[c(1L, 3L)]
     m <- matrix(seq(0.5, 1.5, length.out = U * nT), U, nT)
     shapes <- list(rows = m, cols = t(m), frame = as.data.frame(m),
                    vector = c(0.5, 1, 1.5), scalar = 0.8)
     want <- list(rows = m[c(1L, 3L), , drop = FALSE], cols = t(m)[, c(1L, 3L), drop = FALSE],
                  frame = as.data.frame(m)[c(1L, 3L), , drop = FALSE],
                  vector = c(0.5, 1.5), scalar = 0.8)
     sub_plain <- get_location_config(iso = keep, config = cfg)
     beta_plain <- MOSAIC::run_simulation(sub_plain, rng = "expected", quiet = TRUE)$results$beta_jt_human
     for (s in names(shapes)) {
          cfg_s <- cfg
          cfg_s$beta_jt_multiplier <- shapes[[s]]
          sub <- get_location_config(iso = keep, config = cfg_s)
          expect_identical(sub$beta_jt_multiplier, want[[s]], info = s)
          res <- expect_no_error(MOSAIC::run_simulation(sub, rng = "expected", quiet = TRUE))$results
          expect_identical(nrow(res$beta_jt_human), 2L, info = s)
          if (s == "rows") {
               # each kept location carries its own row of the multiplier
               expect_equal(res$beta_jt_human, beta_plain * want$rows, tolerance = 1e-12, info = s)
          }
     }
})
