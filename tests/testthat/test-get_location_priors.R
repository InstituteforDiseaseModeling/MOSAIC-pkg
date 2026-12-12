library(MOSAIC)

test_that("get_location_priors works with default priors and single location", {
     # Extract priors for single location
     eth_priors <- get_location_priors(iso = "ETH")
     
     # Check it returns a list with correct structure
     expect_type(eth_priors, "list")
     expect_true("metadata" %in% names(eth_priors))
     expect_true("parameters_global" %in% names(eth_priors))
     expect_true("parameters_location" %in% names(eth_priors))
     
     # Check global parameters are preserved
     expect_equal(eth_priors$parameters_global, priors_default$parameters_global)
     
     # Every location-specific parameter must be filtered to ETH alone. Priors
     # store the per-location entries directly under $location.
     expect_gt(length(eth_priors$parameters_location), 0)
     for (nm in names(eth_priors$parameters_location)) {
          expect_identical(names(eth_priors$parameters_location[[nm]]$location), "ETH",
                           info = nm)
     }
})

test_that("get_location_priors works with multiple locations", {
     # Extract priors for multiple locations
     multi_priors <- get_location_priors(iso = c("ETH", "KEN", "UGA"))
     
     # Check structure
     expect_type(multi_priors, "list")
     
     # Every location-specific parameter must hold exactly the requested set.
     expect_gt(length(multi_priors$parameters_location), 0)
     for (nm in names(multi_priors$parameters_location)) {
          expect_setequal(names(multi_priors$parameters_location[[nm]]$location),
                          c("ETH", "KEN", "UGA"))
     }
})

test_that("get_location_priors handles missing iso argument", {
     expect_error(get_location_priors(), "iso argument is required")
     expect_error(get_location_priors(iso = NULL), "iso argument is required")
})

test_that("get_location_priors handles invalid iso types", {
     expect_error(get_location_priors(iso = 123), "iso must be a character vector")
     expect_error(get_location_priors(iso = list("ETH")), "iso must be a character vector")
})

test_that("get_location_priors handles empty iso vector", {
     expect_error(get_location_priors(iso = character(0)), "iso must contain at least one location")
})

test_that("get_location_priors handles non-existent locations", {
     expect_error(
          get_location_priors(iso = "XXX"),
          "location\\(s\\) not found in priors"
     )
})

test_that("get_location_priors handles case insensitivity", {
     # Should work with lowercase
     eth_lower <- get_location_priors(iso = "eth")
     eth_upper <- get_location_priors(iso = "ETH")
     
     # Should produce identical results
     expect_equal(eth_lower, eth_upper)
})

test_that("get_location_priors removes duplicate locations", {
     # Should handle duplicates gracefully: "ETH", "ETH", "eth" all collapse to a
     # single ETH entry. Per-location priors are keyed by iso under
     # parameters_location[[param]]$location (e.g. beta_j0_tot$location$ETH).
     priors_dup <- get_location_priors(iso = c("ETH", "ETH", "eth"))

     expect_gt(length(priors_dup$parameters_location), 0)
     first_param <- priors_dup$parameters_location[[1]]
     expect_false(is.null(first_param$location))
     expect_equal(length(first_param$location), 1)
     expect_equal(names(first_param$location), "ETH")
})

test_that("get_location_priors works with custom priors object", {
     # Use default priors as custom priors
     custom_priors <- priors_default
     
     # Extract with custom priors
     eth_priors <- get_location_priors(priors = custom_priors, iso = "ETH")
     
     # Check it works correctly
     expect_type(eth_priors, "list")
     expect_true("parameters_location" %in% names(eth_priors))
})

test_that("get_location_priors handles invalid priors structure", {
     # Test with non-list priors
     expect_error(
          get_location_priors(priors = "not a list", iso = "ETH"),
          "priors must be a list"
     )
     
     # Test with missing parameters_location
     bad_priors <- list(metadata = list(), parameters_global = list())
     expect_error(
          get_location_priors(priors = bad_priors, iso = "ETH"),
          "missing 'parameters_location'"
     )
})

test_that("get_location_priors preserves metadata", {
     eth_priors <- get_location_priors(iso = "ETH")
     
     # Check metadata is preserved
     if (!is.null(priors_default$metadata)) {
          expect_equal(eth_priors$metadata, priors_default$metadata)
     }
})

test_that("get_location_priors preserves all parameter attributes", {
     eth_priors <- get_location_priors(iso = "ETH")

     # Check that location-specific parameter structure is preserved.
     # Location priors have nested structure: {description, location: {ISO: {distribution, parameters}}}
     if (length(eth_priors$parameters_location) > 0) {
          for (param_name in names(eth_priors$parameters_location)) {
               param <- eth_priors$parameters_location[[param_name]]

               # Top level should have description and location
               expect_true("description" %in% names(param) || "location" %in% names(param),
                    info = paste("Parameter", param_name, "should have description or location field"))

               # If location-specific, check nested structure
               if ("location" %in% names(param) && "ETH" %in% names(param$location)) {
                    loc_prior <- param$location$ETH
                    expect_true("distribution" %in% names(loc_prior),
                         info = paste("Location prior for", param_name, "should have distribution"))
                    expect_true("parameters" %in% names(loc_prior),
                         info = paste("Location prior for", param_name, "should have parameters"))
               }
          }
     }
})

test_that("get_location_priors class attribute is preserved if exists", {
     eth_priors <- get_location_priors(iso = "ETH")
     
     # Check if class is preserved (only if original has a class)
     if (inherits(priors_default, "mosaic_priors")) {
          expect_s3_class(eth_priors, "mosaic_priors")
     } else {
          # If no special class, should still be a list
          expect_type(eth_priors, "list")
     }
})
test_that("get_location_priors matches location names exactly before upper-casing them", {
     # Upper-casing every requested name turned a non-ISO location into one the
     # priors do not hold ("MOZ_Cabo_Delgado" -> "MOZ_CABO_DELGADO"). Names are
     # now matched exactly first; an ISO3 code in any case still resolves.
     pr <- get_location_priors(iso = c("ETH", "KEN", "UGA"))
     rename <- c(ETH = "ETH", KEN = "MOZ_Cabo_Delgado", UGA = "Lusaka-1")
     for (p in names(pr$parameters_location)) {
          loc <- pr$parameters_location[[p]]$location
          names(loc) <- unname(rename[names(loc)])
          pr$parameters_location[[p]]$location <- loc
     }
     if (!is.null(pr$mu_jt$location)) {
          names(pr$mu_jt$location) <- unname(rename[names(pr$mu_jt$location)])
     }
     first <- names(pr$parameters_location)[1]

     sub <- get_location_priors(iso = c("Lusaka-1", "MOZ_Cabo_Delgado"), priors = pr)
     expect_identical(names(sub$parameters_location[[first]]$location),
                      c("MOZ_Cabo_Delgado", "Lusaka-1"))                      # source order
     expect_identical(sub$parameters_location[[first]]$location[["Lusaka-1"]],
                      pr$parameters_location[[first]]$location[["Lusaka-1"]])
     if (!is.null(pr$mu_jt$location)) {
          expect_setequal(names(sub$mu_jt$location), c("MOZ_Cabo_Delgado", "Lusaka-1"))
     }

     eth <- get_location_priors(iso = c("eth", "ETH"), priors = pr)
     expect_identical(names(eth$parameters_location[[first]]$location), "ETH")
})
