# Tier-3 (local, keras + MOSAIC-data): end-to-end psi on a MIXED panel of three
# MOSAIC countries plus three synthetic county codes (KAA/KAB/KAC, derived from
# KEN's inputs, parent KEN). Builds every input in a tempdir PATHS (MOSAIC-data
# is only read or symlinked), compiles the panel with locations/location_parent,
# then fits a tiny 1-seed LSTM with country_pool = "all". Skipped unless
# MOSAIC_RUN_KERAS_TESTS is set (~2 min).

test_that("compile + est_suitability run end to end for countries plus county codes", {
     testthat::skip_on_cran()
     testthat::skip_on_ci()
     testthat::skip_if_not_installed("keras3")
     testthat::skip_if_not_installed("reticulate")
     if (!nzchar(Sys.getenv("MOSAIC_RUN_KERAS_TESTS")))
          testthat::skip("set MOSAIC_RUN_KERAS_TESTS=1 to run the keras end-to-end smoke")
     md <- file.path(path.expand(Sys.getenv("MOSAIC_ROOT", "~/MOSAIC")), "MOSAIC-data", "processed")
     testthat::skip_if(!file.exists(file.path(md, "climate/weekly/KEN.parquet")), "MOSAIC-data not available")

     root <- withr::local_tempdir()
     for (x in c("climate/weekly", "cholera/weekly", "processed/demographics", "model_input"))
          dir.create(file.path(root, x), recursive = TRUE)
     file.symlink(file.path(md, "world_bank"), file.path(root, "processed/world_bank"))
     file.symlink(file.path(md, "WASH"), file.path(root, "processed/WASH"))
     countries <- c("UGA", "NGA", "COD")                  # three WHO regions: the hazard GAMs need >= 2
     share <- c(KAA = 0.40, KAB = 0.25, KAC = 0.10)       # share of KEN cases
     pshare <- c(KAA = 0.020, KAB = 0.015, KAC = 0.010)   # ~1.0M, 0.75M, 0.5M people
     for (iso in countries)
          file.symlink(file.path(md, "climate/weekly", paste0(iso, ".parquet")),
                       file.path(root, "climate/weekly", paste0(iso, ".parquet")))
     set.seed(1)
     ken <- as.data.frame(arrow::read_parquet(file.path(md, "climate/weekly/KEN.parquet")))
     for (cc in names(share)) {
          z <- ken; z$iso_code <- cc
          pr <- z$variable_name == "precipitation_sum"
          z$value[pr] <- z$value[pr] * exp(stats::rnorm(sum(pr), 0, 0.2))
          arrow::write_parquet(z, file.path(root, "climate/weekly", paste0(cc, ".parquet")))
     }
     cs <- utils::read.csv(file.path(md, "cholera/weekly/cholera_surveillance_weekly_combined.csv"),
                           stringsAsFactors = FALSE)
     k <- cs[cs$iso_code == "KEN", ]
     fake <- do.call(rbind, lapply(names(share), function(cc) {
          z <- k; z$iso_code <- cc; z$cases <- round(z$cases * share[[cc]]); z }))
     utils::write.csv(rbind(cs[cs$iso_code %in% countries, ], fake),
                      file.path(root, "cholera/weekly/cholera_surveillance_weekly_combined.csv"),
                      row.names = FALSE)
     pop <- utils::read.csv(file.path(md, "demographics/UN_world_population_prospects_daily.csv"),
                            stringsAsFactors = FALSE)
     kp <- pop[pop$iso_code == "KEN", ]
     fp <- do.call(rbind, lapply(names(pshare), function(cc) {
          z <- kp; z$iso_code <- cc
          z$total_population <- round(z$total_population * pshare[[cc]]); z }))
     utils::write.csv(rbind(pop[pop$iso_code %in% countries, ], fp),
                      file.path(root, "processed/demographics/UN_world_population_prospects_daily.csv"),
                      row.names = FALSE)
     PATHS <- list(DATA_CLIMATE = file.path(root, "climate/weekly"), DATA_ENSO = file.path(md, "enso"),
                   DATA_CHOLERA_WEEKLY = file.path(root, "cholera/weekly"),
                   DATA_PROCESSED = file.path(root, "processed"),
                   DATA_ELEVATION = file.path(md, "elevation"),
                   DATA_EMDAT = file.path(md, "EMDAT/weekly"),
                   MODEL_INPUT = file.path(root, "model_input"))

     suppressWarnings(suppressMessages(MOSAIC::compile_suitability_data(
          PATHS, cutoff = 1, date_start = "2010-01-01", forecast_horizon = 9, include_lags = TRUE,
          locations = c(countries, names(share)),
          location_parent = c(KAA = "KEN", KAB = "KEN", KAC = "KEN"))))
     panel <- utils::read.csv(file.path(PATHS$DATA_CHOLERA_WEEKLY,
                                        "cholera_country_weekly_suitability_data.csv"))
     expect_setequal(unique(panel$iso_code), c(countries, names(share)))
     cty <- panel[panel$iso_code %in% names(share), ]
     expect_true(all(cty$location_parent == "KEN"))
     expect_true(all(cty$region == "East Africa"))        # parent's WHO region
     expect_false(anyNA(cty$Piped_Water))                 # inherited from KEN
     expect_lt(stats::median(cty$total_population[cty$iso_code == "KAA"]), 2e6)  # own population

     suppressWarnings(suppressMessages(MOSAIC::est_suitability(
          PATHS, fit_date_start = "2015-01-01",
          arch_control = list(n_seeds = 1L, epochs = 2L, patience = 1L, rw_subsample = 24L,
                              units_1 = 8L, units_2 = 8L, units_3 = 8L,
                              country_pool = "all", region_map = "snf_k5"))))
     day <- utils::read.csv(file.path(PATHS$MODEL_INPUT, "pred_psi_suitability_day.csv"))
     expect_setequal(unique(day$iso_code), c(countries, names(share)))
     for (cc in names(share)) {
          x <- day$psi[day$iso_code == cc]
          expect_gt(length(x), 1000L)
          expect_true(all(is.finite(x) & x >= 0 & x <= 1))
     }
     cfg <- jsonlite::read_json(file.path(PATHS$MODEL_INPUT, "psi_suitability_config.json"))
     expect_equal(cfg$n_countries, 6L)
     expect_equal(cfg$provenance$country_pool, "all")
})
