# Red team 2026-12, ML-6: .psi_build_data() set NA cases (unobserved weeks) to 0
# before taking obs_all, so the psi output files (data_psi_suitability.csv and
# the cases/cases_binary columns of the day and week files) recorded unobserved
# weeks as observed zero-case weeks. The model inputs never read obs_all$cases.

mk_unobserved_panel <- function() {
     set.seed(5)
     dts <- seq(as.Date("2015-01-01"), by = "week", length.out = 300L)
     p <- do.call(rbind, lapply(c("MOZ", "MWI"), function(iso) {
          n <- length(dts)
          data.frame(iso_code = iso, date = dts, cases = stats::rpois(n, 5),
                     region = "SOUTH",
                     f1 = stats::rnorm(n), f2 = stats::rnorm(n), f3 = stats::rnorm(n),
                     f4 = stats::rnorm(n), f5 = stats::rnorm(n),
                     stringsAsFactors = FALSE)
     }))
     p$cases[p$iso_code == "MOZ" & p$date %in% dts[100:110]] <- NA   # unobserved gap
     p$cases[p$iso_code == "MWI" & p$date %in% dts[200:205]] <- 0    # reported quiet weeks
     p
}

test_that("obs_all keeps unobserved weeks as NA cases and reported zeros as 0", {
     p <- mk_unobserved_panel()
     csv <- withr::local_tempfile(fileext = ".csv")
     utils::write.csv(p, csv, row.names = FALSE)
     b <- MOSAIC:::.psi_build_data(
          source_csv = csv, cutoff_date = "2019-06-01", fit_date_start = "2015-01-01",
          pred_date_stop = "2020-09-01", country_pool = "regional", target_iso = "MOZ",
          features = paste0("f", 1:5),
          split_params = list(rw_step_months = 6L, rw_test_months = 5L),
          response_var = "transmission_intensity", verbose = FALSE)
     o <- b$obs_all
     src <- p$cases[match(paste(o$iso_code, o$date), paste(p$iso_code, p$date))]
     expect_gt(sum(is.na(src)), 0L)
     expect_identical(is.na(o$cases), is.na(src))
     expect_equal(o$cases[!is.na(src)], src[!is.na(src)])
     expect_true(all(is.na(o$intensity[is.na(o$cases)])))        # no target either
     expect_true(any(o$cases == 0, na.rm = TRUE))                 # quiet weeks stay 0
     expect_identical(is.na(b$obs_target$cases), is.na(o$cases[o$iso_code == "MOZ"]))
     # The writer's cases_binary propagates the NA instead of recording a 0.
     expect_true(all(is.na(as.integer(o$cases > 0)[is.na(src)])))
})
