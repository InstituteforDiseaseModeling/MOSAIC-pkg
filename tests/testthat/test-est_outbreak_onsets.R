# Tests for est_outbreak_onsets(): weekly series from a config, imputed-day handling, population
# lookup, and equality with calc_outbreak_onset() on the same weekly series.

.onset_config <- function() {
     dates <- seq(as.Date("2020-01-01"), as.Date("2022-12-31"), by = "day")   # starts on a Wednesday
     nd <- length(dates)
     day <- seq_len(nd)
     a <- round(2 + 120 * exp(-((day - 500) / 45)^2) + 60 * exp(-((day - 900) / 40)^2))
     tier_a <- rep(1L, nd)
     # the second wave is a reconstruction: tier 3 on whole Monday-Sunday weeks
     mon <- which(format(dates, "%u") == "1")
     imp_days <- unlist(lapply(mon[mon >= 790 & mon <= 1010], function(i) i:(i + 6)))   # 2022-02-28 to 2022-10-09
     tier_a[imp_days] <- 3L
     b <- rep(0, nd)
     b[1:200] <- NA                                                  # unreported start
     list(date_start = dates[1], date_stop = dates[nd], location_name = c("AAA", "BBB"),
          reported_cases = rbind(a, b), reported_tier = rbind(tier_a, ifelse(is.na(b), NA, 1L)))
}
.onset_pop <- data.frame(iso_code = c("AAA", "AAA", "BBB"),
                         date = as.Date(c("2019-01-01", "2021-06-07", "2019-01-01")),
                         population = c(1e6, 2e6, 5e5))

test_that("weeks are the complete Monday-Sunday weeks and sum their days", {
     cfg <- .onset_config()
     x <- est_outbreak_onsets(cfg, population = .onset_pop, imputed = "keep")
     s <- attr(x, "series")
     sa <- s[s$iso_code == "AAA", ]
     expect_equal(sa$week_start[1], as.Date("2020-01-06"))         # the partial first week is dropped
     expect_true(all(format(sa$week_start, "%u") == "1"))
     dates <- seq(as.Date(cfg$date_start), as.Date(cfg$date_stop), by = "day")
     i <- match(sa$week_start[10], dates)
     expect_equal(sa$cases[10], sum(cfg$reported_cases[1, i:(i + 6)]))
     sb <- s[s$iso_code == "BBB", ]
     expect_false(any(sb$observed[sb$week_start < as.Date("2020-07-20")]))   # day 200 is 2020-07-18
     expect_true(all(sb$observed[sb$week_start >= as.Date("2020-07-20")]))
})

test_that("imputed days are unreported by default and counted with imputed = 'keep'", {
     cfg <- .onset_config()
     un <- est_outbreak_onsets(cfg, population = .onset_pop, locations = "AAA")
     kp <- est_outbreak_onsets(cfg, population = .onset_pop, locations = "AAA", imputed = "keep")
     su <- attr(un, "series"); sk <- attr(kp, "series")
     imp_weeks <- su$week_start >= as.Date("2022-02-28") & su$week_start <= as.Date("2022-10-03")
     expect_false(any(su$observed[imp_weeks]))
     expect_true(all(sk$observed[imp_weeks]))
     # with the reconstruction kept, its wave is detected and flagged as imputed
     expect_gt(nrow(kp), nrow(un))
     expect_false(any(un$onset_week > as.Date("2022-01-01")))
     late <- kp$onset_week > as.Date("2022-01-01")
     expect_true(any(late))
     expect_true(all(kp$imputed_share[late] > 0.5))
     expect_true(all(kp$imputed_share[!late] == 0 | is.na(kp$imputed_share[!late])))
})

test_that("each location's result equals calc_outbreak_onset() on its weekly series", {
     cfg <- .onset_config()
     for (m in c("growth", "growth_sensitive", "zheng")) for (src in c("smooth", "raw")) {
          x <- est_outbreak_onsets(cfg, method = m, source = src, population = .onset_pop, imputed = "keep")
          s <- attr(x, "series")
          for (iso in c("AAA", "BBB")) {
               si <- s[s$iso_code == iso, ]
               pop <- if (iso == "BBB") 5e5 else ifelse(si$week_start >= as.Date("2021-06-07"), 2e6, 1e6)
               direct <- calc_outbreak_onset(si$cases, si$week_start, pop, observed = si$observed, method = m,
                                             source = src)
               got <- x[x$iso_code == iso, setdiff(names(x), c("iso_code", "imputed_share"))]
               rownames(got) <- NULL
               expect_equal(got, direct, ignore_attr = TRUE, info = paste(m, src, iso))
          }
     }
     # raw_weeks reaches calc_outbreak_onset() through ...
     r3 <- est_outbreak_onsets(cfg, source = "raw", raw_weeks = 3, population = .onset_pop, locations = "AAA")
     r2 <- est_outbreak_onsets(cfg, source = "raw", population = .onset_pop, locations = "AAA")
     expect_false(identical(attr(r3, "series")$r, attr(r2, "series")$r))
})

test_that("a location too short to smooth gives no outbreaks and the other locations still run", {
     cfg <- .onset_config()
     dates <- seq(as.Date(cfg$date_start), as.Date(cfg$date_stop), by = "day")
     cc <- rep(NA_real_, length(dates))
     for (d0 in c("2021-03-01", "2021-06-07")) cc[match(as.Date(d0), dates) + 0:6] <- 3   # two reported weeks
     cfg3 <- cfg
     cfg3$location_name <- c(cfg$location_name, "CCC")
     cfg3$reported_cases <- rbind(cfg$reported_cases, cc)
     cfg3$reported_tier <- rbind(cfg$reported_tier, ifelse(is.na(cc), NA, 1L))
     pop3 <- rbind(.onset_pop, data.frame(iso_code = "CCC", date = as.Date("2019-01-01"), population = 1e6))
     expect_warning(x <- est_outbreak_onsets(cfg3, population = pop3), "^CCC: .*too few reported weeks to smooth")
     ref <- est_outbreak_onsets(cfg, population = .onset_pop)
     expect_gt(nrow(ref), 0L)
     expect_false(any(x$iso_code == "CCC"))
     s <- attr(x, "series")
     expect_equal(sum(s$iso_code == "CCC" & s$observed), 2L)
     attr(x, "series") <- NULL
     attr(ref, "series") <- NULL
     expect_identical(x, ref)
})

test_that("population is the latest value on or before each week, else the earliest", {
     wk <- as.Date(c("2018-12-31", "2019-01-07", "2021-06-07", "2021-06-14"))
     p <- MOSAIC:::.onset_population(.onset_pop, c("AAA", "BBB"), wk)
     expect_equal(p$AAA, c(1e6, 1e6, 2e6, 2e6))
     expect_equal(p$BBB, rep(5e5, 4))
     expect_error(MOSAIC:::.onset_population(.onset_pop, "CCC", wk), "No population for CCC")
     expect_error(MOSAIC:::.onset_population(data.frame(iso = "AAA"), "AAA", wk), "data frame")
})

test_that("real time, rule settings and the imputed share pass through the wrapper", {
     cfg <- .onset_config()
     rt <- est_outbreak_onsets(cfg, mode = "realtime", population = .onset_pop, locations = "AAA", imputed = "keep")
     s <- attr(rt, "series")
     direct <- calc_outbreak_onset(s$cases, s$week_start, ifelse(s$week_start >= as.Date("2021-06-07"), 2e6, 1e6),
                                   observed = s$observed, mode = "realtime")
     expect_equal(rt[, setdiff(names(rt), c("iso_code", "imputed_share"))], direct, ignore_attr = TRUE)
     expect_true(all(!is.na(rt$detection_week)))
     # a setting passed through ... reaches calc_outbreak_onset()
     strict <- est_outbreak_onsets(cfg, population = .onset_pop, locations = "AAA", imputed = "keep",
                                   growth_min = 5)
     expect_equal(nrow(strict), 0L)
     # imputed_share is the imputed share of the config's cases in the onset week +/- 2 weeks
     kp <- est_outbreak_onsets(cfg, population = .onset_pop, locations = "AAA", imputed = "keep")
     dates <- seq(as.Date(cfg$date_start), as.Date(cfg$date_stop), by = "day")
     i <- which(kp$onset_week > as.Date("2022-01-01"))[1]
     win <- dates >= kp$onset_week[i] - 14 & dates <= kp$onset_week[i] + 20
     y <- cfg$reported_cases[1, win]
     expect_equal(kp$imputed_share[i], sum(y[cfg$reported_tier[1, win] == 3L]) / sum(y))
})

test_that("an empty location set is rejected and duplicates run once", {
     cfg <- .onset_config()
     expect_error(est_outbreak_onsets(cfg, population = .onset_pop, locations = character(0)), "empty")
     one <- est_outbreak_onsets(cfg, population = .onset_pop, locations = "AAA")
     two <- est_outbreak_onsets(cfg, population = .onset_pop, locations = c("AAA", "AAA"))
     expect_equal(two, one)
})

test_that("malformed configs and unknown locations are rejected", {
     cfg <- .onset_config()
     expect_error(est_outbreak_onsets(cfg[c("date_start", "location_name")], population = .onset_pop),
                  "missing: date_stop, reported_cases")
     expect_error(est_outbreak_onsets(cfg, population = .onset_pop, locations = "ZZZ"), "not in the config")
     bad <- cfg; bad$reported_cases <- bad$reported_cases[, -1]
     expect_error(est_outbreak_onsets(bad, population = .onset_pop), "locations x days")
     bad <- cfg; bad$reported_tier <- bad$reported_tier[1, , drop = FALSE]
     expect_error(est_outbreak_onsets(bad, population = .onset_pop), "reported_tier")
})

test_that("a config without reported_tier treats every reported day as observed", {
     cfg <- .onset_config()
     cfg$reported_tier <- NULL
     a <- est_outbreak_onsets(cfg, population = .onset_pop, locations = "AAA")
     b <- est_outbreak_onsets(.onset_config(), population = .onset_pop, locations = "AAA", imputed = "keep")
     expect_equal(a[, names(a) != "imputed_share"], b[, names(b) != "imputed_share"], ignore_attr = TRUE)
     expect_true(all(a$imputed_share == 0 | is.na(a$imputed_share)))
})

test_that("n_cores must be a single whole number >= 1", {
     cfg <- .onset_config()
     for (bad in list(0, -1, 1.5, NA_real_, Inf, "2", c(1, 2), NULL)) {
          expect_error(est_outbreak_onsets(cfg, population = .onset_pop, n_cores = bad), "n_cores", info = format(bad))
     }
})

test_that("a parallel run returns exactly the serial result, in both modes", {
     skip_on_os("windows")
     skip_if_testthat_parallel()
     cfg <- .onset_config()
     for (md in c("retrospective", "realtime")) {
          a <- est_outbreak_onsets(cfg, mode = md, population = .onset_pop, imputed = "keep", min_size = 1.2)
          b <- est_outbreak_onsets(cfg, mode = md, population = .onset_pop, imputed = "keep", min_size = 1.2,
                                   n_cores = 2)
          expect_gte(nrow(a), 2L)
          expect_identical(b, a)
     }
     # more cores than locations
     expect_identical(est_outbreak_onsets(cfg, population = .onset_pop, n_cores = 64),
                      est_outbreak_onsets(cfg, population = .onset_pop))
})

test_that("warnings and errors carry their location, the same in serial and parallel runs", {
     skip_on_os("windows")
     skip_if_testthat_parallel()
     cfg <- .onset_config()
     real <- calc_outbreak_onset
     # AAA (population 1e6 at the start) warns and then runs; BBB (5e5) fails
     local_mocked_bindings(calc_outbreak_onset = function(cases, week_start, population, ...) {
          if (population[1] == 5e5) stop("broken smoother")
          warning("smoother warning")
          real(cases, week_start, population, ...)
     })
     for (nc in c(1L, 2L)) {
          expect_warning(expect_error(est_outbreak_onsets(cfg, population = .onset_pop, n_cores = nc),
                                      "^BBB: broken smoother$"),
                         "^AAA: smoother warning$")
          expect_warning(x <- est_outbreak_onsets(cfg, population = .onset_pop, locations = "AAA", n_cores = nc),
                         "^AAA: smoother warning$")
          expect_true(all(x$iso_code == "AAA"))
     }
})

test_that("without forking the locations run one after another, with a warning", {
     cfg <- .onset_config()
     serial <- est_outbreak_onsets(cfg, population = .onset_pop)
     local_mocked_bindings(.onset_can_fork = function() FALSE)
     expect_warning(x <- est_outbreak_onsets(cfg, population = .onset_pop, n_cores = 2), "forking")
     expect_identical(x, serial)
     expect_no_warning(est_outbreak_onsets(cfg, population = .onset_pop, n_cores = 1))
})

test_that("a worker that returns nothing or a try-error stops the call with its location", {
     expect_error(MOSAIC:::.onset_collect(list(NULL), "CCC"), "^CCC: the worker process returned no result")
     r <- try(stop("lost worker"), silent = TRUE)
     expect_error(MOSAIC:::.onset_collect(list(r), "CCC"), "^CCC: lost worker$")
     expect_silent(MOSAIC:::.onset_collect(list(list(warnings = character(0))), "CCC"))
})
