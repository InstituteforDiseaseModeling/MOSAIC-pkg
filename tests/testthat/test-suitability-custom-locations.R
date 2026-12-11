# Custom-location (county) support for the psi pipeline (plan-mosaic-county-model
# §4 0.1): compile_suitability_data(locations =, location_parent =), the
# est_suitability country_pool / region_map extensions, and the preallocated
# sequence builder. All keras-free; the end-to-end LSTM smoke on a mixed
# country + county panel lives in test-suitability-custom-locations-e2e.R.

ns <- asNamespace("MOSAIC")

# ---- Verbatim copy of the pre-preallocation builder (v1.3.0) ----------------
# Pins the rewritten .psi_build_sequences() to identical output. Do not edit.
.old_build_sequences <- function(X, y, countries, dates, timesteps = 13L,
                                 max_gap_days = 14L,
                                 country_id_lookup = NULL,
                                 region_for_country = NULL,
                                 cw = NULL,
                                 lead = 0L,
                                 predict_mode = FALSE) {
     dates <- as.Date(dates)
     uniq  <- unique(countries)
     seqs <- list(); ys <- numeric(0); cs <- character(0)
     ds <- as.Date(character(0))
     c_ids <- integer(0); r_ids <- integer(0)
     cw_track <- if (!is.null(cw)) numeric(0) else NULL
     for (iso in uniq) {
          m <- countries == iso
          Xi <- X[m, , drop = FALSE]; yi <- y[m]; di <- dates[m]
          cwi <- if (!is.null(cw)) cw[m] else NULL
          ord <- order(di)
          Xi <- Xi[ord, , drop = FALSE]; yi <- yi[ord]; di <- di[ord]
          if (!is.null(cwi)) cwi <- cwi[ord]
          n <- nrow(Xi)
          cid <- if (!is.null(country_id_lookup)) as.integer(country_id_lookup[[iso]]) else NA_integer_
          rid <- if (!is.null(region_for_country)) as.integer(region_for_country[[iso]]) else NA_integer_
          if (isTRUE(predict_mode)) {
               # Prediction: every input window, target stamped lead weeks after
               # its last input week; no target row needed.
               if (n < timesteps) next
               for (i in timesteps:n) {
                    sub_d <- di[(i - timesteps + 1):i]
                    if (any(as.numeric(diff(sub_d)) > max_gap_days)) next
                    seqs[[length(seqs) + 1]] <- Xi[(i - timesteps + 1):i, , drop = FALSE]
                    ys <- c(ys, NA_real_); cs <- c(cs, iso)
                    ds <- c(ds, di[i] + 7L * as.integer(lead))
                    c_ids <- c(c_ids, cid); r_ids <- c(r_ids, rid)
                    if (!is.null(cwi)) cw_track <- c(cw_track, cwi[i])
               }
               next
          }
          if (n < timesteps + lead) next
          for (i in timesteps:(n - lead)) {
               sub_d <- di[(i - timesteps + 1):i]
               if (any(as.numeric(diff(sub_d)) > max_gap_days)) next
               ti <- i + lead                      # target index (== i when lead = 0)
               # With a lead, the input window and its target must not be
               # separated by a data gap either: require the observed spacing to
               # be within one max_gap_days of the nominal `lead` weeks.
               if (lead > 0L &&
                   as.numeric(di[ti] - di[i]) > (7 * lead + max_gap_days)) next
               seqs[[length(seqs) + 1]] <- Xi[(i - timesteps + 1):i, , drop = FALSE]
               ys <- c(ys, yi[ti]); cs <- c(cs, iso); ds <- c(ds, di[ti])
               c_ids <- c(c_ids, cid); r_ids <- c(r_ids, rid)
               # Per-sequence confidence weight is anchored at the TARGET, which
               # is where y comes from (identical to the old behaviour at lead 0).
               if (!is.null(cwi)) cw_track <- c(cw_track, cwi[ti])
          }
     }
     if (length(seqs) == 0) stop(".psi_build_sequences: no valid sequences built")
     X3 <- array(0, dim = c(length(seqs), timesteps, ncol(X)))
     for (i in seq_along(seqs)) X3[i, , ] <- seqs[[i]]
     list(X = X3, y = ys, countries = cs, dates = ds,
          country_ids = c_ids, region_ids = r_ids,
          cw = cw_track)
}

.mk_seq_input <- function(seed = 1L, n_feat = 4L) {
     set.seed(seed)
     isos <- c("MOZ", "KAA", "UGA")
     rows <- do.call(rbind, lapply(isos, function(iso) {
          dts <- seq(as.Date("2016-01-07"), by = "week", length.out = 60L)
          if (iso == "KAA") dts <- dts[-c(20:22)]      # a 4-week gap: breaks windows
          if (iso == "UGA") dts <- dts[1:10]           # too short for timesteps = 13
          data.frame(iso = iso, date = dts, stringsAsFactors = FALSE)
     }))
     rows <- rows[sample(nrow(rows)), ]                # unsorted input
     X <- matrix(rnorm(nrow(rows) * n_feat), ncol = n_feat)
     list(X = X, y = runif(nrow(rows)), countries = rows$iso, dates = rows$date,
          cw = runif(nrow(rows)),
          cid = c(MOZ = 0L, KAA = 1L, UGA = 2L), rid = c(MOZ = 0L, KAA = 1L, UGA = 1L))
}

test_that("preallocated .psi_build_sequences is identical to the old c()-in-loop builder", {
     for (n_feat in c(1L, 4L)) {
          inp <- .mk_seq_input(n_feat = n_feat)
          for (cfg in list(list(lead = 0L, predict_mode = FALSE, cw = TRUE),
                           list(lead = 3L, predict_mode = FALSE, cw = TRUE),
                           list(lead = 0L, predict_mode = TRUE,  cw = FALSE),
                           list(lead = 5L, predict_mode = TRUE,  cw = TRUE),
                           list(lead = 0L, predict_mode = FALSE, cw = FALSE, ts = 1L))) {
               a <- list(X = inp$X, y = inp$y, countries = inp$countries, dates = inp$dates,
                         timesteps = if (is.null(cfg$ts)) 13L else cfg$ts, max_gap_days = 14L,
                         country_id_lookup = inp$cid, region_for_country = inp$rid,
                         cw = if (cfg$cw) inp$cw else NULL,
                         lead = cfg$lead, predict_mode = cfg$predict_mode)
               expect_identical(do.call(ns$.psi_build_sequences, a),
                                do.call(.old_build_sequences, a),
                                info = sprintf("n_feat=%d lead=%d predict=%s", n_feat,
                                               cfg$lead, cfg$predict_mode))
          }
     }
     # no lookups: ids are NA_integer_ in both
     inp <- .mk_seq_input()
     a <- list(X = inp$X, y = inp$y, countries = inp$countries, dates = inp$dates)
     expect_identical(do.call(ns$.psi_build_sequences, a), do.call(.old_build_sequences, a))
})

test_that(".psi_build_sequences still errors when no window is valid", {
     X <- matrix(0, 5, 2)
     expect_error(ns$.psi_build_sequences(X, rep(0, 5), rep("MOZ", 5),
                                          seq(as.Date("2020-01-02"), by = "week", length.out = 5)),
                  "no valid sequences built")
})

# ---- country_pool ------------------------------------------------------------
test_that(".psi_resolve_pool keeps all_mosaic and adds 'all' and code vectors", {
     panel <- c("UGA", "KAA", "KAB", "NGA", "XYZ")
     expect_identical(ns$.psi_resolve_pool(panel, "all_mosaic"),
                      intersect(panel, MOSAIC::iso_codes_mosaic))
     expect_identical(ns$.psi_resolve_pool(panel, "all"), panel)
     expect_identical(ns$.psi_resolve_pool(panel, "regional"), c("MOZ", "MWI", "TZA", "ZMB", "ZWE"))
     expect_identical(ns$.psi_resolve_pool(panel, "moz_only"), "MOZ")
     expect_identical(ns$.psi_resolve_pool(panel, c("KAA", "UGA")), c("KAA", "UGA"))
     expect_identical(ns$.psi_resolve_pool(panel, "KAB"), "KAB")
     expect_warning(p <- ns$.psi_resolve_pool(panel, c("KAA", "ZZZ")), "not in the panel")
     expect_identical(p, "KAA")
     expect_error(ns$.psi_resolve_pool(panel, "all_mosiac"), "Unknown country_pool")
     expect_error(suppressWarnings(ns$.psi_resolve_pool(panel, c("ZZ1", "ZZ2"))), "none of the supplied")
     expect_error(ns$.psi_resolve_pool(panel, character(0)), "country_pool must be")
})

# ---- region map ----------------------------------------------------------------
test_that("unmapped locations inherit the parent's region only via location_parent", {
     rm5 <- ns$.psi_resolve_region_map("snf_k5")
     d <- data.frame(iso_code = c("KEN", "KAA", "KAB", "ZZZ"),
                     location_parent = c(NA, "KEN", "KEN", "QQQ"), stringsAsFactors = FALSE)
     out <- ns$.psi_inherit_parent_region(rm5, d, c("UGA", "KAA", "KAB", "ZZZ"))
     expect_equal(unname(out[c("KAA", "KAB")]), c("snf_2", "snf_2"))
     expect_false("ZZZ" %in% names(out))                 # parent not mapped: stays unmapped
     expect_identical(out[names(rm5)], rm5)               # existing entries untouched
     d$location_parent <- NULL                            # national panel: no-op
     expect_identical(ns$.psi_inherit_parent_region(rm5, d, c("KAA")), rm5)
})

test_that(".psi_region_map_arg accepts names, named vectors and data frames", {
     expect_identical(ns$.psi_region_map_arg("snf_k5"), ns$.psi_resolve_region_map("snf_k5"))
     expect_null(ns$.psi_region_map_arg("csv"))
     expect_identical(ns$.psi_region_map_arg(NULL), ns$.psi_resolve_region_map("snf_k5"))
     v <- c(KAA = "r1", UGA = "r2")
     expect_identical(ns$.psi_region_map_arg(v), v)
     expect_identical(ns$.psi_region_map_arg(data.frame(iso_code = c("KAA", "UGA"), region = c("r1", "r2"))), v)
     expect_error(ns$.psi_region_map_arg(data.frame(code = "KAA")), "iso_code and region")
     expect_error(ns$.psi_region_map_arg(c(KAA = "r1", KAA = "r2")), "unique names")
     expect_error(ns$.psi_region_map_arg("not_a_map"), "should be one of")
     expect_identical(ns$.psi_region_map_label("snf_k5"), "snf_k5")
     expect_identical(ns$.psi_region_map_label(v), "custom")
})

# ---- compile_suitability_data helpers --------------------------------------
test_that("compile_suitability_data defaults reproduce the national build", {
     fm <- formals(MOSAIC::compile_suitability_data)
     expect_identical(eval(fm$locations, envir = ns), MOSAIC::iso_codes_mosaic)
     expect_null(fm$location_parent)
     src <- paste(deparse(MOSAIC::compile_suitability_data), collapse = "\n")
     expect_false(grepl("%in% iso_codes_mosaic", src, fixed = TRUE))   # every filter uses `locations`
})

test_that(".csd_check_locations validates locations and cleans the parent map", {
     expect_null(ns$.csd_check_locations(c("UGA", "KAA")))
     expect_error(ns$.csd_check_locations(character(0)), "non-empty")
     expect_error(ns$.csd_check_locations(c("UGA", "UGA")), "duplicated")
     expect_error(ns$.csd_check_locations("UGA", c("KEN")), "named character")
     expect_error(ns$.csd_check_locations("KAA", c(KAA = NA_character_)), "named character")
     expect_message(p <- ns$.csd_check_locations(c("KAA", "UGA"), c(KAA = "KEN", KZZ = "KEN")),
                    "not in `locations` ignored")
     expect_identical(p, c(KAA = "KEN"))
})

test_that(".csd_locations_table is a plain filter without parents and inherits with them", {
     tab <- data.frame(iso_code = c("KEN", "KEN", "UGA", "NGA"), year = c(2019, 2020, 2020, 2020),
                       GDP = c(1, 2, 3, 4), stringsAsFactors = FALSE)
     plain <- suppressMessages(ns$.csd_locations_table(tab, c("UGA", "KAA"), NULL))
     expect_identical(plain, tab[tab$iso_code %in% c("UGA", "KAA"), ])
     expect_message(ns$.csd_locations_table(tab, c("UGA", "KAA"), NULL), "no rows for 1 location")
     msgs <- testthat::capture_messages(
          inh <- ns$.csd_locations_table(tab, c("UGA", "KAA", "KAB"), c(KAA = "KEN", KAB = "QQQ"), "GDP"))
     expect_true(any(grepl("1 location\\(s\\) inherit their parent's rows \\(KAA<-KEN\\)", msgs)))
     expect_true(any(grepl("no rows for 1 location\\(s\\).*KAB", msgs)))
     expect_equal(inh$GDP[inh$iso_code == "KAA"], c(1, 2))
     expect_false("KAB" %in% inh$iso_code)                # parent absent from the table
     expect_false("KEN" %in% inh$iso_code)                # the parent itself is not added
     expect_identical(ns$.csd_locations_table(tab, c("UGA", "NGA")), tab[3:4, ])
})

test_that(".csd_who_region gives county codes the parent's WHO region", {
     expect_identical(ns$.csd_who_region(c("KEN", "NGA")), MOSAIC::get_who_region(c("KEN", "NGA")))
     expect_warning(r <- ns$.csd_who_region(c("UGA", "KAA")), "no WHO region")
     expect_identical(r, c("East Africa", "Unknown"))
     r2 <- suppressMessages(ns$.csd_who_region(c("UGA", "KAA", "KAA"), c(KAA = "KEN")))
     expect_identical(r2, rep("East Africa", 3))
})

# ---- per-location population in target D ------------------------------------
test_that("target D uses each location's own population and the 5-case floor", {
     dts <- seq(as.Date("2020-01-02"), by = "week", length.out = 100L)
     mk <- function(iso, pop, cases) data.frame(iso_code = iso, date = dts, cases = cases,
                                                total_population = pop, stringsAsFactors = FALSE)
     # small county: at most 3 cases/week, so its p99 rate sits below the
     # 5-cases/week-equivalent floor and the floor anchors the target
     small <- mk("KAA", 9e5, c(rep(0, 90), 1, 2, 3, rep(0, 7)))
     big   <- mk("KAB", 4.4e6, c(rep(0, 50), seq(10, 500, length.out = 50)))
     d <- rbind(small, big); d$rate <- d$cases / d$total_population * 1e5
     out <- ns$.csd_response_targets(d, rep(TRUE, nrow(d)), c("KAA", "KAB"))
     D <- out$target_D_rate_per_country_floored
     floor_rate <- 5 / 9e5 * 1e5
     s <- out$iso_code == "KAA"
     expect_equal(D[s][91], log1p(1 / 9e5 * 1e5) / log1p(floor_rate))
     expect_true(all(D[s] < 1))                          # nothing reaches the floor
     # the same county with one 5-case week saturates exactly at the floor
     small$cases[95] <- 5; d2 <- rbind(small, big); d2$rate <- d2$cases / d2$total_population * 1e5
     D2 <- ns$.csd_response_targets(d2, rep(TRUE, nrow(d2)), c("KAA", "KAB"))$target_D_rate_per_country_floored
     expect_equal(D2[d2$iso_code == "KAA"][95], 1)
     # a big outbreak county is anchored on its own p99, not the floor
     b <- out$iso_code == "KAB"
     p99 <- stats::quantile(big$cases / 4.4e6 * 1e5, 0.99)
     expect_gt(p99, 5 / 4.4e6 * 1e5)
     expect_equal(max(D[b]), 1)
     expect_lt(stats::median(D[b][51:100]), 1)
})

# ---- .psi_build_data on a mixed country + county panel ------------------------
.mk_mixed_panel <- function() {
     set.seed(7)
     feats <- MOSAIC::MINFEAT_V7_3_FEATURE_SET
     dts <- seq(as.Date("2015-01-01"), by = "week", length.out = 160L)
     codes <- c(UGA = NA, NGA = NA, KAA = "KEN", KAB = "KEN")
     d <- do.call(rbind, lapply(names(codes), function(iso) {
          z <- data.frame(iso_code = iso, date = dts, stringsAsFactors = FALSE)
          z$cases <- stats::rpois(nrow(z), 2)
          z$target_D_rate_per_country_floored <- pmin(1, z$cases / 6)
          z$region <- if (iso == "NGA") "West Africa" else "East Africa"
          z$location_parent <- unname(codes[iso])
          z$confidence_weight <- 1
          z
     }))
     X <- matrix(stats::rnorm(nrow(d) * length(feats)), ncol = length(feats),
                 dimnames = list(NULL, feats))
     d <- cbind(d, as.data.frame(X))
     d$year <- as.integer(format(d$date, "%G")); d$week <- as.integer(format(d$date, "%V"))
     csv <- tempfile(fileext = ".csv")
     utils::write.csv(d, csv, row.names = FALSE)
     list(csv = csv, feats = feats)
}

.bd <- function(p, ...) suppressWarnings(ns$.psi_build_data(
     source_csv = p$csv, cutoff_date = "2017-06-01", fit_date_start = "2015-01-01",
     pred_date_stop = "2018-01-01", features = p$feats, timesteps = 13L,
     split_params = list(rw_step_months = 1L, rw_test_months = 5L, rw_subsample = 6L, rw_gap_weeks = 4L),
     response_var = "target_D_rate_per_country_floored", verbose = FALSE, ...))

test_that(".psi_build_data pools counties with country_pool = 'all' and a code vector", {
     p <- .mk_mixed_panel(); on.exit(unlink(p$csv))
     b_def <- .bd(p, region_map = ns$.psi_resolve_region_map("snf_k5"))
     expect_setequal(b_def$encoders$iso_list, c("NGA", "UGA"))    # all_mosaic default: no counties
     b_all <- .bd(p, region_map = ns$.psi_resolve_region_map("snf_k5"), country_pool = "all")
     expect_setequal(b_all$encoders$iso_list, c("KAA", "KAB", "NGA", "UGA"))
     expect_true(all(c("KAA", "KAB") %in% b_all$countries_pred))
     # counties inherit KEN's snf_k5 region (snf_2), shared with UGA
     expect_equal(unname(b_all$encoders$iso_to_region[c("KAA", "KAB", "UGA", "NGA")]),
                  c("snf_2", "snf_2", "snf_2", "snf_3"))
     expect_identical(b_all$encoders$region_for_country[["KAA"]], b_all$encoders$region_for_country[["UGA"]])
     b_vec <- .bd(p, region_map = ns$.psi_resolve_region_map("snf_k5"), country_pool = c("KAA", "UGA"))
     expect_setequal(b_vec$encoders$iso_list, c("KAA", "UGA"))
})

test_that("region_map = 'csv' uses the panel region column for counties", {
     p <- .mk_mixed_panel(); on.exit(unlink(p$csv))
     b <- .bd(p, region_map = NULL, country_pool = "all")
     expect_equal(unname(b$encoders$iso_to_region[c("KAA", "NGA")]), c("East Africa", "West Africa"))
     expect_equal(b$encoders$n_regions, 2L)
})

test_that("target_iso outside the pool leaves obs_target empty and changes nothing else", {
     p <- .mk_mixed_panel(); on.exit(unlink(p$csv))
     b1 <- .bd(p, country_pool = "all", target_iso = "MOZ")
     b2 <- .bd(p, country_pool = "all", target_iso = "KAA")
     expect_equal(nrow(b1$obs_target), 0L)
     expect_gt(nrow(b2$obs_target), 0L)
     drop <- c("obs_target", "target_iso")
     expect_identical(b1[setdiff(names(b1), drop)], b2[setdiff(names(b2), drop)])
})

test_that("fit-date auto-detection honours the pooled location set", {
     src <- paste(deparse(ns$.est_suitability_lstm_v2), collapse = "\n")
     expect_true(grepl(".psi_resolve_pool(unique(dd$iso_code)", src, fixed = TRUE))
     expect_false(grepl("dd$iso_code %in% MOSAIC::iso_codes_mosaic", src, fixed = TRUE))
})

# ---- prediction-only context window (pred_date_start < fit_date_start) --------
.bdc <- function(p, fit_date_start, pred_date_start = NULL, response_var = "target_D_rate_per_country_floored")
     suppressWarnings(ns$.psi_build_data(
          source_csv = p$csv, cutoff_date = "2017-06-01", fit_date_start = fit_date_start,
          pred_date_stop = "2018-01-01", pred_date_start = pred_date_start, features = p$feats,
          timesteps = 13L, country_pool = "all",
          split_params = list(rw_step_months = 1L, rw_test_months = 5L, rw_subsample = 6L, rw_gap_weeks = 4L),
          use_confidence_weight = TRUE, response_var = response_var, verbose = FALSE))

test_that("pred_date_start on/after fit_date_start (or NULL) reproduces the bundle exactly", {
     p <- .mk_mixed_panel(); on.exit(unlink(p$csv))
     b0 <- .bdc(p, "2015-06-01")
     expect_identical(.bdc(p, "2015-06-01", "2015-06-01"), b0)
     expect_identical(.bdc(p, "2015-06-01", "2016-01-01"), b0)
     expect_identical(ns$.psi_context_start("2015-06-01", NULL), as.Date("2015-06-01"))
     expect_identical(ns$.psi_context_start("2015-06-01", "2015-04-01", 13L), as.Date("2015-04-01") - 91L)
})

test_that("context rows reach prediction only: training, scaling, anchors and RW pool unchanged", {
     p <- .mk_mixed_panel(); on.exit(unlink(p$csv))
     for (rv in c("target_D_rate_per_country_floored", "transmission_intensity")) {
          b0 <- .bdc(p, "2015-06-01", response_var = rv)
          bc <- .bdc(p, "2015-06-01", "2015-04-01", response_var = rv)
          for (k in c("X_train", "y_train", "country_ids_train", "region_ids_train",
                      "confidence_weight_train", "scaler_center", "scaler_scale", "cases_99th",
                      "rw_steps", "encoders", "features", "cutoff_date", "fit_date_start"))
               expect_identical(bc[[k]], b0[[k]], info = paste(rv, k))
          pc <- bc$pool_data; p0 <- b0$pool_data
          expect_identical(pc$dates, p0$dates)
          expect_identical(pc$intensity, p0$intensity)
          expect_identical(as.vector(pc$X), as.vector(p0$X)); expect_identical(dim(pc$X), dim(p0$X))
          expect_gte(min(pc$dates), as.Date("2015-06-01"))
          # prediction grid now starts before fit_date_start (and its post-fit
          # part is the original grid)
          expect_lt(min(bc$dates_pred), as.Date("2015-06-01"))
          expect_lte(min(bc$dates_pred), as.Date("2015-04-09"))
          post <- bc$dates_pred >= min(b0$dates_pred)
          expect_identical(bc$dates_pred[post], b0$dates_pred)
          expect_identical(bc$X_pred[post, , , drop = FALSE], b0$X_pred)
          expect_lt(min(bc$obs_all$date), as.Date("2015-06-01"))
     }
})
