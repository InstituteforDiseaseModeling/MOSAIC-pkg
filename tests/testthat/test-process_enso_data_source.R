test_that("process_enso_data switches between bom and nmme sources", {

     # Build a minimal fake enso-data repo with both sources compiled.
     repo <- withr::local_tempdir()
     out  <- withr::local_tempdir()

     make_source <- function(src_dir, src_tag, latest_rel, with_model, vadj) {
          comp <- file.path(repo, "downloads", src_dir, latest_rel, "compiled")
          dir.create(comp, recursive = TRUE, showWarnings = FALSE)
          writeLines(latest_rel, file.path(repo, "downloads", src_dir, "LATEST"))
          for (freq in c("daily", "weekly", "monthly")) {
               d <- data.frame(
                    variable    = c("ENSO34", "ENSO34"),
                    year        = c(2026L, 2026L),
                    month       = c(6L, 7L),
                    month_name  = c("June", "July"),
                    value_org   = vadj + 0.10,
                    value_adj   = vadj,
                    data_source = c("observed", "forecast"),
                    date_start  = c("2026-06-01", "2026-07-01"),
                    date_stop   = c("2026-06-30", "2026-07-31"),
                    stringsAsFactors = FALSE
               )
               if (with_model) d$model <- c("", "ENSMEAN")
               utils::write.csv(
                    d,
                    file.path(comp, paste0("compiled_ENSO_", src_tag, "_", freq, ".csv")),
                    row.names = FALSE
               )
          }
     }

     make_source("bom",  "BOM",  "2026/2026-06-01", with_model = FALSE, vadj = c(1.10, 1.25))
     make_source("nmme", "NMME", "2026/2026-06-08", with_model = TRUE,  vadj = c(2.10, 2.25))

     PATHS <- list(ENSO_DATA_REPO = repo, DATA_ENSO = out)

     # Default source is NMME (v0.55.5): reads compiled_ENSO_NMME_* and drops the
     # extra `model` provenance column. The fixture's June ENSO34 row is labelled
     # observed without a model, i.e. BOM's relative index, which is flagged.
     expect_warning(process_enso_data(PATHS), "relative indices")
     nmme_weekly <- utils::read.csv(file.path(out, "enso_weekly.csv"),
                                    stringsAsFactors = FALSE)
     expect_equal(nmme_weekly$value, c(2.10, 2.25))         # NMME values, value_adj renamed
     expect_false("value_adj" %in% names(nmme_weekly))
     expect_false("model" %in% names(nmme_weekly))

     # Explicit BOM source (legacy): reads compiled_ENSO_BOM_*; identical schema.
     expect_warning(process_enso_data(PATHS, source = "bom"), "relative indices")
     bom_weekly <- utils::read.csv(file.path(out, "enso_weekly.csv"),
                                   stringsAsFactors = FALSE)
     expect_equal(bom_weekly$value, c(1.10, 1.25))          # BOM values
     expect_false("model" %in% names(bom_weekly))
     expect_setequal(names(nmme_weekly), names(bom_weekly))

     # Unknown source is rejected.
     expect_error(process_enso_data(PATHS, source = "iri"))

     # Missing source LATEST gives an informative error.
     PATHS_bad <- list(ENSO_DATA_REPO = withr::local_tempdir(), DATA_ENSO = out)
     expect_error(process_enso_data(PATHS_bad, source = "nmme"),
                  "Cannot find LATEST")
})

# An NMME compile in a fake enso-data repo, shaped like enso-data 3ff888b (the
# November 2026 compile, whose Nino anchors for 2026-11-01 came from BOM).
.enso_nmme_fixture <- function(nov_source = "observed", freqs = c("daily", "weekly", "monthly")) {
     repo <- withr::local_tempdir(.local_envir = parent.frame())
     comp <- file.path(repo, "downloads", "nmme", "2026", "2026-11-08", "compiled")
     dir.create(comp, recursive = TRUE)
     writeLines("2026/2026-11-08", file.path(repo, "downloads", "nmme", "LATEST"))
     tables <- list(
          daily = data.frame(
               date = c("2026-10-01", "2026-11-01", "2026-11-15", "2026-12-01", "2026-11-01", "2026-12-01"),
               year = 2026L, month = c(10L, 11L, 11L, 12L, 11L, 12L), month_name = "x", week = 1L, doy = 1L,
               variable = c("ENSO4", "ENSO4", "ENSO4", "ENSO4", "IOD", "ENSO3"),
               value_org = 0, value_adj = c(1.62, 0.64, 1.30, 2.12, 0.83, 3.87),
               data_source = c("historical", nov_source, nov_source, "forecast", "observed", "observed"),
               model = c("", "", "", "ENSMEAN", "", "ENSMEAN")),
          weekly = data.frame(
               variable = c("ENSO4", "ENSO4", "IOD"), year = 2026L, week = c(45L, 49L, 45L),
               value_org = 0, value_adj = c(0.84, 2.10, 0.80),
               data_source = c(nov_source, "forecast", "observed"),
               date_start = c("2026-11-02", "2026-11-30", "2026-11-02"),
               date_stop = c("2026-11-08", "2026-12-06", "2026-11-08"), model = c("", "ENSMEAN", "")),
          monthly = data.frame(
               variable = "ENSO4", year = 2026L, month = c(11L, 12L), month_name = c("November", "December"),
               value_org = 0, value_adj = c(1.36, 2.03), data_source = c(nov_source, "forecast"),
               date_start = c("2026-11-01", "2026-12-01"), date_stop = c("2026-11-30", "2026-12-31"),
               model = c("", "ENSMEAN")))
     for (f in freqs) utils::write.csv(tables[[f]], file.path(comp, sprintf("compiled_ENSO_NMME_%s.csv", f)),
                                       row.names = FALSE)
     list(ENSO_DATA_REPO = repo, DATA_ENSO = withr::local_tempdir(.local_envir = parent.frame()))
}

test_that("process_enso_data warns about BOM relative Nino rows, naming the indices and dates", {
     P <- .enso_nmme_fixture()
     w <- expect_warning(suppressMessages(process_enso_data(P)), "relative indices")
     msg <- conditionMessage(w)
     expect_match(msg, "ENSO4 2026-11-01 to 2026-11-30", fixed = TRUE)
     expect_match(msg, "nmme_gapfill_anchor_E.py", fixed = TRUE)
     expect_no_match(msg, "IOD")     # BOM's IOD is not a relative index
     expect_no_match(msg, "ENSO3")   # labelled observed, but carries an NMME model
     # the rows are written unchanged
     d <- utils::read.csv(file.path(P$DATA_ENSO, "enso_daily.csv"))
     expect_equal(d$value[d$variable == "ENSO4" & d$date == "2026-11-01"], 0.64)
     expect_true(all(file.exists(file.path(P$DATA_ENSO, sprintf("enso_%s.csv", c("daily", "weekly", "monthly"))))))
})

test_that("process_enso_data does not warn when the Nino record is NOAA's", {
     P <- .enso_nmme_fixture(nov_source = "historical")
     expect_no_warning(suppressMessages(process_enso_data(P)))
})

test_that("process_enso_data stops without writing anything when a compiled frequency is missing", {
     P <- .enso_nmme_fixture(freqs = c("daily", "monthly"))
     expect_error(suppressMessages(process_enso_data(P)),
                  "Missing NMME compiled file\\(s\\).*compiled_ENSO_NMME_weekly\\.csv")
     expect_false(any(file.exists(file.path(P$DATA_ENSO, sprintf("enso_%s.csv", c("daily", "weekly", "monthly"))))))
})
