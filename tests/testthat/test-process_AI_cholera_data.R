test_that("process_AI_cholera_data applies keep-and-weight filter, reformats, strips CRLF", {
  tmp  <- tempfile("aitest"); dir.create(tmp)
  repo <- file.path(tmp, "repo")
  outd <- file.path(tmp, "out")
  ddir <- file.path(repo, "data", "MOZ"); dir.create(ddir, recursive = TRUE)

  ws <- seq(as.Date("2020-06-01"), by = "week", length.out = 5)  # Mondays
  df <- data.frame(
    iso_code  = "MOZ",
    year      = 2020,
    iso_week  = as.integer(format(ws, "%V")),
    week_start = as.character(ws),
    week_end   = as.character(ws + 6),
    sCh       = c(10, 5, 0, 3, 99),
    deaths    = c(1, 0, 0, 0, 9),
    source    = c("WHO", "JHU", "AI", "AI", "JHU"),  # collection-method tag (should be ignored)
    confidence_weight = c(0.9, 0.5, 0.8, 0.5, 0.5),
    disaggregation_method = c("observed", "fourier_country_k2", "documented_zero",
                              "assumed_zero", "fourier_regional_East Africa_k5"),
    stringsAsFactors = FALSE
  )
  # Write with CRLF line endings to mimic the real AI repo files.
  con <- file(file.path(ddir, "cholera_weekly_MOZ.csv"), "wb")
  write.table(df, con, row.names = FALSE, sep = ",", eol = "\r\n", qmethod = "double")
  close(con)

  PATHS <- list(AI_CHOLERA_REPO = repo, DATA_AI_WEEKLY = outd)
  res <- process_AI_cholera_data(PATHS)

  # assumed_zero dropped (row 4); the other 4 kept
  expect_equal(nrow(res), 4L)
  expect_false(any(res$disaggregation_method == "assumed_zero"))
  expect_true(all(c("observed", "documented_zero", "fourier_country_k2",
                    "fourier_regional_East Africa_k5") %in% res$disaggregation_method))

  # CRLF stripped from the last column
  expect_false(any(grepl("\r", res$disaggregation_method)))

  # schema matches WHO/JHU + the 2 AI columns; collection-method `source` NOT emitted
  expect_setequal(names(res),
    c("iso_code", "country", "year", "week", "cases", "deaths",
      "date_start", "date_stop", "month", "confidence_weight", "disaggregation_method"))
  expect_false("source" %in% names(res))

  # column mapping
  expect_true(is.numeric(res$confidence_weight))
  expect_true(all(res$confidence_weight > 0 & res$confidence_weight <= 1))
  expect_equal(res$cases[res$week == as.integer(format(ws[1], "%V"))], 10)  # sCh -> cases
  expect_true(all(res$country == "Mozambique"))
  expect_s3_class(res$date_start, "Date")

  # output file written
  expect_true(file.exists(file.path(outd, "cholera_country_weekly_processed.csv")))
})

test_that("process_AI_cholera_data keeps inferred zeros with their weight and drops unknown methods (v1.0.1)", {
  tmp  <- withr::local_tempdir()
  repo <- file.path(tmp, "repo"); ddir <- file.path(repo, "data", "UGA"); dir.create(ddir, recursive = TRUE)
  ws <- seq(as.Date("2026-06-01"), by = "week", length.out = 4)
  df <- data.frame(iso_code = "UGA", year = 2026, iso_week = as.integer(format(ws, "%V")),
                   week_start = as.character(ws), week_end = as.character(ws + 6),
                   sCh = c(0, 0, 0, 4), deaths = 0, source = "AI",
                   confidence_weight = c(0.6, 0.45, 0.5, 0.9),
                   disaggregation_method = c("inferred_zero", "inferred_zero", "not_a_method", "observed"),
                   stringsAsFactors = FALSE)
  utils::write.csv(df, file.path(ddir, "cholera_weekly_UGA.csv"), row.names = FALSE)
  res <- process_AI_cholera_data(list(AI_CHOLERA_REPO = repo, DATA_AI_WEEKLY = file.path(tmp, "out")))
  expect_equal(nrow(res), 3L)
  expect_equal(sum(res$disaggregation_method == "inferred_zero"), 2L)
  expect_false(any(res$disaggregation_method == "not_a_method"))
  iz <- res[res$disaggregation_method == "inferred_zero", ]
  expect_equal(iz$cases, c(0, 0))
  expect_equal(iz$confidence_weight, c(0.6, 0.45))
})

test_that("process_AI_cholera_data errors when the repo data dir is missing", {
  PATHS <- list(AI_CHOLERA_REPO = tempfile("nope"), DATA_AI_WEEKLY = tempfile("out"))
  expect_error(process_AI_cholera_data(PATHS), "not found")
})

test_that("process_AI_cholera_data drops non-MOSAIC pilot countries (NPL) with a message", {
  tmp  <- withr::local_tempdir()
  repo <- file.path(tmp, "repo")
  ws <- seq(as.Date("2024-06-03"), by = "week", length.out = 3)
  mk <- function(iso) data.frame(iso_code = iso, year = 2024,
                                 iso_week = as.integer(format(ws, "%V")),
                                 week_start = as.character(ws), week_end = as.character(ws + 6),
                                 sCh = c(5, 7, 9), deaths = 0, source = "AI",
                                 confidence_weight = 0.9, disaggregation_method = "observed",
                                 stringsAsFactors = FALSE)
  for (iso in c("MOZ", "NPL")) {
    d <- file.path(repo, "data", iso); dir.create(d, recursive = TRUE)
    utils::write.csv(mk(iso), file.path(d, sprintf("cholera_weekly_%s.csv", iso)), row.names = FALSE)
  }
  # A confirmed-case pilot series also matches the file pattern; it has no sCh
  # column, so read_one() skips it before the country guard is even reached.
  utils::write.csv(data.frame(iso_code = "NPL", year = 2024, iso_week = 23, week_start = "2024-06-03",
                              week_end = "2024-06-09", cCh = 3, deaths = 0, source = "AI",
                              confidence_weight = 0.9, disaggregation_method = "observed"),
                   file.path(repo, "data", "NPL", "cholera_weekly_confirmed_NPL.csv"), row.names = FALSE)

  expect_message(
    res <- process_AI_cholera_data(list(AI_CHOLERA_REPO = repo, DATA_AI_WEEKLY = file.path(tmp, "out"))),
    "non-MOSAIC country code\\(s\\): NPL")
  expect_equal(unique(res$iso_code), "MOZ")
  expect_equal(nrow(res), 3L)
})

test_that("process_AI_cholera_data output is unchanged by the presence of a pilot file", {
  tmp  <- withr::local_tempdir()
  repo <- file.path(tmp, "repo")
  ws <- seq(as.Date("2024-06-03"), by = "week", length.out = 3)
  d <- file.path(repo, "data", "MOZ"); dir.create(d, recursive = TRUE)
  utils::write.csv(data.frame(iso_code = "MOZ", year = 2024, iso_week = as.integer(format(ws, "%V")),
                              week_start = as.character(ws), week_end = as.character(ws + 6),
                              sCh = c(5, 7, 9), deaths = 0, source = "AI", confidence_weight = 0.9,
                              disaggregation_method = "observed", stringsAsFactors = FALSE),
                   file.path(d, "cholera_weekly_MOZ.csv"), row.names = FALSE)
  before <- suppressMessages(process_AI_cholera_data(list(AI_CHOLERA_REPO = repo, DATA_AI_WEEKLY = file.path(tmp, "o1"))))
  n <- file.path(repo, "data", "NPL"); dir.create(n)
  utils::write.csv(data.frame(iso_code = "NPL", year = 2024, iso_week = 23, week_start = "2024-06-03",
                              week_end = "2024-06-09", sCh = 50, deaths = 0, source = "AI",
                              confidence_weight = 0.9, disaggregation_method = "observed"),
                   file.path(n, "cholera_weekly_NPL.csv"), row.names = FALSE)
  after <- suppressMessages(process_AI_cholera_data(list(AI_CHOLERA_REPO = repo, DATA_AI_WEEKLY = file.path(tmp, "o2"))))
  expect_identical(before, after)
  expect_identical(readLines(file.path(tmp, "o1", "cholera_country_weekly_processed.csv")),
                   readLines(file.path(tmp, "o2", "cholera_country_weekly_processed.csv")))
})

test_that("process_AI_cholera_data stops on a week_start that is not a Monday", {
  # The surveillance combiner keys weeks on their Monday; a midpoint-keyed AI file
  # (Thursdays) would otherwise lose every week there.
  tmp  <- withr::local_tempdir()
  repo <- file.path(tmp, "repo"); d <- file.path(repo, "data", "MOZ"); dir.create(d, recursive = TRUE)
  thu <- seq(as.Date("2024-06-06"), by = "week", length.out = 3)
  utils::write.csv(data.frame(iso_code = "MOZ", year = 2024, iso_week = as.integer(format(thu, "%V")),
                              week_start = as.character(thu), week_end = as.character(thu + 6),
                              sCh = c(5, 7, 9), deaths = 0, source = "AI", confidence_weight = 0.9,
                              disaggregation_method = "observed", stringsAsFactors = FALSE),
                   file.path(d, "cholera_weekly_MOZ.csv"), row.names = FALSE)
  out <- file.path(tmp, "out")
  expect_error(process_AI_cholera_data(list(AI_CHOLERA_REPO = repo, DATA_AI_WEEKLY = out)),
               "3 AI row\\(s\\) have a week_start that is not a Monday \\(country code\\(s\\): MOZ; first: 2024-06-06\\)")
  expect_false(file.exists(file.path(out, "cholera_country_weekly_processed.csv")))
})
