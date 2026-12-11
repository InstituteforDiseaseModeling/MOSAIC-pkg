# process_EMDAT_data(admin_level = 1): sub-national flood/cyclone panels keyed
# by an admin lookup (GADM gids, GAUL codes/names, national nodes). Synthetic
# CSV extract in the download_EMDAT_data() shape with fake location codes.

.cl_emdat_csv <- function() {
  ev <- data.frame(
    `DisNo.` = c("E1", "E2", "E3", "E4", "E5", "E6"),
    ISO = c("KEN", "KEN", "KEN", "KEN", "UGA", "MOZ"),
    `Disaster Type` = c("Flood", "Flood", "Flood", "Flood", "Flood", "Storm"),
    `Disaster Subtype` = c("Riverine flood", "Flash flood", "Flood (General)", "Riverine flood",
                           "Riverine flood", "Tropical cyclone"),
    `Start Year` = c(2015, 2016, 2017, 2018, 2015, 2019),
    `Start Month` = c(5, 4, 3, 10, 5, 3), `Start Day` = c(4, 11, 6, 1, 11, 14),
    `End Year` = c(2015, 2016, 2017, 2018, 2015, 2019),
    `End Month` = c(5, 4, 3, 10, 5, 3), `End Day` = c(10, 24, 12, 7, 17, 20),
    `Total Affected` = c(3000, 1000, 500, 100, 200, 9000),
    `Total Deaths` = c(10, 4, NA, 0, 1, 50),
    # E1: GADM gid_2 (rolls up to KEN.1_1) + gid_1 KEN.2_1; E2: GAUL code only;
    # E3: GAUL name of a province (one-to-many); E4: nothing (unmatched)
    `GADM Admin Units` = c('[{"gid_2":"KEN.1.2_1","name_2":"Sub A"},{"gid_1":"KEN.2_1","name_1":"Beta"}]',
                           NA, NA, NA, NA, NA),
    `Admin Units` = c('[{"adm2_code":111,"adm2_name":"Old A"}]', '[{"adm2_code":333,"adm2_name":"Old C"}]',
                      '[{"adm1_code":900,"adm1_name":"Big Province"}]', NA, NA, NA),
    check.names = FALSE, stringsAsFactors = FALSE)
  ev
}

.cl_emdat_paths <- function(envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  raw <- file.path(root, "raw"); dir.create(raw)
  utils::write.csv(.cl_emdat_csv(), file.path(raw, "public_emdat_2099-01-01.csv"), row.names = FALSE, na = "")
  list(DATA_EMDAT_RAW = raw, DATA_EMDAT = file.path(root, "out"))
}

.cl_lookup <- data.frame(
  iso_code      = c("KEN", "KEN", "KEN", "KEN", "KEN", "UGA"),
  location_code = c("XAA", "XAB", "XAC", "XAB", "XAC", "UGA"),
  gadm_gid      = c("KEN.1_1", "KEN.2_1", "KEN.3_1", NA, NA, NA),
  gaul_code     = c(NA, NA, "333", NA, NA, NA),
  gaul_name     = c(NA, NA, NA, "big province", "BIG PROVINCE", NA),
  stringsAsFactors = FALSE)

test_that("admin_level = 1 writes a location-week panel in the country schema", {
  P <- .cl_emdat_paths()
  res <- suppressMessages(process_EMDAT_data(P, admin_level = 1, admin_lookup = .cl_lookup,
                                             admin_label = "county"))
  fl <- utils::read.csv(res[["flood"]], stringsAsFactors = FALSE)
  expect_named(fl, c("iso_code", "year", "week", "date_start", "date_stop", "emdat_flood_active",
                     "emdat_flood_new", "emdat_flood_affected", "emdat_flood_deaths"))
  expect_setequal(unique(fl$iso_code), c("XAA", "XAB", "XAC", "UGA"))
  expect_true(file.exists(file.path(P$DATA_EMDAT, "cyclones_county_weekly.csv")))
  expect_false(file.exists(file.path(P$DATA_EMDAT, "floods_country_weekly.csv")))
  new <- tapply(fl$emdat_flood_new, fl$iso_code, sum)
  # E1 -> XAA (gid_2 parent) + XAB; E2 -> XAC (GAUL code); E3 -> XAB + XAC (province);
  # E4 unmatched -> all keyed KEN locations; E5 -> national node UGA
  expect_equal(as.numeric(new[c("XAA", "XAB", "XAC", "UGA")]), c(2, 3, 3, 1))
  # E1's 3000 affected are split equally over its two locations
  w <- fl$year == 2015 & fl$week == 19
  expect_equal(fl$emdat_flood_affected[w & fl$iso_code == "XAA"], log1p(1500))
  expect_equal(fl$emdat_flood_affected[w & fl$iso_code == "UGA"], 0)
  m <- utils::read.csv(res[["event_map"]], stringsAsFactors = FALSE)
  src <- stats::setNames(m$match_source, m$DisNo)
  expect_equal(unname(src[c("E1", "E2", "E3", "E4", "E5")]),
               c("gadm", "gaul_code", "gaul_name", "unmatched_all", "national"))
  expect_false("E6" %in% m$DisNo)   # MOZ is not in the lookup
})

test_that("unmatched = 'drop' leaves events without a matching admin unit out", {
  P <- .cl_emdat_paths()
  res <- suppressMessages(process_EMDAT_data(P, admin_level = 1, admin_lookup = .cl_lookup,
                                             unmatched = "drop"))
  expect_true(file.exists(file.path(P$DATA_EMDAT, "floods_admin1_weekly.csv")))
  fl <- utils::read.csv(res[["flood"]])
  new <- tapply(fl$emdat_flood_new, fl$iso_code, sum)
  expect_equal(as.numeric(new[c("XAA", "XAB", "XAC")]), c(1, 2, 2))
})

test_that("the sub-national grid matches the country panel grid; default still writes country panels", {
  P <- .cl_emdat_paths()
  suppressMessages(process_EMDAT_data(P))
  cf <- utils::read.csv(file.path(P$DATA_EMDAT, "floods_country_weekly.csv"))
  expect_setequal(unique(cf$iso_code), MOSAIC::iso_codes_mosaic)
  res <- suppressMessages(process_EMDAT_data(P, admin_level = 1, admin_lookup = .cl_lookup))
  fl <- utils::read.csv(res[["flood"]])
  expect_identical(sort(unique(fl$date_start)), sort(unique(cf$date_start)))
  # the national node equals the country panel row for row
  u_cf <- cf[cf$iso_code == "UGA", ]; u_fl <- fl[fl$iso_code == "UGA", ]
  rownames(u_cf) <- rownames(u_fl) <- NULL
  expect_equal(u_fl, u_cf)
})

test_that("a malformed lookup is rejected", {
  P <- .cl_emdat_paths()
  expect_error(process_EMDAT_data(P, admin_level = 1), "admin_lookup")
  expect_error(process_EMDAT_data(P, admin_level = 1,
                                  admin_lookup = data.frame(iso_code = "KEN", location_code = "XAA")),
               "at least one of")
  expect_error(process_EMDAT_data(P, admin_level = 2, admin_lookup = .cl_lookup), "admin_level")
})

test_that("GADM parent walk drops one level at a time", {
  expect_equal(MOSAIC:::.emdat_gadm_parent("KEN.1.2_1"), "KEN.1_1")
  expect_equal(MOSAIC:::.emdat_gadm_parent("KEN.1.2.3_1"), "KEN.1.2_1")
  expect_true(is.na(MOSAIC:::.emdat_gadm_parent("KEN.1_1")))
})
