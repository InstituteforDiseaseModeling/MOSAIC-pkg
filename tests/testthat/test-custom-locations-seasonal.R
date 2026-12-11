# Custom-locations path of est_seasonal_dynamics(): `locations` and `polygons`
# replace iso_codes_mosaic and the AFRICA_ADM0 / <iso>_ADM0.shp reads. A
# location with too few case weeks is inferred from a neighbour instead of
# crashing, and nothing is written to PATHS$DOCS_TABLES.

skip_if_not_installed("arrow")
skip_if_not_installed("sf")
skip_if_not_installed("minpack.lm")
skip_if_not_installed("FNN")

.cl_season_setup <- function(envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  for (d in c("climate", "weekly", "input", "docs")) dir.create(file.path(root, d))
  days <- seq(as.Date("2015-01-01"), as.Date("2019-12-31"), by = "day")
  doy <- as.numeric(format(days, "%j"))
  set.seed(4)
  # three locations with phase-shifted rainy seasons; XAC rains like XAB
  phase <- c(XAA = 0, XAB = 150, XAC = 160)
  for (loc in names(phase)) {
    v <- pmax(0, 5 + 5 * cos(2 * pi * (doy - phase[[loc]]) / 365) + stats::rnorm(length(days), 0, 0.5))
    arrow::write_parquet(data.frame(date = days, variable_name = "precipitation_sum", value = v),
                         file.path(root, "climate", paste0(loc, ".parquet")))
  }
  mondays <- seq(as.Date("2015-01-05"), as.Date("2019-12-23"), by = "week")
  wdoy <- as.numeric(format(mondays, "%j"))
  wk <- function(loc, ph, keep = TRUE) {
    data.frame(iso_code = loc, date_start = mondays, date_stop = mondays + 6,
               cases = round(20 + 15 * cos(2 * pi * (wdoy - ph) / 365) + stats::rpois(length(mondays), 2)),
               source = "WHO")[keep, ]
  }
  surv <- rbind(wk("XAA", 0), wk("XAB", 160),
                wk("XAC", 160, keep = seq_along(mondays) <= 10))   # 10 weeks < min_obs
  utils::write.csv(surv, file.path(root, "weekly", "cholera_surveillance_weekly_combined.csv"), row.names = FALSE)
  sq <- function(x0) sf::st_polygon(list(rbind(c(x0, 0), c(x0 + 1, 0), c(x0 + 1, 1), c(x0, 1), c(x0, 0))))
  polys <- sf::st_sf(iso_code = c("XAA", "XAB", "XAC"),
                     geometry = sf::st_sfc(sq(30), sq(31), sq(32), crs = 4326))
  list(PATHS = list(DATA_CLIMATE_DAILY = file.path(root, "climate"),
                    DATA_CHOLERA_WEEKLY = file.path(root, "weekly"),
                    MODEL_INPUT = file.path(root, "input"),
                    DOCS_TABLES = file.path(root, "docs"),
                    DATA_SHAPEFILES = file.path(root, "no_shapefiles_here")),
       polygons = polys)
}

test_that("locations + polygons fit custom codes and infer a sparse location from a neighbour", {
  s <- .cl_season_setup()
  suppressWarnings(suppressMessages(
    est_seasonal_dynamics(s$PATHS, date_start = "2015-01-01", date_stop = "2020-01-01", min_obs = 30,
                          clustering_method = "ward.D2", k = 5, locations = c("XAA", "XAB", "XAC"),
                          polygons = s$polygons)))
  p <- utils::read.csv(file.path(s$PATHS$MODEL_INPUT, "param_seasonal_dynamics.csv"), stringsAsFactors = FALSE)
  expect_setequal(unique(p$country_iso_code), c("XAA", "XAB", "XAC"))
  cases <- p[p$response == "cases", ]
  expect_false(anyNA(cases$mean))
  xac <- cases[cases$country_iso_code == "XAC", ]
  expect_true(all(xac$inferred_from_neighbor == "XAB"))
  expect_equal(xac$mean, cases$mean[cases$country_iso_code == "XAB"])
  expect_true(all(is.na(cases$inferred_from_neighbor[cases$country_iso_code != "XAC"])))
  expect_equal(unique(p$country_name[p$country_iso_code == "XAA"]), "XAA")
  pred <- utils::read.csv(file.path(s$PATHS$MODEL_INPUT, "pred_seasonal_dynamics_day.csv"))
  expect_equal(nrow(pred), 3 * 365)
  # a custom run does not overwrite the documentation tables
  expect_length(list.files(s$PATHS$DOCS_TABLES), 0)
})

test_that("without polygons a no-data custom location still needs <iso>_ADM0.shp (default contract)", {
  s <- .cl_season_setup()
  expect_error(suppressWarnings(suppressMessages(
    est_seasonal_dynamics(s$PATHS, date_start = "2015-01-01", date_stop = "2020-01-01", min_obs = 30,
                          clustering_method = "ward.D2", k = 2, locations = c("XAA", "XAB", "XAC")))))
})

test_that("polygons must carry iso_code", {
  s <- .cl_season_setup()
  bad <- s$polygons; names(bad)[1] <- "code"
  expect_error(est_seasonal_dynamics(s$PATHS, "2015-01-01", "2020-01-01", clustering_method = "ward.D2",
                                     k = 2, locations = "XAA", polygons = bad), "iso_code")
  expect_true(isTRUE(eval(formals(est_seasonal_dynamics)$docs_tables,
                          list(locations = NULL, polygons = NULL))))
})
