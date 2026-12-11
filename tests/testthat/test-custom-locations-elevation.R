# Custom-locations path of get_elevation(): an sf `polygons` argument (column
# iso_code) and a single `dem_file` raster replace the per-country shapefiles
# and per-country DEMs. Output file name and schema are unchanged.

skip_if_not_installed("raster")
skip_if_not_installed("exactextractr")
skip_if_not_installed("sf")

.cl_elev_setup <- function(envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  # 20 x 10 cells over lon 30-32, lat 0-1: 100 m west of lon 31, 500 m east
  r <- raster::raster(nrows = 10, ncols = 20, xmn = 30, xmx = 32, ymn = 0, ymx = 1,
                      crs = "+proj=longlat +datum=WGS84 +no_defs")
  xy <- raster::xyFromCell(r, seq_len(raster::ncell(r)))
  raster::values(r) <- ifelse(xy[, 1] < 31, 100, 500)
  dem <- file.path(root, "dem.tif")
  raster::writeRaster(r, dem, overwrite = TRUE)
  sq <- function(x0) sf::st_polygon(list(rbind(c(x0, 0), c(x0 + 1, 0), c(x0 + 1, 1), c(x0, 1), c(x0, 0))))
  polys <- sf::st_sf(iso_code = c("XAA", "XAB"), geometry = sf::st_sfc(sq(30), sq(31), crs = 4326))
  dir.create(file.path(root, "elevation"))
  list(PATHS = list(DATA_ELEVATION = file.path(root, "elevation")), dem = dem, polygons = polys)
}

test_that("polygons + dem_file give per-location elevation in the country schema", {
  s <- .cl_elev_setup()
  suppressMessages(get_elevation(s$PATHS, method = "mean", polygons = s$polygons, dem_file = s$dem))
  out <- utils::read.csv(file.path(s$PATHS$DATA_ELEVATION, "country_elevation_mean.csv"))
  expect_named(out, c("country", "iso_code", "elevation"))
  expect_equal(out$iso_code, c("XAA", "XAB"))
  expect_equal(out$country, c("XAA", "XAB"))
  expect_equal(out$elevation, c(100, 500), tolerance = 1e-6)
})

test_that("polygons in another CRS are transformed to the DEM's CRS", {
  s <- .cl_elev_setup()
  p3857 <- sf::st_transform(s$polygons, 3857)
  suppressMessages(get_elevation(s$PATHS, method = "median", polygons = p3857[2, ], dem_file = s$dem))
  out <- utils::read.csv(file.path(s$PATHS$DATA_ELEVATION, "country_elevation_median.csv"))
  expect_equal(out$elevation, 500)
})

test_that("iso_codes is still required without polygons", {
  s <- .cl_elev_setup()
  expect_error(get_elevation(s$PATHS), "iso_codes")
})
