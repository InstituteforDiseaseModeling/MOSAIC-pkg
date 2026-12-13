# get_elevation() wrote its CSV and returned the NULL of its last message()
# instead of the documented data frame (shelf review 2026-12, E-6).
test_that("get_elevation returns the elevation table it writes", {
  skip_if_not_installed("raster")
  skip_if_not_installed("sf")
  skip_if_not_installed("exactextractr")
  root <- withr::local_tempdir()
  P <- list(DATA_SHAPEFILES = file.path(root, "shp"), DATA_DEM = file.path(root, "dem"),
            DATA_ELEVATION = file.path(root, "elev"))
  for (d in P) dir.create(d)
  # A 1 x 1 degree square, half of it at 10 m and half at 30 m: mean 20.
  dem <- raster::raster(nrows = 10, ncols = 10, xmn = 30, xmx = 31, ymn = 0, ymx = 1,
                        crs = "+proj=longlat +datum=WGS84")
  raster::values(dem) <- c(rep(10, 50), rep(30, 50))
  raster::writeRaster(dem, file.path(P$DATA_DEM, "KEN_1km_DEM.tif"))
  square <- sf::st_sf(geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(30, 0), c(31, 0), c(31, 1), c(30, 1), c(30, 0)))), crs = 4326))
  sf::st_write(square, file.path(P$DATA_SHAPEFILES, "KEN_ADM0.shp"), quiet = TRUE)

  out <- suppressMessages(get_elevation(P, iso_codes = c("KEN", "TZA"), method = "mean"))
  expect_s3_class(out, "data.frame")
  expect_identical(out$iso_code, "KEN")          # TZA has no shapefile: skipped
  expect_equal(out$elevation, 20, tolerance = 1e-6)
  csv <- utils::read.csv(file.path(P$DATA_ELEVATION, "country_elevation_mean.csv"))
  expect_equal(csv$elevation, out$elevation)
  expect_identical(csv$iso_code, out$iso_code)
})

# The statistic was computed before the check for extracted values, and the
# check (length() of a data frame is its column count) never fired: a boundary
# outside the DEM wrote a NaN elevation (2026-12 shelf review).
test_that("get_elevation skips a country whose boundary holds no DEM value", {
  skip_if_not_installed("raster")
  skip_if_not_installed("sf")
  skip_if_not_installed("exactextractr")
  root <- withr::local_tempdir()
  P <- list(DATA_SHAPEFILES = file.path(root, "shp"), DATA_DEM = file.path(root, "dem"),
            DATA_ELEVATION = file.path(root, "elev"))
  for (d in P) dir.create(d)
  dem <- raster::raster(nrows = 10, ncols = 10, xmn = 30, xmx = 31, ymn = 0, ymx = 1,
                        crs = "+proj=longlat +datum=WGS84")
  raster::values(dem) <- c(rep(10, 50), rep(30, 50))
  na_dem <- dem; raster::values(na_dem) <- NA_real_
  raster::writeRaster(dem, file.path(P$DATA_DEM, "KEN_1km_DEM.tif"))
  raster::writeRaster(dem, file.path(P$DATA_DEM, "TZA_1km_DEM.tif"))
  raster::writeRaster(na_dem, file.path(P$DATA_DEM, "UGA_1km_DEM.tif"))
  square <- function(x0) sf::st_sf(geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(x0, 0), c(x0 + 1, 0), c(x0 + 1, 1), c(x0, 1), c(x0, 0)))), crs = 4326))
  sf::st_write(square(30), file.path(P$DATA_SHAPEFILES, "KEN_ADM0.shp"), quiet = TRUE)
  sf::st_write(square(40), file.path(P$DATA_SHAPEFILES, "TZA_ADM0.shp"), quiet = TRUE)   # outside the DEM
  sf::st_write(square(30), file.path(P$DATA_SHAPEFILES, "UGA_ADM0.shp"), quiet = TRUE)   # all cells NA

  for (m in c("mean", "median")) {
    msgs <- character()
    out <- withCallingHandlers(
      get_elevation(P, iso_codes = c("KEN", "TZA", "UGA"), method = m),
      message = function(c) { msgs <<- c(msgs, conditionMessage(c)); invokeRestart("muffleMessage") })
    expect_identical(out$iso_code, "KEN", info = m)
    expect_true(all(is.finite(out$elevation)), info = m)
    expect_true(any(grepl("No elevation data available for TZA", msgs)), info = m)
    expect_true(any(grepl("No elevation data available for UGA", msgs)), info = m)
  }
})
