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
