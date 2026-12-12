# Entry points that need a Suggests package stop with a message naming it,
# instead of failing later inside a keras3:: or mgcv:: call. requireNamespace()
# is stubbed to FALSE inside each function, so these run whether or not keras3
# and mgcv are installed, and the arguments are never reached.

test_that(".est_suitability_legacy() stops when keras3 is not installed", {
  skip_if_not_installed("mockery")
  mockery::stub(.est_suitability_legacy, "requireNamespace", FALSE)
  expect_error(.est_suitability_legacy(PATHS = list()),
               "package 'keras3' is required")
})

test_that(".est_suitability_lstm_v2() stops when keras3 is not installed", {
  skip_if_not_installed("mockery")
  mockery::stub(.est_suitability_lstm_v2, "requireNamespace", FALSE)
  expect_error(.est_suitability_lstm_v2(PATHS = list()),
               "package 'keras3' is required \\(install.packages\\('keras3'\\)\\)")
})

test_that(".psi_fit_predict_lstm() stops when keras3 is not installed", {
  skip_if_not_installed("mockery")
  mockery::stub(.psi_fit_predict_lstm, "requireNamespace", FALSE)
  expect_error(.psi_fit_predict_lstm(data_bundle = list()),
               "package 'keras3' is required")
})

test_that(".psi_keras_fit_and_eval() stops when keras3 is not installed", {
  skip_if_not_installed("mockery")
  mockery::stub(.psi_keras_fit_and_eval, "requireNamespace", FALSE)
  expect_error(.psi_keras_fit_and_eval(model = NULL, lc = list(), hp = list(),
                                       data_bundle = list()),
               "package 'keras3' is required")
})

test_that("impute_flood_probability() stops when mgcv is not installed", {
  skip_if_not_installed("mockery")
  mockery::stub(impute_flood_probability, "requireNamespace", FALSE)
  expect_error(impute_flood_probability(data.frame()),
               "package 'mgcv' is required")
})

test_that("impute_cyclone_probability() stops when mgcv is not installed", {
  skip_if_not_installed("mockery")
  mockery::stub(impute_cyclone_probability, "requireNamespace", FALSE)
  expect_error(impute_cyclone_probability(data.frame()),
               "package 'mgcv' is required")
})

test_that("impute_drought_probability() stops when mgcv is not installed", {
  skip_if_not_installed("mockery")
  mockery::stub(impute_drought_probability, "requireNamespace", FALSE)
  expect_error(impute_drought_probability(data.frame()),
               "package 'mgcv' is required")
})
