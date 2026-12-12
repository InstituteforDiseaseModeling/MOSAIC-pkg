# Red team 2026-12, ML-1: Keras 3 takes its default seeds (weight initializers,
# dropout and recurrent-dropout masks) from Python's `random` module, which the
# psi fit did not seed (it seeded only TF and NumPy). The same seed therefore
# gave a different fit even twice in one process. Toy model, at most 2 TF threads.

test_that("the same seed gives an identical psi fit twice in one process", {
     skip_on_cran()
     skip_if_not_installed("keras3")
     if (!nzchar(Sys.getenv("MOSAIC_RUN_KERAS_TESTS")))
          skip("set MOSAIC_RUN_KERAS_TESTS=1 to run the keras tests")
     withr::local_envvar(OMP_NUM_THREADS = "2", MOSAIC_PSI_TF_INTRAOP = "2",
                         MOSAIC_PSI_TF_INTEROP = "1", TF_CPP_MIN_LOG_LEVEL = "3")
     skip_without_tensorflow()
     withr::local_seed(1)

     n <- 120L; ts <- 4L; nf <- 3L
     X <- array(stats::rnorm(n * ts * nf), dim = c(n, ts, nf))
     y <- stats::plogis(X[, ts, 1]); y[sample(n, 40L)] <- 0
     cid <- sample(0:1, n, replace = TRUE)
     bundle <- list(X_train = X, y_train = y, country_ids_train = cid,
                    region_ids_train = cid, confidence_weight_train = NULL,
                    X_val = NULL, y_val = NULL,
                    X_pred = X[1:20, , , drop = FALSE], country_ids_pred = cid[1:20],
                    region_ids_pred = cid[1:20],
                    encoders = list(n_countries = 2L, n_regions = 2L))
     hp <- list(units_1 = 4L, units_2 = 4L, units_3 = 2L, country_dim = 2L,
                n_epochs_fixed = 2L, batch_size = 32L)
     fit <- function(seed)
          MOSAIC:::.psi_fit_predict_lstm(bundle, seed = seed, hyperparams = hp)$pred

     p11a <- fit(11L)
     p11b <- fit(11L)
     p22  <- fit(22L)
     expect_identical(p11a, p11b)
     expect_false(identical(p11a, p22))   # the seed still changes the fit
})
