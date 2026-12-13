# =============================================================================
# compat.R -- API shim across MOSAIC engine generations
#
# The suite produces comparable rows from libraries that do not share an entry
# point or an engine:
#
#   0.67.x and earlier  run_LASER(config, seed, quiet, ...) runs the Python
#                       laser-cholera engine and returns a reticulate handle
#                       imported with `convert = FALSE`
#   0.68.0 - 0.69.x     run_LASER(config, seed, quiet, ...) runs the R engine
#                       and returns a plain R list
#   0.70.0 and later    run_simulation(config, seed, quiet, ...) runs the R
#                       engine and returns a plain R list
#
# The callable subset is (config, seed, quiet). Everything else is dispatched
# here so the workload definitions stay engine-agnostic.
#
# The `convert = FALSE` detail is not cosmetic. reticulate converts lazily, so
# timing the Python run_LASER() alone charges that arm for the simulation and
# NOT for materialising the result, which the calibration worker pays the
# moment it touches model$results$reported_cases. Every engine workload here
# therefore times call + extraction of the two channels the worker consumes.
# =============================================================================

# The engine the library runs. The entry point does not say: 0.68.0-0.69.x run
# the R engine under the run_LASER() name.
.bench_engine_kind <- function(version = utils::packageVersion("MOSAIC")) {
     if (package_version(version) >= "0.68.0") "R" else "python"
}

.bench_engine_version <- function() {
     if (.bench_engine_kind() == "python") {
          v <- tryCatch({
               im <- reticulate::import("importlib.metadata", convert = TRUE)
               im$version("laser-cholera")
          }, error = function(e) NA_character_)
          paste0("laser-cholera ", v)
     } else {
          paste0("R engine ", as.character(utils::packageVersion("MOSAIC")))
     }
}

# Run one simulation and materialise the channels the calibration worker reads.
# Returns list(rc = <matrix>, rd = <matrix>) in every generation.
.bench_run <- function(config, seed = 1L) {
     if (exists("run_simulation", envir = asNamespace("MOSAIC"), inherits = FALSE)) {
          m  <- MOSAIC::run_simulation(config = config, seed = seed, quiet = TRUE)
          rc <- m$results$reported_cases
          rd <- m$results$reported_deaths
     } else {
          m  <- MOSAIC::run_LASER(config = config, seed = seed, quiet = TRUE)
          # Force the lazy conversion of a Python handle here, inside the timed
          # region. The 0.68.0-0.69.x R engine returns R matrices, which
          # py_to_r() passes through unchanged.
          rc <- reticulate::py_to_r(m$results$reported_cases)
          rd <- reticulate::py_to_r(m$results$reported_deaths)
     }
     list(rc = rc, rd = rd)
}

# Cross-engine results are statistically equivalent but NOT draw-for-draw
# identical (dev/migrate-laser-r.md section 7), so an exact digest is only
# meaningful WITHIN an engine generation. Emit both: the digest for
# within-engine bit-parity, the sums for a cross-engine distributional band.
.bench_fingerprint <- function(res) {
     f <- tempfile(); on.exit(unlink(f), add = TRUE)
     saveRDS(list(rc = res$rc, rd = res$rd), f, compress = FALSE)
     list(digest     = unname(tools::md5sum(f)),
          cases_sum  = sum(as.numeric(res$rc), na.rm = TRUE),
          deaths_sum = sum(as.numeric(res$rd), na.rm = TRUE))
}
