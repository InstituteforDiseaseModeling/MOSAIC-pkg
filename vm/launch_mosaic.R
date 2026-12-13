# ==============================================================================
# MOSAIC Production Calibration (single- or multi-country)
# ==============================================================================
# VM-compatible launcher for a production-level MOSAIC calibration. Edit the
# `iso_codes` and `dir_output` assignments below to select the country/region.
# - Fixed 1,000-draw budget by default; --adaptive for the adaptive mode
#   (stops on the 1.4.0 convergence status)
# - Multi-location mobility params auto-enabled when length(iso_codes) > 1
# - Resumes an interrupted run in dir_output instead of wiping it (see
#   FORCE_RERUN below)
# ==============================================================================
#
# Run via the GLIBCXX wrapper (see vm/HEDGEHOG.md), e.g.:
#   nohup ~/bin/r-mosaic-Rscript ~/launch_mosaic.R </dev/null >run.log 2>&1 &
#
# ==============================================================================

# Set library path for VM user installation
.libPaths(c('~/R/library', .libPaths()))

# Load required packages
library(MOSAIC)





# Create output directory and set up logging
dir_output <- path.expand("~/MOSAIC/output/SOM")

# An interrupted run in dir_output is resumed, not wiped: run_MOSAIC(resume =
# TRUE) with clean_output = FALSE. A run killed while sampling continues from
# its shards; one killed after sampling (2_calibration/samples.parquet with the
# marker 2_calibration/state/sampling_complete.rds, MOSAIC 1.5.0+) restarts
# post-calibration. A complete run (3_results/summary.json), a samples.parquet
# combined before MOSAIC 1.5.0 (no marker), or FORCE_RERUN = TRUE runs fresh and
# wipes the directory. Resuming needs the config, priors and control of the
# interrupted run (run_MOSAIC() stops otherwise): after changing them, delete
# dir_output or set FORCE_RERUN = TRUE.
FORCE_RERUN <- FALSE
resume_run <- !FORCE_RERUN && dir.exists(dir_output) &&
  !file.exists(file.path(dir_output, "3_results", "summary.json")) &&
  (!file.exists(file.path(dir_output, "2_calibration", "samples.parquet")) ||
     file.exists(file.path(dir_output, "2_calibration", "state", "sampling_complete.rds")))
if (!dir.exists(dir_output)) dir.create(dir_output, recursive = TRUE)

set_root_directory("~/MOSAIC")

cat("==============================================================================\n")
cat("MOSAIC Production Calibration\n")
cat("==============================================================================\n")
cat("Start time:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("Output directory:", dir_output, "\n")
cat("Resume:", if (resume_run) "yes (interrupted run found)" else "no (fresh run)", "\n")
cat("==============================================================================\n\n")

start_time <- Sys.time()

#iso_codes <- iso_codes_mosaic[iso_codes_mosaic != 'SSD']

iso_codes <- c("MOZ", "MWI", "ZMB", "ZWE",
               "TZA", "KEN", "ETH", "SOM")

#iso_codes <- c("TZA", "UGA", "KEN", "ETH")

#iso_codes <- c("MOZ", "MWI", "ZMB", "ZWE")

#iso_codes <- c("ETH", "KEN")

#iso_codes <- "ETH"
iso_codes <- "SOM"

priors <- get_location_priors(iso=iso_codes)
config <- get_location_config(iso=iso_codes)

control <- mosaic_control_defaults()

# Fixed budget by default: exactly 1,000 draws (its convergence status is
# assessed, not used to stop). Pass --adaptive for the MOSAIC 1.4.0 adaptive
# mode, which stops when the sampling checks of the convergence status are
# green at two consecutive checks (or at max_simulations_total = 150,000):
#   ~/bin/r-mosaic-Rscript ~/launch_mosaic.R --adaptive
adaptive <- "--adaptive" %in% commandArgs(trailingOnly = TRUE)
control$calibration$n_simulations <- if (adaptive) NULL else 1000   # integer = fixed mode; NULL = adaptive
control$calibration$n_iterations <- 3
control$calibration$batch_size_adaptive <- 1000
control$calibration$min_batches_adaptive <- 5
control$calibration$min_draws <- 5000
control$calibration$max_simulations_total <- 150000
cat("Calibration mode:", if (adaptive) "adaptive (--adaptive), cap 150,000 simulations" else "fixed, 1,000 draws", "\n")

control$parallel$enable <- TRUE
control$parallel$n_cores <- parallel::detectCores()-1

# Member caps from the MOSAIC 1.4.0 memory sizing (workstream WS6; its report is not
# in the repository): national 1000 (1,000 members x 5 reruns took 2.3 GB on the
# master and 1.1 GB per worker), a multi-country (regional) run 300 (~0.30 TB at
# 168 workers), the 40-location continental run 108 (~0.45 TB; 300 members would
# need ~0.76 TB, only as the machine's sole job).
control$targets$max_ensemble_members <- if (length(iso_codes) >= 40) 108 else if (length(iso_codes) > 1) 300 else 1000

control$sampling$sample_tau_i <- length(iso_codes) > 1 # Travel probability
control$sampling$sample_mobility_gamma <- length(iso_codes) > 1  # Gravity model exponent
control$sampling$sample_mobility_omega <- length(iso_codes) > 1  # Mobility rate

control$likelihood$weight_cases <- 1
control$likelihood$weight_deaths <- 0.05

control$predictions$n_iter_best <- 100
control$predictions$n_iter_ensemble <- 10

control$paths$clean_output <- !resume_run   # never wipe a run being resumed
control$io <- mosaic_io_presets("fast")

control$logging$verbose <- TRUE



result <- run_MOSAIC(
     dir_output = dir_output,
     config = config,
     priors = priors,
     control = control,
     resume = resume_run
)




# Report completion and runtime
end_time <- Sys.time()
runtime <- difftime(end_time, start_time, units = "hours")

cat("\n==============================================================================\n")
cat("MOSAIC Calibration Complete\n")
cat("==============================================================================\n")
cat("End time:", format(end_time, "%Y-%m-%d %H:%M:%S"), "\n")
cat("Total runtime:", round(runtime, 2), "hours\n")
cat("Output directory:", dir_output, "\n")
cat("==============================================================================\n")





# ==============================================================================
# Compress output directory for transfer
# ==============================================================================

cat("\n==============================================================================\n")
cat("Compressing output directory for transfer\n")
cat("==============================================================================\n")

# Extract directory name from full path
output_parent <- path.expand("~/MOSAIC/output")
dir_name <- basename(dir_output)
tar_file <- file.path(output_parent, paste0(dir_name, ".tar.gz"))

cat("  Source directory:", dir_output, "\n")
cat("  Archive file:", tar_file, "\n")

# Check if directory exists
if (!dir.exists(dir_output)) {
  cat("  ERROR: Output directory does not exist!\n")
} else {
  # Get directory size before compression
  dir_size <- sum(file.size(list.files(dir_output, recursive = TRUE, full.names = TRUE))) / 1024^3
  cat(sprintf("  Directory size: %.2f GB\n", dir_size))

  # Compress using tar (equivalent to: tar -czf output.tar.gz directory/)
  compress_start <- Sys.time()
  result <- system2(
    command = "tar",
    args = c("-czf", tar_file, "-C", output_parent, dir_name),
    stdout = TRUE,
    stderr = TRUE
  )
  compress_time <- difftime(Sys.time(), compress_start, units = "secs")

  # Check if compression succeeded
  if (file.exists(tar_file)) {
    tar_size <- file.size(tar_file) / 1024^3
    compression_ratio <- (1 - tar_size / dir_size) * 100
    cat(sprintf("  ✓ Compression complete in %.1f seconds\n", compress_time))
    cat(sprintf("  Archive size: %.2f GB (%.1f%% compression)\n", tar_size, compression_ratio))

    # Get username and IP address for scp command
    username <- Sys.info()["user"]

    # Try to get public IP address (for external SSH access)
    ip_address <- tryCatch({
      # First: try to get public IP from external service
      public_ip <- system2("curl", args = c("-s", "--max-time", "3", "ifconfig.me"),
                          stdout = TRUE, stderr = FALSE)
      if (length(public_ip) > 0 && nchar(trimws(public_ip)) > 0) {
        trimws(public_ip)
      } else {
        stop("No public IP")
      }
    }, error = function(e) {
      # Fallback 1: try local IP with hostname -I
      tryCatch({
        ip_result <- system2("hostname", args = "-I", stdout = TRUE, stderr = FALSE)
        trimws(strsplit(ip_result, " ")[[1]][1])
      }, error = function(e2) {
        # Fallback 2: try hostname -i
        tryCatch({
          system2("hostname", args = "-i", stdout = TRUE, stderr = FALSE)
        }, error = function(e3) {
          "SERVER_IP"  # Final fallback placeholder
        })
      })
    })

    cat("\n  Ready to transfer:\n")
    cat(sprintf("  scp %s@%s:%s .\n", username, ip_address, tar_file))
  } else {
    cat("  ERROR: Compression failed!\n")
    cat("  Message:", paste(result, collapse = "\n"), "\n")
  }
}

cat("==============================================================================\n")


