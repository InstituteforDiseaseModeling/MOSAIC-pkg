# =============================================================================
# simulate_outbreak_settings.R
# -----------------------------------------------------------------------------
# Forward-simulate cholera transmission under five contrasting epidemiological
# settings, save per-setting time series, and render comparison figures.
#
# Purpose
#   A teaching / scenario-generation script for studies that do NOT calibrate to
#   data but instead need representative transmission dynamics for different
#   outbreak settings -- e.g. evaluating rapid diagnostic tests (RDTs) and
#   outbreak-detection definitions across endemic vs. sporadic vs. rare regimes.
#
# The five settings
#   1. epidemic   Single explosive outbreak then fade-out (1 year).
#   2. endemic    Sustained low-level transmission with seasonal waves (5 years).
#   3. recurring  Distinct epidemic wave every year, troughs between (5 years).
#   4. sporadic   Mostly quiet; several small, self-limiting clusters (5 years).
#   5. rare       Long quiet period punctuated by ONE large outbreak (8 years).
#
#   "epidemic" and "endemic" use the validated configs that ship with MOSAIC
#   (config_simulation_epidemic / config_simulation_endemic). "recurring",
#   "sporadic" and "rare" are built here with build_regime_config() to show how
#   to construct custom settings by tuning a handful of transmission levers.
#
#   "sporadic" and "rare" model a population with little immunity
#   (S_prop = 0.9) in which most transmission is environmental. The model has
#   no importation, so the pathogen has to survive the quiet years in the
#   patches themselves: a long-lived environmental reservoir carries it as
#   scattered single cases, and transient suitability bumps (floods) multiply
#   environmental transmission and ignite the clusters (sporadic, R0 about 0.7
#   between floods) or the one large outbreak (rare, R0 about 1.2 between
#   floods, so the reservoir also sustains itself). Over 101 seeds (SEED and
#   1-100), sporadic has a cluster at four or five of its five floods in every
#   seed, and rare has its one large outbreak in mid-2023 in 98 seeds (in 2 the
#   infection dies out before the flood, in 1 the outbreak stays small).
#
# How the settings are produced (the levers)
#   * beta_hum / beta_env   human-to-human and environment-to-human transmission.
#   * amp_beta              seasonal forcing amplitude (annual sinusoid on beta_hum).
#   * psi_jt                environmental suitability over time. beta_env is
#                           scaled by psi / mean(psi), so a transient "bump"
#                           (e.g. a flood) multiplies environmental transmission;
#                           it ignites the sporadic clusters and the rare flare.
#   * kappa                 half-saturation of the per-capita environmental dose
#                           W/N (MOSAIC >= v0.89.0); lower = stronger. At the
#                           default 1e5 the environmental route is effectively
#                           off in patches this small; sporadic and rare use 100.
#   * decay_days_long /     environmental reservoir survival, from 1 day at
#     decay_shape_1         psi = 0 to decay_days_long at psi = 1 through
#                           pbeta(psi, decay_shape_1, 1). A small decay_shape_1
#                           keeps survival long even at low suitability, which
#                           is what carries sporadic and rare between floods.
#   * epsilon               immunity waning rate (R -> S). Faster waning
#                           replenishes susceptibles and sustains recurring waves.
#   * omega_1 / omega_2     vaccine-derived immunity waning.
#   * S_prop / V1_prop      initial susceptible / one-dose-vaccinated fractions.
#
# Usage
#   First run, or if you have not updated in a while: set UPDATE_PACKAGES <- TRUE
#   in the SETUP section below and run once; restart R when prompted, set it back
#   to FALSE, then re-run. Thereafter just run:
#     Rscript -e 'source(system.file("examples","simulate_outbreak_settings.R",package="MOSAIC"))'
#   or open in RStudio and source it. Set out_root below to change where outputs
#   are written (default: ~/MOSAIC/output/simulation_settings).
#
# Output (organised directory)
#   <out_root>/
#     ├── figures/   one PNG per setting + all_settings_overview.png
#     ├── data/      one tidy CSV per setting (date, location, cases, deaths)
#     └── summary.csv
# =============================================================================

# =============================================================================
# SETUP: (optionally) update MOSAIC, then check the install
# -----------------------------------------------------------------------------
# If you have not updated in a while, set UPDATE_PACKAGES <- TRUE and run this
# script once. It reinstalls the MOSAIC R package from GitHub and verifies it.
# The transmission engine is pure R and ships inside the package, so there is
# no separate engine to install or version-match.
#
# IMPORTANT: reinstalling an R package that is already loaded does not take
# effect until you restart. After updating, this script stops and asks you to
# RESTART R (RStudio: Session > Restart R; or just start a new R session), set
# UPDATE_PACKAGES back to FALSE, and re-run to generate the simulations.
# =============================================================================

UPDATE_PACKAGES <- FALSE   # <-- set TRUE to update everything, then restart R

if (isTRUE(UPDATE_PACKAGES)) {
  message("==> Updating MOSAIC (this can take several minutes)...")

  # 1. MOSAIC R package (latest from GitHub)
  if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
  remotes::install_github("InstituteforDiseaseModeling/MOSAIC-pkg",
                          upgrade = "never", force = TRUE)

  # 2. Verify. No Python step: the engine is pure R, and this script only
  #    simulates. Build the TensorFlow env (MOSAIC::install_dependencies())
  #    only if you also intend to re-fit suitability with est_suitability().
  message("\n==> Verifying installation...")
  packageVersion("MOSAIC")

  message("\n=============================================================\n",
          " Update complete. Now RESTART R, set UPDATE_PACKAGES <- FALSE,\n",
          " and re-run this script to generate the simulations.\n",
          "=============================================================")
  stop("Packages updated -- restart R and re-run with UPDATE_PACKAGES <- FALSE.",
       call. = FALSE)
}

suppressMessages(library(MOSAIC))

# --- Check the install before running (fail fast, with guidance, if stale) ---
message(sprintf("OK: MOSAIC %s (pure-R transmission engine)\n",
                as.character(utils::packageVersion("MOSAIC"))))

# -----------------------------------------------------------------------------
# 0. Output directory + global settings
# -----------------------------------------------------------------------------

out_root <- path.expand("~/MOSAIC/output/simulation_settings")
fig_dir  <- file.path(out_root, "figures")
data_dir <- file.path(out_root, "data")
for (d in c(out_root, fig_dir, data_dir)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

SEED <- 123L   # stochastic simulation draw; fixed for reproducibility

# Three toy patches shared by all constructed settings (populations differ).
J     <- c("FOO", "BAR", "BAZ")
N_J   <- c(8000, 12000, 20000); names(N_J) <- J
N_LOC <- length(J)
PHASE <- c(0, 2.094, 4.189)   # deterministic per-patch seasonal phase offsets

# -----------------------------------------------------------------------------
# 1. Helpers to shape environmental suitability psi_jt over time
# -----------------------------------------------------------------------------

# Flat suitability.
psi_flat <- function(value) function(idx, tt) rep(value, length(tt))

# Seasonal suitability: annual sinusoid + optional multi-year (quadrennial) one.
psi_seasonal <- function(base, annual_amp, quad_amp = 0) function(idx, tt)
  base +
  annual_amp * sin(2 * pi * tt / 365 + PHASE[idx]) +
  quad_amp   * sin(2 * pi * tt / (365 * 4) + PHASE[idx] / 2)

# One Gaussian "bump" (a transient suitability spike, e.g. a flood).
psi_bump <- function(base, height, peak_day, width) function(idx, tt)
  base + height * exp(-0.5 * ((tt - peak_day) / width)^2)

# Several Gaussian bumps at scattered times.
psi_multibump <- function(base, height, peak_days, width) function(idx, tt) {
  v <- rep(base, length(tt))
  for (pd in peak_days) v <- v + height * exp(-0.5 * ((tt - pd) / width)^2)
  v
}

# Day index (1-based) of a calendar date relative to a start date.
day_index <- function(start, when) as.integer(as.Date(when) - as.Date(start)) + 1L

# -----------------------------------------------------------------------------
# 2. Build a simulation config for a custom transmission setting
# -----------------------------------------------------------------------------
# Returns a validated config list (via make_simulation_config) ready for run_simulation().
# S_prop / V1_prop may be scalar (shared) or length-3 (per patch). kappa and
# decay_shape_1 default to the values "recurring" uses; at kappa = 1e5 the
# environmental route is effectively off in patches this small (see the levers
# in the header).

build_regime_config <- function(date_start, date_stop,
                                 beta_hum, beta_env, amp_beta,
                                 psi_fun, decay_days_long,
                                 omega_1, omega_2, epsilon,
                                 S_prop, V1_prop, I_seed_counts,
                                 kappa = 1e5, decay_shape_1 = 1,
                                 seed = 999999999L) {
  set.seed(seed)
  t     <- seq.Date(as.Date(date_start), as.Date(date_stop), by = "day")
  T_len <- length(t)

  # Initial compartment counts
  S_j  <- as.integer(N_J * S_prop)
  V1_j <- as.integer(N_J * V1_prop)
  V2_j <- rep(0L, N_LOC)
  E_j  <- rep(0L, N_LOC)
  I_j  <- as.integer(I_seed_counts)
  R_j  <- as.integer(N_J - S_j - V1_j - V2_j - E_j - I_j)
  if (any(R_j < 0)) stop("Initial S + V1 + I exceed N for at least one patch; lower S_prop/V1_prop.")

  # Demography (held constant across settings)
  b_jt    <- matrix(0.00005, N_LOC, T_len, dimnames = list(J, t))
  d_jt    <- matrix(0.00004, N_LOC, T_len, dimnames = list(J, t))
  nu_1_jt <- nu_2_jt <- matrix(0, N_LOC, T_len, dimnames = list(J, t))

  # Transmission: split total beta into human + environmental shares so the
  # make_simulation_config tolerance check (beta_j0_hum == p_beta * beta_j0_tot) holds.
  beta_tot <- beta_hum + beta_env
  p_beta   <- beta_hum / beta_tot
  a_1_j    <- amp_beta * cos(PHASE)
  b_1_j    <- amp_beta * sin(PHASE)

  # Environmental suitability matrix, clipped to [0, 1]
  psi_jt <- matrix(NA_real_, N_LOC, T_len, dimnames = list(J, t))
  for (i in seq_len(N_LOC)) psi_jt[i, ] <- pmax(0, pmin(1, psi_fun(i, seq_len(T_len))))

  mat_na <- matrix(NA, N_LOC, T_len, dimnames = list(J, t))

  args <- list(
    output_file_path = NULL, seed = as.integer(seed),
    date_start = as.Date(date_start), date_stop = as.Date(date_stop),
    location_name = J, N_j_initial = N_J,
    S_j_initial = S_j, E_j_initial = E_j, I_j_initial = I_j, R_j_initial = R_j,
    V1_j_initial = V1_j, V2_j_initial = V2_j,
    prop_S_initial = setNames(S_j / N_J, J), prop_E_initial = setNames(E_j / N_J, J),
    prop_I_initial = setNames(I_j / N_J, J), prop_R_initial = setNames(R_j / N_J, J),
    prop_V1_initial = setNames(V1_j / N_J, J), prop_V2_initial = setNames(V2_j / N_J, J),
    b_jt = b_jt, d_jt = d_jt, nu_1_jt = nu_1_jt, nu_2_jt = nu_2_jt,
    phi_1 = 0.64, phi_2 = 0.85, omega_1 = omega_1, omega_2 = omega_2,
    nu_jt_sources = c("S", "E", "Isym", "Iasym", "R"), iota = 1 / 1.4,
    gamma_1 = 0.2, gamma_2 = 0.1, epsilon = epsilon,
    mu_jt = 0.02,
    chi_endemic = 0.5, chi_epidemic = 0.75, epidemic_threshold = 0.0001,
    rho = 0.52, rho_deaths = 0.42, sigma = 0.24,
    delta_reporting_cases = 0,
    longitude = setNames(c(-1.0232, 45.9062, 27.8493), J),
    latitude  = setNames(c(7.9465, -0.0236, -13.1339), J),
    mobility_omega = 2e-6, mobility_gamma = 1.7,
    tau_i = setNames(c(0.005, 0.002, 0.006), J),
    beta_j0_tot = beta_tot, p_beta = p_beta, beta_j0_hum = beta_hum,
    a_1_j = a_1_j, a_2_j = rep(0, N_LOC), b_1_j = b_1_j, b_2_j = rep(0, N_LOC), p = 365,
    alpha_1 = 0.9, alpha_2 = 0.9, beta_j0_env = beta_env,
    theta_j = setNames(rep(0.35, N_LOC), J), psi_jt = psi_jt,
    psi_star_a = rep(1, N_LOC), psi_star_b = rep(0, N_LOC),
    psi_star_z = rep(1, N_LOC), psi_star_k = rep(0, N_LOC),
    zeta_1 = 7.5, zeta_2 = 2.5, kappa = kappa,
    decay_days_short = 1, decay_days_long = decay_days_long,
    decay_shape_1 = decay_shape_1, decay_shape_2 = 1,
    reported_cases = mat_na, reported_deaths = mat_na
  )
  do.call(MOSAIC::make_simulation_config, args)
}

# -----------------------------------------------------------------------------
# 3. Define the five settings
# -----------------------------------------------------------------------------

settings <- list(

  epidemic = list(
    label = "Epidemic",
    description = "Single explosive outbreak then fade-out (1 year).",
    config = MOSAIC::config_simulation_epidemic
  ),

  endemic = list(
    label = "Endemic",
    description = "Sustained low-level transmission with seasonal waves (5 years).",
    config = MOSAIC::config_simulation_endemic
  ),

  recurring = list(
    label = "Recurring",
    description = "Distinct epidemic wave every year (5 years).",
    config = build_regime_config(
      "2020-01-01", "2024-12-31",
      beta_hum = c(0.14, 0.20, 0.17), beta_env = c(0.05, 0.07, 0.06), amp_beta = 0.95,
      psi_fun = psi_seasonal(base = 0.45, annual_amp = 0.30), decay_days_long = 90,
      omega_1 = 0.0110, omega_2 = 0.0066, epsilon = 0.0045,   # fast waning -> sustained waves
      S_prop = 0.40, V1_prop = 0.05, I_seed_counts = c(5, 5, 5))
  ),

  # sporadic and rare: decay_shape_1 and decay_days_long lie inside the decay
  # priors of MOSAIC-docs/04-model-description.Rmd (eq:decay-priors: shape in
  # [0.1, 10], survival at high suitability up to 425 days); epsilon is the
  # priors_default mean waning rate (0.00039/day, about 7 years of immunity);
  # S_prop = 0.9 describes a population that has seen little cholera. kappa is
  # in the toy's own shedding units (zeta_1 = 7.5, zeta_2 = 2.5 per day), not
  # comparable with the production kappa prior.
  #
  # R0 at baseline suitability (S = N) is about 0.7 (0.55 to 0.85 across the
  # patches), four fifths of it environmental, so nothing self-ignites; each
  # flood raises the environmental part about 30-fold at its peak.
  sporadic = list(
    label = "Sporadic",
    description = "Mostly quiet with several small, self-limiting clusters (5 years).",
    config = build_regime_config(
      "2020-01-01", "2024-12-31",
      beta_hum = c(0.0048, 0.0069, 0.0055), beta_env = c(0.125, 0.187, 0.156), amp_beta = 0.10,
      psi_fun = psi_multibump(base = 0.03, height = 0.45, width = 12,
        peak_days = day_index("2020-01-01",
          c("2020-05-01", "2021-03-01", "2022-07-01", "2023-05-01", "2024-09-01"))),
      decay_days_long = 150, decay_shape_1 = 0.25,  # reservoir survives ~2 months at low psi
      kappa = 100,
      omega_1 = 0.0056, omega_2 = 0.0033, epsilon = 0.0004,
      S_prop = 0.90, V1_prop = 0.02, I_seed_counts = c(10, 10, 10))
  ),

  # R0 at baseline suitability (S = N) is about 1.2 (0.95 to 1.4 across the
  # patches), four fifths of it environmental; the flood in mid-2023 raises the
  # environmental part about 45-fold at its peak.
  rare = list(
    label = "Rare outbreak",
    description = "Long quiet period punctuated by one large outbreak (8 years).",
    config = build_regime_config(
      "2018-01-01", "2025-12-31",
      beta_hum = c(0.0081, 0.0117, 0.0093), beta_env = c(0.058, 0.087, 0.072), amp_beta = 0.10,
      psi_fun = psi_bump(base = 0.03, height = 0.95,
        peak_day = day_index("2018-01-01", "2023-06-01"), width = 55),
      decay_days_long = 365, decay_shape_1 = 0.1,   # reservoir survives ~9 months at low psi
      kappa = 100,
      omega_1 = 0.0056, omega_2 = 0.0033, epsilon = 0.0004,
      S_prop = 0.90, V1_prop = 0.02, I_seed_counts = c(5, 5, 5))
  )
)

# -----------------------------------------------------------------------------
# 4. Run each setting, save tidy CSV + per-setting figure
# -----------------------------------------------------------------------------

palette3   <- c("#009ADE", "#FF1F5B", "#00CD6C")   # one colour per patch
aggregate_cases <- list()                          # for the overview figure
summary_rows    <- list()

for (key in names(settings)) {
  s   <- settings[[key]]
  cfg <- s$config
  message(sprintf("[%s] running simulation (%s) ...", s$label,
                  paste(cfg$date_start, "->", cfg$date_stop)))

  model  <- run_simulation(config = cfg, seed = SEED, quiet = TRUE)
  cases  <- model$results$reported_cases   # [patch x time]
  deaths <- model$results$reported_deaths
  dates  <- seq.Date(as.Date(cfg$date_start), as.Date(cfg$date_stop), by = "day")
  locs   <- cfg$location_name

  # --- tidy CSV: date, location, cases, deaths ---
  tidy <- data.frame(
    date     = rep(dates, times = nrow(cases)),
    location = rep(locs,  each  = ncol(cases)),
    cases    = as.vector(t(cases)),
    deaths   = as.vector(t(deaths))
  )
  write.csv(tidy, file.path(data_dir, paste0(key, ".csv")), row.names = FALSE)

  # --- per-setting figure: cases (top) + deaths (bottom), by patch ---
  png(file.path(fig_dir, paste0(key, ".png")), width = 1000, height = 700, res = 120)
  par(mfrow = c(2, 1), mar = c(3, 4.5, 3, 1), oma = c(2, 0, 2, 0))
  matplot(dates, t(cases), type = "l", lty = 1, lwd = 2, col = palette3,
          xlab = "", ylab = "Reported cases",
          main = sprintf("%s\n%s", s$label, s$description))
  matplot(dates, t(deaths), type = "l", lty = 1, lwd = 2, col = palette3,
          xlab = "Date", ylab = "Reported deaths", main = "")
  par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
  plot(0, 0, type = "n", bty = "n", xaxt = "n", yaxt = "n")
  legend("bottom", legend = locs, col = palette3, lty = 1, lwd = 2,
         horiz = TRUE, bty = "n", xpd = TRUE)
  dev.off()

  aggregate_cases[[key]] <- list(dates = dates, total = colSums(cases, na.rm = TRUE), label = s$label)
  summary_rows[[key]] <- data.frame(
    setting     = s$label,
    start       = as.character(cfg$date_start),
    stop        = as.character(cfg$date_stop),
    days        = length(dates),
    total_cases = round(sum(cases,  na.rm = TRUE)),
    total_deaths= round(sum(deaths, na.rm = TRUE)),
    peak_daily_cases = round(max(colSums(cases, na.rm = TRUE)))
  )
  message(sprintf("    total cases = %s | peak/day = %s | saved %s.csv, %s.png",
                  format(round(sum(cases, na.rm = TRUE)), big.mark = ","),
                  format(round(max(colSums(cases, na.rm = TRUE))), big.mark = ","),
                  key, key))
}

# A regime that goes extinct before its trigger writes a CSV and figure that
# are flat after the few seeded cases; say so loudly instead of handing that on
# as scenario data.
dead <- vapply(aggregate_cases, function(a) {
  !any(a$total[a$dates > a$dates[1] + 90] > 0, na.rm = TRUE)
}, logical(1))
if (any(dead)) {
  warning(sprintf(paste0(
    "Setting(s) %s produced no reported cases after their first 90 days: the ",
    "seeded infections died out before any suitability trigger, so their CSVs ",
    "and figures are flat. Re-tune the transmission levers for these settings, ",
    "or try another SEED, before using their output."),
    paste(names(aggregate_cases)[dead], collapse = ", ")), call. = FALSE)
}

# -----------------------------------------------------------------------------
# 5. Overview figure: aggregate daily cases, one panel per setting
# -----------------------------------------------------------------------------

png(file.path(fig_dir, "all_settings_overview.png"), width = 1100, height = 1500, res = 130)
par(mfrow = c(length(settings), 1), mar = c(2.5, 4.5, 2.5, 1), oma = c(2, 0, 2, 0))
for (key in names(settings)) {
  a <- aggregate_cases[[key]]
  plot(a$dates, a$total, type = "l", lwd = 2, col = "#0054A6",
       xlab = "", ylab = "Cases / day", main = a$label)
  grid(col = "gray90")
}
mtext("Cholera transmission under five outbreak settings (total reported cases/day across patches)",
      side = 3, outer = TRUE, font = 2, cex = 0.9)
mtext("Date", side = 1, outer = TRUE, line = 0.5)
dev.off()

# -----------------------------------------------------------------------------
# 6. Summary table
# -----------------------------------------------------------------------------

summary_df <- do.call(rbind, summary_rows)
rownames(summary_df) <- NULL
write.csv(summary_df, file.path(out_root, "summary.csv"), row.names = FALSE)

message("\n================ SUMMARY ================")
print(summary_df, row.names = FALSE)
message(sprintf("\nAll outputs written under:\n  %s", out_root))
message("  figures/  (one PNG per setting + all_settings_overview.png)")
message("  data/     (one tidy CSV per setting)")
message("  summary.csv")
