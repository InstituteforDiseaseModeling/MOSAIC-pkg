# How many workers the two memory-heavy per-location figure families may use.
# Each worker rendering posterior-detail pages re-reads samples.parquet (~1.2 GB
# at 100,000 x 1,523) and each trajectory worker holds the exported
# trajectories_ensemble object (~79 MB at 40 locations). Neither cost scales
# with the number of locations, only with the number of workers, so the fan-out
# is capped independently of the calibration cluster's size -- an 80-worker
# production cluster would otherwise want ~96 GB for the detail pages alone.
.MOSAIC_DETAIL_MAX_WORKERS <- 8L

# Seed for the renderer's HSIC recompute, used only when a run directory has no
# parameter_sensitivity.csv, so repeated renders of that directory agree.
.MOSAIC_RENDER_SENSITIVITY_SEED <- 20240101L

#' Unnest single-element lists produced by jsonlite
#'
#' \code{jsonlite::read_json(simplifyVector = FALSE)} wraps every scalar in a
#' length-1 list. This collapses those so the prior/posterior objects can be
#' indexed by name. Package-scoped so the renderer and
#' \code{plot_model_distributions()} parse identically -- it used to be a local
#' closure inside the latter, which made it unreachable from anywhere else.
#'
#' @param x A parsed JSON object.
#' @return \code{x} with single-element unnamed lists collapsed.
#' @noRd
.mosaic_unnest_json <- function(x) {
  if (is.list(x) && length(x) == 1 && !is.null(names(x))) return(x)
  if (is.list(x) && length(x) == 1) return(x[[1]])
  if (is.list(x)) return(lapply(x, .mosaic_unnest_json))
  x
}

#' Location codes carried by a parsed prior/posterior methods list
#'
#' Single source of truth for "which locations does this run estimate
#' per-location parameters for". \code{plot_model_distributions()} uses it to
#' decide what to draw; \code{render_MOSAIC_figures()} uses it to decide what to
#' fan out. Keeping one derivation avoids the lockstep-sibling drift of
#' CLAUDE.md lesson #11.
#'
#' @param methods_data Named list of unnested prior/posterior objects.
#' @return Character vector of ISO codes, or NULL when none are present.
#' @noRd
.mosaic_location_codes_from_methods <- function(methods_data) {
  for (method_data in methods_data) {
    pl <- method_data$parameters_location
    if (is.null(pl)) next
    for (param in names(pl)) {
      if (!is.null(pl[[param]]$location)) return(names(pl[[param]]$location))
    }
  }
  NULL
}

#' Location codes for a run, read from its posterior (and quantile) artifacts
#'
#' File-level wrapper over \code{.mosaic_location_codes_from_methods()}, unioned
#' with the location column of the quantiles CSV when one is given -- the
#' posterior-detail plots derive their location set from both sources, so both
#' must be represented or a location would silently never render.
#'
#' @param posteriors_file Path to the posteriors JSON, or NULL.
#' @param quantiles_file Optional path to the posterior quantiles CSV.
#' @return Character vector of ISO codes (possibly empty).
#' @noRd
.mosaic_posterior_location_codes <- function(posteriors_file, quantiles_file = NULL) {
  codes <- character(0)

  if (!is.null(posteriors_file) && file.exists(posteriors_file)) {
    obj <- tryCatch(
      .mosaic_unnest_json(jsonlite::read_json(posteriors_file, simplifyVector = FALSE)),
      error = function(e) {
        # Never silent: a swallowed failure here degrades to quantiles-only and
        # silently drops whole locations from the figure set.
        warning("could not parse ", posteriors_file, " for location codes: ",
                conditionMessage(e), call. = FALSE)
        NULL
      }
    )
    if (!is.null(obj)) {
      from_json <- .mosaic_location_codes_from_methods(list(obj))
      if (!is.null(from_json)) codes <- union(codes, from_json)
    }
  }

  if (!is.null(quantiles_file) && file.exists(quantiles_file)) {
    q <- tryCatch(utils::read.csv(quantiles_file, stringsAsFactors = FALSE),
                  error = function(e) NULL)
    if (!is.null(q) && "location" %in% names(q)) {
      loc <- unique(q$location[!is.na(q$location) & nzchar(q$location)])
      codes <- union(codes, loc)
    }
  }

  codes
}

#' Build a per-location render worker in a minimal environment
#'
#' Defined at FILE scope on purpose. A closure created inside
#' \code{render_MOSAIC_figures()} would carry that function's frame as its
#' environment, and \code{parLapply} serialises a closure together with its
#' environment -- by the time figures render, that frame holds the ensemble and
#' trajectory objects, so every worker chunk would ship hundreds of megabytes.
#' Built here the closure's parent is the package namespace, so only
#' \code{fn_name} (a string), \code{args} (file paths and flags) and
#' \code{arg_name} travel.
#'
#' @param fn_name Name of the exported MOSAIC plotting function to call.
#' @param args Named list of arguments shared across locations.
#' @param arg_name Name of the argument that receives the per-location value.
#' @return A function of one argument suitable for \code{parLapplyLB}.
#' @noRd
.mosaic_mk_render_worker <- function(fn_name, args, arg_name) {
  force(fn_name); force(args); force(arg_name)
  function(el) {
    # Inlined (not .mosaic_with_null_device()) so a worker running an older
    # installed build still resolves it.
    grDevices::pdf(NULL)
    dev <- grDevices::dev.cur()
    on.exit(if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev),
            add = TRUE)
    a <- args
    a[[arg_name]] <- el
    do.call(getExportedValue("MOSAIC", fn_name), a)
  }
}

#' Render one trajectory page from worker globals
#'
#' Takes \code{traj} and \code{out_traj} from the worker's global environment
#' (put there once per worker by \code{clusterExport}) rather than as arguments,
#' so the ~79 MB trajectories object is shipped once per worker instead of once
#' per page.
#'
#' @param location Location code to render.
#' @return Invisibly, whatever \code{plot_model_trajectories()} returns.
#' @noRd
.mosaic_traj_render_worker <- function(location) {
  grDevices::pdf(NULL)
  dev <- grDevices::dev.cur()
  on.exit(if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev),
          add = TRUE)
  plot_model_trajectories(
    trajectories = get("traj", envir = globalenv()),
    location     = location,
    output_dir   = get("out_traj", envir = globalenv()),
    verbose      = FALSE
  )
}

#' Hold a null graphics device for the duration of a render
#'
#' Several plotting functions draw to the current device as a side effect --
#' \code{plot_spatial_hazard()}, \code{plot_diffusion_pi()},
#' \code{plot_departure_tau()} and \code{plot_mobility_flux_matrix()} call
#' \code{print()}, \code{plot_mobility_flux_network()} calls
#' \code{gridExtra::grid.arrange()}, and \code{plot_model_likelihood()} prints
#' when \code{verbose = TRUE}. With no device open, R opens the default one,
#' which under \code{Rscript} is \code{pdf("Rplots.pdf")} in the working
#' directory. Opening \code{pdf(NULL)} first gives those draws somewhere to go
#' that writes nothing. \code{ggsave()} opens and closes its own device and
#' returns to this one, so files are unaffected.
#'
#' @return The device number, for \code{.mosaic_release_device()}.
#' @noRd
.mosaic_hold_null_device <- function() {
  grDevices::pdf(NULL)
  grDevices::dev.cur()
}

#' Close a device opened by .mosaic_hold_null_device(), if still open
#' @param dev Device number.
#' @noRd
.mosaic_release_device <- function(dev) {
  if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev)
  invisible(NULL)
}

#' Signal a figure the render could not produce
#'
#' A warning of class \code{"mosaic_render_failure"}, printed like any other
#' warning; \code{.mosaic_render_figures()} records the group it came from and
#' returns it in the \code{"failures"} attribute. Takes the same arguments as
#' the \code{warning()} calls it replaces.
#' @param ... Pieces of the message, pasted together.
#' @param call. Ignored (the condition never carries a call).
#' @noRd
.mosaic_render_failure <- function(..., call. = FALSE) {
  warning(structure(class = c("mosaic_render_failure", "warning", "condition"),
                    list(message = paste0(...), call = NULL)))
}

#' The failures a render recorded, as a data frame
#' @param x List of one-row data frames (group, message).
#' @return Data frame with columns \code{group} and \code{message}.
#' @noRd
.mosaic_render_failures_df <- function(x = list()) {
  if (!length(x)) return(data.frame(group = character(0), message = character(0), stringsAsFactors = FALSE))
  do.call(rbind, x)
}

#' Render all MOSAIC figures from a finished run directory
#'
#' Reconstructs every \code{run_MOSAIC()} pipeline figure \strong{from the data
#' artifacts on disk} in a finished output directory, writing them into
#' \code{3_results/figures/**}. This is the visualization layer of the
#' modeling/visualization split: \code{run_MOSAIC()} writes a complete,
#' self-describing run directory (all numeric artifacts, ensemble \code{.rds}
#' objects, diagnostic CSVs) independent of plotting, and this function turns
#' that directory into figures. It can therefore be run post-hoc, on a different
#' machine, or repeatedly without re-running calibration.
#'
#' @section Pure read-render (no re-simulation):
#' This function \strong{never} calls \code{calc_model_ensemble()},
#' \code{run_simulation()}, or \code{sample_parameters()}. Ensemble plots are
#' reconstructed from the persisted \code{.rds} objects
#' (\code{2_calibration/ensemble_optimized.rds} or
#' \code{ensemble_candidate.rds}, and \code{medoid_ensemble.rds}). A missing,
#' corrupt, or schema-incompatible artifact causes the affected figure to be
#' \strong{warned-and-skipped}, never rebuilt — rebuilding would trigger local
#' simulation on the client (\code{calc_model_ensemble()} always simulates, via
#' PSOCK or sequentially), which this function deliberately avoids. Every figure
#' is wrapped in \code{tryCatch} so one failure never aborts the rest.
#'
#' @section Calibration diagnostics written before 1.5.1:
#' The \code{"convergence"} group upgrades a
#' \code{3_results/calibration_diagnostics.json} written before MOSAIC 1.5.1 to
#' the 1.5.1 contract before drawing the report: the budget, member bounds and
#' thresholds from \code{1_inputs/control.json}, the full-week weekly series
#' from the prediction CSVs and the persisted ensemble (weekly-summed member
#' trajectories when its arrays were persisted), and every display string. The
#' upgraded file replaces the original, which is kept byte for byte as
#' \code{calibration_diagnostics.pre151.json}; this is the one file the
#' function writes outside \code{3_results/figures/}. A file already at 1.5.1
#' is left untouched.
#'
#' @param dir_output Character. Path to a finished \code{run_MOSAIC()} output
#'   directory (the one containing \code{1_inputs/}, \code{2_calibration/},
#'   \code{3_results/}).
#' @param which Character vector selecting figure groups to render, or
#'   \code{NULL} (default) for all. Valid groups: \code{"convergence"},
#'   \code{"posterior"}, \code{"predictions"}, \code{"ppc"},
#'   \code{"sensitivity"}, \code{"psi_star"},
#'   \code{"spatial"}, \code{"trajectories"}.
#' @param plots Logical. Master switch. When \code{FALSE} the function returns
#'   immediately without rendering (mirrors \code{control$paths$plots}). Default
#'   \code{TRUE}.
#' @param verbose Logical. Print progress messages. Default \code{TRUE}.
#' @param cl Optional PSOCK cluster (from \code{\link{make_mosaic_cluster}}) used
#'   to render the three per-location figure families in parallel: the
#'   prior/posterior distributions, the per-category posterior detail pages, and
#'   the trajectory pages. A cluster passed here is \strong{borrowed, never
#'   stopped} -- the caller owns its lifecycle. One figure per worker process,
#'   each opening and closing its own graphics device, so no device is ever
#'   shared.
#' @param n_cores Integer. When \code{cl} is \code{NULL} and this is greater
#'   than 1, render builds its own PSOCK cluster of this size and stops it before
#'   returning. Capped at \code{.MOSAIC_DETAIL_MAX_WORKERS} for the two
#'   memory-heavy families regardless. Default \code{1L} (serial, unchanged).
#'
#' @section Parallel rendering:
#' At 40 locations this stage is the largest single-threaded block in a
#' production run: measured at 35.9 min of a 260-min 100,000-simulation run, of
#' which \code{plot_model_posteriors_detail()} alone was 20.0 min for 286 PDFs.
#' The work is embarrassingly parallel -- every page is an independent
#' \code{ggsave} to its own filename -- so passing \code{cl} or \code{n_cores}
#' divides it across workers. \code{run_MOSAIC()} passes \code{n_cores}: by the
#' time figures render, the calibration cluster has already been stopped (it goes
#' at \code{R/run_MOSAIC.R}, right after the calibration loop) and
#' \code{calc_model_ensemble()}'s own cluster has come and gone too, so there is
#' nothing left to borrow and nothing to contend with for R's 128-connection
#' ceiling.
#'
#' Per-location failures are isolated: a worker that errors on one location
#' produces a warning on the master and the remaining locations still render,
#' matching the serial path's per-figure \code{tryCatch}.
#'
#' @return Invisibly, a named logical vector indicating which figure groups were
#'   attempted (\code{TRUE}) vs skipped (\code{FALSE}), with attribute
#'   \code{"failures"}: a data frame (\code{group}, \code{message}) with one
#'   row per figure, or set of figures, that an attempted group could not
#'   produce (a plot that failed, or an input artifact that is missing or
#'   unreadable). Each is also raised as a warning; zero rows when every figure
#'   was drawn. Figures a run has no data for by design (mobility figures of a
#'   single-location run, trajectories of a run with
#'   \code{capture_trajectories = FALSE}) are skipped with a message and are
#'   not failures.
#'
#' @seealso \code{\link{run_MOSAIC}} (writes the run directory),
#'   \code{\link{plot_model_ensemble}}, \code{\link{plot_model_ppc}}.
#'
#' @export
render_MOSAIC_figures <- function(dir_output,
                                  which   = NULL,
                                  plots   = TRUE,
                                  verbose = TRUE,
                                  cl      = NULL,
                                  n_cores = 1L) {
  .mosaic_render_figures(dir_output, which = which, plots = plots,
                         verbose = verbose, cl = cl, n_cores = n_cores)
}

#' Render a run directory's figures, optionally with a known central method
#'
#' The body of \code{render_MOSAIC_figures()}. \code{run_MOSAIC()} calls it
#' with the \code{central_method} it resolved, so the in-run render draws and
#' captions the run's own central line without re-deriving it from files on
#' disk; with \code{central_method = NULL} (every post-hoc render) the method
#' is read from the run directory by \code{.mosaic_run_central_method()}.
#'
#' @param dir_output,which,plots,verbose,cl,n_cores See
#'   \code{render_MOSAIC_figures()}.
#' @param central_method \code{NULL}, or a central method (scalar or per
#'   channel) to use instead of the run directory's.
#' @return As \code{render_MOSAIC_figures()}.
#' @noRd
.mosaic_render_figures <- function(dir_output,
                                   which   = NULL,
                                   plots   = TRUE,
                                   verbose = TRUE,
                                   cl      = NULL,
                                   n_cores = 1L,
                                   central_method = NULL) {

  if (!isTRUE(plots)) {
    if (verbose) message("render_MOSAIC_figures: plots = FALSE; nothing to render.")
    return(invisible(structure(stats::setNames(logical(0), character(0)),
                               failures = .mosaic_render_failures_df())))
  }

  if (missing(dir_output) || is.null(dir_output) || !nzchar(dir_output))
    stop("dir_output is required")
  if (!dir.exists(dir_output))
    stop("dir_output does not exist: ", dir_output)

  valid_groups <- c("convergence", "posterior", "predictions", "ppc",
                    "sensitivity", "psi_star", "spatial",
                    "trajectories")
  if (is.null(which)) {
    which <- valid_groups
  } else {
    unknown <- setdiff(which, valid_groups)
    if (length(unknown))
      stop("Unknown figure group(s): ", paste(unknown, collapse = ", "),
           ". Valid: ", paste(valid_groups, collapse = ", "))
  }

  # Directory tree (creates any missing figures subdirs; clean_output = FALSE
  # so existing artifacts are never clobbered).
  dirs <- .mosaic_ensure_dir_tree(dir_output, clean_output = FALSE)

  # Stray draws (print() inside plot_* functions) go here, not to Rplots.pdf.
  null_dev <- .mosaic_hold_null_device()
  on.exit(.mosaic_release_device(null_dev), add = TRUE)

  .vmsg <- function(...) if (verbose) message(sprintf(...))

  # --- Cluster lifecycle -----------------------------------------------------
  # A cluster passed in is the caller's; one built here is ours to stop. Size is
  # capped at .MOSAIC_DETAIL_MAX_WORKERS because the two memory-heavy families
  # cannot use more than that anyway, so a bigger cluster would only cost
  # spin-up time and sockets.
  if (is.null(cl)) {
    n_cores <- suppressWarnings(as.integer(n_cores))
    if (length(n_cores) != 1L || is.na(n_cores)) n_cores <- 1L
    n_cores <- min(n_cores, .MOSAIC_DETAIL_MAX_WORKERS)
    if (n_cores > 1L) {
      # require_root = FALSE: rendering workers are handed explicit paths from the
      # run directory, so demanding set_root_directory() would make this function
      # unusable exactly where it is meant to shine -- post-hoc, on a machine
      # with no MOSAIC tree. Without it the cluster silently failed to start and
      # every render quietly ran serially.
      cl <- tryCatch(make_mosaic_cluster(n_cores = n_cores, type = "PSOCK",
                                         require_root = FALSE),
                     error = function(e) {
                       warning("render_MOSAIC_figures: could not start a cluster (",
                               conditionMessage(e), "); rendering serially.",
                               call. = FALSE)
                       NULL
                     })
      if (!is.null(cl)) {
        .vmsg("Rendering figures on %d workers", length(cl))
        on.exit(try(.mosaic_stop_cluster(cl), silent = TRUE), add = TRUE)
      }
    }
  }

  # --- Per-location dispatch -------------------------------------------------
  # Maps `f` over `x`, on `cl` when one was supplied and there is more than one
  # element to do. Errors are returned as strings rather than thrown, so one bad
  # location cannot abort the group (and a worker-side condition still surfaces
  # on the master, which is not true of a bare warning() inside a PSOCK worker).
  # parLapplyLB, not parLapply: per-location cost varies several-fold with how
  # many parameters a location estimates, so static chunking would leave workers
  # idle behind a long tail.
  .render_map <- function(x, f, label, on = cl) {
    if (!length(x)) return(invisible(NULL))
    wrapped <- function(el) tryCatch({ f(el); NULL },
                                     error = function(e) conditionMessage(e))
    res <- if (is.null(on) || length(on) < 2L || length(x) < 2L) {
      lapply(x, wrapped)
    } else {
      parallel::parLapplyLB(on, x, wrapped)
    }
    for (i in seq_along(res)) {
      if (!is.null(res[[i]]))
        .mosaic_render_failure(label, " failed for ", as.character(x[[i]])[1], ": ", res[[i]],
                               call. = FALSE)
    }
    invisible(NULL)
  }

  # --- Schema-checked .rds loader (P5: load, never rebuild) -------------------
  .load_rds <- function(path, label) {
    if (!file.exists(path)) {
      .mosaic_render_failure(label, ": artifact not found (", path, "); skipping figure.",
                             call. = FALSE)
      return(NULL)
    }
    obj <- tryCatch(readRDS(path), error = function(e) {
      .mosaic_render_failure(label, ": failed to read ", path, " (", conditionMessage(e),
                             "); skipping figure.", call. = FALSE)
      NULL
    })
    if (is.null(obj)) return(NULL)
    sv <- .mosaic_artifact_schema_version(obj)
    if (!is.na(sv) && sv > .MOSAIC_ARTIFACT_SCHEMA_VERSION) {
      .mosaic_render_failure(label, ": artifact schema v", sv, " is newer than this package ",
                             "(v", .MOSAIC_ARTIFACT_SCHEMA_VERSION, "); skipping figure.",
                             call. = FALSE)
      return(NULL)
    }
    obj
  }

  # --- Resolve the canonical posterior ensemble .rds --------------------------
  # Prefer the optimized ensemble (canonical when optimize_subset succeeded),
  # falling back to the candidate (tier) ensemble.
  .resolve_ensemble_rds <- function() {
    opt  <- file.path(dirs$calibration, "ensemble_optimized.rds")
    cand <- file.path(dirs$calibration, "ensemble_candidate.rds")
    if (file.exists(opt)) opt else if (file.exists(cand)) cand else NA_character_
  }

  # --- Resolve the posterior columns (the prediction members) ---------------
  # The posterior is built from the draws the predictions use under every
  # weighting scheme: the optimised subset when samples.parquet has a usable
  # one, else the ensemble members (is_best_subset / weight_best). The scheme
  # (from control.json: posterior_weighting, or best_subset_weighting before
  # 1.4.0; a run whose control predates both is "saturated") only labels the
  # source. .mosaic_posterior_cols() is the mapping
  # run_MOSAIC() itself uses, so a post-hoc render reads the same columns the
  # run built its posterior from, for new and pre-1.3.0 run directories alike.
  .resolve_posterior_cols <- function() {
    weighting <- tryCatch({
      cf <- file.path(dirs$inputs, "control.json")
      ctl <- if (file.exists(cf)) jsonlite::fromJSON(cf, simplifyVector = TRUE) else NULL
      ctl <- if (!is.null(ctl$control)) ctl$control else ctl
      w <- ctl$targets$posterior_weighting %||% ctl$targets$best_subset_weighting
      if (is.character(w) && length(w) == 1L) w else "saturated"
    }, error = function(e) "saturated")
    use_opt <- FALSE
    sp <- file.path(dirs$calibration, "samples.parquet")
    if (file.exists(sp)) {
      # Only the one flag column is needed; the full table is ~1.2 GB at production scale.
      res <- tryCatch(arrow::read_parquet(sp, col_select = dplyr::any_of("is_best_subset_opt")),
                      error = function(e) NULL)
      use_opt <- !is.null(res) && "is_best_subset_opt" %in% names(res) &&
                 isTRUE(any(as.logical(res$is_best_subset_opt), na.rm = TRUE))
    }
    .mosaic_posterior_cols(weighting, use_opt)
  }

  # --- Resolve central_method from the run's control.json -------------------
  .resolve_central <- function()
    .mosaic_run_central_method(dirs$inputs, results_dir = dirs$results,
                               calibration_dir = dirs$calibration)

  files <- list(
    samples     = file.path(dirs$calibration, "samples.parquet"),
    priors      = file.path(dirs$inputs, "priors.json"),
    quantiles   = file.path(dirs$cal_posterior, "posterior_quantiles.csv"),
    posteriors  = file.path(dirs$cal_posterior, "posteriors.json"),
    wm_csv      = file.path(dirs$res_fig_diag, "model_fit_windows.csv")
  )

  post_cols  <- .resolve_posterior_cols()
  subset_col <- post_cols$subset_col   # weighted posterior (density / detail plots)
  weight_col <- post_cols$weight_col
  sample_col <- post_cols$sample_col   # posterior draws (sensitivity / correlation)
  # run_MOSAIC() passes the method it resolved; a post-hoc render reads the run
  # directory's. A control.json this renderer cannot interpret must not abort
  # every group.
  central_method <- if (!is.null(central_method)) {
    .mosaic_resolve_central_method(central_method)
  } else tryCatch(.resolve_central(), error = function(e) {
    warning("central_method in control.json could not be resolved (",
            conditionMessage(e), "); assuming the median, the pre-v0.38.0 ",
            "behaviour (the current package default is the median for cases and ",
            "the mean for deaths).", call. = FALSE)
    .mosaic_resolve_central_method("median")
  })

  attempted <- stats::setNames(logical(length(valid_groups)), valid_groups)

  # Each figure the render cannot produce raises a "mosaic_render_failure"
  # warning (.mosaic_render_failure()); the group it came from is recorded here
  # and returned, so a caller (run_MOSAIC() logs them) sees which groups lost
  # figures. The warning itself goes on as before.
  failures <- list()
  .in_group <- function(group, expr) withCallingHandlers(expr, mosaic_render_failure = function(w) {
    failures[[length(failures) + 1L]] <<- data.frame(group = group, message = conditionMessage(w),
                                                     stringsAsFactors = FALSE)
  })

  # ===========================================================================
  # CONVERGENCE
  # ===========================================================================
  if ("convergence" %in% which) .in_group("convergence", {
    attempted["convergence"] <- TRUE
    .vmsg("Rendering convergence figures...")

    # The calibration-diagnostics report, from calibration_diagnostics.json
    # (MOSAIC 1.4.0+); a run made before 1.4.0 gets a one-page legacy notice.
    tryCatch(
      .mosaic_render_calibration_report(dir_output, dirs$res_fig_diag, verbose = verbose),
      error = function(e) .mosaic_render_failure("calibration report failed: ", conditionMessage(e), call. = FALSE)
    )

    if (file.exists(files$samples)) {
      tryCatch({
        results <- arrow::read_parquet(
          files$samples, col_select = dplyr::any_of(c("likelihood", "sim", "iter")))
        plot_model_likelihood(results = results, output_dir = dirs$res_fig_diag,
                              verbose = verbose)
      }, error = function(e) .mosaic_render_failure("likelihood curve plot failed: ",
                                                    conditionMessage(e), call. = FALSE))
    }

    # Windowed-metrics figure (from the unconditional CSV).
    if (file.exists(files$wm_csv)) {
      tryCatch({
        wm <- utils::read.csv(files$wm_csv, stringsAsFactors = FALSE)
        .mosaic_plot_windowed_metrics(
          wm, file.path(dirs$res_fig_diag, "model_fit_windows.png"))
      }, error = function(e) .mosaic_render_failure("windowed metrics plot failed: ",
                                                    conditionMessage(e), call. = FALSE))
    }

    # Subset-optimization figure (from subset_opt.rds, written only when the
    # opt-in subset optimiser ran: absence is normal, so no warning).
    subset_opt_path <- file.path(dirs$calibration, "subset_opt.rds")
    subset_opt <- if (file.exists(subset_opt_path)) .load_rds(subset_opt_path, "subset_optimization")
    if (!is.null(subset_opt)) {
      tryCatch(
        plot_model_subset_optimization(
          subset_opt  = subset_opt,
          output_dir  = dirs$res_fig_diag,
          file_prefix = "subset_optimization",
          verbose     = verbose
        ),
        error = function(e) .mosaic_render_failure("subset optimization plot failed: ",
                                                   conditionMessage(e), call. = FALSE)
      )
    }
  })

  # ===========================================================================
  # POSTERIOR (quantiles, distributions, detail)
  # ===========================================================================
  if ("posterior" %in% which) .in_group("posterior", {
    attempted["posterior"] <- TRUE
    .vmsg("Rendering posterior figures...")

    if (file.exists(files$quantiles)) {
      tryCatch(
        plot_model_posterior_quantiles(
          csv_files  = files$quantiles,
          output_dir = dirs$res_fig_post,
          verbose    = verbose
        ),
        error = function(e) .mosaic_render_failure("posterior quantiles plot failed: ",
                                                   conditionMessage(e), call. = FALSE)
      )
    } else {
      .mosaic_render_failure("posterior quantiles: ", files$quantiles, " not found; skipping.",
                             call. = FALSE)
    }

    if (file.exists(files$priors) && file.exists(files$posteriors)) {
      .dist_args <- list(json_files   = c(files$priors, files$posteriors),
                         method_names = c("Prior", "Posterior"),
                         output_dir   = dirs$res_fig_post)
      dist_locs <- tryCatch(
        .mosaic_posterior_location_codes(files$posteriors),
        error = function(e) NULL
      )
      if (is.null(cl) || length(cl) < 2L || is.null(dist_locs) || length(dist_locs) < 2L) {
        tryCatch(do.call(plot_model_distributions, .dist_args),
                 error = function(e) .mosaic_render_failure("distributions plot failed: ",
                                                            conditionMessage(e), call. = FALSE))
      } else {
        # Global page first (it is a single figure, not per-location), then fan
        # the per-location pages out. `locations = character(0)` renders only the
        # global page; a location vector renders only those locations.
        tryCatch(do.call(plot_model_distributions,
                         c(.dist_args, list(locations = character(0)))),
                 error = function(e) .mosaic_render_failure("distributions plot failed (global): ",
                                                            conditionMessage(e), call. = FALSE))
        .render_map(dist_locs,
                    .mosaic_mk_render_worker("plot_model_distributions",
                                             .dist_args, "locations"),
                    "distributions plot")
      }
    }

    if (file.exists(files$quantiles) && file.exists(files$samples) &&
        file.exists(files$priors)) {
      .det_args <- list(
        quantiles_file  = files$quantiles,
        results_file    = files$samples,
        priors_file     = files$priors,
        posteriors_file = if (file.exists(files$posteriors)) files$posteriors else NULL,
        output_dir      = dirs$res_fig_post_detail,
        subset_col      = subset_col,
        weight_col      = weight_col,
        verbose         = verbose
      )
      det_locs <- tryCatch(
        .mosaic_posterior_location_codes(files$posteriors, files$quantiles),
        error = function(e) NULL
      )
      # Each worker re-reads samples.parquet rather than receiving it: the read
      # is 0.2 s (measured at 100,000 x 1,523 on dugong) while the frame is
      # ~1.2 GB, so shipping it would cost far more than re-reading it. The
      # trade is worker MEMORY, which is why the fan-out is capped -- see
      # .MOSAIC_DETAIL_MAX_WORKERS.
      if (is.null(cl) || length(cl) < 2L || is.null(det_locs) || length(det_locs) < 2L) {
        tryCatch(do.call(plot_model_posteriors_detail, .det_args),
                 error = function(e) .mosaic_render_failure("posteriors detail plot failed: ",
                                                            conditionMessage(e), call. = FALSE))
      } else {
        sub_cl <- cl[seq_len(min(length(cl), .MOSAIC_DETAIL_MAX_WORKERS))]
        tryCatch(do.call(plot_model_posteriors_detail,
                         c(.det_args, list(locations = character(0)))),
                 error = function(e) .mosaic_render_failure("posteriors detail plot failed (global): ",
                                                            conditionMessage(e), call. = FALSE))
        .render_map(det_locs,
                    .mosaic_mk_render_worker("plot_model_posteriors_detail",
                                             .det_args, "locations"),
                    "posteriors detail plot", on = sub_cl)
      }
    }
  })

  # ===========================================================================
  # SENSITIVITY (HSIC + correlation)
  # ===========================================================================
  if ("sensitivity" %in% which) .in_group("sensitivity", {
    attempted["sensitivity"] <- TRUE
    .vmsg("Rendering parameter sensitivity / correlation figures...")

    if (file.exists(files$samples)) {
      # run_MOSAIC() already wrote parameter_sensitivity.csv in its data layer.
      # Render from that artifact rather than re-running HSIC, which would
      # overwrite it with a fresh Monte Carlo resample on every render. Only a
      # directory without the CSV is recomputed, on a fixed seed so re-renders
      # agree, and the caller's RNG stream is restored afterwards.
      sens_csv <- file.path(dirs$res_fig_diag, "parameter_sensitivity.csv")
      sens_pre <- .mosaic_read_sensitivity_csv(sens_csv)
      .plot_sens <- function() plot_model_parameter_sensitivity(
        results_file = files$samples,
        priors_file  = if (file.exists(files$priors)) files$priors else NULL,
        output_dir   = dirs$res_fig_diag,
        sensitivity  = sens_pre,
        subset_col   = sample_col,
        verbose      = verbose
      )
      tryCatch(
        if (is.null(sens_pre)) {
          .mosaic_with_fixed_seed(.MOSAIC_RENDER_SENSITIVITY_SEED, .plot_sens)
        } else {
          .plot_sens()
        },
        error = function(e) .mosaic_render_failure("parameter sensitivity plot failed: ",
                                                   conditionMessage(e), call. = FALSE)
      )
      tryCatch(
        plot_model_parameter_correlation(
          results_file = files$samples,
          priors_file  = if (file.exists(files$priors)) files$priors else NULL,
          output_dir   = dirs$res_fig_diag,
          subset_col   = sample_col,
          verbose      = verbose
        ),
        error = function(e) .mosaic_render_failure("parameter correlation plot failed: ",
                                                   conditionMessage(e), call. = FALSE)
      )
    } else {
      .mosaic_render_failure("sensitivity: ", files$samples, " not found; skipping.",
                             call. = FALSE)
    }
  })

  # ===========================================================================
  # PREDICTIONS (ensemble + medoid prediction plots from persisted .rds)
  # ===========================================================================
  if ("predictions" %in% which) .in_group("predictions", {
    attempted["predictions"] <- TRUE
    .vmsg("Rendering prediction figures...")

    # Posterior ensemble. show_burn_in = TRUE draws the predictions from the
    # first time step with the unscored head shaded; the prediction CSVs keep
    # that head blank.
    ens_rds <- .resolve_ensemble_rds()
    if (!is.na(ens_rds)) {
      ensemble <- .load_rds(ens_rds, "ensemble predictions")
      if (!is.null(ensemble) && inherits(ensemble, "mosaic_ensemble")) {
        tryCatch(
          plot_model_ensemble(
            ensemble       = ensemble,
            output_dir     = dirs$res_fig_pred,
            file_prefix    = "ensemble",
            title_label    = "Posterior Ensemble",
            central_method = central_method,
            show_burn_in   = TRUE,
            verbose        = verbose
          ),
          error = function(e) .mosaic_render_failure("ensemble prediction plot failed: ",
                                                     conditionMessage(e), call. = FALSE)
        )
      } else if (!is.null(ensemble)) {
        .mosaic_render_failure("ensemble predictions: ", basename(ens_rds),
                               " is not a mosaic_ensemble; skipping.", call. = FALSE)
      }
    } else {
      .mosaic_render_failure("ensemble predictions: no ensemble .rds found; skipping.",
                             call. = FALSE)
    }

    # Medoid.
    medoid_ensemble <- .load_rds(file.path(dirs$calibration, "medoid_ensemble.rds"),
                                 "medoid predictions")
    if (!is.null(medoid_ensemble) && inherits(medoid_ensemble, "mosaic_ensemble")) {
      tryCatch(
        plot_model_ensemble(
          ensemble       = medoid_ensemble,
          output_dir     = dirs$res_fig_pred,
          file_prefix    = "medoid",
          title_label    = "Medoid Model",
          central_method = central_method,
          show_burn_in   = TRUE,
          verbose        = verbose
        ),
        error = function(e) .mosaic_render_failure("medoid prediction plot failed: ",
                                                   conditionMessage(e), call. = FALSE)
      )
    } else if (!is.null(medoid_ensemble)) {
      .mosaic_render_failure("medoid predictions: medoid_ensemble.rds is not a mosaic_ensemble; skipping.",
                             call. = FALSE)
    }
  })

  # ===========================================================================
  # PPC (posterior predictive checks from the prediction CSVs)
  # ===========================================================================
  if ("ppc" %in% which) .in_group("ppc", {
    attempted["ppc"] <- TRUE
    .vmsg("Rendering posterior predictive check figures...")

    pred_csvs <- list.files(dirs$res_predictions, pattern = "\\.csv$")
    if (length(pred_csvs) > 0L) {
      tryCatch(
        plot_model_ppc(
          predictions_dir = dirs$res_predictions,
          output_dir      = dirs$res_figures,
          verbose         = verbose
        ),
        error = function(e) {
          if (grepl("unused argument", conditionMessage(e))) {
            .mosaic_render_failure("plot_model_ppc using legacy signature; skipping.", call. = FALSE)
          } else {
            .mosaic_render_failure("PPC plot failed: ", conditionMessage(e), call. = FALSE)
          }
        }
      )
    } else {
      .mosaic_render_failure("ppc: no prediction CSVs in ", dirs$res_predictions, "; skipping.",
                             call. = FALSE)
    }
  })

  # ===========================================================================
  # PSI_STAR (raw LSTM psi vs calibrated psi*)
  # ===========================================================================
  if ("psi_star" %in% which) .in_group("psi_star", {
    attempted["psi_star"] <- TRUE
    .vmsg("Rendering psi_star diagnostic figures...")

    # Derive the location list from config.json (avoids needing it passed in).
    location_names <- NULL
    cj <- file.path(dirs$inputs, "config.json")
    if (file.exists(cj)) {
      cfg <- tryCatch(jsonlite::fromJSON(cj, simplifyVector = TRUE),
                      error = function(e) NULL)
      if (!is.null(cfg)) location_names <- cfg$location_name %||% cfg$location
    }

    if (!is.null(location_names) && length(location_names) > 0L) {
      # The raw psi is the run's own config.json psi_jt; get_paths() is only a
      # fallback source for configs without one, so its absence is not fatal.
      PATHS <- tryCatch(get_paths(), error = function(e) NULL)
      tryCatch(
        plot_psi_star_diagnostic(
          dirs           = dirs,
          PATHS          = PATHS,
          location_names = as.character(location_names),
          verbose        = verbose
        ),
        error = function(e) .mosaic_render_failure("psi_star diagnostic plot failed: ",
                                                   conditionMessage(e), call. = FALSE)
      )
    } else {
      .mosaic_render_failure("psi_star: no location_name in config.json; skipping.", call. = FALSE)
    }
  })

  # ===========================================================================
  # SPATIAL (mobility figs 1-4 from config.json with its calibrated mobility
  # parameters -- tau_i, mobility_omega, mobility_gamma -- replaced by their
  # posterior medians; fig 1 prefers the persisted engine pi_ij; hazard/coupling
  # figs 5-6 from persisted engine arrays). Pure read-render (P5): config + .rds
  # + posterior CSV + a packaged basemap only -- never a simulation or a
  # GeoBoundaries API call.
  # ===========================================================================
  if ("spatial" %in% which) .in_group("spatial", {
    attempted["spatial"] <- TRUE
    .vmsg("Rendering spatial-structure figures...")

    out_dir <- dirs$res_fig_spatial
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

    .save_fig <- function(p, file, width = 8, height = 6) {
      tryCatch(
        ggplot2::ggsave(file.path(out_dir, file), plot = p,
                        width = width, height = height, dpi = 200),
        error = function(e) .mosaic_render_failure("spatial: failed to save ", file, " (",
                                                   conditionMessage(e), ")", call. = FALSE))
    }

    # --- Load config.json -----------------------------------------------------
    cfg <- NULL
    cj <- file.path(dirs$inputs, "config.json")
    if (file.exists(cj)) {
      cfg <- tryCatch(jsonlite::fromJSON(cj, simplifyVector = TRUE),
                      error = function(e) NULL)
    }

    if (is.null(cfg)) {
      .mosaic_render_failure("spatial: 1_inputs/config.json missing or unreadable; ",
                             "skipping mobility figures.", call. = FALSE)
    } else if (length(cfg$location_name) < 2L) {
      # Mobility needs two or more locations (calc_mobility_flux()), so a
      # single-location run has no mobility figures to draw: not a failure.
      .vmsg("spatial: single-location run; the mobility figures need two or more locations.")
    } else {
      # 1_inputs/config.json holds the PRE-calibration mobility values; swap in
      # the posterior medians so figs 2-4 match the posterior fig 1.
      post_mob <- .mosaic_posterior_mobility_config(
        cfg, if (!is.null(dirs$res_posterior))
               file.path(dirs$res_posterior, "parameter_estimates.csv"))
      cfg <- post_mob$config
      # Fixed parameters (degenerate posterior rows) and parameters without a
      # posterior keep their config value, which is what the model ran with.
      if (!identical(post_mob$source, "posterior"))
        .vmsg("spatial: mobility figures use %s values for tau_i/mobility_omega/mobility_gamma (%d sampled, %d held fixed, %d without a posterior).",
              post_mob$source, post_mob$n_posterior, post_mob$n_fixed,
              post_mob$n_missing)
      mf <- tryCatch(calc_mobility_flux(cfg), error = function(e) {
        .mosaic_render_failure("spatial: calc_mobility_flux failed (", conditionMessage(e),
                               "); skipping mobility figures.", call. = FALSE)
        NULL
      })

      if (!is.null(mf)) {
        # Fig 1: pi_ij. Prefer the persisted ENGINE pi_ij over the R recompute
        # when present (F4); reconcile its diagonal to NA for display.
        pi_disp <- mf$pi
        pij_art <- .load_rds(file.path(dirs$calibration, "pi_ij_ensemble.rds"),
                             "engine pi_ij")
        if (!is.null(pij_art) && is.list(pij_art) && !is.null(pij_art$array)) {
          pe <- pij_art$array
          if (is.matrix(pe) && all(dim(pe) == dim(mf$pi))) {
            diag(pe) <- NA_real_
            ln <- pij_art$location_name %||% mf$location_name
            dimnames(pe) <- list(ln, ln)
            pi_disp <- pe
          }
        }
        pi_lat <- mf$coords[, "latitude"]
        tryCatch(.save_fig(plot_diffusion_pi(pi_disp,
                                             rownames(pi_disp) %||% mf$location_name,
                                             latitude = pi_lat),
                           "diffusion_pi.png", width = 9, height = 9),
                 error = function(e) .mosaic_render_failure("spatial: diffusion_pi failed: ",
                                                            conditionMessage(e), call. = FALSE))

        # Fig 2: departure tau with its posterior 95% CI; the upstream
        # fit_prob_travel interval (mobility_tau_ci.csv) is used only when the
        # run has no tau_i posterior.
        tau_ci <- post_mob$tau_ci
        tau_ci_file <- file.path(dirs$inputs, "mobility_tau_ci.csv")
        if (is.null(tau_ci)) {
          if (file.exists(tau_ci_file)) {
            tau_ci <- tryCatch(utils::read.csv(tau_ci_file, stringsAsFactors = FALSE),
                               error = function(e) NULL)
          } else {
            warning("spatial: no tau_i posterior interval and no ",
                    "mobility_tau_ci.csv; tau plot is point-only.", call. = FALSE)
          }
        }
        tryCatch(.save_fig(plot_departure_tau(mf$tau, mf$N, mf$location_name, ci = tau_ci),
                           "departure_tau.png", width = 7, height = 9),
                 error = function(e) .mosaic_render_failure("spatial: departure_tau failed: ",
                                                            conditionMessage(e), call. = FALSE))

        # Fig 3: modeled flux matrix.
        tryCatch(.save_fig(plot_mobility_flux_matrix(mf$flux, mf$location_name,
                                                     latitude = mf$coords[, "latitude"]),
                           "mobility_flux_matrix.png", width = 9, height = 9),
                 error = function(e) .mosaic_render_failure("spatial: flux_matrix failed: ",
                                                            conditionMessage(e), call. = FALSE))

        # Fig 4: mobility network over the packaged Africa basemap (or
        # centroid-only when no basemap matches). Never an API call (P5).
        basemap <- .mosaic_load_spatial_basemap(mf$location_name, verbose)
        tryCatch(.save_fig(plot_mobility_flux_network(mf$flux, mf$coords,
                                                      mf$location_name,
                                                      basemap = basemap),
                           "mobility_flux_network.png", width = 9, height = 9),
                 error = function(e) .mosaic_render_failure("spatial: flux_network failed: ",
                                                            conditionMessage(e), call. = FALSE))
      }
    }

    # --- Fig 5: spatial hazard (engine array, element-wise median) ------------
    sh_art <- .load_rds(file.path(dirs$calibration, "spatial_hazard_ensemble.rds"),
                        "spatial hazard")
    if (!is.null(sh_art) && is.list(sh_art) && !is.null(sh_art$array)) {
      H <- sh_art$array
      if (is.matrix(H)) {
        if (is.null(rownames(H)) && !is.null(sh_art$location_name) &&
            nrow(H) == length(sh_art$location_name))
          rownames(H) <- sh_art$location_name
        tryCatch(.save_fig(plot_spatial_hazard(H), "spatial_hazard.png",
                           width = 10, height = 7),
                 error = function(e) .mosaic_render_failure("spatial: hazard plot failed: ",
                                                            conditionMessage(e), call. = FALSE))
      }
    }

    # --- Fig 6: coupling C_ij (engine array, element-wise median; NaN-masked) -
    cpl_art <- .load_rds(file.path(dirs$calibration, "coupling_ensemble.rds"),
                         "coupling")
    if (!is.null(cpl_art) && is.list(cpl_art) && !is.null(cpl_art$array)) {
      C <- cpl_art$array
      if (is.matrix(C)) {
        if (is.null(rownames(C)) && !is.null(cpl_art$location_name) &&
            nrow(C) == length(cpl_art$location_name))
          dimnames(C) <- list(cpl_art$location_name, cpl_art$location_name)
        tryCatch(.save_fig(plot_spatial_correlation_heatmap(C),
                           "spatial_coupling.png", width = 7, height = 6),
                 error = function(e) .mosaic_render_failure("spatial: coupling plot failed: ",
                                                            conditionMessage(e), call. = FALSE))
      }
    }
  })

  # ===========================================================================
  # TRAJECTORIES (comprehensive internal-state channels: compartments, FOI,
  # incidence, burden + derived). Pure read-render (P5): loads the persisted
  # trajectories_ensemble.rds and renders one figure per location -- never a
  # engine replay. Skipped with a message when the run turned capture off, and
  # warned-and-skipped when the artifact is otherwise absent (the run predates
  # the feature, or the capture failed).
  # ===========================================================================
  if ("trajectories" %in% which) .in_group("trajectories", {
    attempted["trajectories"] <- TRUE
    .vmsg("Rendering trajectory figures...")

    # A run that set capture_trajectories = FALSE has no artifact by design, so
    # its absence is a skip, not a figure that could not be drawn.
    traj_file <- file.path(dirs$calibration, "trajectories_ensemble.rds")
    captured <- tryCatch({
      cf <- file.path(dirs$inputs, "control.json")
      ctl <- if (file.exists(cf)) jsonlite::fromJSON(cf, simplifyVector = TRUE) else NULL
      ctl <- if (!is.null(ctl$control)) ctl$control else ctl
      ctl$predictions$capture_trajectories
    }, error = function(e) NULL)
    traj <- if (!file.exists(traj_file) && isFALSE(captured)) {
      .vmsg("trajectories: the run did not capture trajectories (capture_trajectories = FALSE); skipping.")
      NULL
    } else .load_rds(traj_file, "trajectories")
    if (!is.null(traj) && inherits(traj, "mosaic_trajectories")) {
      locs <- traj$location_names
      if (is.null(locs) || !length(locs)) {
        .mosaic_render_failure("trajectories: artifact carries no location_names; skipping.",
                               call. = FALSE)
      } else {
        # Every page needs the whole `traj` object, so unlike the two families
        # above it is exported rather than re-read -- ONCE per worker via
        # clusterExport, never once per page. The artifact is ~79 MB at 40
        # locations x 100k, so the fan-out is capped the same way the detail
        # pages are.
        out_traj <- dirs$res_fig_trajectories
        traj_cl  <- if (is.null(cl)) NULL
                    else cl[seq_len(min(length(cl), .MOSAIC_DETAIL_MAX_WORKERS))]
        if (!is.null(traj_cl) && length(traj_cl) > 1L && length(locs) > 1L) {
          .traj_env <- new.env(parent = emptyenv())
          assign("traj",     traj,     envir = .traj_env)
          assign("out_traj", out_traj, envir = .traj_env)
          parallel::clusterExport(traj_cl, c("traj", "out_traj"), envir = .traj_env)
          # Reparent to globalenv() before dispatch. R serialises a function
          # that is a NAMESPACE BINDING by reference -- it sends the name, and
          # the worker looks it up in ITS MOSAIC, which is whatever library()
          # loaded. An internal added in this version is then "object not found"
          # on any worker running a different build. Reparenting ships the body
          # by value instead, and its `plot_model_trajectories` call resolves
          # through the worker's search path. Same reason .mosaic_run_batch()
          # does this to its worker_func.
          traj_worker <- .mosaic_traj_render_worker
          environment(traj_worker) <- globalenv()
          .render_map(locs, traj_worker, "trajectories plot", on = traj_cl)
        } else {
          for (loc in locs) {
            tryCatch(
              plot_model_trajectories(
                trajectories = traj,
                location     = loc,
                output_dir   = out_traj,
                verbose      = verbose
              ),
              error = function(e) .mosaic_render_failure("trajectories plot failed for ", loc,
                                                         ": ", conditionMessage(e), call. = FALSE)
            )
          }
        }
      }
    } else if (!is.null(traj)) {
      .mosaic_render_failure("trajectories: trajectories_ensemble.rds is not a ",
                             "mosaic_trajectories; skipping.", call. = FALSE)
    }
  })

  if (verbose) message("render_MOSAIC_figures complete.")
  invisible(structure(attempted, failures = .mosaic_render_failures_df(failures)))
}

#' Load the spatial-figure network basemap (Natural Earth, offline)
#'
#' Returns an \pkg{sf} polygon layer for the mobility-network backdrop, or
#' \code{NULL} for the centroid-only fallback. Uses
#' \code{rnaturalearth::ne_countries(continent = "Africa", scale = 50)}, which is
#' served \strong{offline} from the bundled \pkg{rnaturalearthdata} (public
#' domain) — it never downloads and never calls a GeoBoundaries /
#' \code{get_country_shp()} API (P5). The \strong{full} continent is returned
#' (all African countries) so neighbors render as reference outlines; the plotter
#' (\code{\link{plot_mobility_flux_network}}) crops the view to the network
#' countries' bounding box. The Natural Earth \code{iso_a3} field is exposed as
#' \code{iso3}. Returns \code{NULL} (centroid-only fallback) when \pkg{sf} or
#' \pkg{rnaturalearth} is unavailable or the layer cannot be built.
#'
#' @param location_name Character vector of the run's locations (config order).
#'   Retained for signature stability; the full basemap is returned regardless.
#' @param verbose Logical.
#' @return An \pkg{sf} object (the full Africa basemap with an \code{iso3}
#'   column), or \code{NULL}.
#' @noRd
.mosaic_load_spatial_basemap <- function(location_name, verbose = TRUE) {
  if (!requireNamespace("sf", quietly = TRUE) ||
      !requireNamespace("rnaturalearth", quietly = TRUE)) {
    if (verbose)
      message("spatial: 'sf'/'rnaturalearth' unavailable; centroid-only network.")
    return(NULL)
  }
  bm <- tryCatch(
    rnaturalearth::ne_countries(continent = "Africa", scale = 50,
                                returnclass = "sf"),
    error = function(e) NULL)
  if (is.null(bm) || !nrow(bm)) return(NULL)

  # Expose the Natural Earth ISO3 ("iso_a3") as `iso3` for the plotter's crop.
  # iso_a3 covers every African country incl. SSD/TZA/RWA (adm0_a3 does not).
  iso_field <- intersect(c("iso_a3", "iso_a3_eh"), names(bm))[1]
  if (is.na(iso_field)) return(NULL)
  bm$iso3 <- as.character(bm[[iso_field]])
  bm[, "iso3"]
}

# The ensemble central tendency a finished run used, per channel (the in-run
# render does not call this: run_MOSAIC() passes the method it resolved to
# .mosaic_render_figures()). Sources, most authoritative first:
#   1. 3_results/summary.json central_method_cases/_deaths -- the values
#      run_MOSAIC() resolved, written after the in-run render (so available to
#      post-hoc renders only; an earlier run's copy is removed with the other
#      post-calibration artifacts, .mosaic_clear_posterior_artifacts());
#   2. 2_calibration/subset_opt.rds $central_method -- also resolved, present
#      when best-subset optimization ran;
#   3. 1_inputs/control.json predictions$central_method -- the RAW user control,
#      nested under $control (an unnested control is also accepted).
# control.json is ambiguous because jsonlite drops the names of an atomic
# vector: c(deaths = "median", cases = "mean") is stored as ["median","mean"]
# and a single named c(deaths = "median") as the scalar "median". A bare
# two-element array with DIFFERENT values is therefore read in the documented
# order (cases, deaths) with a warning that the order is assumed; equal values
# are unambiguous. A bare scalar is read as applying to both channels, which is
# the documented meaning of a scalar. A control.json without the setting
# predates it (v0.38.0), and those runs used the median.
.mosaic_run_central_method <- function(inputs_dir, results_dir = NULL,
                                       calibration_dir = NULL) {
  valid <- c("mean", "median")
  .pair <- function(cs, dt) {
    v <- c(cases = as.character(cs %||% NA_character_)[1L],
           deaths = as.character(dt %||% NA_character_)[1L])
    if (all(v %in% valid)) v else NULL
  }

  if (!is.null(results_dir)) {
    sj <- file.path(results_dir, "summary.json")
    if (file.exists(sj)) {
      sm <- tryCatch(jsonlite::fromJSON(sj, simplifyVector = TRUE), error = function(e) NULL)
      v <- tryCatch(.pair(sm$central_method_cases, sm$central_method_deaths),
                    error = function(e) NULL)
      if (!is.null(v)) return(v)
    }
  }
  if (!is.null(calibration_dir)) {
    so_path <- file.path(calibration_dir, "subset_opt.rds")
    if (file.exists(so_path)) {
      so <- tryCatch(readRDS(so_path), error = function(e) NULL)
      cm <- if (is.list(so)) so$central_method else NULL
      v <- if (!is.null(cm) && !is.null(names(cm)))
        tryCatch(.pair(cm[["cases"]], cm[["deaths"]]), error = function(e) NULL)
      if (!is.null(v)) return(v)
    }
  }

  cj <- file.path(inputs_dir, "control.json")
  cm <- "median"
  if (file.exists(cj)) {
    ctrl <- tryCatch(jsonlite::fromJSON(cj, simplifyVector = TRUE), error = function(e) NULL)
    v <- tryCatch(ctrl$control$predictions$central_method %||% ctrl$predictions$central_method,
                  error = function(e) NULL)
    if (is.list(v)) v <- unlist(v)
    if (!is.null(v) && length(v) == 2L &&
        (is.null(names(v)) || all(!nzchar(names(v))))) {
      v <- as.character(v)
      if (!identical(v[1L], v[2L]))
        warning("control.json stores a per-channel central_method without its ",
                "channel names (", paste(v, collapse = ", "), "); assuming the ",
                "documented order (cases, deaths). If the run set deaths first, ",
                "the two channels are swapped.", call. = FALSE)
      v <- stats::setNames(v, c("cases", "deaths"))
    }
    if (!is.null(v) && length(v) >= 1L) cm <- v
  }
  .mosaic_resolve_central_method(cm)
}

# Evaluate fn() on an isolated, fixed-seed RNG stream and restore the caller's
# stream afterwards (even on error), so a render neither varies run to run nor
# advances the user's RNG.
.mosaic_with_fixed_seed <- function(seed, fn) {
  state <- .sim_rng_begin(seed)
  on.exit(.sim_rng_end(state), add = TRUE)
  fn()
}

# Read a run's persisted parameter_sensitivity.csv into the list shape
# plot_model_parameter_sensitivity(sensitivity = ) accepts, or NULL when the
# file is absent, unreadable or empty. The weighting and n_used columns record
# how the HSIC draws were chosen; a CSV written before they existed yields a
# generic label and n_used = NA, and the subtitle then omits n.
.mosaic_read_sensitivity_csv <- function(path) {
  if (!file.exists(path)) return(NULL)
  df <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE),
                 error = function(e) NULL)
  need <- c("parameter", "hsic_r2", "p_value", "sig", "description")
  if (is.null(df) || !nrow(df) || !all(need %in% names(df))) return(NULL)
  first_ok <- function(col) {
    if (!col %in% names(df)) return(NA)
    v <- df[[col]][!is.na(df[[col]]) & nzchar(as.character(df[[col]]))]
    if (length(v)) v[1L] else NA
  }
  weighting <- first_ok("weighting")
  n_used    <- suppressWarnings(as.integer(first_ok("n_used")))
  df$sig[is.na(df$sig)] <- ""
  df <- df[order(-df$hsic_r2), need, drop = FALSE]
  rownames(df) <- NULL
  list(sens_df = df,
       subset_label = if (is.na(weighting)) "as computed at calibration" else as.character(weighting),
       n_used = n_used)
}

# Overwrite a run config's calibrated mobility parameters with their posterior
# medians from 3_results/posterior/parameter_estimates.csv, so the mobility
# figures describe the calibrated model rather than the pre-calibration inputs
# in 1_inputs/config.json. The CSV also carries every FIXED parameter, as a
# degenerate row (median == Q2.5 == Q97.5), so a row only counts as a posterior
# when its 95% interval has width; a degenerate or absent row keeps the config
# value, which is the value the calibrated model ran with. Returns
# list(config, tau_ci, source, n_posterior, n_fixed, n_missing): tau_ci is the
# posterior 95% interval of tau_i (location/lower/upper) when every location's
# tau_i was sampled, else NULL (so the caller can use the upstream
# mobility_tau_ci.csv interval); source is "posterior", "partial posterior" or
# "input config".
.mosaic_posterior_mobility_config <- function(cfg, param_csv) {
  out <- list(config = cfg, tau_ci = NULL, source = "input config",
              n_posterior = 0L, n_fixed = 0L, n_missing = 0L)
  if (is.null(param_csv) || !nzchar(param_csv) || !file.exists(param_csv)) return(out)
  pe <- tryCatch(utils::read.csv(param_csv, stringsAsFactors = FALSE),
                 error = function(e) NULL)
  if (is.null(pe) || !all(c("parameter", "median") %in% names(pe))) return(out)

  .get <- function(nm, col = "median") {
    if (!col %in% names(pe)) return(NA_real_)
    v <- pe[[col]][match(nm, pe$parameter)]
    if (length(v) != 1L || !is.finite(v)) NA_real_ else as.numeric(v)
  }
  # "posterior" (interval has width), "fixed" (degenerate row) or "missing".
  # Without quantile columns a fixed parameter cannot be told apart, so a row
  # with a finite median is taken as a posterior.
  .status <- function(nm) {
    med <- .get(nm)
    if (is.na(med)) return("missing")
    lo <- .get(nm, "Q2.5"); hi <- .get(nm, "Q97.5")
    if (is.na(lo) || is.na(hi)) return("posterior")
    scale <- max(abs(c(lo, hi, med)))
    if (abs(hi - lo) <= sqrt(.Machine$double.eps) * scale) "fixed" else "posterior"
  }

  status <- character()
  for (nm in c("mobility_omega", "mobility_gamma")) {
    st <- .status(nm)
    status <- c(status, st)
    if (st == "posterior") cfg[[nm]] <- .get(nm)
  }

  loc <- as.character(cfg$location_name)
  if (length(loc) && length(cfg$tau_i) == length(loc)) {
    tau <- as.numeric(cfg$tau_i)
    keys <- paste0("tau_i_", loc)
    st_tau <- vapply(keys, .status, character(1L), USE.NAMES = FALSE)
    status <- c(status, st_tau)
    hit <- st_tau == "posterior"
    tau[hit] <- vapply(keys[hit], .get, numeric(1L), USE.NAMES = FALSE)
    cfg$tau_i <- tau
    if (all(hit)) {
      lo <- vapply(keys, .get, numeric(1L), col = "Q2.5",  USE.NAMES = FALSE)
      hi <- vapply(keys, .get, numeric(1L), col = "Q97.5", USE.NAMES = FALSE)
      if (!anyNA(lo) && !anyNA(hi))
        out$tau_ci <- data.frame(location = loc, lower = lo, upper = hi,
                                 stringsAsFactors = FALSE)
    }
  }

  out$config      <- cfg
  out$n_posterior <- sum(status == "posterior")
  out$n_fixed     <- sum(status == "fixed")
  out$n_missing   <- sum(status == "missing")
  out$source <- if (out$n_posterior == 0L) "input config" else
    if (out$n_posterior == length(status)) "posterior" else "partial posterior"
  out
}


#' Upgrade a run's calibration_diagnostics.json to the 1.5.1 contract
#'
#' A file written before MOSAIC 1.5.1 (no \code{schema_revision}) lacks the
#' fields the 1.5.1 report and the dashboard read. They are derived
#' deterministically from the run directory:
#' \itemize{
#'   \item \code{run.max_simulations_total}, \code{run.n_simulations_requested},
#'     \code{run.min_ensemble_members}, \code{run.max_ensemble_members} and
#'     \code{status.thresholds} from \code{1_inputs/control.json};
#'     \code{run.central_method} from the prediction CSVs;
#'   \item \code{fit.weekly} (every complete week, \code{scored}, nullable
#'     \code{observed}) and \code{fit.weekly_meta} from
#'     \code{3_results/predictions/predictions_ensemble_*.csv} and the persisted
#'     ensemble (\code{2_calibration/ensemble_optimized.rds}, else
#'     \code{ensemble_candidate.rds}): the weekly-summed member trajectories
#'     when its arrays were persisted (\code{persist_ensemble_arrays = TRUE},
#'     as in production), else the weekly sums of the daily table
#'     (\code{weekly_meta$source = "daily_sums"}); with no prediction CSV the
#'     file's own scored weeks are kept;
#'   \item every display field, by \code{.mosaic_calrep_complete()}: the same
#'     function the 1.5.1 writer uses, so the strings match a 1.5.1 run's.
#' }
#' The upgraded file replaces \code{calibration_diagnostics.json} (written
#' atomically) so the dashboard reads old runs through the 1.5.1 contract; the
#' original is kept, byte for byte, as \code{calibration_diagnostics.pre151.json}
#' (never overwritten). \code{run.mosaic_version} stays the version that ran
#' the calibration; an \code{upgrade} block records the upgrading version and
#' the weekly source. A file already at 1.5.1 is returned untouched.
#' @param dir_output Run directory.
#' @param write Logical; write the upgraded file (and the backup). Default TRUE.
#' @param verbose Logical.
#' @return The upgraded diagnostics (parsed list), invisibly; NULL when the
#'   run has no readable schema-2 file.
#' @noRd
.mosaic_upgrade_calibration_diagnostics <- function(dir_output, write = TRUE, verbose = FALSE) {
  js <- file.path(dir_output, "3_results", "calibration_diagnostics.json")
  if (!file.exists(js)) return(NULL)
  j <- tryCatch(jsonlite::read_json(js, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(j) || !identical(as.character(unlist(j$schema_version)), "2")) return(NULL)
  if (identical(.mosaic_cd_chr(j$schema_revision), .mosaic_cd_revision())) return(invisible(j))
  num <- function(x) .mosaic_cd_num(x)

  # control.json (nested under $control since v0.98)
  cf <- file.path(dir_output, "1_inputs", "control.json")
  ctl <- if (file.exists(cf)) tryCatch(jsonlite::read_json(cf, simplifyVector = TRUE), error = function(e) NULL)
  ctl <- if (!is.null(ctl$control)) ctl$control else ctl
  if (!is.null(ctl)) {
    j$run$n_simulations_requested <- num(ctl$calibration$n_simulations)
    j$run$max_simulations_total <- num(ctl$calibration$max_simulations_total)
    j$run$min_ensemble_members <- num(ctl$targets$min_ensemble_members)
    j$run$max_ensemble_members <- num(ctl$targets$max_ensemble_members)
    th <- tryCatch(.mosaic_convergence_thresholds(ctl$targets$status_thresholds), error = function(e) NULL)
    if (!is.null(th)) { j$status$thresholds <- th; j$status$thresholds_source <- "run control" }
  }

  # weekly series: prediction CSVs + persisted ensemble
  pdir <- file.path(dir_output, "3_results", "predictions")
  csvs <- list.files(pdir, pattern = "^predictions_ensemble_.*\\.csv$", full.names = TRUE)
  csvs <- csvs[!grepl("_all\\.csv$", csvs)]
  pt <- if (length(csvs)) tryCatch(do.call(rbind, lapply(csvs, utils::read.csv, stringsAsFactors = FALSE)),
                                   error = function(e) NULL)
  weekly_source <- "scored_weeks"
  if (!is.null(pt) && nrow(pt)) {
    cal <- file.path(dir_output, "2_calibration")
    rds <- c(file.path(cal, "ensemble_optimized.rds"), file.path(cal, "ensemble_candidate.rds"))
    rds <- rds[file.exists(rds)]
    ens <- NULL
    for (f in rds) {
      e <- tryCatch(readRDS(f), error = function(e) NULL)
      if (!is.null(e) && !is.null(e$cases_array)) { ens <- e; break }
    }
    wk <- .mosaic_calibration_weekly(pt, ensemble = ens)
    j$fit$weekly <- wk$weekly
    j$fit$weekly_meta <- wk$meta
    j$run$central_method <- wk$meta$central_method
    weekly_source <- wk$meta$source
  }

  j$run$mosaic_version <- j$run$mosaic_version %||% NA_character_
  j <- .mosaic_calrep_complete(j, .mosaic_glossary())
  j$upgrade <- list(from_schema_revision = NA_character_,
                    by_mosaic_version = as.character(utils::packageVersion("MOSAIC")),
                    weekly_source = weekly_source, control_read = !is.null(ctl))
  if (isTRUE(write)) {
    ok <- tryCatch({
      bak <- file.path(dirname(js), "calibration_diagnostics.pre151.json")
      if (!file.exists(bak)) file.copy(js, bak, overwrite = FALSE, copy.date = TRUE)
      .mosaic_write_calibration_diagnostics(j, js)
      TRUE
    }, error = function(e) {
      warning("calibration_diagnostics.json not upgraded on disk: ", conditionMessage(e), call. = FALSE)
      FALSE
    })
    if (ok && isTRUE(verbose)) message("Upgraded calibration_diagnostics.json to ", .mosaic_cd_revision(), ": ", js)
  }
  invisible(j)
}

#' Render the calibration-diagnostics report of a run directory
#'
#' \code{plot_model_calibration_report()} on
#' \code{3_results/calibration_diagnostics.json}, written to
#' \code{3_results/figures/diagnostics/calibration_report.pdf}. A file from
#' before MOSAIC 1.5.1 is first upgraded on disk
#' (\code{.mosaic_upgrade_calibration_diagnostics()}). A run made before MOSAIC
#' 1.4.0 (decided from summary.json's \code{schema_version}, or, with no
#' readable summary.json, from the MOSAIC version in environment.json) gets a
#' single page carrying the shared legacy notice, and any other run whose
#' diagnostics file is missing or unreadable gets a page saying so; either
#' page has the report footer, and nothing fails.
#' @param dir_output Run directory.
#' @param fig_dir Destination directory.
#' @param verbose Logical.
#' @return The PDF path, invisibly.
#' @noRd
.mosaic_render_calibration_report <- function(dir_output, fig_dir, verbose = FALSE) {
  js <- file.path(dir_output, "3_results", "calibration_diagnostics.json")
  sm_path <- file.path(dir_output, "3_results", "summary.json")
  sm <- if (file.exists(sm_path)) tryCatch(jsonlite::read_json(sm_path), error = function(e) NULL)
  # Legacy or not is decided by the run's schema (R8), not by whether the
  # diagnostics file happens to be there: a 1.4.0 run that lost it is not
  # "made before 1.4.0".
  schema2 <- !is.null(sm) && .mosaic_calrep_is_schema2(sm)
  if (file.exists(js) && (schema2 || is.null(sm))) {
    up <- tryCatch(.mosaic_upgrade_calibration_diagnostics(dir_output, write = TRUE, verbose = verbose),
                   error = function(e) {
                     warning("calibration_diagnostics.json upgrade failed: ", conditionMessage(e), call. = FALSE)
                     NULL
                   })
    out <- tryCatch(plot_model_calibration_report(up %||% js, dir_output = fig_dir, verbose = verbose),
                    error = function(e) {
                      .mosaic_render_failure("calibration report: ", conditionMessage(e), call. = FALSE)
                      NULL
                    })
    if (!is.null(out)) return(out)
  }
  gl <- .mosaic_glossary()
  # The version that made the run (environment.json R$MOSAIC), and the run's
  # location rather than the directory name (PN3).
  env_path <- file.path(dir_output, "1_inputs", "environment.json")
  env <- if (file.exists(env_path)) tryCatch(jsonlite::read_json(env_path), error = function(e) NULL)
  ver <- unlist(env$R$MOSAIC %||% env$mosaic_version %||% NULL)
  # "Made before 1.4.0" needs evidence: a summary.json that is not schema 2,
  # or, with no readable summary.json, an environment.json version before
  # 1.4.0. run_MOSAIC() renders before it writes summary.json, so a current
  # run whose diagnostics could not be written or drawn gets the "missing" page.
  pre140 <- if (!is.null(sm)) !schema2 else
    length(ver) == 1L &&
      isTRUE(numeric_version(sub("[^0-9.].*$", "", as.character(ver)), strict = FALSE) < "1.4.0")
  what <- if (pre140) "pre140" else "missing"
  notice <- .mosaic_calrep_legacy_text(what, gl)
  detail <- .mosaic_calrep_legacy_text(paste0(what, "_detail"), gl)
  # summary.json's location is the names joined by ", " (names hold no comma).
  # The label is the report's run title, so a long list stays on the page.
  cfg_path <- file.path(dir_output, "1_inputs", "config.json")
  locs <- if (!is.null(sm$location)) strsplit(as.character(unlist(sm$location))[1], ", ", fixed = TRUE)[[1]]
          else if (file.exists(cfg_path))
            tryCatch(as.character(unlist(jsonlite::read_json(cfg_path)$location_name)), error = function(e) NULL)
  locs <- locs[!is.na(locs) & nzchar(locs)]
  run_lab <- if (length(locs)) .mosaic_calrep_title(list(run = list(locations = locs)), gl)
             else basename(normalizePath(dir_output, mustWork = FALSE))
  foot <- .mosaic_fill(.mosaic_gl_text(gl, "footer"), title = run_lab, version = if (length(ver) == 1L) ver else "?",
                       date = format(Sys.Date()), page = 1L, pages = 1L)
  dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
  out <- file.path(fig_dir, "calibration_report.pdf")
  tmp <- tempfile(pattern = "calibration_report_", tmpdir = fig_dir, fileext = ".pdf")
  grDevices::pdf(tmp, width = 11, height = 8.5, useDingbats = FALSE)
  dev <- grDevices::dev.cur()
  on.exit(if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev), add = TRUE)
  grid::grid.newpage()
  grid::grid.text(.mosaic_calrep_legacy_text("title", gl), x = 0.06, y = 0.9, hjust = 0,
                  gp = grid::gpar(fontsize = 18, fontface = "bold"))
  grid::grid.text(run_lab, x = 0.06, y = 0.85, hjust = 0, gp = grid::gpar(fontsize = 11, col = "grey40"))
  grid::grid.text(paste0(notice, "."), x = 0.06, y = 0.75, hjust = 0, gp = grid::gpar(fontsize = 13))
  grid::grid.text(detail, x = 0.06, y = 0.68, hjust = 0, vjust = 1, gp = grid::gpar(fontsize = 10, col = "grey30"))
  grid::grid.text(foot, x = 0.965, y = 0.025, hjust = 1, gp = grid::gpar(fontsize = 7.5, col = "grey50"))
  grDevices::dev.off(dev)
  if (!file.rename(tmp, out)) { file.copy(tmp, out, overwrite = TRUE); unlink(tmp) }
  if (isTRUE(verbose)) message("Calibration report (", what, " notice): ", out)
  invisible(out)
}
