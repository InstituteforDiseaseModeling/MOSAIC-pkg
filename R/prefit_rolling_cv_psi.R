#' Pre-fit and freeze the environmental-suitability (psi) cache for rolling CV
#'
#' Fits the environmental-suitability (psi) LSTM once per rolling-origin cutoff
#' \code{T} (with \code{fit_date_stop = T}) and freezes each fit's daily psi
#' prediction into a per-cutoff CSV under \code{dir_cache}. The frozen cache is
#' consumed by \code{\link{run_rolling_cv}} via its \code{psi_cache} argument, so
#' the (expensive) psi fit is run exactly once per cutoff and
#' the calibration backtest reuses the identical frozen psi across reruns.
#'
#' @details
#' \strong{Leakage discipline.} Each cutoff's fit uses \code{fit_date_stop = T}
#' (no observation after \code{T} informs the psi representation); the prediction
#' window (\code{pred_date_start}/\code{pred_date_stop}) is harness-owned and held
#' fixed across cutoffs so every frozen CSV spans the same grid.
#'
#' \strong{Leak-free v7.4 hazard panel (opt-in).} When the RAW
#' \code{est_suitability_spec} requests \code{feature_set = "v7.4"}, the four
#' imputed hazard channels (flood/cyclone/drought probabilities) would LEAK if
#' their GAMs were fit once on the full series: a fold's covariates would depend
#' on outcomes in that fold's OOS future. To prevent this, for each cutoff
#' \code{T} this function rebuilds a \emph{leak-free} panel via
#' \code{\link{compile_suitability_data}(gam_train_stop = T, include_flood_prob
#' = TRUE)} -- every hazard GAM is fit only on rows with \code{date <= T} and
#' then predicts every row -- writes it to \code{dir_cache/panel_v74_<T>.csv},
#' and fits psi via \code{est_suitability(source_csv = <panel>, feature_set =
#' "v7.4", fit_date_stop = T)}. The panel is compiled ONCE per cutoff and reused
#' across the whole \eqn{\ge}10-seed psi ensemble (the 3 GAMs are not refit per
#' seed). When v7.4 is not requested the DEFAULT path is unchanged: psi is fit
#' from the canonical panel with no \code{source_csv} and no
#' \code{gam_train_stop} (v1/v7.3 behaviour). That panel is \strong{not}
#' leak-free: its per-country target anchors (for the precomputed
#' \code{target_*} responses, including the default) and the flood-probability
#' GAM behind the \code{emdat_flood_prob*} channels of the default
#' \code{"v7.3"} feature set were fitted on every row, including rows after
#' \code{T}. The function warns in that case, and the manifest entries carry no
#' \code{hazard_panel = "v7.4_leakfree"} marker, which
#' \code{\link{run_rolling_cv}} also warns about.
#'
#' \strong{Panel-window alignment (v7.4).} The leak-free panel's compile/GAM-fit
#' window is deliberately aligned to the psi-LSTM \emph{training} window
#' \[\code{fit_date_start}, T\], NOT an arbitrary-wide (e.g. 2000->2027)
#' span. Imputed hazard-probability magnitudes dilute when the compile window is
#' wider than the LSTM fit window (more all-zero rows shrink the same event
#' labels), so the hazard probabilities the LSTM ingests must be computed over
#' the same rows the LSTM trains on. The compile \code{date_start} is therefore
#' resolved from the spec's LSTM \code{fit_date_start}
#' (\code{est_suitability_spec$arch_control$fit_date_start}, default
#' \code{"2015-01-01"}) and \code{date_stop} from the cutoff \code{T}. This
#' resolved window is folded into the cache spec-hash (below) so a panel built
#' over a different window cannot be silently reused.
#'
#' \strong{Isolated, atomic writes.} Each cutoff's \code{est_suitability()} fit
#' runs with \code{MODEL_INPUT} (and \code{DOCS_FIGURES}) redirected to a
#' private scratch directory, so it never overwrites the canonical
#' \code{PATHS$MODEL_INPUT/pred_psi_suitability_day.csv} that
#' \code{data-raw/make_config_default.R} reads, and concurrent calls sharing one
#' \code{PATHS} cannot pick up each other's psi. The fitted file is copied into
#' \code{dir_cache/psi_<T>.csv} via a tempfile + \code{file.rename} so a
#' partially-written cache file can never be observed. Concurrent calls must
#' still use different \code{dir_cache} directories: the manifest itself is
#' not locked.
#'
#' \strong{Cache key (spec hash).} For each cutoff a \code{spec_hash} is computed
#' over \code{list(fit_date_stop = T, est_suitability_spec)} where the resolved
#' spec includes \code{arch_control$n_seeds}. The number of pooled seeds is part
#' of the key: refitting with a different seed count invalidates the cache. When
#' the spec requests \code{feature_set = "v7.4"}, a \code{v74_panel} block
#' (\code{leakfree = TRUE}, resolved \code{compile_date_start}, and
#' \code{gam_train_stop = T}) is also folded into the hash, so a frozen psi
#' built from a v7.3 panel -- or from a v7.4 panel compiled over a different
#' window -- cannot be silently reused. \code{run_rolling_cv(psi_cache=)}
#' recomputes the same hash from its own \code{est_suitability_spec} and
#' \strong{hard-errors} on a mismatch.
#'
#' \strong{Idempotent / resume.} A cutoff is skipped when its \code{psi_<T>.csv}
#' exists and the manifest already records a matching \code{spec_hash} and the
#' same prediction window for that cutoff; rerunning therefore only fits the
#' missing/changed cutoffs. The cache can be extended over several calls: the
#' manifest keeps every previously frozen cutoff, not only those in the current
#' call. Each entry records its own \code{pred_date_start}/\code{pred_date_stop};
#' the top-level values describe the most recent call.
#'
#' @param PATHS Path list from \code{\link{get_paths}}.
#' @param cutoffs Date or character vector of rolling-origin cutoffs.
#' @param est_suitability_spec Named list of \emph{modeling} arguments forwarded
#'   to \code{\link{est_suitability}} (e.g. \code{architecture}, \code{feature_set},
#'   \code{response_var}, \code{bias_correct}, and the lstm_v2 \code{arch_control}
#'   list, which carries \code{n_seeds}/\code{parallel_seeds}). Date keys are
#'   ignored (harness-owned) with a warning.
#' @param pred_date_start,pred_date_stop Prediction window (Date/character) used
#'   for every cutoff fit. Held fixed so all frozen CSVs share one date grid.
#' @param dir_cache Directory to hold the frozen \code{psi_<T>.csv} files and the
#'   \code{psi_manifest.json} (created if needed).
#' @param verbose Logical (default TRUE).
#'
#' @return Invisibly, the manifest list (also written to
#'   \code{dir_cache/psi_manifest.json}). Side effects: one \code{psi_<T>.csv}
#'   per fitted cutoff plus the manifest under \code{dir_cache}; nothing is
#'   written to \code{PATHS$MODEL_INPUT}.
#'
#' @seealso \code{\link{run_rolling_cv}}, \code{\link{est_suitability}}
#' @export
prefit_rolling_cv_psi <- function(PATHS,
                                  cutoffs,
                                  est_suitability_spec = list(),
                                  pred_date_start,
                                  pred_date_stop,
                                  dir_cache,
                                  verbose = TRUE) {

     if (missing(PATHS) || is.null(PATHS$MODEL_INPUT))
          stop("PATHS (with $MODEL_INPUT) is required.")
     if (missing(dir_cache) || is.null(dir_cache) || !nzchar(dir_cache))
          stop("dir_cache is required.")
     if (missing(pred_date_start) || missing(pred_date_stop))
          stop("pred_date_start and pred_date_stop are required.")
     cutoffs <- sort(unique(as.Date(cutoffs)))
     if (length(cutoffs) == 0L) stop("No cutoffs supplied.")

     # Strip harness-owned date keys from the user spec (same contract as
     # run_rolling_cv); what remains is the modeling spec that the hash keys on.
     spec <- .rcv_strip_date_keys(est_suitability_spec)

     # Leak-free v7.4 hazard-panel mode. Guard on the RAW requested spec (NOT a
     # default-merged value) per CLAUDE.md lesson #13: v7.4 is active only when
     # the caller explicitly asked for feature_set == "v7.4". Everything else --
     # including the default (no feature_set) and v1/v7.3 -- keeps the canonical
     # panel + no gam_train_stop (byte-unchanged legacy path).
     v74 <- .rcv_psi_v74_request(spec)
     if (v74$active && verbose)
          message(sprintf(
               "prefit_rolling_cv_psi: v7.4 leak-free hazard panels ON (compile window %s -> <cutoff>, gam_train_stop = cutoff)",
               v74$compile_date_start))
     if (!v74$active)
          warning(.rcv_psi_leak_warning(
               "prefit_rolling_cv_psi() without feature_set = \"v7.4\" fits psi from the canonical panel"),
               call. = FALSE)

     pred_start <- as.Date(pred_date_start)
     pred_stop  <- as.Date(pred_date_stop)

     dir.create(dir_cache, recursive = TRUE, showWarnings = FALSE)
     manifest_path <- file.path(dir_cache, "psi_manifest.json")

     # Resume: read any prior manifest so we can skip already-frozen cutoffs whose
     # spec_hash matches what we would compute now.
     prior <- .rcv_psi_read_manifest(manifest_path)

     # The manifest used to also stamp a laser-cholera version here. That field
     # was write-only provenance (nothing ever read it back -- cache hits key on
     # spec_hash), and psi is upstream of the transmission engine entirely, so
     # the engine version was never relevant to whether a frozen psi CSV is
     # reusable. With the engine in R it would just duplicate mosaic_version.
     mosaic_ver <- as.character(utils::packageVersion("MOSAIC"))
     n_seeds    <- .rcv_spec_n_seeds(spec)
     par_seeds  <- .rcv_spec_parallel_seeds(spec)

     entries <- if (length(prior$cutoffs)) prior$cutoffs else list()
     # Index prior entries by cutoff string for quick lookup.
     prior_by_cut <- stats::setNames(
          lapply(entries, identity),
          vapply(entries, function(e) as.character(e$cutoff), character(1)))

     for (k in seq_along(cutoffs)) {
          T_k     <- cutoffs[k]
          T_chr   <- as.character(T_k)
          csv_dst <- file.path(dir_cache, sprintf("psi_%s.csv", T_chr))
          spec_hash <- .rcv_psi_spec_hash(T_k, spec)

          prev <- prior_by_cut[[T_chr]]
          # The prediction window is part of the cache-hit test: a CSV frozen over
          # a shorter window would otherwise be reused and carried flat past its
          # end. Entries written before the window was recorded per entry fall
          # back to the prior manifest's top-level window.
          prev_start <- prev$pred_date_start %||% prior$pred_date_start
          prev_stop  <- prev$pred_date_stop  %||% prior$pred_date_stop
          same_window <- !is.null(prev_start) && !is.null(prev_stop) &&
               identical(as.character(as.Date(prev_start)), as.character(pred_start)) &&
               identical(as.character(as.Date(prev_stop)),  as.character(pred_stop))
          if (!is.null(prev) && file.exists(csv_dst) &&
              identical(prev$spec_hash, spec_hash) && same_window) {
               if (verbose)
                    message(sprintf("[%d/%d] %s  cache hit (spec_hash + window match) -> skip fit",
                                    k, length(cutoffs), T_chr))
               # keep the (validated) prior entry as-is
               prior_by_cut[[T_chr]] <- prev
               next
          }

          if (verbose)
               message(sprintf("[%d/%d] %s  fitting psi (fit_date_stop=%s)%s",
                               k, length(cutoffs), T_chr, T_chr,
                               if (v74$active) "  [v7.4 leak-free panel]" else ""))

          owned <- list(
               PATHS           = PATHS,
               fit_date_stop   = T_k,
               pred_date_start = pred_start,
               pred_date_stop  = pred_stop)

          # v7.4: compile the leak-free hazard panel ONCE for this cutoff
          # (3 GAMs fit on date <= T, predict all rows) over the LSTM training
          # window, then point est_suitability at it. Reused across every seed
          # of the psi ensemble. Non-v7.4 leaves owned untouched -> canonical
          # panel, no source_csv (byte-unchanged legacy path).
          if (v74$active) {
               panel_csv <- file.path(dir_cache, sprintf("panel_v74_%s.csv", T_chr))
               .rcv_build_leakfree_panel_v74(
                    PATHS          = PATHS,
                    cutoff         = T_k,
                    compile_date_start = v74$compile_date_start,
                    out_csv        = panel_csv,
                    verbose        = verbose)
               owned$source_csv <- panel_csv
          }

          # Fit into a private scratch MODEL_INPUT and atomically freeze the
          # daily psi into the cache (never touches PATHS$MODEL_INPUT).
          es_args <- .rcv_merge_est_args(spec, owned)
          fitted  <- .rcv_fit_psi_isolated(es_args, csv_dst)
          # What the fit actually pooled (seeds that failed are dropped with only
          # a console warning), its target-anchor end and the source-panel hash
          # exist only in the fit config, which the scratch directory deletes.
          fit_prov <- .rcv_psi_config_fields(attr(fitted, "config_json"))

          entry <- c(list(
               cutoff          = T_chr,
               csv             = basename(csv_dst),
               sha256          = .rcv_file_hash(csv_dst),
               spec_hash       = spec_hash,
               pred_date_start = as.character(pred_start),
               pred_date_stop  = as.character(pred_stop),
               n_seeds         = if (is.na(n_seeds) && !is.null(fit_prov$n_seeds_requested))
                                      as.integer(fit_prov$n_seeds_requested) else n_seeds,
               parallel_seeds  = par_seeds,
               mosaic_version  = mosaic_ver),
               fit_prov[setdiff(names(fit_prov), "n_seeds_requested")])
          if (v74$active) {
               entry$hazard_panel        <- "v7.4_leakfree"
               entry$panel_csv           <- sprintf("panel_v74_%s.csv", T_chr)
               entry$compile_date_start  <- v74$compile_date_start
               entry$gam_train_stop      <- T_chr
          }
          prior_by_cut[[T_chr]] <- entry

          # Persist after every cutoff so a long interrupted run resumes cleanly.
          # Write every known cutoff (earlier calls included), in date order.
          .rcv_psi_write_manifest(manifest_path,
                                  prior_by_cut[sort(names(prior_by_cut))],
                                  spec = spec, pred_start = pred_start,
                                  pred_stop = pred_stop, mosaic_ver = mosaic_ver)
     }

     manifest <- .rcv_psi_write_manifest(
          manifest_path, prior_by_cut[sort(names(prior_by_cut))],
          spec = spec, pred_start = pred_start, pred_stop = pred_stop,
          mosaic_ver = mosaic_ver)

     if (verbose)
          message(sprintf("Done: %d cutoff(s) frozen. Cache: %s",
                          length(cutoffs), dir_cache))
     invisible(manifest)
}


# ============================ internal helpers ============================

#' Strip harness-owned date keys from an est_suitability_spec (with warning)
#' @keywords internal
#' @noRd
.rcv_strip_date_keys <- function(spec) {
     date_keys <- c("fit_date_start", "fit_date_stop", "pred_date_start", "pred_date_stop")
     bad <- intersect(names(spec), date_keys)
     if (length(bad)) {
          warning("est_suitability_spec date args ignored (harness-owned): ",
                  paste(bad, collapse = ", "), call. = FALSE)
          spec <- spec[setdiff(names(spec), date_keys)]
     }
     spec
}

#' Resolve whether an est_suitability_spec requests the leak-free v7.4 hazard
#' panel, and the compile window aligned to the psi-LSTM training window.
#'
#' \strong{RAW-spec guard (CLAUDE.md lesson #13).} v7.4 is active ONLY when the
#' caller explicitly set \code{feature_set == "v7.4"} in the spec. The default
#' (no \code{feature_set}) and any other value (\code{"v1"}/\code{"v7.3"}/...)
#' return \code{active = FALSE}, so the byte-unchanged legacy path is used. The
#' guard reads the spec directly; it never keys off a default-merged value.
#'
#' \strong{Window alignment.} \code{compile_date_start} is resolved from the
#' spec's LSTM training start, \code{arch_control$fit_date_start} (the same key
#' \code{est_suitability()} reads, default \code{"2015-01-01"} from the B4
#' fixture). This aligns the hazard-GAM compile window to the LSTM fit window so
#' the imputed hazard-probability magnitudes are not diluted by out-of-window
#' zero rows. The compile \code{date_stop} is the cutoff itself (set by the
#' caller). ml can vary the window by setting
#' \code{est_suitability_spec$arch_control$fit_date_start}.
#' @keywords internal
#' @noRd
.rcv_psi_v74_request <- function(spec) {
     fs     <- spec$feature_set
     active <- is.character(fs) && length(fs) == 1L && identical(fs, "v7.4")
     # Resolve the compile start from the SAME key est_suitability() reads for
     # the LSTM training start. Kept in sync with .est_suitability_lstm_v2()'s
     # `ac$fit_date_start %||% "2015-01-01"` default.
     start <- spec$arch_control$fit_date_start %||% "2015-01-01"
     list(active = isTRUE(active),
          compile_date_start = as.character(as.Date(start)))
}

#' Build a leak-free v7.4 hazard panel for ONE cutoff.
#'
#' Regenerates the suitability panel via \code{compile_suitability_data()} with
#' \code{gam_train_stop = cutoff} so all three hazard GAMs (flood/cyclone/
#' drought) are fit only on rows with \code{date <= cutoff} and predict every
#' row (leak-free). The compile window is \code{[compile_date_start, cutoff]},
#' aligned to the psi-LSTM training window (see \code{\link{prefit_rolling_cv_psi}}
#' panel-window alignment).
#'
#' \strong{Non-destructive isolation.} \code{compile_suitability_data()} writes
#' its output to the CANONICAL
#' \code{PATHS$DATA_CHOLERA_WEEKLY/cholera_country_weekly_suitability_data.csv}.
#' To avoid clobbering that committed artefact (the default psi path reads it),
#' this helper redirects \code{PATHS$DATA_CHOLERA_WEEKLY} to a per-cutoff
#' scratch dir into which the one input file compile reads from that dir
#' (\code{cholera_surveillance_weekly_combined.csv}) is copied, and points
#' \code{PATHS$DOCS_FIGURES} at the same scratch dir so the per-cutoff hazard-GAM
#' diagnostics do not overwrite the production
#' \code{MOSAIC-docs/figures/\{flood,cyclone,drought\}_imputation/} outputs. All
#' read paths (\code{DATA_CLIMATE}, \code{DATA_ENSO}, ...) are untouched.
#' The produced panel is then atomically moved into place at \code{out_csv}.
#' @keywords internal
#' @noRd
.rcv_build_leakfree_panel_v74 <- function(PATHS, cutoff, compile_date_start,
                                          out_csv, verbose = TRUE) {
     if (length(PATHS$DATA_CHOLERA_WEEKLY) != 1L || !nzchar(PATHS$DATA_CHOLERA_WEEKLY))
          stop(".rcv_build_leakfree_panel_v74: PATHS$DATA_CHOLERA_WEEKLY must be a single path.")
     cutoff <- as.Date(cutoff)

     dir_cache <- dirname(out_csv)
     scratch   <- file.path(dir_cache, sprintf(".compile_v74_%s", as.character(cutoff)))
     if (dir.exists(scratch)) unlink(scratch, recursive = TRUE, force = TRUE)
     dir.create(scratch, recursive = TRUE, showWarnings = FALSE)
     on.exit(unlink(scratch, recursive = TRUE, force = TRUE), add = TRUE)

     # Stage the one input file compile reads from DATA_CHOLERA_WEEKLY into the
     # scratch dir so the redirected PATHS still finds its cases input.
     cases_in <- file.path(PATHS$DATA_CHOLERA_WEEKLY,
                           "cholera_surveillance_weekly_combined.csv")
     if (!file.exists(cases_in))
          stop(".rcv_build_leakfree_panel_v74: missing cases input ", cases_in)
     cases_stage <- file.path(scratch, "cholera_surveillance_weekly_combined.csv")
     if (!file.copy(cases_in, cases_stage, overwrite = TRUE))
          stop(".rcv_build_leakfree_panel_v74: failed to stage cases input into ", scratch)

     PATHS_c <- PATHS
     PATHS_c$DATA_CHOLERA_WEEKLY <- scratch
     PATHS_c$DOCS_FIGURES        <- scratch   # hazard-GAM diagnostics stay in scratch

     if (verbose)
          message(sprintf(
               "  building leak-free v7.4 panel: compile %s -> %s, gam_train_stop = %s",
               compile_date_start, as.character(cutoff), as.character(cutoff)))

     # Compile settings mirror the canonical panel build (model/LAUNCH.R) so the
     # leak-free panel is column-identical to the canonical one EXCEPT for the
     # three intentional divergences that make it leak-free AND window-aligned:
     #
     #   date_start         -> compile_date_start (LSTM-window alignment, not 2000)
     #   gam_train_stop     -> cutoff             (leak-free hazard GAMs)
     #   target_anchor_stop -> cutoff             (leak-free target normalisation)
     #
     # WINDOW ALIGNMENT (the hard requirement): the hazard-prob MAGNITUDES the
     # LSTM ingests dilute when the GAM-fit window is wider than the LSTM train
     # window (same event labels, more all-zero rows). gam_train_stop = cutoff
     # already caps the GAM-fit UPPER bound at T; date_start = compile_date_start
     # caps its LOWER bound at the LSTM train start, so the GAM fits over exactly
     # [compile_date_start, T] -- the same rows the LSTM trains on.
     #
     # date_stop stays NULL (auto = full availability): the panel MUST still span
     # rows > T so est_suitability() can PREDICT the OOS forecast window. Those
     # future rows carry leak-free hazard probs (GAM fit <= T predicts every row)
     # -- truncating the panel at T would break the prediction window, not just
     # the fit window. Keeping those rows is what made target_anchor_stop
     # necessary: they were in the panel, so they were in the p99 anchors.
     compile_suitability_data(
          PATHS              = PATHS_c,   # write redirected to scratch (non-destructive)
          cutoff             = NULL,
          use_epidemic_peaks = TRUE,
          date_start         = compile_date_start,
          date_stop          = NULL,
          forecast_mode      = TRUE,
          forecast_horizon   = 9,
          include_lags       = TRUE,
          include_flood_prob = TRUE,
          gam_train_stop     = cutoff,
          # TARGET-side leakage hygiene, and the reason date_stop can stay NULL
          # above without reintroducing a leak. The response variables are
          # normalised by per-country/global p99 anchors; computed over the whole
          # panel they would be derived from the post-cutoff rows this panel
          # deliberately keeps for prediction, making the target at time t depend
          # on data after t. Bounding the ANCHOR at the cutoff leaves every row
          # with a target but scales them all on information available at T.
          target_anchor_stop = cutoff)

     produced <- file.path(scratch, "cholera_country_weekly_suitability_data.csv")
     if (!file.exists(produced))
          stop(".rcv_build_leakfree_panel_v74: compile_suitability_data() did not produce ",
               produced)

     # Atomic move into place (tempfile in the destination dir + rename).
     tmp <- tempfile(pattern = "panel_v74_", tmpdir = dir_cache, fileext = ".csv.tmp")
     if (!file.copy(produced, tmp, overwrite = TRUE)) {
          if (file.exists(tmp)) unlink(tmp)
          stop(".rcv_build_leakfree_panel_v74: failed to stage panel copy for ", out_csv)
     }
     if (!file.rename(tmp, out_csv)) {
          if (file.exists(tmp)) unlink(tmp)
          stop(".rcv_build_leakfree_panel_v74: failed to atomically place ", out_csv)
     }
     invisible(out_csv)
}

#' Number of pooled psi seeds implied by an est_suitability_spec.
#' Mirrors est_suitability()/arch_control defaults; n_seeds MUST be in the hash.
#' @keywords internal
#' @noRd
.rcv_spec_n_seeds <- function(spec) {
     n <- spec$arch_control$n_seeds
     if (is.null(n)) return(NA_integer_)
     as.integer(n)
}

#' Parallel-seed worker count implied by an est_suitability_spec (provenance).
#' @keywords internal
#' @noRd
.rcv_spec_parallel_seeds <- function(spec) {
     p <- spec$arch_control$parallel_seeds
     if (is.null(p)) return(NA_integer_)
     as.integer(p)
}

#' Deterministic content hash of a config object (no external dep required).
#'
#' Deterministic, dependency-free content hash: serialize the object to a
#' version-pinned byte stream (stable for a fixed R serialization version) then
#' fold into a fixed-width hex digest. \code{n_seeds} enters via the serialized
#' spec (\code{arch_control$n_seeds}), so a change in pooled-seed count
#' invalidates the key. Dependency-free on purpose (no undeclared \code{digest}).
#' @keywords internal
#' @noRd
.rcv_obj_hash <- function(obj) {
     raw <- serialize(obj, connection = NULL, version = 2L)
     .rcv_bytes_hash(raw)
}

#' Version of the psi-producing code, folded into every psi cache key.
#'
#' The cache key otherwise covers only the cutoff and the est_suitability spec,
#' so a change to the estimator or to the covariate-panel code that alters psi
#' under an unchanged spec would be served from a stale cache. Bump this
#' whenever such a change ships. History:
#' \itemize{
#'   \item v0.100.0: the drought_prob GAM lags its predictors past the label
#'     window and takes a climate_obs_stop horizon, and the lstm_v2 full
#'     in-sample refit includes the cutoff week and smooths only up to each
#'     country's covariate edge.
#'   \item v1.10.0: changes that shipped without a bump since v0.100.0 --
#'     the surveillance combiner prefers observed rows to imputed ones
#'     (v0.100.0, 610e93557); compile_suitability_data() gives backfilled weeks
#'     no target anchor and a reduced confidence weight and no longer backfills
#'     by default (v0.101.0, dc1048068 and 802fcb062); calibrate_psi_predictions()
#'     falls back to identity when the clamped slope is below `amp_range[1]`
#'     (v0.102.0, 1e4a1f149) -- plus, in v1.10.0, the LSTM fit seeds Python
#'     `random` through keras3::set_random_seed(), so every fit changes.
#' }
#' @keywords internal
#' @noRd
.MOSAIC_PSI_ALGORITHM_VERSION <- "1.10.0"

#' spec_hash over (fit_date_stop, modeling spec) for one cutoff.
#'
#' The key also carries \code{.MOSAIC_PSI_ALGORITHM_VERSION}, so a cache built
#' by an older psi estimator is refitted rather than reused.
#'
#' When the spec requests the v7.4 leak-free hazard panel, a normalized
#' \code{v74_panel} block (leakfree marker + resolved compile window +
#' gam_train_stop = cutoff) is folded into the hashed key. This makes the cache
#' key sensitive to the panel provenance: a v7.3/default panel, or a v7.4 panel
#' compiled over a different \code{compile_date_start}, hashes differently and
#' cannot be silently reused. Symmetric across prefit and
#' \code{run_rolling_cv(psi_cache=)} because both call this helper on the same
#' (date-stripped) spec.
#' @keywords internal
#' @noRd
.rcv_psi_spec_hash <- function(cutoff, spec) {
     # Drop execution-only knobs that do not change the cached psi CONTENT
     # (parallel_seeds only sets how many seeds fit concurrently). n_seeds stays
     # in the hash (it changes the pooled psi). This keeps the cache valid when
     # the prefit and read phases run with different parallel_seeds (e.g. prefit
     # serial on the whole box, calibrate cells that don't refit at all).
     if (!is.null(spec$arch_control)) spec$arch_control$parallel_seeds <- NULL
     key <- list(fit_date_stop = as.character(as.Date(cutoff)),
                 est_suitability_spec = spec,
                 psi_algorithm = .MOSAIC_PSI_ALGORITHM_VERSION)
     v74 <- .rcv_psi_v74_request(spec)
     if (v74$active)
          key$v74_panel <- list(leakfree = TRUE,
                                compile_date_start = v74$compile_date_start,
                                gam_train_stop     = as.character(as.Date(cutoff)),
                                # Must be in the key: a v7.4 panel cached BEFORE
                                # the target anchors were bounded holds a
                                # different target and would otherwise be
                                # silently reused under an unchanged hash.
                                target_anchor_stop = as.character(as.Date(cutoff)))
     .rcv_obj_hash(key)
}

#' Deterministic byte-fold fingerprint of a file's bytes (dependency-free).
#' @keywords internal
#' @noRd
.rcv_file_hash <- function(path) {
     raw <- readBin(path, what = "raw", n = file.info(path)$size)
     .rcv_bytes_hash(raw)
}

#' Deterministic dependency-free hash of a raw vector (64-hex-char digest).
#' Not cryptographic; only a stable content fingerprint for the no-digest path.
#' @keywords internal
#' @noRd
.rcv_bytes_hash <- function(raw) {
     if (length(raw) == 0L) raw <- as.raw(0L)
     n  <- length(raw)
     iv <- as.integer(raw)                      # 0..255
     # 8 independent rolling 32-bit FNV-1a-style accumulators over strided bytes,
     # concatenated to a 64-hex-char fingerprint (stable across platforms). All
     # arithmetic stays in double precision mod 2^32 (FNV words exceed .Machine
     # integer range), so format each word's unsigned 32-bit value directly.
     hex_words <- character(8)
     for (lane in seq_len(8)) {
          h <- 2166136261                        # FNV offset basis (as double)
          idx <- if (lane <= n) seq.int(lane, n, by = 8L) else integer(0)
          for (b in iv[idx]) {
               # XOR the low byte without leaving double range: x XOR b == x - (x mod 256) + ((x mod 256) XOR b)
               lo <- h %% 256
               h  <- h - lo + bitwXor(as.integer(lo), b)
               h  <- (h * 16777619) %% 4294967296 # FNV prime, mod 2^32
          }
          hi <- as.integer((h %/% 65536) %% 65536)   # top 16 bits
          lo <- as.integer(h %% 65536)                # bottom 16 bits
          hex_words[lane] <- sprintf("%04x%04x", hi, lo)
     }
     paste(hex_words, collapse = "")
}

#' Read a prior psi_manifest.json (returns list(cutoffs=<list>,
#' pred_date_start, pred_date_stop) or empty cutoffs).
#' @keywords internal
#' @noRd
.rcv_psi_read_manifest <- function(path) {
     if (!file.exists(path)) return(list(cutoffs = list()))
     man <- tryCatch(jsonlite::read_json(path, simplifyVector = FALSE),
                     error = function(e) NULL)
     if (is.null(man) || is.null(man$cutoffs)) return(list(cutoffs = list()))
     # jsonlite list-of-objects -> list of named lists with scalar fields unboxed
     cuts <- lapply(man$cutoffs, function(e) lapply(e, function(x) {
          if (is.list(x) && length(x) == 1L) x[[1]] else x
     }))
     unbox <- function(x) if (is.list(x) && length(x) == 1L) x[[1]] else x
     list(cutoffs         = cuts,
          pred_date_start = unbox(man$pred_date_start),
          pred_date_stop  = unbox(man$pred_date_stop))
}

#' Fit psi for one cutoff in an isolated scratch MODEL_INPUT and freeze it.
#'
#' \code{est_suitability()} writes its outputs (the daily/weekly psi CSVs, the
#' fitted weights and config JSON) into \code{PATHS$MODEL_INPUT}. Pointing that
#' at the caller's canonical directory would leave the last cutoff's
#' truncated-training psi in the production
#' \code{pred_psi_suitability_day.csv} (which \code{make_config_default.R}
#' reads) and would let concurrent fits sharing \code{PATHS} read each other's
#' file. This helper redirects \code{MODEL_INPUT} and \code{DOCS_FIGURES} to a
#' private temporary directory, runs the fit, and atomically copies the daily
#' psi CSV to \code{dest_csv} (tempfile in the destination dir + rename). The
#' fit's \code{psi_suitability_config.json} -- the only record of the seeds
#' actually pooled, the target-anchor end and the source-panel hash -- is copied
#' the same way to \code{<dest stem>_config.json} (see
#' \code{.rcv_psi_config_path()}). The scratch directory is removed on exit.
#' @return Invisibly, \code{dest_csv}, with attribute \code{config_json} (the
#'   copied config path, or \code{NULL} when the fit wrote none).
#' @keywords internal
#' @noRd
.rcv_fit_psi_isolated <- function(es_args, dest_csv) {
     scratch <- tempfile("rcv_psi_fit_")
     dir.create(scratch, recursive = TRUE, showWarnings = FALSE)
     on.exit(unlink(scratch, recursive = TRUE, force = TRUE), add = TRUE)
     P <- es_args$PATHS
     P$MODEL_INPUT  <- scratch
     P$DOCS_FIGURES <- scratch
     es_args$PATHS  <- P
     do.call(MOSAIC::est_suitability, es_args)

     psi_src <- file.path(scratch, "pred_psi_suitability_day.csv")
     if (!file.exists(psi_src))
          stop("est_suitability() did not write pred_psi_suitability_day.csv for cutoff ",
               as.character(as.Date(es_args$fit_date_stop)))
     dir.create(dirname(dest_csv), recursive = TRUE, showWarnings = FALSE)
     tmp <- tempfile(pattern = "psi_", tmpdir = dirname(dest_csv), fileext = ".csv.tmp")
     if (!file.copy(psi_src, tmp, overwrite = TRUE)) {
          if (file.exists(tmp)) unlink(tmp)
          stop("failed to stage psi copy for ", dest_csv)
     }
     if (!file.rename(tmp, dest_csv)) {
          if (file.exists(tmp)) unlink(tmp)
          stop("failed to atomically place psi at ", dest_csv)
     }

     cfg_dest <- .rcv_psi_config_path(dest_csv)
     cfg_src  <- file.path(scratch, "psi_suitability_config.json")
     config_json <- NULL
     if (file.exists(cfg_src)) {
          tmp_cfg <- tempfile(pattern = "psi_cfg_", tmpdir = dirname(dest_csv),
                              fileext = ".json.tmp")
          if (!file.copy(cfg_src, tmp_cfg, overwrite = TRUE) ||
              !file.rename(tmp_cfg, cfg_dest)) {
               if (file.exists(tmp_cfg)) unlink(tmp_cfg)
               stop("failed to atomically place the psi fit config at ", cfg_dest)
          }
          config_json <- cfg_dest
     } else if (file.exists(cfg_dest)) {
          # A config left by an earlier fit of this CSV would describe the wrong psi.
          unlink(cfg_dest)
     }
     invisible(structure(dest_csv, config_json = config_json))
}

#' Path of the fit config copied next to a frozen psi CSV
#' (\code{psi_<T>.csv} -> \code{psi_<T>_config.json}).
#' @keywords internal
#' @noRd
.rcv_psi_config_path <- function(psi_csv) {
     sub("\\.csv$", "_config.json", psi_csv)
}

#' Seed and leakage provenance of one psi fit, for its manifest entry
#'
#' Reads the copied \code{psi_suitability_config.json} and returns the fields a
#' manifest entry needs to show what the frozen psi was built from:
#' \code{n_seeds_ok}/\code{seeds_failed} (a seed that failed is dropped from the
#' pool with only a console warning), \code{target_anchor_end} and the source
#' panel's \code{source_csv_md5}. Missing fields (e.g. the lstm_v1_legacy
#' config) are omitted.
#' @param config_json Path returned as \code{attr(, "config_json")} by
#'   \code{.rcv_fit_psi_isolated()}, or \code{NULL}.
#' @return Named list (possibly empty).
#' @keywords internal
#' @noRd
.rcv_psi_config_fields <- function(config_json) {
     if (is.null(config_json) || !file.exists(config_json)) return(list())
     cfg <- tryCatch(jsonlite::read_json(config_json, simplifyVector = TRUE),
                     error = function(e) NULL)
     if (is.null(cfg)) return(list())
     out <- list(
          psi_config        = basename(config_json),
          n_seeds_requested = cfg$n_seeds,
          n_seeds_ok        = cfg$n_seeds_ok,
          seeds_failed      = if (!is.null(cfg$seeds_failed)) I(as.integer(unlist(cfg$seeds_failed))),
          target_anchor_end = cfg$target_anchor_end,
          source_csv_md5    = cfg$provenance$source_csv_md5)
     Filter(Negate(is.null), out)
}

#' Write psi_manifest.json from the per-cutoff entry list.
#' @keywords internal
#' @noRd
.rcv_psi_write_manifest <- function(path, entry_list, spec, pred_start, pred_stop,
                                    mosaic_ver) {
     entry_list <- Filter(Negate(is.null), entry_list)
     manifest <- list(
          experiment      = "rolling_cv_psi_cache",
          created         = as.character(Sys.time()),
          mosaic_version  = mosaic_ver,
          pred_date_start = as.character(pred_start),
          pred_date_stop  = as.character(pred_stop),
          est_suitability_spec = spec,
          cutoffs         = unname(entry_list))
     .rcv_write_json(manifest, path)
     manifest
}
