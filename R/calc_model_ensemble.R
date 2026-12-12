# -----------------------------------------------------------------------------
# Dense-array OOM guard
# -----------------------------------------------------------------------------
# calc_model_ensemble() allocates TWO dense double arrays of shape
# [n_loc x n_time x n_param x n_stoch] on the single orchestrator node, then also
# holds the full gathered results list (each successful element carries its own
# [n_loc x n_time] cases + deaths matrices) at the same time. At a long (e.g.
# 2015) calibration window (~4320 time cols) with production defaults
# (max_best_subset = 1000, n_iter_ensemble = 10) this peaks ~40 GB and silently
# OOMs a 32 GB box, whereas a 2023 window (~1398 cols, ~13 GB) is fine.
#
# This is a WARN-ONLY guard (immediate.): it never changes behavior, perf, or
# allocation for any width -- it merely projects the footprint and, when it would
# exceed ~80% of probed system RAM, emits a loud warning naming the projected GB
# and the knobs to dial down. When RAM cannot be probed portably (non-mac/Linux)
# the projection is skipped. Reuses the package RAM probe .psi_total_system_ram_gb().
#
# Projection: two dense arrays (cases + deaths) at 8 bytes/double, PLUS the
# gathered results list which holds the same payload a second time as per-result
# matrices (cases + deaths) before the arrays are filled -- so the concurrent
# peak is ~2x the dense-array footprint. We use a factor of 2 for the list term
# (conservative; the arrays and list co-exist during the fill loop). With the
# observation-level predictive (v0.101.0) the observation arrays are two more
# dense arrays, and the expected reported deaths the deaths draw needs add one
# matrix per gathered record.
.MOSAIC_ENSEMBLE_RAM_FRACTION <- 0.80
.MOSAIC_ENSEMBLE_GATHERED_LIST_FACTOR <- 2

# Comprehensive default set of internal engine `model$results` channels captured
# for the trajectory figures (the "related quantities" beyond reported cases/
# deaths). reported_cases/reported_deaths are NOT here -- they are sourced from
# the ensemble's engine arrays (cases_engine_array/deaths_engine_array; no
# re-capture). Each is harvested
# defensively per worker (tryCatch -> omit if the engine build lacks it), so an
# absent channel degrades gracefully. RAM/payload is LINEAR in this set's length
# -- it is the documented `trajectory_channels` lever (PLAN sec 14.G/14.H).
.MOSAIC_TRAJECTORY_CHANNELS_DEFAULT <- c(
  # compartments (people-level state stocks)
  "S", "E", "Isym", "Iasym", "R", "V1", "V2", "W", "N",
  # force of infection & per-time transmission rates (hazards)
  "Lambda", "Psi", "beta_jt_human", "beta_jt_env",
  # incidence & infection flows
  "incidence", "incidence_human", "incidence_env", "new_symptomatic",
  # true deaths (disease_deaths: fatal onsets before death reporting; reported
  # deaths / rho_deaths, so they rest on the pinned rho_deaths assumption)
  "disease_deaths"
)

#' Drop the heavy 4-D arrays from a mosaic_ensemble (for lightweight persistence)
#'
#' Returns a copy of a \code{mosaic_ensemble} object with the dense 4-D arrays
#' -- the observation-level \code{cases_array}/\code{deaths_array} and the
#' engine-level \code{cases_engine_array}/\code{deaths_engine_array} -- set to
#' \code{NULL}, preserving the S3 class and every light field (central
#' tendencies, envelopes, weights, seeds, obs, metadata). The captured R_eff
#' inputs (\code{reff_capture}, three arrays of the same size) go with them:
#' the R_eff CI that reads them needs the arrays too. Idempotent: safe to
#' call when the arrays are already \code{NULL}. Used at \code{run_MOSAIC()} save
#' time so persisted ensemble RDS files are small; the in-memory object is never
#' mutated.
#'
#' @param ens A \code{mosaic_ensemble} object.
#' @return The same object with the four arrays nulled.
#' @keywords internal
.mosaic_ensemble_drop_arrays <- function(ens) {
  ens$cases_array         <- NULL
  ens$deaths_array        <- NULL
  ens$cases_engine_array  <- NULL
  ens$deaths_engine_array <- NULL
  ens$reff_capture        <- NULL
  ens
}

.mosaic_ensemble_ram_projection_gb <- function(n_locations, n_time_points,
                                               n_param_sets, n_stoch,
                                               n_capture_channels = 0L,
                                               capture_in_gather = FALSE,
                                               broadcast_gb = 0,
                                               n_obs_arrays = 0L,
                                               n_record_extra = 0L) {
  # One dense double array = n_loc * n_time * n_param * n_stoch * 8 bytes.
  one_array_gb <- (as.numeric(n_locations) * as.numeric(n_time_points) *
                     as.numeric(n_param_sets) * as.numeric(n_stoch) * 8) / 2^30
  # Two dense engine arrays (cases + deaths), plus `n_obs_arrays` observation-
  # level arrays, + the gathered results list (which holds an equivalent
  # cases+deaths payload concurrently during the fill loop, plus `n_record_extra`
  # further matrices per record -- the expected reported deaths).
  dense_gb <- (2 + as.numeric(n_obs_arrays)) * one_array_gb
  list_gb  <- (.MOSAIC_ENSEMBLE_GATHERED_LIST_FACTOR + as.numeric(n_record_extra)) *
                one_array_gb
  # Trajectory capture is STREAM-TO-DISK (PLAN 14.G): on the LOCAL PSOCK/sequential
  # path channels are spilled to a per-sim scratch file at sim time and NEVER
  # accumulated on the gathered list, so peak capture RAM is ONE transient
  # [n_loc x n_time x n_param x n_stoch] array the channel-by-channel reduce
  # builds-and-frees one channel at a time -- FLAT in the channel count (the
  # scratch DISK footprint, not RAM, scales with n_capture_channels).
  #
  # `capture_in_gather` existed for the removed Dask backend, whose gathered
  # result list transiently held all n_capture_channels per record on the client
  # before streaming them to scratch. The local path never does this, so the
  # term is always zero now; the argument is kept so the RAM model stays
  # explicit about what it is and is not counting.
  capture_gb <- if (n_capture_channels > 0L) one_array_gb else 0
  if (isTRUE(capture_in_gather))
    list_gb <- list_gb + as.numeric(n_capture_channels) * one_array_gb
  # `broadcast_gb` is the clusterExport of param_configs to every worker. It
  # belongs in the SAME budget as the arrays above because the only backend left
  # is local PSOCK: the workers are processes on this host, so their copies come
  # out of this machine's RAM. See .mosaic_ensemble_broadcast_gb().
  dense_gb + list_gb + capture_gb + as.numeric(broadcast_gb)
}

#' Projected RAM for broadcasting the sampled configs to PSOCK workers
#'
#' In direct mode (\code{configs} supplied) \code{calc_model_ensemble()}
#' \code{clusterExport}s the whole \code{param_configs} list to every worker,
#' so the cost is (size of one config) x n_param_sets x n_workers, and with
#' local PSOCK every copy lives on this host. In seeds mode (MOSAIC 1.5.0) the
#' workers rebuild each config from its seed and receive only the base config,
#' so the caller passes a one-config list and the cost is one config per worker.
#'
#' Measured at 40 locations: one sampled config is \strong{10.15 MB}, so the
#' broadcast is 1.13 GB per worker at 114 parameter sets and \strong{9.91 GB per
#' worker -- 793 GB across 80 workers} at 1,000. That is the cliff this exists to
#' name: at the subset sizes used so far it is a minor term, and at the sizes the
#' optimiser is allowed to choose it is the dominant one.
#'
#' @param param_configs The list of sampled configs about to be exported.
#' @param n_workers Number of PSOCK workers that will receive a copy.
#' @return Projected gigabytes, or 0 when there is nothing to broadcast.
#' @noRd
.mosaic_ensemble_broadcast_gb <- function(param_configs, n_workers) {
  n_workers <- suppressWarnings(as.integer(n_workers))
  if (length(n_workers) != 1L || is.na(n_workers) || n_workers < 1L) return(0)
  if (!length(param_configs)) return(0)
  # Size ONE config and multiply: object.size() on the whole list is O(n) in
  # deep-list traversal and the configs are structurally identical.
  one_gb <- as.numeric(utils::object.size(param_configs[[1L]])) / 2^30
  one_gb * length(param_configs) * n_workers
}

# Warn (do NOT cap) when the dense-array + gathered-list footprint risks OOM.
# Returns the projected GB invisibly (for testability). total_ram_gb is injectable
# so the projection+warn logic can be unit-tested with a mocked probe.
.mosaic_ensemble_check_ram <- function(n_locations, n_time_points, n_param_sets,
                                       n_stoch, total_ram_gb = NULL,
                                       n_capture_channels = 0L,
                                       capture_in_gather = FALSE,
                                       broadcast_gb = 0,
                                       n_obs_arrays = 0L,
                                       n_record_extra = 0L) {
  proj_gb <- .mosaic_ensemble_ram_projection_gb(n_locations, n_time_points,
                                                n_param_sets, n_stoch,
                                                n_capture_channels,
                                                capture_in_gather,
                                                broadcast_gb,
                                                n_obs_arrays,
                                                n_record_extra)
  if (is.null(total_ram_gb)) total_ram_gb <- .psi_total_system_ram_gb()
  if (is.na(total_ram_gb)) return(invisible(proj_gb))  # un-probed platform: skip
  if (proj_gb > .MOSAIC_ENSEMBLE_RAM_FRACTION * total_ram_gb) {
    bcast_txt <- if (broadcast_gb > 0) sprintf(
      " Of that, ~%.1f GB is the clusterExport of %d sampled configs to every ",
      broadcast_gb, n_param_sets) else ""
    bcast_txt2 <- if (broadcast_gb > 0)
      "PSOCK worker, which lands on THIS host because the workers are local processes." else ""
    warning(sprintf(paste0(
      "calc_model_ensemble: the dense prediction arrays + gathered results list ",
      "project to ~%.1f GB on this orchestrator node (%d dense [%d x %d x %d x %d] ",
      "double arrays + the concurrent gathered list), but the system has ~%.0f GB ",
      "RAM -- this risks an out-of-memory failure.%s%s Reduce max_best_subset (fewer ",
      "parameter sets) and/or n_iter_ensemble (fewer stochastic reruns per set), or ",
      "run on a larger-memory host. This is the dominant memory cliff at long ",
      "(e.g. 2015) calibration windows."),
      proj_gb, 2L + as.integer(n_obs_arrays), n_locations, n_time_points,
      n_param_sets, n_stoch, total_ram_gb, bcast_txt, bcast_txt2),
      immediate. = TRUE, call. = FALSE)
  }
  invisible(proj_gb)
}

# -----------------------------------------------------------------------------
# Worker-death-robust parallel gather (PSOCK)
# -----------------------------------------------------------------------------
# `parallel::parLapply()` / `pbapply::pblapply(cl=)` gather results with a
# BLOCKING `unserialize(node$con)`. If a PSOCK worker PROCESS dies mid-task --
# a fatal C-level abort in compiled code, an OOM kill under memory pressure,
# etc. (NOT an R-level error, which the worker's tryCatch already
# turns into a `success = FALSE` record) -- the behaviour is platform-dependent:
#   * macOS surfaces the half-closed socket as "error reading from connection";
#   * Linux can BLOCK FOREVER on the dead peer's socket.
# The Linux block is the observed "0 CPU on master AND all workers, frozen"
# deadlock: a worker crashed, every other worker finished, and the master is
# parked in unserialize() on the dead socket with no timeout.
#
# This helper replaces the blocking gather with a load-balanced dispatch that
# waits on the worker sockets with `socketSelect(timeout=)`. If NO worker
# produces a result within `idle_timeout_sec` of continuous silence (every
# in-flight worker has gone unresponsive) it tears the cluster down and
# `stop()`s with a diagnostic naming the stalled tasks -- surfacing the failure
# instead of hanging the master indefinitely. A worker that dies but whose
# socket reports readable (EOF / reset) is caught per-task and recorded as a
# failed result so the run degrades gracefully on the survivors.
#
# Callers reuse one cluster across calls (run_MOSAIC()'s adaptive batches), so
# a worker that died in an earlier call is still in `cl`. Each call therefore
# finds such workers before sending anything, and a task whose send fails is
# requeued for another worker: writing to a dead worker's socket raises
# "ignoring SIGPIPE signal" / "error writing to connection", which would
# otherwise end the call, and the run with it.
#
# `socketSelect` is base R. The PSOCK send/recv primitives are accessed via
# `getFromNamespace()` (R CMD check clean; they are stable internal entry
# points used by parallel's own clusterApplyLB).
.mosaic_cluster_lapply_robust <- function(cl, X, fun, idle_timeout_sec = 1800,
                                          progress = TRUE,
                                          label = "calc_model_ensemble") {
  n <- length(X)
  if (n == 0L) return(list())

  sendCall <- utils::getFromNamespace("sendCall", "parallel")
  recvData <- utils::getFromNamespace("recvData", "parallel")

  n_workers <- length(cl)
  results <- vector("list", n)
  # node_task[w] = index into X currently in flight on worker w (NA if idle).
  node_task <- rep(NA_integer_, n_workers)
  next_task <- 1L
  n_done <- 0L
  pb <- NULL
  if (isTRUE(progress)) {
    pb <- utils::txtProgressBar(min = 0, max = n, style = 3, char = "\u2588")
    on.exit(close(pb), add = TRUE)
  }

  # dead[w] = TRUE once worker w's process is known to have crashed; such a
  # worker is never sent another task. It starts with the workers that died
  # before this call.
  dead <- .mosaic_cluster_dead_workers(cl)

  dispatch_to_idle <- function() {
    # Send queued tasks to any worker that is alive AND idle.
    idle <- which(is.na(node_task) & !dead)
    for (w in idle) {
      if (next_task > n) break
      # A failed send means the worker has died: retire it and leave the task
      # queued for the next idle worker.
      sent <- tryCatch({
        sendCall(cl[[w]], fun, list(X[[next_task]]), tag = next_task)
        TRUE
      }, error = function(e) FALSE)
      if (!sent) {
        dead[w] <<- TRUE
        next
      }
      node_task[w] <<- next_task
      next_task <<- next_task + 1L
    }
  }

  # Prime: one task per worker (load-balanced).
  dispatch_to_idle()

  while (n_done < n) {
    busy_w <- which(!is.na(node_task))
    if (length(busy_w) == 0L) {
      # No worker holds a task but work remains -> every worker has died.
      stop(sprintf(paste0(
        "%s parallel gather: all %d worker(s) crashed with %d task(s) ",
        "unfinished. A worker process died at the OS level (a segfault in a compiled ",
        "dependency, or an OOM kill), not an R-level error -- an R error would have been ",
        "returned as a failed task rather than killing the worker. Re-run with ",
        "parallel = FALSE to surface it, or reduce n_cores to lower memory pressure."),
        label, n_workers, n - n_done), call. = FALSE)
    }
    cons <- lapply(cl[busy_w], function(node) node$con)
    # Wait for any busy worker's socket to become readable, with a finite
    # timeout so a dead/silent peer cannot block the master forever. This is the
    # core deadlock guard: a blocking unserialize() on a crashed worker's socket
    # is what hangs the master indefinitely on Linux.
    ready <- socketSelect(cons, write = FALSE, timeout = idle_timeout_sec)
    if (!any(ready)) {
      stalled <- node_task[busy_w]
      stop(sprintf(paste0(
        "%s parallel gather stalled: no worker produced a result ",
        "within %d s. %d task(s) still in flight (indices: %s) on worker(s) that have gone ",
        "unresponsive -- a worker process most likely crashed at the OS level (a segfault in ",
        "a compiled dependency, or an OOM kill). The cluster is being torn down. Re-run ",
        "with parallel = FALSE to surface it, or reduce n_cores to lower memory pressure."),
        label, as.integer(idle_timeout_sec), length(stalled),
        paste(stalled, collapse = ", ")),
        call. = FALSE)
    }
    # Drain every ready worker this round. Read from each ready node SPECIFICALLY
    # (recvData(node), not recvOneResult(cl)) so a failed read is attributed to
    # the correct worker -- the in-flight task on THAT node.
    for (k in which(ready)) {
      w <- busy_w[k]
      task_w <- node_task[w]
      res <- tryCatch(recvData(cl[[w]]), error = function(e) e)
      if (inherits(res, "error")) {
        # Socket reported readable but the read failed (EOF / reset): the worker
        # process died. Record the in-flight task as failed and retire the worker.
        results[[task_w]] <- list(.mosaic_worker_died = TRUE,
                                  success = FALSE,
                                  error = conditionMessage(res))
        node_task[w] <- NA_integer_
        dead[w] <- TRUE
        n_done <- n_done + 1L
        if (!is.null(pb)) utils::setTxtProgressBar(pb, n_done)
        next
      }
      val <- res$value
      if (inherits(val, "try-error")) {
        # The task function itself threw (outside any tryCatch of its own):
        # parallel's workLoop returns a 'snow-try-error' string. Record it as a
        # failed task -- carrying the task's param_idx/stoch_idx when it has
        # them -- so one bad task cannot crash the consumers' `r$field` access.
        tk <- X[[task_w]]
        val <- list(param_idx = if (is.list(tk)) tk[["param_idx"]] else NULL,
                    stoch_idx = if (is.list(tk)) tk[["stoch_idx"]] else NULL,
                    .mosaic_task_error = TRUE,
                    success = FALSE,
                    error = paste(as.character(val), collapse = "\n"))
      }
      results[[task_w]] <- val
      node_task[w] <- NA_integer_
      n_done <- n_done + 1L
      if (!is.null(pb)) utils::setTxtProgressBar(pb, n_done)
    }
    # Feed all freed (alive) workers their next queued tasks.
    dispatch_to_idle()
  }
  results
}

# Which workers of a PSOCK cluster have died? Called when nothing is in flight:
# an idle live worker has nothing to send, so its socket is not readable, while
# a dead worker's socket reads as end of file. Anything else readable is a
# result an earlier, interrupted call never read; it is read and discarded, so
# it cannot pass for the answer to the next request. Nothing is written to any
# worker: a write to a dead one fails, or raises "ignoring SIGPIPE signal".
# Used by the gather above at the start of every call, and by run_MOSAIC() on a
# cluster the caller supplies, both of which may hold workers that died earlier.
.mosaic_cluster_dead_workers <- function(cl) {
  dead <- logical(length(cl))
  if (!length(cl)) return(dead)
  recvData <- utils::getFromNamespace("recvData", "parallel")
  pending <- tryCatch(
    socketSelect(lapply(cl, function(node) node$con), write = FALSE, timeout = 0),
    error = function(e) logical(length(cl)))
  for (w in which(pending)) {
    if (inherits(tryCatch(recvData(cl[[w]]), error = function(e) e), "error")) dead[w] <- TRUE
  }
  dead
}

# Warn about the failure records .mosaic_cluster_lapply_robust() substitutes for
# a crashed worker (.mosaic_worker_died) or a task function that threw
# (.mosaic_task_error). Each warning carries the count and the first recorded
# error text, so a systematic worker-side failure is diagnosable from the log.
# Returns the two counts invisibly.
.mosaic_warn_dispatch_failures <- function(res, label) {
  is_flag <- function(flag) vapply(res, function(r)
    is.list(r) && isTRUE(r[[flag]]), logical(1))
  first_error <- function(idx) {
    e <- res[[which(idx)[1]]]$error
    if (is.null(e) || !nzchar(e[1])) "<no message>" else trimws(e[1])
  }
  died <- is_flag(".mosaic_worker_died")
  errd <- is_flag(".mosaic_task_error")
  if (any(died)) {
    warning(sprintf(paste0(
      "%s: %d task(s) lost to worker-process crashes (fatal engine abort or OOM in a ",
      "PSOCK worker); they are counted as failed and the run proceeds on the ",
      "survivors. Re-run with parallel = FALSE to surface the underlying error. ",
      "First: %s"), label, sum(died), first_error(died)), call. = FALSE)
  }
  if (any(errd)) {
    warning(sprintf(paste0(
      "%s: %d task(s) failed because the task function threw on the worker; ",
      "they are counted as failed. First error: %s"),
      label, sum(errd), first_error(errd)), call. = FALSE)
  }
  invisible(c(worker_died = sum(died), task_error = sum(errd)))
}

# Evaluate `expr` under set.seed(seed) and restore the caller's RNG state (or
# its absence) afterwards, so a reproducible draw never mutates the global
# stream. Uses the session's current RNG kind.
.mosaic_with_local_seed <- function(seed, expr) {
  genv <- globalenv()
  had_seed <- exists(".Random.seed", envir = genv, inherits = FALSE)
  old_seed <- if (had_seed) get(".Random.seed", envir = genv, inherits = FALSE) else NULL
  on.exit({
    if (had_seed) assign(".Random.seed", old_seed, envir = genv)
    else if (exists(".Random.seed", envir = genv, inherits = FALSE))
      rm(".Random.seed", envir = genv)
  }, add = TRUE)
  set.seed(seed)
  expr
}

# `expr` under .mosaic_with_local_seed(seed, .) when `seed` is non-NULL, else
# evaluated as is (no change to the caller's RNG use). `expr` is a promise, so
# assignments inside it land in the caller's frame.
.mosaic_maybe_local_seed <- function(seed, expr) {
  if (is.null(seed)) return(expr)
  .mosaic_with_local_seed(seed, expr)
}

# A seed for one keyed unit of work (e.g. one location), derived from a base
# seed and the key alone, so the stream a unit gets does not depend on the
# order units are processed in or on whether they run in a forked worker.
# The key is hashed with a polynomial rolling hash (base 131) modulo the prime
# 2147483629, which is injective for ISO-3 codes (code points < 131; other keys,
# e.g. non-ASCII location names, are hashed but no longer provably collision-free),
# and the base seed is mixed in multiplicatively. All arithmetic stays below 2^53, so
# it is exact in doubles on every platform.
.mosaic_derive_seed <- function(seed, key) {
  p <- 2147483629
  h <- 0
  for (cp in utf8ToInt(as.character(key))) h <- (h * 131 + cp) %% p
  s <- as.numeric(seed) %% p
  as.integer(((s * 1000003) %% p + h) %% p)
}

# `n` per-draw seeds from one base seed (caller's RNG state untouched).
.mosaic_draw_seeds <- function(seed, n) {
  .mosaic_with_local_seed(seed, sample.int(.Machine$integer.max, n))
}

# Validate an optional seed argument: NULL or one finite number.
.mosaic_check_seed <- function(seed) {
  if (!is.null(seed) && (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed))) {
    stop("`seed` must be NULL or a single finite number.", call. = FALSE)
  }
  invisible(seed)
}

#' Weighted per-cell summaries of one channel of a mosaic_ensemble
#'
#' The central lines -- weighted mean and weighted median -- are computed from
#' the ENGINE draws: the member trajectories before observation noise. The
#' observation noise is mean-preserving given each member trajectory, so the
#' engine mean is the exact (Rao-Blackwellised) estimate of the observation-level
#' predictive mean, without the noise's Monte Carlo error; and the median is the
#' central trajectory, not a quantile of the observation noise (a median of the
#' observation predictive collapses toward zero wherever the weekly dispersion
#' is small). The interval envelope and the predictive median -- the quantiles
#' a proper interval score uses together -- come from the OBSERVATION-level draws
#' when \code{obs_array} is supplied, else from the engine draws.
#'
#' Each parameter set's weight is shared equally by its stochastic runs
#' (param-fastest, matching \code{as.vector(array[i, j, , ])}); failed runs (NA)
#' are dropped and the surviving weights renormalised. With
#' \code{obs_array = NULL} this is the pre-v0.101.0 computation, bit for bit.
#'
#' @param engine_array \code{[n_loc x n_time x n_param x n_stoch]} engine draws.
#' @param parameter_weights Normalised weight per parameter set.
#' @param envelope_quantiles Ascending quantiles forming lower/upper pairs.
#' @param obs_array Observation-level draws of the same shape, or \code{NULL}.
#' @return \code{list(mean, median, predictive_median, ci_bounds)}.
#' @noRd
.mosaic_ensemble_summaries <- function(engine_array, parameter_weights,
                                       envelope_quantiles, obs_array = NULL) {
  dims <- dim(engine_array)
  n_locs <- dims[1L]; n_times <- dims[2L]; n_stoch <- dims[4L]
  # `times` (NOT `each`): as.vector(array[i, j, , ]) flattens the [param, stoch]
  # slice param-fastest, so the weights must repeat param-fastest to pair every
  # (param, stoch) prediction with its own parameter's weight.
  sim_weights <- rep(parameter_weights, times = n_stoch) / n_stoch
  n_ci_pairs  <- length(envelope_quantiles) / 2L
  stats_mean   <- matrix(NA_real_, nrow = n_locs, ncol = n_times)
  stats_median <- matrix(NA_real_, nrow = n_locs, ncol = n_times)
  pred_median  <- if (is.null(obs_array)) NULL else matrix(NA_real_, nrow = n_locs, ncol = n_times)
  ci_bounds <- lapply(seq_len(n_ci_pairs), function(ci_idx) {
    list(lower = matrix(NA_real_, nrow = n_locs, ncol = n_times),
         upper = matrix(NA_real_, nrow = n_locs, ncol = n_times))
  })

  for (i in seq_len(n_locs)) {
    for (j in seq_len(n_times)) {
      values <- as.vector(engine_array[i, j, , ])
      valid <- is.finite(values) & is.finite(sim_weights) & sim_weights > 0
      w_sum <- if (any(valid)) sum(sim_weights[valid]) else 0
      stats_mean[i, j] <- if (w_sum > 0) sum(values[valid] * sim_weights[valid]) / w_sum else NA_real_
      if (is.null(obs_array)) {
        # One weighted_quantiles call for median + envelope (single sort).
        qv <- weighted_quantiles(values, sim_weights, c(0.5, envelope_quantiles))
        stats_median[i, j] <- qv[1]
      } else {
        stats_median[i, j] <- weighted_quantiles(values, sim_weights, 0.5)
        qv <- weighted_quantiles(as.vector(obs_array[i, j, , ]), sim_weights,
                                 c(0.5, envelope_quantiles))
        pred_median[i, j] <- qv[1]
      }
      all_q <- qv[-1]
      for (ci_idx in seq_len(n_ci_pairs)) {
        ci_bounds[[ci_idx]]$lower[i, j] <- all_q[ci_idx]
        ci_bounds[[ci_idx]]$upper[i, j] <- all_q[length(envelope_quantiles) - ci_idx + 1L]
      }
    }
  }

  list(mean = stats_mean, median = stats_median,
       predictive_median = if (is.null(obs_array)) stats_median else pred_median,
       ci_bounds = ci_bounds)
}

#' Compute Weighted Ensemble Predictions from Multiple Parameter Sets
#'
#' @description
#' Runs simulations for multiple parameter sets (with stochastic reruns
#' per set) and aggregates results using importance weights. Returns a
#' \code{mosaic_ensemble} object containing weighted mean, median, and quantile
#' envelopes for cases and deaths.
#'
#' With an \code{observation_model} (as \code{run_MOSAIC()} supplies), every
#' member trajectory also receives an observation-level draw consistent with
#' the calibration likelihood, so the interval envelope is a posterior
#' predictive interval for the OBSERVED counts rather than for the engine's
#' trajectories alone. Cases: each weekly total (the blocks the dispersion was
#' estimated on) is drawn from a negative binomial around the member's weekly
#' total with the run's per-location weekly size \eqn{k}, then apportioned to
#' the week's days in proportion to the member's daily counts (integer counts,
#' every day within one of its exact share and equal to it in expectation,
#' weekly totals exact). Deaths (when \code{deaths_integration} is supplied):
#' each weekly total gets the integrated deaths likelihood's quasi-Poisson
#' variance \eqn{\phi_j \mu} around the member's expected reported deaths,
#' coupled to the member's post-hoc deaths so that \eqn{\phi_j = 1} leaves them
#' unchanged. The draws are seeded from each member's simulation seed. The
#' central lines (\code{*_mean}, \code{*_median}) stay ENGINE-level: the noise is
#' mean-preserving, so the engine mean is the exact predictive mean, and the
#' median is the central trajectory rather than a quantile of the noise. See
#' \code{.mosaic_ensemble_summaries()}.
#'
#' This is the computation half of the ensemble workflow. Use
#' \code{\link{plot_model_ensemble}} to render plots from the returned object.
#'
#' @param config Base configuration object (provides observed data and template).
#' @param parameter_seeds Numeric vector of seeds for \code{\link{sample_parameters}}.
#'   Each seed generates a different parameter set.
#' @param configs List of pre-sampled configuration objects (direct mode).
#'   Mutually exclusive with \code{parameter_seeds}.
#' @param parameter_weights Numeric vector of importance weights, same length as
#'   \code{parameter_seeds} or \code{configs}. Normalized internally to sum to 1.
#'   If \code{NULL}, all parameter sets are weighted equally.
#' @param n_simulations_per_config Integer. Stochastic reruns per parameter
#'   set. Default \code{10L}.
#' @param envelope_quantiles Numeric vector of quantiles for confidence intervals.
#'   Must be even length to form lower/upper pairs. Default
#'   \code{c(0.025, 0.25, 0.75, 0.975)} for 50 and 95 percent CIs.
#' @param PATHS List of paths from \code{\link{get_paths}}. Required for sampling mode.
#' @param priors Priors object for parameter sampling. Required for sampling mode.
#' @param sampling_args Named list of additional arguments for
#'   \code{\link{sample_parameters}}.
#' @param n_cases_warmup_mask Integer. Number of LEADING cases timesteps that are
#'   an initial-condition warm-up transient (seeded E flushing into
#'   new_symptomatic before the SEIR dynamics settle). Default \code{2L}, matching
#'   \code{\link{plot_model_ensemble}}. This value is NOT applied to any of the
#'   returned series here; it is recorded in the returned \code{artifact_mask}
#'   element so downstream scoring (R2/bias) can exclude these positions. Set to
#'   \code{0L} to record "no cases warm-up mask".
#' @param mask_final_deaths_step Logical. If \code{TRUE}, record that the FINAL
#'   deaths timestep is a structural zero to exclude from scoring. That was true
#'   of the laser-cholera engine (\code{reported_deaths} written at tick and
#'   leading-trimmed, so the last slot was never written; laser-cholera issue #82).
#'   Since v0.96.0 the R engine reports deaths on the same row as cases, and the
#'   post-hoc death redraw fills the final column, so the default is \code{FALSE}.
#'   This value is NOT applied to any returned series here; it is recorded in the
#'   returned \code{artifact_mask} element for downstream scoring.
#' @param score_idx_cases,score_idx_deaths Integer (1-based). Per-channel scored
#'   time-window START index (burn-in / deaths-era start). Columns strictly
#'   BEFORE these indices are unscored and recorded in \code{artifact_mask} so
#'   R2/bias scoring drops them. Default \code{1L} (no-op). NOT applied to the
#'   returned series here.
#' @param parallel Logical. Use parallel cluster for simulations. Default \code{FALSE}.
#' @param n_cores Integer or \code{NULL}. Number of cores when \code{parallel = TRUE}.
#' @param root_dir Character. MOSAIC root directory. Required when \code{parallel = TRUE}.
#' @param capture_trajectories Logical. When \code{TRUE}, harvest the
#'   comprehensive internal-state channels (\code{trajectory_channels}) from each
#'   member and attach a compact \code{$trajectories} (\code{mosaic_trajectories})
#'   object -- a per-channel central line (field \code{$median}, kept for schema
#'   stability) + a uniform-thinned set of actual member trajectories + derived
#'   series. \code{reported_cases}/\code{reported_deaths} are the ENGINE-level
#'   member trajectories (\code{cases_engine_array}/\code{deaths_engine_array}).
#'   Their central line follows the trajectory reducer's default
#'   \code{central_method} -- the weighted median for \code{reported_cases},
#'   the weighted mean for \code{reported_deaths} and \code{disease_deaths} --
#'   matching the prediction plots' \code{predicted_central}; every other
#'   captured channel uses the weighted median. \code{I_total} is the sum of the Isym and Iasym medians,
#'   \code{mass_balance} a ratio of compartment weighted means, \code{CFR} a
#'   ratio of 28-day rolling weighted-mean deaths and cases, and
#'   \code{epidemic_frac} the weighted mean of the reconstructed epidemic flag.
#'   Default \code{FALSE} (\code{run_MOSAIC()} enables it for the posterior
#'   ensemble; never for the medoid). RAM/payload is linear in
#'   \code{length(trajectory_channels)}.
#' @param trajectory_channels Character vector of \code{model$results} channels to
#'   capture when \code{capture_trajectories = TRUE}. Default
#'   \code{.MOSAIC_TRAJECTORY_CHANNELS_DEFAULT} (the comprehensive set). The
#'   documented RAM lever -- shorten it to reduce capture cost.
#' @param trajectory_n_lines Integer. Number of uniform-thinned member
#'   trajectories retained per location for the spaghetti display. Default 150.
#' @param trajectory_scratch_dir Character or \code{NULL}. Directory for the
#'   per-sim trajectory-channel scratch spill (stream-to-disk capture). When
#'   \code{NULL} and capturing, a temporary directory is created. When provided,
#'   the CALLER owns its lifecycle (it is not auto-deleted) -- used by
#'   \code{run_MOSAIC()} to reduce over the optimized subset post-optimization.
#' @param reduce_trajectories Logical. When \code{TRUE} (default) the trajectory
#'   reduction runs here over all members and is attached as \code{$trajectories}.
#'   When \code{FALSE}, the channels are spilled to scratch but NOT reduced; the
#'   scratch handle is returned in \code{$trajectory_scratch} so the caller can
#'   reduce over a final (e.g. optimized) subset without re-simulating.
#' @param deaths_integration Optional run-level setup from
#'   \code{run_MOSAIC()} (\code{control$likelihood$.deaths_integration}). When
#'   supplied, each member's deaths are redrawn after its simulation from the
#'   reported CFR's posterior given that member's path -- the same integration
#'   calibration scores with -- so predicted deaths, true deaths and forecast
#'   years carry the calibrated CFR; the ensemble also returns
#'   \code{cfr_posterior}. When \code{NULL} (default) deaths are the engine's,
#'   drawn at the config's \code{mu_jt} -- for configs sampled from the priors
#'   that is the PRIOR reported CFR, not the calibrated one. To reproduce a
#'   run's calibrated deaths post hoc, pass
#'   \code{readRDS("<dir_output>/2_calibration/deaths_integration.rds")}.
#' @param observation_model Optional observation model for the posterior
#'   predictive: a list with \code{k_cases} (weekly negative binomial size per
#'   location, or one for all; \code{Inf} = Poisson) and optionally
#'   \code{week_offset} (0-6 days after Monday on which each location's
#'   reporting weeks start; default 0), or the table of
#'   \code{<dir_output>/2_calibration/diagnostics/nb_dispersion.csv} (its cases
#'   rows, matched by location). \code{run_MOSAIC()} supplies the dispersion its
#'   likelihood scored with. The cases draw is this weekly negative binomial
#'   under either cases scoring rule. Under the default
#'   \code{control$likelihood$cases_scoring = "daily"}, whose per-day cells at
#'   the same \eqn{k} imply a weekly variance of about \eqn{C + C^2/(7k)} for a
#'   weekly total \eqn{C} (the predictive uses \eqn{C + C^2/k}), the intervals
#'   are therefore wider than the likelihood implies; under \code{"weekly"} they
#'   match it. The deaths dispersion is read from
#'   \code{deaths_integration}. When \code{NULL} (default) no observation noise
#'   is drawn and \code{cases_array}/\code{deaths_array} are the engine draws.
#' @param verbose Logical. Print progress messages. Default \code{TRUE}.
#'
#' @return S3 object of class \code{"mosaic_ensemble"} containing:
#' \describe{
#'   \item{cases_mean}{Matrix (n_locations x n_time_points) of weighted mean
#'     cases, from the engine draws (the exact predictive mean).}
#'   \item{cases_median}{Matrix of weighted median cases: the median engine
#'     trajectory.}
#'   \item{deaths_mean}{Matrix of weighted mean deaths (engine draws).}
#'   \item{deaths_median}{Matrix of weighted median deaths (engine draws).}
#'   \item{ci_bounds}{List with \code{$cases} and \code{$deaths}, each a list of
#'     interval pairs with \code{$lower} and \code{$upper} matrices: quantiles of
#'     the observation-level draws (of the engine draws when no
#'     \code{observation_model} is given).}
#'   \item{predictive_median}{List with \code{$cases} and \code{$deaths}: the
#'     0.5 quantile of the same draws as \code{ci_bounds}, the median a proper
#'     interval score (WIS) pairs with those intervals, and the
#'     \code{predicted_median} of the prediction CSVs \code{run_MOSAIC()}
#'     writes. Equal to \code{*_median} when no observation noise was drawn.}
#'   \item{obs_cases}{Observed cases matrix from config.}
#'   \item{obs_deaths}{Observed deaths matrix from config.}
#'   \item{cases_array}{4-D array (n_locations x n_time_points x n_param_sets x
#'     n_stoch) of OBSERVATION-level draws (the engine draws when no
#'     \code{observation_model} is given).}
#'   \item{deaths_array}{4-D array of OBSERVATION-level deaths when the deaths
#'     received quasi-Poisson overdispersion (an \code{observation_model} and a
#'     \code{deaths_integration} with some \eqn{\phi_j > 1}); otherwise the
#'     engine deaths, identical to \code{deaths_engine_array} (no
#'     \code{deaths_integration}, every \eqn{\phi_j \le 1}, or no
#'     \code{observation_model}).}
#'   \item{cases_engine_array}{4-D array of the ENGINE-level reported cases (the
#'     member trajectories before observation noise), same dimensions. The
#'     medoid, R_eff, trajectory and implied-CFR consumers read these.}
#'   \item{deaths_engine_array}{4-D array of engine-level reported deaths (after
#'     the post-hoc CFR redraw when \code{deaths_integration} is supplied).}
#'   \item{observation_model}{List recording the observation noise applied:
#'     \code{cases} (logical, whether cases received NB noise), \code{deaths}
#'     (logical, whether deaths received quasi-Poisson overdispersion: only
#'     where some \code{phi_deaths > 1}; at \eqn{\phi = 1} the engine deaths,
#'     binomial draws around the expected deaths, already are the
#'     observation-level deaths), \code{k_cases}, \code{week_offset} and
#'     \code{phi_deaths} (per location, \code{NULL} when not applied).}
#'   \item{parameter_weights}{Normalized weight vector.}
#'   \item{seeds}{Integer vector of per-member simulation seeds, aligned with the
#'     parameter dimension of the arrays (member \code{i} <-> \code{seeds[i]}). Bound to
#'     the parameter set that produced each member so consumers (e.g. medoid
#'     selection) need not rely on positional alignment with an external vector.}
#'   \item{n_param_sets}{Number of parameter sets.}
#'   \item{n_simulations_per_config}{Stochastic runs per parameter set.}
#'   \item{n_successful}{Number of successful simulations.}
#'   \item{location_names}{Character vector of location names.}
#'   \item{n_locations}{Number of locations (rows of the central matrices).}
#'   \item{n_time_points}{Number of time steps (columns of the central matrices).}
#'   \item{date_start}{Simulation start date.}
#'   \item{date_stop}{Simulation end date.}
#'   \item{envelope_quantiles}{Quantiles used for CI envelopes.}
#'   \item{spatial_hazard_ensemble}{Element-wise median over successful members
#'     of the engine's \code{spatial_hazard} (locations x time), or \code{NULL}.}
#'   \item{coupling_ensemble}{Element-wise median of the engine's \code{coupling}
#'     matrix (locations x locations), or \code{NULL}.}
#'   \item{pi_ij_ensemble}{Element-wise median of the engine's \code{pi_ij}
#'     mobility matrix (locations x locations), or \code{NULL}.}
#'   \item{trajectories}{\code{mosaic_trajectories} object when
#'     \code{capture_trajectories = TRUE} and \code{reduce_trajectories = TRUE}
#'     (see \code{capture_trajectories}), else \code{NULL}.}
#'   \item{trajectory_scratch}{Scratch-spill handle when
#'     \code{capture_trajectories = TRUE} and \code{reduce_trajectories = FALSE},
#'     for a caller-side reduce over a final subset; else \code{NULL}.}
#'   \item{artifact_mask}{List recording the engine-artifact masking spec for
#'     downstream scoring: \code{$cases_warmup} (integer, leading cases timesteps
#'     to exclude), \code{$deaths_final} (logical, exclude the final deaths
#'     timestep), and \code{$score_idx_cases}/\code{$score_idx_deaths} (integer,
#'     1-based per-channel scored-window start; columns before are dropped). The
#'     central/quantile/array fields above are RAW (unmasked); this spec is the
#'     contract scoring sites use to drop artifact positions.}
#'   \item{cfr_posterior}{When \code{deaths_integration} is supplied: a data frame
#'     with one row per location and calendar year -- \code{location},
#'     \code{year}, \code{cfr_median}, \code{cfr_lower}, \code{cfr_upper} (the
#'     weighted median and 95% interval over members of each member's mean daily
#'     reported CFR in that year) and \code{prior_cfr} (the prior \code{mu_jt}'s
#'     mean over the same days). Conditional on each member's modelled cases.
#'     \code{NULL} otherwise.}
#'   \item{forecast_shift}{When \code{deaths_integration} is supplied: one value
#'     per location, the weighted mean over members of the posterior-mode logit
#'     CFR deviation for the location's latest observed year (\code{NA} for a
#'     location with no forecast years). \code{run_MOSAIC()} centres forecast
#'     years on it. \code{NULL} otherwise.}
#' }
#'
#' @seealso \code{\link{plot_model_ensemble}} to render plots from this object.
#'
#' @export
calc_model_ensemble <- function(config,
                                parameter_seeds = NULL,
                                configs = NULL,
                                parameter_weights = NULL,
                                n_simulations_per_config = 10L,
                                envelope_quantiles = c(0.025, 0.25, 0.75, 0.975),
                                PATHS = NULL,
                                priors = NULL,
                                sampling_args = list(),
                                n_cases_warmup_mask = 2L,
                                mask_final_deaths_step = FALSE,
                                score_idx_cases = 1L,
                                score_idx_deaths = 1L,
                                parallel = FALSE,
                                n_cores = NULL,
                                root_dir = NULL,
                                capture_trajectories = FALSE,
                                trajectory_channels = .MOSAIC_TRAJECTORY_CHANNELS_DEFAULT,
                                trajectory_n_lines = 150L,
                                trajectory_scratch_dir = NULL,
                                reduce_trajectories = TRUE,
                                deaths_integration = NULL,
                                observation_model = NULL,
                                verbose = TRUE) {
  .mosaic_calc_model_ensemble(
    config = config,
    parameter_seeds = parameter_seeds,
    configs = configs,
    parameter_weights = parameter_weights,
    n_simulations_per_config = n_simulations_per_config,
    envelope_quantiles = envelope_quantiles,
    PATHS = PATHS,
    priors = priors,
    sampling_args = sampling_args,
    n_cases_warmup_mask = n_cases_warmup_mask,
    mask_final_deaths_step = mask_final_deaths_step,
    score_idx_cases = score_idx_cases,
    score_idx_deaths = score_idx_deaths,
    parallel = parallel,
    n_cores = n_cores,
    root_dir = root_dir,
    capture_trajectories = capture_trajectories,
    trajectory_channels = trajectory_channels,
    trajectory_n_lines = trajectory_n_lines,
    trajectory_scratch_dir = trajectory_scratch_dir,
    reduce_trajectories = reduce_trajectories,
    deaths_integration = deaths_integration,
    observation_model = observation_model,
    verbose = verbose)
}

#' The body of calc_model_ensemble(), with the run_MOSAIC()-only R_eff capture
#'
#' \code{calc_model_ensemble()} calls it with \code{capture_reff = FALSE};
#' \code{run_MOSAIC()} calls it directly for the posterior ensemble.
#' @inheritParams calc_model_ensemble
#' @param capture_reff Logical. Harvest from each member the inputs of its
#'   route-decomposed R_eff (route incidences, decay rates, initial stocks, an
#'   exact checksum of its reported cases) and return them as
#'   \code{$reff_capture}, so \code{add_reproductive_numbers(recompute_ci =
#'   TRUE)} need not re-simulate the members (MOSAIC 1.5.0). When \code{FALSE}
#'   the returned object has no \code{reff_capture} element, exactly as
#'   before.
#' @return As \code{calc_model_ensemble()}, plus \code{reff_capture} when
#'   \code{capture_reff = TRUE}.
#' @noRd
.mosaic_calc_model_ensemble <- function(config,
                                parameter_seeds = NULL,
                                configs = NULL,
                                parameter_weights = NULL,
                                n_simulations_per_config = 10L,
                                envelope_quantiles = c(0.025, 0.25, 0.75, 0.975),
                                PATHS = NULL,
                                priors = NULL,
                                sampling_args = list(),
                                n_cases_warmup_mask = 2L,
                                mask_final_deaths_step = FALSE,
                                score_idx_cases = 1L,
                                score_idx_deaths = 1L,
                                parallel = FALSE,
                                n_cores = NULL,
                                root_dir = NULL,
                                capture_trajectories = FALSE,
                                trajectory_channels = .MOSAIC_TRAJECTORY_CHANNELS_DEFAULT,
                                trajectory_n_lines = 150L,
                                trajectory_scratch_dir = NULL,
                                reduce_trajectories = TRUE,
                                deaths_integration = NULL,
                                observation_model = NULL,
                                capture_reff = FALSE,
                                verbose = TRUE) {

  # ===========================================================================
  # Input validation and mode determination
  # ===========================================================================

  if (missing(config) || is.null(config)) stop("config is required")

  # Engine-artifact mask spec (carried, not applied to returned series). Validate
  # identically to plot_model_ensemble() for consistency.
  n_cases_warmup_mask <- as.integer(n_cases_warmup_mask)
  if (length(n_cases_warmup_mask) != 1L || is.na(n_cases_warmup_mask) ||
      n_cases_warmup_mask < 0L)
    stop("n_cases_warmup_mask must be a single non-negative integer")
  if (length(mask_final_deaths_step) != 1L || is.na(mask_final_deaths_step) ||
      !is.logical(mask_final_deaths_step))
    stop("mask_final_deaths_step must be a single logical value")

  # Per-channel scored-window start indices (1-based). Default 1L => no-op
  # (existing ensembles/tests unchanged). Recorded in artifact_mask so the R2/
  # bias scoring sites drop the unscored head via .mosaic_mask_central_for_scoring().
  score_idx_cases  <- as.integer(score_idx_cases)
  score_idx_deaths <- as.integer(score_idx_deaths)
  if (length(score_idx_cases) != 1L || is.na(score_idx_cases) || score_idx_cases < 1L)
    stop("score_idx_cases must be a single integer >= 1")
  if (length(score_idx_deaths) != 1L || is.na(score_idx_deaths) || score_idx_deaths < 1L)
    stop("score_idx_deaths must be a single integer >= 1")

  if (!is.null(configs)) {
    # Direct mode: pre-sampled configs provided
    if (verbose) message("Using ", length(configs), " provided configurations")
    param_configs <- configs
    n_param_sets <- length(configs)

  } else if (!is.null(parameter_seeds)) {
    # Sampling mode: generate configs from seeds

    # Filter to non-zero weights if provided
    if (!is.null(parameter_weights)) {
      if (length(parameter_weights) != length(parameter_seeds))
        stop("parameter_weights must have same length as parameter_seeds")

      nonzero_idx <- parameter_weights > 0
      n_zero <- sum(!nonzero_idx)
      if (verbose && n_zero > 0) {
        message("  Filtering: ", sum(nonzero_idx), " non-zero weighted seeds (",
                n_zero, " zero-weight skipped)")
      }
      parameter_seeds <- parameter_seeds[nonzero_idx]
      parameter_weights <- parameter_weights[nonzero_idx]
      if (length(parameter_seeds) == 0) stop("No parameter sets with non-zero weights")
    }

    n_param_sets <- length(parameter_seeds)

    # Generate configs from seeds for simulation. The Dask backend used to
    # hand in pre-gathered results here and skip sampling entirely; with
    # only the local path left, sampling always happens.
    # Full sampling mode: generate configs from seeds for simulation
    if (is.null(priors)) stop("priors required when using parameter_seeds")
    if (is.null(PATHS)) stop("PATHS required when using parameter_seeds")

    if (verbose) {
      message("Sampling ", n_param_sets, " parameter sets (",
              n_param_sets * n_simulations_per_config, " total sims)...")
    }

    param_configs <- vector("list", n_param_sets)
    if (verbose) {
      pb <- utils::txtProgressBar(min = 0, max = n_param_sets, style = 1,
                                  char = "\u2588")
    }
    .cfg_src <- list(config = config, priors = priors, PATHS = PATHS,
                     sampling_args = sampling_args, seeds = parameter_seeds)
    for (i in seq_along(parameter_seeds)) {
      if (verbose) utils::setTxtProgressBar(pb, i)
      param_configs[[i]] <- tryCatch(
        .mosaic_ensemble_member_config(.cfg_src, i),
        error = function(e) {
          warning("Failed to sample parameters with seed ", parameter_seeds[i],
                  ": ", e$message)
          NULL
        }
      )
    }
    if (verbose) close(pb)

    # Drop failed re-samples AND their seeds/weights in lockstep, then let the
    # validation block below renormalize. Degrades gracefully to the survivors
    # instead of erroring on the length mismatch -- one transient sampling
    # failure must not discard the entire posterior ensemble.
    keep <- !vapply(param_configs, is.null, logical(1))
    param_configs <- param_configs[keep]
    n_param_sets <- length(param_configs)
    if (n_param_sets == 0) stop("All parameter sampling attempts failed")

    if (any(!keep)) {
      parameter_seeds <- parameter_seeds[keep]
      if (!is.null(parameter_weights)) parameter_weights <- parameter_weights[keep]
      warning(sprintf(
        "calc_model_ensemble: %d of %d parameter sets failed to sample; proceeding on the %d that succeeded",
        sum(!keep), length(keep), n_param_sets))
    }
    # The workers rebuild configs by index into these seeds: the survivors'.
    .cfg_src$seeds <- parameter_seeds

  } else {
    stop("Must provide either 'configs' or 'parameter_seeds' (with config + priors + PATHS)")
  }

  # Validate and normalize parameter weights
  if (!is.null(parameter_weights)) {
    if (length(parameter_weights) != n_param_sets)
      stop("parameter_weights must have the same length as configs or parameter_seeds")
    if (any(!is.finite(parameter_weights)) || any(parameter_weights < 0))
      stop("parameter_weights must be non-negative finite values")
    parameter_weights <- parameter_weights / sum(parameter_weights)
  } else {
    parameter_weights <- rep(1 / n_param_sets, n_param_sets)
  }

  # Validate envelope quantiles
  if (length(envelope_quantiles) %% 2 != 0)
    stop("envelope_quantiles must have an even number of elements to form CI pairs")
  if (any(!is.finite(envelope_quantiles)) || any(envelope_quantiles < 0) ||
      any(envelope_quantiles > 1))
    stop("envelope_quantiles must be finite values between 0 and 1")
  if (any(diff(envelope_quantiles) <= 0))
    stop("envelope_quantiles must be in ascending order")

  if (parallel && is.null(root_dir))
    stop("root_dir is required when parallel = TRUE")

  # ===========================================================================
  # Extract metadata from first config
  # ===========================================================================

  first_config   <- param_configs[[1]]
  obs_cases      <- first_config$reported_cases
  obs_deaths     <- first_config$reported_deaths
  location_names <- first_config$location_name
  date_start     <- first_config$date_start
  date_stop      <- first_config$date_stop

  if (is.null(obs_cases) || is.null(obs_deaths))
    stop("configs must contain reported_cases and reported_deaths")

  if (is.null(location_names)) {
    n_locations    <- if (is.matrix(obs_cases)) nrow(obs_cases) else 1L
    location_names <- if (n_locations == 1L) "Location" else paste0("Location_", seq_len(n_locations))
  }

  n_locations   <- length(location_names)
  n_time_points <- if (is.matrix(obs_cases)) ncol(obs_cases) else length(obs_cases)
  if (!is.null(deaths_integration) &&
      (!identical(as.integer(deaths_integration$setup$nL), as.integer(n_locations)) ||
       !identical(as.integer(deaths_integration$n_time), as.integer(n_time_points))))
    stop(sprintf(paste0("deaths_integration was resolved for %d location(s) x %d days, but these ",
                        "configs have %d x %d; pass the deaths_integration.rds of the run these ",
                        "configs come from."),
                 deaths_integration$setup$nL, deaths_integration$n_time, n_locations, n_time_points),
         call. = FALSE)
  total_sims    <- n_param_sets * n_simulations_per_config

  if (verbose) {
    message(sprintf("calc_model_ensemble: %d param sets x %d stochastic = %d total | %d location(s) | %d time steps",
                    n_param_sets, n_simulations_per_config, total_sims, n_locations, n_time_points))
  }

  # ===========================================================================
  # Observation model (posterior predictive at the observation level)
  # ===========================================================================
  # Cases: weekly NB(k_j) around each member's weekly total. Deaths: the
  # integrated deaths likelihood's quasi-Poisson dispersion phi_j, which needs
  # each member's expected reported deaths -- requested from the task only when
  # some phi_j > 1 (at phi_j = 1 the post-hoc deaths already carry the Poisson
  # part and are kept as they are). See R/calc_model_ensemble_obs.R.
  obs_spec   <- .mosaic_normalize_observation_model(observation_model, location_names)
  obs_cases_on <- !is.null(obs_spec)
  phi_deaths <- NULL
  if (obs_cases_on && !is.null(deaths_integration)) {
    phi_deaths <- as.numeric(deaths_integration$dispersion)
    if (length(phi_deaths) != n_locations || any(!is.finite(phi_deaths)))
      stop("deaths_integration$dispersion must hold one finite value per location.", call. = FALSE)
  }
  obs_deaths_on <- !is.null(phi_deaths) && any(phi_deaths > 1)
  obs_blocks <- if (obs_cases_on)
    .mosaic_observation_blocks(n_time_points, date_start, obs_spec$week_offset) else NULL
  if (verbose && obs_cases_on)
    message(sprintf("  Observation-level predictive: cases weekly NB k = %s%s",
                    paste(signif(obs_spec$k_cases, 3), collapse = ", "),
                    if (!is.null(phi_deaths))
                      sprintf(" | deaths quasi-Poisson phi = %s",
                              paste(signif(phi_deaths, 3), collapse = ", ")) else ""))

  # ===========================================================================
  # OOM guard: project the dense-array + gathered-list footprint and warn loudly
  # (warn-only, no behavior change) before the large allocation below.
  # ===========================================================================

  # The worker count is resolved properly further down (it is clamped to the
  # connection budget there). Project against the REQUESTED count: this is a
  # warning about risk, so the upper bound is the honest input, and a clamp can
  # only make the real figure smaller.
  # Seeds mode: PSOCK workers rebuild each task's config from its seed
  # (.mosaic_ensemble_member_config(), the recipe the configs above were built
  # with) instead of receiving every config. Direct mode (`configs`) ships them.
  .rebuild_on_worker <- is.null(configs) && !is.null(parameter_seeds)
  .ram_n_workers <- if (!parallel) 0L
                    else if (is.null(n_cores)) max(1L, parallel::detectCores() - 1L)
                    else as.integer(n_cores)

  .mosaic_ensemble_check_ram(n_locations, n_time_points, n_param_sets,
                             n_simulations_per_config,
                             n_capture_channels = if (isTRUE(capture_trajectories))
                               length(trajectory_channels) else 0L,
                             # Local PSOCK spills at sim time (flat), so nothing
                             # is ever held in a gather step.
                             capture_in_gather = FALSE,
                             # Seeds mode exports the base config once per
                             # worker (one config's size); direct mode
                             # exports every config.
                             broadcast_gb = .mosaic_ensemble_broadcast_gb(
                               if (.rebuild_on_worker) param_configs[1L] else param_configs,
                               .ram_n_workers),
                             n_obs_arrays   = as.integer(obs_cases_on) + as.integer(obs_deaths_on) +
                                              3L * as.integer(isTRUE(capture_reff)),
                             n_record_extra = as.integer(obs_deaths_on) +
                                              3L * as.integer(isTRUE(capture_reff)))

  # ===========================================================================
  # Run simulations (parallel or sequential)
  # ===========================================================================

  # Engine-level draws (the member trajectories), plus observation-level draws
  # for each channel that receives observation noise.
  .ens_dim <- c(n_locations, n_time_points, n_param_sets, n_simulations_per_config)
  cases_engine_array  <- array(NA_real_, dim = .ens_dim)
  deaths_engine_array <- array(NA_real_, dim = .ens_dim)
  cases_obs_array  <- if (obs_cases_on)  array(NA_real_, dim = .ens_dim) else NULL
  deaths_obs_array <- if (obs_deaths_on) array(NA_real_, dim = .ens_dim) else NULL

  # ---------------------------------------------------------------------------
  # Trajectory capture is STREAM-TO-DISK (capture-don't-replay, PLAN 14.G/14.H):
  # each sim's comprehensive internal-state channels are spilled to a per-sim
  # scratch RDS keyed by (param_idx, stoch_idx) AT SIM TIME -- never accumulated
  # in RAM on the gathered list, never re-simulated. The local PSOCK/sequential
  # workers write scratch directly. The reducer
  # (.mosaic_build_trajectories) reads the scratch back channel-by-channel,
  # bounding peak RAM to ONE dense array regardless of n_param (scales to 40-loc
  # on local + VM). reported_cases/reported_deaths are NOT captured -- they are
  # taken from the engine arrays (exact, no re-sim).
  .capture <- isTRUE(capture_trajectories)
  .scratch_owned <- FALSE
  traj_scratch <- NULL
  if (.capture) {
    traj_scratch <- trajectory_scratch_dir
    if (is.null(traj_scratch) || !nzchar(traj_scratch)) {
      traj_scratch <- tempfile("mosaic_traj_")
      .scratch_owned <- TRUE   # we created it -> we clean it up
    }
    dir.create(traj_scratch, recursive = TRUE, showWarnings = FALSE)
    # Clean up an auto-created scratch dir when we also reduce here (standalone
    # use). When reduce_trajectories = FALSE the CALLER (run_MOSAIC) owns the
    # scratch lifecycle and reduces post-optimize, so do NOT unlink here.
    if (.scratch_owned && isTRUE(reduce_trajectories))
      on.exit(unlink(traj_scratch, recursive = TRUE, force = TRUE), add = TRUE)
  }
  # Capture flags resolved once; threaded explicitly into the worker (NOT via
  # closure capture, which is fragile when the task fn's environment is reset
  # to .GlobalEnv for PSOCK export).
  .capture_traj  <- isTRUE(capture_trajectories)
  .traj_channels <- as.character(trajectory_channels)
  .traj_scratch  <- traj_scratch   # NULL unless capturing (set above)
  .deaths_int    <- deaths_integration
  .ret_expected  <- obs_deaths_on  # carry expected deaths only when the deaths draw needs them
  .capture_reff  <- isTRUE(capture_reff)

  # The per-task simulation worker is the package-level
  # .mosaic_ensemble_sim_task() (R/calc_model_ensemble_task.R). PSOCK workers
  # resolve it from the loaded MOSAIC namespace, so it is not exported to them.

  task_list <- expand.grid(param_idx = seq_len(n_param_sets),
                           stoch_idx = seq_len(n_simulations_per_config))

  if (parallel) {
    n_cores_use <- if (is.null(n_cores)) max(1L, parallel::detectCores() - 1L) else n_cores
    # run_MOSAIC() derives this from control$parallel$n_cores, which is NOT
    # clamped on the way in (it only clamps the calibration cluster it builds
    # itself). Unclamped, makeCluster() throws "all 128 connections are in
    # use", run_MOSAIC()'s tryCatch swallows it, and the entire ensemble stage
    # vanishes from a run that reports success. Clamp instead.
    n_cores_use <- .mosaic_clamp_psock_workers(n_cores_use, reserve = 2L,
                                               what = "ensemble workers")

    MOSAIC:::.mosaic_set_all_thread_env(1L)

    cl <- parallel::makeCluster(n_cores_use, type = "PSOCK")
    # Reap workers that outlive the shutdown request -- a leaked worker holds
    # this process's stdout open. See ?.mosaic_stop_cluster.
    .worker_pids <- .mosaic_cluster_worker_pids(cl)
    on.exit(.mosaic_stop_cluster(cl, .worker_pids), add = TRUE)

    # Workers load the same MOSAIC build as this parent (no hardcoded path).
    .parent_libs <- .libPaths()
    parallel::clusterExport(cl, ".parent_libs", envir = environment())
    # The worker preamble is now just "load MOSAIC and pin threads". Before the
    # R engine it also imported laser.cholera and parked the module in each
    # worker's .GlobalEnv, which is why .mosaic_ensemble_sim_task() used to
    # look for an `lc` binding there; the R engine is reached through
    # run_simulation() from the loaded namespace, so there is nothing to preload.
    parallel::clusterEvalQ(cl, {
      .libPaths(unique(c(.parent_libs, .libPaths())))
      library(MOSAIC)
      MOSAIC:::.mosaic_set_blas_threads(1L)
      NULL
    })

    if (!is.null(root_dir)) {
      # An anonymous function serialises with its enclosing environment, and here
      # that is this whole frame: the four all-NA ensemble arrays (~1.2 GB each at
      # 40 locations x 3,406 days x 108 x 10), param_configs, config and priors.
      # clusterCall would ship ~5.7 GB to every worker before any task ran, which
      # took the continental ensemble to the 1.47 TB watchdog on dugong. Detach it,
      # as .ens_task_fun is below.
      .set_root <- function(rd) {
        MOSAIC::set_root_directory(rd)
        invisible(NULL)
      }
      environment(.set_root) <- .GlobalEnv
      parallel::clusterCall(cl, .set_root, root_dir)
    }

    # Export what the tasks read, AND the worker function, to each worker's
    # global env so the per-task dispatch closure (below) carries no payload --
    # it resolves both from the worker side.
    #
    # Seeds mode exports the base config, priors and seeds (.cfg_src) and each
    # worker rebuilds its task's config from its seed (MOSAIC 1.5.0). Exporting
    # every sampled config instead serialised the whole list once per worker.
    # Measured on dugong under production load at 42 workers, that took 62 s
    # for 108 national configs (110 MB, 4.6 GB sent) and 581 s for 108
    # continental ones (1.26 GB, 53 GB sent) -- paid in both the CFR pilot and
    # the ensemble, with every worker holding the copy -- against a rebuild of
    # 8-150 ms per task. The rebuilt config is the same object
    # (sample_parameters() is a function of its seed). Direct mode
    # (`configs`) ships the configs as before.
    # .ens_sim_task is bound here, inside the namespace, so the worker-side
    # closure needs neither a MOSAIC::: prefix nor a namespace lookup.
    .ens_sim_task <- .mosaic_ensemble_sim_task
    # sample_parameters() seeds with set.seed() under the caller's RNG kind, but
    # a fresh PSOCK worker starts with the default kind: give the workers this
    # session's, or a rebuilt config differs from the master's under any
    # non-default RNGkind().
    .set_kind <- function(kind) {
      RNGkind(kind[1L], kind[2L], kind[3L])
      invisible(NULL)
    }
    environment(.set_kind) <- .GlobalEnv
    parallel::clusterCall(cl, .set_kind, RNGkind())
    .ens_cfg_src  <- if (.rebuild_on_worker) .cfg_src else NULL
    .ens_configs  <- if (.rebuild_on_worker) NULL else param_configs
    parallel::clusterExport(cl, c(".ens_configs", ".ens_cfg_src", ".ens_sim_task",
                                   ".capture_traj", ".traj_channels",
                                   ".traj_scratch", ".deaths_int", ".ret_expected",
                                   ".capture_reff"),
                            envir = environment())

    if (verbose) message("Parallel execution on ", n_cores_use, " cores...")

    # Worker-death-robust gather (see .mosaic_cluster_lapply_robust): a PSOCK
    # worker that crashes its process (OS-level abort in a compiled dependency, OOM kill)
    # would otherwise block the master forever in unserialize() on Linux.
    # This dispatcher waits on the worker sockets with a finite timeout and
    # surfaces a diagnostic stop() instead of hanging.
    .ens_idle_timeout <- as.numeric(
      getOption("MOSAIC.ensemble_worker_timeout_sec", 1800))
    .ens_task_fun <- function(row) .ens_sim_task(
      row, .ens_configs, .capture_traj, .traj_channels, .traj_scratch, .deaths_int,
      return_expected_deaths = .ret_expected, capture_reff = .capture_reff,
      config_source = .ens_cfg_src)
    environment(.ens_task_fun) <- .GlobalEnv  # resolve names worker-side
    results_list <- .mosaic_cluster_lapply_robust(
      cl = cl,
      X  = split(task_list, seq_len(nrow(task_list))),
      fun = .ens_task_fun,
      idle_timeout_sec = .ens_idle_timeout,
      progress = isTRUE(verbose)
    )
  } else {
    if (verbose) message("Running ", total_sims, " simulations sequentially...")
    # Pin BLAS threads so a threaded matrix op inside the engine cannot
    # oversubscribe the box. The parallel branch pins its workers; run_MOSAIC
    # pins the orchestrator; pin here too so standalone
    # calc_model_ensemble(parallel = FALSE) is self-sufficient. Idempotent.
    MOSAIC:::.mosaic_set_blas_threads(1L)
    pbo <- pbapply::pboptions(type = "timer", char = "\u2588", style = 1)
    on.exit(pbapply::pboptions(pbo), add = TRUE)

    results_list <- pbapply::pblapply(
      split(task_list, seq_len(nrow(task_list))),
      function(row) .mosaic_ensemble_sim_task(row, param_configs,
                                              .capture_traj, .traj_channels,
                                              .traj_scratch, .deaths_int,
                                              return_expected_deaths = .ret_expected,
                                              capture_reff = .capture_reff)
    )
  }

  # Surface worker-process deaths and task-function errors recorded by the
  # robust dispatcher: both are dropped by the success check below, so the user
  # must be told (with the first error text) rather than silently losing slices.
  .mosaic_warn_dispatch_failures(results_list, "calc_model_ensemble")

  # Fill arrays from results. The observation-level draw of each member is
  # seeded from that member's simulation seed (param_idx * 1000 + stoch_idx, as
  # .mosaic_ensemble_sim_task() seeds the engine), hashed onto its own stream,
  # so it is reproducible whatever order the members are gathered in.
  .as_loc_mat <- function(x) if (is.null(x) || is.matrix(x)) x else matrix(x, nrow = 1L)
  # Captured R_eff inputs (capture_reff = TRUE). A member that failed, or whose
  # capture failed, keeps NA inputs and its error, as a re-simulation would.
  reff_capture <- NULL
  if (.capture_reff) {
    # Kept compact for ensemble_candidate.rds: the decay rates delta_jt are a
    # precomputed channel (a function of the config alone), so they are held
    # once per parameter set and checked against every rerun; the route
    # incidences, which are counts, are stored as integers (below).
    reff_capture <- list(
      schema_version = 2L,
      inc_hum = array(NA_real_, dim = .ens_dim),
      inc_env = array(NA_real_, dim = .ens_dim),
      delta   = array(NA_real_, dim = c(n_locations, n_time_points, n_param_sets)),
      init    = array(NA_real_, dim = c(n_locations, 3L, n_param_sets, n_simulations_per_config)),
      cases_checksum = array(NA_real_, dim = c(3L, n_param_sets, n_simulations_per_config)),
      error   = matrix(NA_character_, n_param_sets, n_simulations_per_config),
      # Per parameter set: the route kernel (or the message of the error that
      # stopped it being built) and the kernel parameters.
      kernels = lapply(param_configs, function(cfg)
        tryCatch(.mosaic_reff_config_kernel(cfg), error = function(e) conditionMessage(e))),
      kernel_params = do.call(rbind, lapply(param_configs, .mosaic_reff_member_kernel_params))
    )
  }
  n_no_expected <- 0L
  n_with_expected <- 0L
  for (result in results_list) {
    if (isTRUE(result$success)) {
      p <- result$param_idx
      s <- result$stoch_idx
      if (is.matrix(result$reported_cases)) {
        cases_engine_array[, , p, s]  <- result$reported_cases
        deaths_engine_array[, , p, s] <- result$reported_deaths
      } else {
        cases_engine_array[1L, , p, s]  <- result$reported_cases
        deaths_engine_array[1L, , p, s] <- result$reported_deaths
      }
      if (.capture_reff) {
        rf <- result$reff
        if (is.null(rf)) {
          reff_capture$error[p, s] <- "the ensemble task returned no R_eff inputs"
        } else if (!is.null(rf$error)) {
          reff_capture$error[p, s] <- rf$error
        } else {
          d_p <- reff_capture$delta[, , p]
          if (all(is.na(d_p))) {
            reff_capture$delta[, , p] <- rf$delta
          } else if (!identical(as.numeric(d_p), as.numeric(rf$delta))) {
            reff_capture$error[p, s] <- "delta_jt differs between the reruns of one parameter set"
          }
          if (is.na(reff_capture$error[p, s])) {
            reff_capture$inc_hum[, , p, s] <- rf$inc_hum
            reff_capture$inc_env[, , p, s] <- rf$inc_env
            reff_capture$init[, , p, s]    <- rf$init
            reff_capture$cases_checksum[, p, s] <- rf$cases_checksum
          }
        }
      }
      if (obs_cases_on) {
        exp_d <- if (obs_deaths_on) .as_loc_mat(result$expected_deaths) else NULL
        if (obs_deaths_on) {
          if (is.null(exp_d)) n_no_expected <- n_no_expected + 1L
          else n_with_expected <- n_with_expected + 1L
        }
        ob <- .mosaic_observation_draw(
          cases           = matrix(as.numeric(cases_engine_array[, , p, s]),  n_locations, n_time_points),
          deaths          = matrix(as.numeric(deaths_engine_array[, , p, s]), n_locations, n_time_points),
          expected_deaths = exp_d,
          blocks          = obs_blocks,
          k_cases         = obs_spec$k_cases,
          phi_deaths      = phi_deaths,
          seed            = .mosaic_derive_seed((p * 1000L) + s, "observation"))
        cases_obs_array[, , p, s] <- ob$cases
        if (obs_deaths_on) deaths_obs_array[, , p, s] <- ob$deaths
      }
    }
  }
  if (.capture_reff) {
    # Integer storage halves the incidence arrays on disk; converting back to
    # double is exact, so the R_eff they give is unchanged.
    for (nm in c("inc_hum", "inc_env")) {
      v <- reff_capture[[nm]]
      f <- v[!is.na(v)]
      if (all(f == round(f)) && all(abs(f) < .Machine$integer.max)) storage.mode(reff_capture[[nm]]) <- "integer"
    }
  }
  if (n_no_expected > 0L)
    warning(sprintf(paste0("calc_model_ensemble: %d member(s) carried no expected reported deaths, ",
                           "so their observation-level deaths are their engine deaths (no ",
                           "quasi-Poisson overdispersion)."), n_no_expected), call. = FALSE)

  # ===========================================================================
  # Count successful simulations
  # ===========================================================================

  n_successful <- sum(!is.na(cases_engine_array[1L, 1L, , ]))
  if (n_successful == 0L) stop("All ensemble simulations failed")

  if (verbose) {
    message(sprintf("Ensemble complete: %d/%d successful (%.0f%%)",
                    n_successful, total_sims, 100 * n_successful / total_sims))
  }

  # ===========================================================================
  # Spatial-structure aggregation (figs 5-6): element-wise MEDIAN across the
  # posterior-ensemble members (DM#5). The engine arrays spatial_hazard (J x T),
  # coupling (J x J), and pi_ij (J x J) are extracted inside each worker before
  # the model is discarded (F1) and carried on every result record. The member
  # set is exactly the set of successful records.
  # pi_ij is deterministic across members (function of N/omega/gamma),
  # so its median equals any member's; persisting it lets the renderer prefer the
  # engine pi_ij over an R recompute (F4).
  # ===========================================================================

  spatial_source <- if (exists("results_list", inherits = FALSE)) results_list else NULL

  spatial_hazard_ensemble <- NULL
  coupling_ensemble       <- NULL
  pi_ij_ensemble          <- NULL

  if (!is.null(spatial_source)) {
    .as_mat <- function(x) {
      if (is.null(x)) return(NULL)
      m <- suppressWarnings(as.matrix(x))
      if (!is.numeric(m) || any(dim(m) == 0L)) return(NULL)
      m
    }
    .elementwise_median <- function(mats) {
      mats <- Filter(Negate(is.null), mats)
      if (length(mats) == 0L) return(NULL)
      d0 <- dim(mats[[1L]])
      mats <- Filter(function(m) identical(dim(m), d0), mats)
      if (length(mats) == 0L) return(NULL)
      stk <- array(unlist(mats, use.names = FALSE),
                   dim = c(d0[1L], d0[2L], length(mats)))
      # Element-wise median over the member dimension; preserve NaN/NA cells
      # that are NaN/NA across all members (DM#4 coupling masking downstream).
      out <- apply(stk, c(1L, 2L), function(v) {
        v <- v[is.finite(v)]
        if (length(v) == 0L) NaN else stats::median(v)
      })
      dim(out) <- d0
      out
    }

    sh_list  <- lapply(spatial_source, function(r) if (isTRUE(r$success)) .as_mat(r$spatial_hazard) else NULL)
    cpl_list <- lapply(spatial_source, function(r) if (isTRUE(r$success)) .as_mat(r$coupling)       else NULL)
    pij_list <- lapply(spatial_source, function(r) if (isTRUE(r$success)) .as_mat(r$pi_ij)          else NULL)

    spatial_hazard_ensemble <- .elementwise_median(sh_list)
    coupling_ensemble       <- .elementwise_median(cpl_list)
    pi_ij_ensemble          <- .elementwise_median(pij_list)

    # Attach config-order labels (F3). Hazard is J x T: rows = locations.
    if (!is.null(spatial_hazard_ensemble) &&
        nrow(spatial_hazard_ensemble) == n_locations) {
      rownames(spatial_hazard_ensemble) <- location_names
      # Column (time) labels from the run's date span when shapes line up.
      if (!is.null(date_start) && !is.null(date_stop)) {
        dseq <- tryCatch(
          seq(as.Date(date_start), as.Date(date_stop), by = "day"),
          error = function(e) NULL)
        if (!is.null(dseq) && length(dseq) == ncol(spatial_hazard_ensemble))
          colnames(spatial_hazard_ensemble) <- as.character(dseq)
      }
    }
    for (nm in c("coupling_ensemble", "pi_ij_ensemble")) {
      m <- get(nm)
      if (!is.null(m) && nrow(m) == n_locations && ncol(m) == n_locations) {
        dimnames(m) <- list(location_names, location_names)
        assign(nm, m)
      }
    }
  }

  # ===========================================================================
  # Trajectory capture reduction (comprehensive internal-state channels). Read
  # back from the per-sim SCRATCH spill (capture-don't-replay), channel-by-channel
  # to bound peak RAM to one dense array (PLAN sec 14.G). When reduce_trajectories
  # is TRUE (standalone use) the reduction runs here over ALL members and is
  # attached as $trajectories. When FALSE (run_MOSAIC), the scratch handle is
  # returned instead so the caller can reduce over the FINAL displayed subset
  # (optimized weights) AFTER optimize_ensemble_subset(), with NO re-simulation
  # (PLAN sec 14.B B-PERSIST, deviation-#1). The medoid passes
  # capture_trajectories = FALSE (PLAN 14.H B-MEDOID).
  # ===========================================================================

  trajectories       <- NULL
  trajectory_scratch <- NULL
  if (.capture) {
    if (isTRUE(reduce_trajectories)) {
      trajectories <- tryCatch(
        .mosaic_build_trajectories(
          scratch_dir       = traj_scratch,
          subset_orig_pidx  = seq_len(n_param_sets),
          subset_weights    = parameter_weights,
          cases_array       = cases_engine_array,
          deaths_array      = deaths_engine_array,
          n_stoch           = n_simulations_per_config,
          n_locations       = n_locations,
          n_time_points     = n_time_points,
          location_names    = location_names,
          date_start        = date_start,
          date_stop         = date_stop,
          n_successful      = n_successful,
          obs_cases         = obs_cases,
          obs_deaths        = obs_deaths,
          trajectory_channels = trajectory_channels,
          n_lines           = trajectory_n_lines,
          verbose           = verbose
        ),
        error = function(e) {
          warning("calc_model_ensemble: trajectory reduction failed: ",
                  conditionMessage(e), call. = FALSE)
          NULL
        })
    } else {
      # Caller-owned scratch: hand back everything needed to reduce later over the
      # optimized subset. member_seeds aligns scratch param_idx -> seed so the
      # caller can map optimized members (by seed) back to their scratch files.
      trajectory_scratch <- list(
        dir                 = traj_scratch,
        trajectory_channels = as.character(trajectory_channels),
        n_param_sets        = n_param_sets,
        n_stoch             = n_simulations_per_config,
        n_lines             = trajectory_n_lines
      )
    }
  }

  # ===========================================================================
  # Weighted statistics aggregation
  # ===========================================================================

  # Central lines from the engine draws; predictive median and interval
  # envelope from the observation-level draws of each channel that received
  # observation noise (see .mosaic_ensemble_summaries()).
  cases_stats  <- .mosaic_ensemble_summaries(cases_engine_array, parameter_weights,
                                             envelope_quantiles, obs_array = cases_obs_array)
  deaths_stats <- .mosaic_ensemble_summaries(deaths_engine_array, parameter_weights,
                                             envelope_quantiles, obs_array = deaths_obs_array)

  # Posterior reported CFR by location and year -- each member's mean daily CFR
  # over the year, from the post-hoc death redraw (member weights shared equally
  # across its stochastic runs, as for the predictions) -- beside the prior's
  # yearly mean CFR on the same footing. It is conditional on each member's
  # modelled cases: a year whose cases a member over-predicts gets a lower CFR, so
  # read it with the cases fit. NULL when deaths were not redrawn.
  cfr_posterior <- NULL
  forecast_shift <- NULL
  if (!is.null(deaths_integration)) {
    n_infeasible <- sum(vapply(results_list, function(r)
      if (isTRUE(r$success) && !is.null(r$cfr_infeasible)) as.numeric(r$cfr_infeasible) else 0, numeric(1)))
    if (n_infeasible > 0)
      warning(sprintf(paste0("%d member-location(s) needed a reported CFR the reporting parameters ",
                             "cannot produce (per-onset fatality >= 1: the path has far too few onsets ",
                             "for the observed deaths); they keep the engine's deaths at the prior mu_jt."),
                      as.integer(n_infeasible)), call. = FALSE)
    yrs <- deaths_integration$years
    cfr_arr <- array(NA_real_, dim = c(n_locations, length(yrs), n_param_sets, n_simulations_per_config))
    for (result in results_list) {
      if (isTRUE(result$success) && !is.null(result$cfr_year)) {
        cfr_arr[, , result$param_idx, result$stoch_idx] <- result$cfr_year
      }
    }
    sim_w <- rep(parameter_weights, times = n_simulations_per_config) / n_simulations_per_config
    rows <- vector("list", n_locations * length(yrs))
    r <- 0L
    for (i in seq_len(n_locations)) for (y in seq_along(yrs)) {
      v <- as.vector(cfr_arr[i, y, , ])
      q <- weighted_quantiles(v, sim_w, c(0.5, 0.025, 0.975))
      r <- r + 1L
      rows[[r]] <- data.frame(location = location_names[i], year = yrs[y],
                              cfr_median = q[1], cfr_lower = q[2], cfr_upper = q[3],
                              prior_cfr = mean(stats::plogis(deaths_integration$base_logit_full[
                                i, deaths_integration$year_full == yrs[y]])),
                              stringsAsFactors = FALSE)
    }
    cfr_posterior <- do.call(rbind, rows)

    # The members' latest-year CFR shift: the weighted mean over members of each
    # path's posterior-mode deviation for the location's anchor (latest observed)
    # year. Each path's own deviation also absorbs its case error that year; the
    # mean keeps the shift the members share.
    anc_arr <- array(NA_real_, dim = c(n_locations, n_param_sets, n_simulations_per_config))
    for (result in results_list) {
      if (isTRUE(result$success) && !is.null(result$anchor_dev))
        anc_arr[, result$param_idx, result$stoch_idx] <- result$anchor_dev
    }
    forecast_shift <- vapply(seq_len(n_locations), function(i) {
      v <- as.vector(anc_arr[i, , ]); ok <- is.finite(v) & sim_w > 0
      if (any(ok)) sum(v[ok] * sim_w[ok]) / sum(sim_w[ok]) else NA_real_
    }, numeric(1))
  }

  # ===========================================================================
  # Per-member seeds, aligned with cases_array's param dimension (member i <->
  # seeds[i]). Bound to the parameter set that PRODUCED each member so downstream
  # consumers (medoid selection, optimize_ensemble_subset) never have to rely on
  # positional alignment with a separately-passed seed vector -- the failure mode
  # that mis-mapped the medoid to a collapsed member. Precedence:
  #   (a) the per-member config seed (local-sampling and direct-config paths build
  #       cases_array member i from param_configs[[i]], whose $seed is authoritative);
  #   (b) last-resort positional fallback to the supplied parameter_seeds.
  # ===========================================================================

  member_seeds <- rep(NA_integer_, n_param_sets)
  if (length(param_configs) == n_param_sets) {
    for (i in seq_len(n_param_sets)) {
      s <- param_configs[[i]]$seed
      if (!is.null(s) && length(s)) member_seeds[i] <- suppressWarnings(as.integer(s)[1])
    }
  }
  if (anyNA(member_seeds) && !is.null(parameter_seeds) &&
      length(parameter_seeds) == n_param_sets) {
    na_i <- is.na(member_seeds)
    member_seeds[na_i] <- suppressWarnings(as.integer(parameter_seeds))[na_i]
  }

  # ===========================================================================
  # Return mosaic_ensemble object
  # ===========================================================================

  out <- structure(
    list(
      cases_mean                = cases_stats$mean,
      cases_median              = cases_stats$median,
      deaths_mean               = deaths_stats$mean,
      deaths_median             = deaths_stats$median,
      ci_bounds                 = list(cases = cases_stats$ci_bounds,
                                       deaths = deaths_stats$ci_bounds),
      obs_cases                 = obs_cases,
      obs_deaths                = obs_deaths,
      # Observation-level draws; the engine arrays themselves (no copy) for a
      # channel that received no observation noise.
      cases_array               = if (obs_cases_on)  cases_obs_array  else cases_engine_array,
      deaths_array              = if (obs_deaths_on) deaths_obs_array else deaths_engine_array,
      parameter_weights         = parameter_weights,
      seeds                     = member_seeds,
      n_param_sets              = n_param_sets,
      n_simulations_per_config  = as.integer(n_simulations_per_config),
      n_successful              = n_successful,
      location_names            = location_names,
      n_locations               = n_locations,
      n_time_points             = n_time_points,
      date_start                = date_start,
      date_stop                 = date_stop,
      envelope_quantiles        = envelope_quantiles,
      spatial_hazard_ensemble   = spatial_hazard_ensemble,
      coupling_ensemble         = coupling_ensemble,
      pi_ij_ensemble            = pi_ij_ensemble,
      trajectories              = trajectories,
      trajectory_scratch        = trajectory_scratch,
      cfr_posterior             = cfr_posterior,
      forecast_shift            = forecast_shift,
      artifact_mask             = list(
        cases_warmup     = as.integer(n_cases_warmup_mask),
        deaths_final     = isTRUE(mask_final_deaths_step),
        score_idx_cases  = score_idx_cases,
        score_idx_deaths = score_idx_deaths
      ),
      predictive_median         = list(cases  = cases_stats$predictive_median,
                                       deaths = deaths_stats$predictive_median),
      cases_engine_array        = cases_engine_array,
      deaths_engine_array       = deaths_engine_array,
      observation_model         = list(
        cases       = obs_cases_on,
        deaths      = obs_deaths_on && n_with_expected > 0L,
        k_cases     = if (obs_cases_on) obs_spec$k_cases else NULL,
        week_offset = if (obs_cases_on) obs_spec$week_offset else NULL,
        phi_deaths  = phi_deaths
      )
    ),
    class = "mosaic_ensemble"
  )
  # Only an ensemble that captured carries the element, so a capture-off object
  # is structurally the 1.4.2 object.
  if (.capture_reff) out$reff_capture <- reff_capture
  out
}

#' Build the compact trajectory summary from the per-sim SCRATCH spill
#'
#' Capture-don't-replay (PLAN sec 14.G design B), STREAM-TO-DISK: the per-sim
#' channels were spilled to \code{scratch_dir} at sim time (keyed by the ORIGINAL
#' candidate \code{(param_idx, stoch_idx)}). This reducer reads them back over the
#' FINAL displayed subset (\code{subset_orig_pidx} -> scratch files,
#' \code{subset_weights} aligned) in two bounded passes: (1) a TRANSPOSE pass that
#' reads each present sim file ONCE and appends each channel's \code{[n_loc x
#' n_time]} matrix to a per-channel serialize connection (and streams the
#' \code{epidemic_frac} accumulators); (2) a per-channel reduce that reads ONE
#' channel back into a single \code{[n_loc x n_time x n_disp x n_stoch]} array,
#' computes the exact weighted median per (loc, t) with \code{weighted_quantiles()}
#' (weight applied ONCE; DM F6), and a UNIFORM-thinned set of actual member
#' trajectories for the spaghetti, then frees it. Peak RAM is ONE dense array
#' regardless of n_param (scales to 40-loc on local + VM). No re-simulation.
#'
#' \code{reported_cases}/\code{reported_deaths} are taken from the supplied
#' \code{cases_array}/\code{deaths_array} (already in display order), which must
#' be the ENGINE-level arrays (\code{cases_engine_array}/\code{deaths_engine_array})
#' -- the member trajectories, not their observation-level draws. Their central
#' line, reduced with \code{central_method} per channel (\code{disease_deaths}
#' follows the deaths method), is then an exact match to the prediction plots'
#' central line, no re-capture (PLAN sec 5.5); other channels use the weighted
#' median. Derived series:
#' \code{I_total} is the sum of the Isym/Iasym medians, \code{mass_balance} a
#' ratio of compartment weighted means, \code{CFR} a ratio of rolling weighted
#' means; \code{epidemic_frac} is the streaming weighted-MEAN of the
#' reconstructed engine epidemic flag over ALL members (DM F5).
#'
#' Returns a \code{mosaic_trajectories} object, or \code{NULL} (with a loud
#' \code{warning()}) when no scratch files exist (PLAN sec 14.H capability
#' check). Never silently partial.
#' @noRd
.mosaic_build_trajectories <- function(scratch_dir, subset_orig_pidx,
                                       subset_weights, cases_array, deaths_array,
                                       n_stoch, n_locations, n_time_points,
                                       location_names, date_start, date_stop,
                                       n_successful, obs_cases, obs_deaths,
                                       trajectory_channels,
                                       central_method = c(cases = "median",
                                                          deaths = "mean"),
                                       n_lines = 150L,
                                       line_stride = 7L, verbose = TRUE) {
  if (is.null(scratch_dir) || !dir.exists(scratch_dir)) return(NULL)
  # Resolve central tendency to a c(cases=, deaths=) pair so the reported_*
  # central line matches the prediction plots under EITHER central_method (the
  # prediction line is predicted_central = mean or median per channel). All other
  # channels have no prediction-plot counterpart -> conventional weighted median.
  central_method <- .mosaic_resolve_central_method(central_method)
  n_disp <- length(subset_orig_pidx)
  if (n_disp == 0L) return(NULL)
  subset_orig_pidx <- as.integer(subset_orig_pidx)
  subset_weights   <- as.numeric(subset_weights)

  sim_file <- function(j, s)
    file.path(scratch_dir, sprintf("sim_%d_%d.rds", subset_orig_pidx[j], s))

  present_files <- matrix(FALSE, n_disp, n_stoch)
  for (s in seq_len(n_stoch)) for (j in seq_len(n_disp))
    present_files[j, s] <- file.exists(sim_file(j, s))

  # Capability check (PLAN 14.H): no scratch at all -> capture produced nothing.
  # Warn loudly and skip rather than emitting a partial artifact.
  if (!any(present_files)) {
    warning("calc_model_ensemble: capture_trajectories = TRUE but no trajectory ",
            "scratch was produced. Skipping the trajectory artifact.",
            call. = FALSE)
    return(NULL)
  }

  pf    <- which(present_files, arr.ind = TRUE)[1L, ]
  probe <- tryCatch(readRDS(sim_file(pf[1L], pf[2L])), error = function(e) NULL)
  present_ch <- if (!is.null(probe))
    intersect(trajectory_channels, names(probe$traj)) else character(0)

  # per-member weights, display-index-fastest (matches array fill [.,.,j,s]).
  sim_weights <- rep(subset_weights, times = n_stoch) / n_stoch

  # Orientation-robust coercion of a channel to [n_loc x n_time]; trim a trailing
  # tick+1 column (flow/FOI channels) or pad short -- mirrors enrich to_vec, so a
  # one-tick offset never silently empties a panel (DM Finding 2).
  .rec_mat <- function(val) {
    if (is.null(val)) return(NULL)
    m <- suppressWarnings(as.numeric(unlist(val, use.names = FALSE)))
    L <- length(m); target <- n_locations * n_time_points
    if (L == target) return(matrix(m, nrow = n_locations, ncol = n_time_points))
    if (L %% n_locations == 0L) {
      t_eff <- L %/% n_locations
      mm <- matrix(m, nrow = n_locations, ncol = t_eff)
      if (t_eff >= n_time_points) return(mm[, seq_len(n_time_points), drop = FALSE])
      out <- matrix(NA_real_, n_locations, n_time_points)
      out[, seq_len(t_eff)] <- mm
      return(out)
    }
    NULL
  }

  # UNIFORM thinning over present (j,s) (never prob = w; DM F6); LOCAL seed so the
  # reproducible draw never mutates the caller's global RNG (RNG-purity).
  ps_ok <- which(present_files, arr.ind = TRUE)   # col1 = j, col2 = s
  if (nrow(ps_ok) > n_lines) {
    keep <- .mosaic_with_local_seed(
      20260625L, sort(sample(seq_len(nrow(ps_ok)), n_lines, replace = FALSE)))
    ps_thin <- ps_ok[keep, , drop = FALSE]
  } else ps_thin <- ps_ok
  n_thin     <- nrow(ps_thin)
  # Time-stride grid: every `line_stride`-th day starting at day 1. Using
  # seq.int (NOT `seq_len(n) %% line_stride == 1L`) so stride = 1 yields the FULL
  # daily-consecutive grid (the modulo form yielded an EMPTY set at stride 1 and
  # was never daily-consecutive at stride > 1 -- it broke any daily renewal
  # convolution downstream, e.g. the calc_Reff posterior CI). Phase-2 fix.
  t_idx      <- seq.int(1L, n_time_points, by = max(1L, as.integer(line_stride)))
  member_ids <- (ps_thin[, 2L] - 1L) * n_disp + ps_thin[, 1L]
  member_w   <- subset_weights[ps_thin[, 1L]] / n_stoch

  # ---- TRANSPOSE pass: read each present sim file ONCE, append each channel's
  # matrix to a per-channel serialize connection (display-fastest then stoch),
  # and stream the epidemic_frac accumulators. RAM = one sim file at a time. -----
  chan_dir <- file.path(scratch_dir, "_bychan")
  dir.create(chan_dir, showWarnings = FALSE)
  cons <- lapply(present_ch, function(ch)
    file(file.path(chan_dir, paste0("c_", ch)), "wb"))
  names(cons) <- present_ch
  # Close every write connection on ANY exit from here on (error or normal) so a
  # failure mid-transpose cannot leak the N open connections (R's 128-connection
  # limit). The explicit close below makes this a harmless idempotent re-close.
  on.exit(for (cc in cons) try(close(cc), silent = TRUE), add = TRUE)

  ef_comp <- c("S", "E", "Isym", "Iasym", "R", "V1", "V2")
  ef_ok   <- all(ef_comp %in% present_ch)
  wflag   <- matrix(0, n_locations, n_time_points)
  wsum    <- matrix(0, n_locations, n_time_points)
  any_ef  <- FALSE
  na_mat  <- matrix(NA_real_, n_locations, n_time_points)

  for (s in seq_len(n_stoch)) for (j in seq_len(n_disp)) {
    rec  <- if (present_files[j, s])
      tryCatch(readRDS(sim_file(j, s)), error = function(e) NULL) else NULL
    traj <- if (!is.null(rec)) rec$traj else NULL
    for (ch in present_ch) {
      m <- if (!is.null(traj)) .rec_mat(traj[[ch]]) else NULL
      if (is.null(m)) m <- na_mat
      serialize(m, cons[[ch]])
    }
    if (ef_ok && !is.null(traj)) {
      epi   <- rec$traj_epi
      delta <- suppressWarnings(as.numeric(unlist(epi$delta_reporting_cases)))
      thr   <- suppressWarnings(as.numeric(unlist(epi$epidemic_threshold)))
      Isym  <- .rec_mat(traj[["Isym"]])
      # The engine's rng-mode classifier divides by the Census N at the probe
      # row; fall back to the compartment sum when N was not captured.
      Neff  <- if ("N" %in% present_ch) .rec_mat(traj[["N"]]) else NULL
      if (is.null(Neff))
        Neff <- tryCatch(Reduce(`+`, lapply(ef_comp, function(c) .rec_mat(traj[[c]]))),
                         error = function(e) NULL)
      if (length(delta) && length(thr) && !is.null(Isym) && !is.null(Neff) &&
          !all(is.na(delta)) && !all(is.na(thr))) {
        delta <- rep(delta, length.out = n_locations)
        thr   <- rep(thr,   length.out = n_locations)
        w_m   <- subset_weights[j] / n_stoch
        for (i in seq_len(n_locations)) {
          d <- as.integer(round(delta[i]))
          lagged <- lagged_n <- rep(NA_real_, n_time_points)
          if (!is.na(d) && d >= 0L && d < n_time_points) {
            src <- seq_len(n_time_points - d)
            lagged[src + d]   <- Isym[i, src]
            lagged_n[src + d] <- Neff[i, src]
          }
          # Same rule as the engine (sim_components.R): epidemic when the
          # probe-row Isym/N is at or above the threshold, with Isym and N both
          # read at the lagged probe row.
          flag  <- as.numeric(lagged >= thr[i] * lagged_n)
          valid <- is.finite(flag)
          wflag[i, valid] <- wflag[i, valid] + w_m * flag[valid]
          wsum[i, valid]  <- wsum[i, valid] + w_m
        }
        any_ef <- TRUE
      }
    }
  }
  for (cc in cons) close(cc)

  # ---- per-channel reduce (one dense array at a time) ------------------------
  summary_list <- list()
  thin_store   <- list()

  # `method` selects the central line: "median" (weighted median) or "mean"
  # (weighted mean), matching the prediction path's predicted_central. The list
  # field is named `median` for schema stability -- it holds the central series.
  reduce_arr <- function(arr, method = "median") {
    cen      <- matrix(NA_real_, n_locations, n_time_points)
    use_mean <- identical(method, "mean")
    for (i in seq_len(n_locations)) for (t in seq_len(n_time_points)) {
      v <- as.vector(arr[i, t, , ])
      if (use_mean) {
        ok <- is.finite(v) & is.finite(sim_weights)
        cen[i, t] <- if (any(ok)) stats::weighted.mean(v[ok], sim_weights[ok]) else NA_real_
      } else {
        cen[i, t] <- weighted_quantiles(v, sim_weights, 0.5)
      }
    }
    ts <- array(NA_real_, dim = c(n_locations, length(t_idx), n_thin))
    for (m in seq_len(n_thin))
      ts[, , m] <- arr[, t_idx, ps_thin[m, 1L], ps_thin[m, 2L]]
    list(median = cen, thin = ts)
  }

  # reported_* from the engine prediction arrays (exact match to the prediction
  # plots' central line; no re-capture, no re-sim). cases_array/deaths_array are
  # the ENGINE arrays, in display order. The
  # central line follows central_method PER CHANNEL so it is BIT-IDENTICAL to the
  # prediction plots' predicted_central under both "median" and "mean" modes.
  rc <- reduce_arr(cases_array,  central_method[["cases"]])
  summary_list[["reported_cases"]]  <- list(median = rc$median)
  thin_store[["reported_cases"]]    <- rc$thin
  rd <- reduce_arr(deaths_array, central_method[["deaths"]])
  summary_list[["reported_deaths"]] <- list(median = rd$median)
  thin_store[["reported_deaths"]]   <- rd$thin

  # The mass-balance check needs the compartments' weighted MEANS: each member
  # balances exactly, and a mean of balanced members balances too, while a sum of
  # per-compartment medians does not (it drifted by up to 1.6%).
  mb_comp <- c("S", "E", "Isym", "Iasym", "R", "V1", "V2")
  mean_store <- list()
  for (ch in present_ch) {
    con <- file(file.path(chan_dir, paste0("c_", ch)), "rb")
    arr <- array(NA_real_, dim = c(n_locations, n_time_points, n_disp, n_stoch))
    for (s in seq_len(n_stoch)) for (j in seq_len(n_disp)) {
      m <- tryCatch(unserialize(con), error = function(e) NULL)
      if (!is.null(m) && is.matrix(m)) arr[, , j, s] <- m
    }
    close(con)
    # True deaths share the reported deaths' central method, so the two deaths
    # panels are comparable; the other channels use the weighted median.
    r <- reduce_arr(arr, if (ch == "disease_deaths") central_method[["deaths"]] else "median")
    summary_list[[ch]] <- list(median = r$median)
    thin_store[[ch]]   <- r$thin
    if (ch %in% c(mb_comp, "N")) mean_store[[ch]] <- reduce_arr(arr, "mean")$median
    rm(arr)
  }
  unlink(chan_dir, recursive = TRUE, force = TRUE)

  .med <- function(ch) if (!is.null(summary_list[[ch]])) summary_list[[ch]]$median else NULL

  # I_total = Isym + Iasym (missing Iasym -> 0; DM F7)
  if (!is.null(.med("Isym"))) {
    ia_med <- .med("Iasym"); if (is.null(ia_med)) ia_med <- 0
    summary_list[["I_total"]] <- list(median = .med("Isym") + ia_med)
    ia_thn <- thin_store[["Iasym"]]; if (is.null(ia_thn)) ia_thn <- 0
    thin_store[["I_total"]] <- thin_store[["Isym"]] + ia_thn
  }

  # mass_balance = (S+E+Isym+Iasym+R+V1+V2)/N -- POINT series, ratio of the
  # compartments' weighted means (exactly 1 when every member balances).
  if (all(vapply(c(mb_comp, "N"), function(c) !is.null(mean_store[[c]]), logical(1)))) {
    num <- Reduce(`+`, mean_store[mb_comp])
    den <- mean_store[["N"]]; den[den == 0] <- NA_real_
    summary_list[["mass_balance"]] <- list(median = num / den)
  }

  # CFR(t) = rolling(reported_deaths,W)/rolling(reported_cases,W) of the weighted
  # MEAN series; W = min(28, n_time) so short series don't error. A ratio of
  # median series is 0 wherever the median daily death count is 0, which is most
  # days in a sparse-deaths country, so it cannot show the reported CFR.
  if (!is.null(.med("reported_cases")) && !is.null(.med("reported_deaths"))) {
    roll_w <- min(28L, n_time_points)
    roll28 <- function(M) {
      out <- matrix(NA_real_, n_locations, n_time_points)
      for (i in seq_len(n_locations))
        out[i, ] <- as.numeric(stats::filter(M[i, ], rep(1, roll_w), sides = 1))
      out
    }
    rc28 <- roll28(reduce_arr(cases_array,  "mean")$median)
    rd28 <- roll28(reduce_arr(deaths_array, "mean")$median)
    cfr <- rd28 / rc28
    cfr[!is.finite(cfr) | rc28 <= 5] <- NA_real_
    summary_list[["CFR"]] <- list(median = cfr)
  }

  # epidemic_frac: weighted MEAN of the streamed engine flag over ALL members.
  if (any_ef) {
    ef <- wflag / wsum; ef[!is.finite(ef)] <- NA_real_
    summary_list[["epidemic_frac"]] <- list(median = ef)
  }

  # ---- assemble long-form display lines from the thinned strided slices -------
  n_t <- length(t_idx)
  lines_parts <- list()
  for (ch in names(thin_store)) {
    ts <- thin_store[[ch]]; if (is.null(ts)) next
    for (i in seq_len(n_locations)) {
      lines_parts[[length(lines_parts) + 1L]] <- data.frame(
        member_id = rep(member_ids, each = n_t),
        weight    = rep(member_w, each = n_t),
        location  = location_names[i],
        channel   = ch,
        t         = rep(t_idx, times = n_thin),
        value     = as.vector(ts[i, , ]),
        stringsAsFactors = FALSE)
    }
  }
  lines <- if (length(lines_parts)) do.call(rbind, lines_parts) else
    data.frame(member_id = integer(0), weight = numeric(0), location = character(0),
               channel = character(0), t = integer(0), value = numeric(0))
  lines <- lines[is.finite(lines$value), , drop = FALSE]

  # NA transparency (DM F3): captured channels are reduced only over members whose
  # scratch spilled; reported_* use ALL members (from the prediction arrays). If a
  # sim filled cases_array but failed to spill, its channel cells are NA, so a
  # compartment-panel central can rest on fewer members than the reported_* panel
  # beside it -- surface that count rather than let it read as a model inconsistency.
  if (verbose)
    message(sprintf(paste0("  trajectories: %d channels, %d display lines/location ",
                           "reduced; captured-channel members present %d/%d (reported_* ",
                           "use all %d)."),
                    length(summary_list), n_thin, sum(present_files),
                    n_disp * n_stoch, n_disp * n_stoch))

  structure(list(
    schema                   = "mosaic_trajectories",
    channels                 = names(summary_list),
    location_names           = location_names,
    n_locations              = n_locations,
    n_time_points            = n_time_points,
    date_start               = date_start,
    date_stop                = date_stop,
    n_param_sets             = n_disp,
    n_simulations_per_config = as.integer(n_stoch),
    n_successful             = n_successful,
    summary                  = summary_list,
    lines                    = lines,
    obs_cases                = obs_cases,
    obs_deaths               = obs_deaths
  ), class = "mosaic_trajectories")
}


#' Build one ensemble member's config from its seed
#'
#' The recipe of every seeds-mode ensemble member:
#' \code{sample_parameters()} at the member's seed, then
#' \code{.mosaic_clamp_transmission_params()}. \code{calc_model_ensemble()}
#' builds the configs with it on the master, and its PSOCK workers rebuild each
#' task's config with it from \code{src} rather than receiving every config.
#'
#' @param src List with \code{config}, \code{priors}, \code{PATHS},
#'   \code{sampling_args} and \code{seeds}.
#' @param p Index of the member (into \code{src$seeds}).
#' @return The member's config.
#' @keywords internal
#' @noRd
.mosaic_ensemble_member_config <- function(src, p) {
  .mosaic_clamp_transmission_params(
    sample_parameters(PATHS = src$PATHS, priors = src$priors, config = src$config,
                      seed = src$seeds[p], sample_args = src$sampling_args,
                      verbose = FALSE))
}
