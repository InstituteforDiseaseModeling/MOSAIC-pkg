#' Removed MOSAIC functions and arguments
#'
#' Names that MOSAIC used to export or accept and no longer does. Each raises
#' an error saying what it was and what to use instead.
#'
#' Nothing is silently absorbed. The alternative -- accepting an argument or a
#' name and quietly doing something else -- is precisely the failure mode of
#' CLAUDE.md lesson #13, where a back-compat shim silently reverted user
#' settings to defaults for fifteen versions with no warning. A loud error is
#' cheaper than a deprecation cycle and far safer than silence.
#'
#' \strong{Arguments.} \code{run_MOSAIC()} and \code{run_simulation()} stop
#' with an explanation when given \code{dask_spec} (simulations run on the
#' local R parallel cluster), \code{py_module}, \code{visualize}, \code{pdf}
#' or \code{outdir} (the engine is pure R and writes no files of its own), and
#' with an "unknown argument" error for any other name passed through
#' \code{...}.
#'
#' \strong{Functions.} \code{lock_python_env()} stops and points to
#' \code{\link{attach_mosaic_env}} and \code{\link{check_dependencies}}.
#'
#' @name removed_api
#' @keywords internal
NULL

# Removed run_* arguments -> the message explaining each.
.MOSAIC_REMOVED_ARGS <- c(
     dask_spec = paste0(
          "The Dask/Coiled backend has been removed; simulations now run on ",
          "the local R parallel cluster, which the pure-R engine makes fast ",
          "enough that distributed compute is no longer needed. Drop the ",
          "`dask_spec` argument and set `control$parallel$n_cores` instead."),
     py_module = paste0(
          "The transmission engine is now pure R, so there is no Python module ",
          "to pass. Drop the `py_module` argument."),
     visualize = paste0(
          "Engine-side plotting (the Python Analyzer / matplotlib path) was not ",
          "ported. Drop `visualize` and use the plot_* functions on the returned ",
          "results instead."),
     pdf = paste0(
          "Engine-side plotting was not ported. Drop `pdf` and use the plot_* ",
          "functions on the returned results instead."),
     outdir = paste0(
          "The engine no longer writes files of its own, so `outdir` has no ",
          "meaning. Drop it.")
)

#' Reject removed arguments captured by \code{...}
#'
#' @param dots The result of \code{list(...)} in the calling function.
#' @param fn Name of the calling function, for the error message.
#' @return Invisibly \code{TRUE}; errors if any removed or unknown argument was
#'   supplied.
#' @keywords internal
.mosaic_reject_removed_args <- function(dots, fn) {

     if (length(dots) == 0L) return(invisible(TRUE))

     nms <- names(dots)
     if (is.null(nms)) nms <- rep("", length(dots))

     removed <- intersect(nms, names(.MOSAIC_REMOVED_ARGS))
     if (length(removed)) {
          stop(sprintf("%s(): `%s` has been removed.\n%s", fn, removed[1],
                       .MOSAIC_REMOVED_ARGS[[removed[1]]]), call. = FALSE)
     }

     # Anything else in `...` is a typo or a stale argument. Erroring here is
     # the "unknown key validator" whose absence let renamed control parameters
     # be silently dropped for fifteen versions (CLAUDE.md lesson #13).
     unknown <- nms[nzchar(nms)]
     if (length(unknown)) {
          stop(sprintf("%s(): unknown argument(s) %s.", fn,
                       paste0("`", unknown, "`", collapse = ", ")), call. = FALSE)
     }
     stop(sprintf("%s(): unnamed arguments passed through `...` are not accepted.", fn),
          call. = FALSE)
}

#' Removed: \code{lock_python_env()}
#'
#' @rdname removed_api
#' @param ... Ignored; present only so the stub accepts any old call shape.
#' @export
lock_python_env <- function(...) {
     stop(paste0(
          "lock_python_env() has been removed (v0.78.0) and is not needed.\n",
          "It pinned every parallel worker to one Python interpreter. Nothing ",
          "on the simulation or calibration path uses Python -- the engine is ",
          "pure R and psi enters it as a precomputed psi_jt matrix -- so there ",
          "are no workers to pin, and importing TensorFlow in each one would ",
          "cost ~26 s per worker for nothing.\n",
          "If you want Python up front in a session that will refit psi, call ",
          "MOSAIC::attach_mosaic_env(). To verify the environment, call ",
          "MOSAIC::check_dependencies()."), call. = FALSE)
}
