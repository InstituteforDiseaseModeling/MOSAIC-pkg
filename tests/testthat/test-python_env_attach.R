# attach_mosaic_env(), use_mosaic_env() and install_dependencies() point
# RETICULATE_PYTHON at the interpreter they then ask reticulate for. Python is
# never initialised: the environment paths and reticulate are mocked.

skip_if_not_installed("reticulate")
skip_if_not_installed("yaml")

# A fake r-mosaic environment laid out like the real one: bin/python is a
# symlink to bin/python3.12, so the normalised path differs from it.
local_symlinked_env <- function(env = parent.frame()) {
     root <- file.path(normalizePath(withr::local_tempdir(.local_envir = env), winslash = "/"), "r-mosaic")
     dir.create(file.path(root, "bin"), recursive = TRUE)
     writeLines(c("#!/bin/sh", "exit 0"), file.path(root, "bin", "python3.12"))
     Sys.chmod(file.path(root, "bin", "python3.12"), "0755")
     file.symlink("python3.12", file.path(root, "bin", "python"))
     exec <- file.path(root, "bin", "python")
     list(env = root, exec = exec, norm = normalizePath(exec, winslash = "/", mustWork = FALSE))
}

# reticulate as it is on a session that has not started Python: use_condaenv()
# asks for the environment's bin/python (reticulate's conda_python()), and warns
# when RETICULATE_PYTHON names another file.
local_mock_reticulate <- function(seen, env = parent.frame()) {
     local_mocked_bindings(
          py_available = function(initialize = FALSE) FALSE,
          use_condaenv = function(condaenv = NULL, conda = "auto", required = NULL) {
               seen$requested <- file.path(condaenv, "bin", "python")
               seen$reticulate_python <- Sys.getenv("RETICULATE_PYTHON")
               if (!identical(seen$reticulate_python, seen$requested))
                    warning("The request to `use_python(\"", seen$requested, "\")` will be ignored because the ",
                            "environment variable RETICULATE_PYTHON is set to \"", seen$reticulate_python, "\"")
               invisible(NULL)
          },
          py_config = function() list(python = seen$requested, version = "3.12"),
          conda_install = function(...) invisible(TRUE),
          conda_create = function(...) stop("unexpected: the environment exists"),
          install_miniconda = function(...) stop("unexpected: no install in a test"),
          .package = "reticulate", .env = env)
}

test_that("attach_mosaic_env() and use_mosaic_env() set RETICULATE_PYTHON to the interpreter they request", {
     skip_on_os("windows")
     paths <- local_symlinked_env()
     expect_false(identical(paths$exec, paths$norm))
     withr::local_envvar(RETICULATE_PYTHON = NA)
     local_mocked_bindings(get_python_paths = function() paths)
     seen <- new.env()
     local_mock_reticulate(seen)
     expect_no_warning(expect_true(attach_mosaic_env(silent = TRUE)))
     expect_identical(seen$reticulate_python, paths$exec)
     expect_identical(Sys.getenv("RETICULATE_PYTHON"), paths$exec)
     seen$reticulate_python <- NULL
     expect_no_warning(suppressMessages(cli::cli_fmt(use_mosaic_env())))
     expect_identical(seen$reticulate_python, paths$exec)
})

test_that("install_dependencies() activates the environment without a reticulate warning", {
     skip_on_os("windows")
     paths <- local_symlinked_env()
     withr::local_envvar(RETICULATE_PYTHON = NA)
     # a conda binary for the availability check, wherever conda is on this machine
     conda_root <- withr::local_tempdir()
     dir.create(file.path(conda_root, "bin"))
     file.create(file.path(conda_root, "bin", "conda"))
     local_mocked_bindings(get_python_paths = function() paths)
     seen <- new.env()
     local_mock_reticulate(seen)
     local_mocked_bindings(miniconda_path = function() conda_root, .package = "reticulate")
     expect_no_warning(utils::capture.output(cli::cli_fmt(install_dependencies())))
     expect_identical(seen$reticulate_python, paths$exec)
})
