# Package code must reach its own datasets (data/*.rda, lazy-loaded) whether or
# not MOSAIC is attached. Lazy data lives in the package environment that
# library() attaches, not in the namespace, so get("<dataset>", envir =
# asNamespace("MOSAIC")) or a bare <dataset> symbol resolves only once
# package:MOSAIC is on the search path. MOSAIC::run_MOSAIC() without
# library(MOSAIC) stopped with "object 'estimated_parameters' not found"
# (.mosaic_check_location_names() -> .mosaic_location_param_bases()).
# MOSAIC::<dataset> works either way.

.pkg_source_root <- function() {
  root <- normalizePath(test_path("..", ".."), mustWork = FALSE)
  if (file.exists(file.path(root, "DESCRIPTION")) && dir.exists(file.path(root, "R")) &&
      dir.exists(file.path(root, "data"))) root else NULL
}

test_that("no package code looks a dataset up by name or by a bare symbol", {
  root <- .pkg_source_root()
  skip_if(is.null(root), "not running from a source tree")
  datasets <- sub("\\.rda$", "", list.files(file.path(root, "data"), pattern = "\\.rda$"))
  expect_true(all(c("estimated_parameters", "iso_codes_mosaic", "config_default") %in% datasets))

  # get("<dataset>"), get0(), exists() or mget() of a dataset name
  lookups <- character(0)
  for (f in list.files(file.path(root, "R"), pattern = "\\.[Rr]$", full.names = TRUE)) {
    pd <- utils::getParseData(parse(f, keep.source = TRUE))
    calls <- pd[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% c("get", "get0", "exists", "mget"), ]
    for (i in seq_len(nrow(calls))) {
      # the call's first argument: the first STR_CONST after the call on its line
      str <- pd[pd$token == "STR_CONST" & pd$line1 == calls$line1[i] & pd$col1 > calls$col1[i], ]
      if (!nrow(str)) next
      nm <- gsub("^[\"']|[\"']$", "", str$text[which.min(str$col1)])
      if (nm %in% datasets)
        lookups <- c(lookups, sprintf("%s:%d %s(\"%s\")", basename(f), calls$line1[i], calls$text[i], nm))
    }
  }
  expect_identical(lookups, character(0))

  # a bare dataset symbol in a function body (codetools free variables); a
  # function that loads the dataset with data(<name>, package = "MOSAIC") first
  # holds its own copy
  skip_if_not_installed("codetools")
  ns <- asNamespace("MOSAIC")
  bare <- character(0)
  for (nm in ls(ns, all.names = TRUE)) {
    fn <- get(nm, envir = ns)
    if (!is.function(fn)) next
    free <- intersect(codetools::findGlobals(fn, merge = FALSE)$variables, datasets)
    if (!length(free)) next
    body_txt <- paste(deparse(fn), collapse = "\n")
    loaded <- vapply(free, function(d) grepl(sprintf("data\\(\"?%s\"?, package = \"MOSAIC\"", d), body_txt),
                     logical(1))
    if (any(!loaded)) bare <- c(bare, sprintf("%s: %s", nm, paste(free[!loaded], collapse = ", ")))
  }
  expect_identical(bare, character(0))
})

test_that("the installed build reaches its datasets with MOSAIC loaded but not attached", {
  skip_on_cran()
  skip_if_installed_build_stale()
  inst_lib <- dirname(find.package("MOSAIC", lib.loc = .libPaths(), quiet = TRUE)[1])
  script <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    sprintf(".libPaths(c(%s, .libPaths()))", deparse(inst_lib)),
    "bases <- MOSAIC:::.mosaic_location_param_bases()",
    "cat('BASES=', 'beta_j0_tot' %in% bases, '\\n', sep = '')",
    "cat('CHECK=', identical(MOSAIC:::.mosaic_check_location_names(c('MOZ', 'MWI')), c('MOZ', 'MWI')), '\\n', sep = '')",
    "cols <- MOSAIC:::.mosaic_weight_health_param_cols(c('beta_j0_tot_MOZ', 'N_j_initial_MOZ', 'sim'))",
    "cat('COLS=', identical(cols, 'beta_j0_tot_MOZ'), '\\n', sep = '')",
    "cat('ATTACHED=', 'package:MOSAIC' %in% search(), '\\n', sep = '')"
  ), script)
  res <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", script),
                                  stdout = TRUE, stderr = TRUE))
  info <- paste(res, collapse = "\n")
  expect_true("ATTACHED=FALSE" %in% res, info = info)
  expect_true("BASES=TRUE" %in% res, info = info)
  expect_true("CHECK=TRUE" %in% res, info = info)
  expect_true("COLS=TRUE" %in% res, info = info)
})
