# =============================================================================
# test-review-runmosaic-git-provenance.R
#
# environment.json recorded only the working directory's repo (git$sha/branch),
# never the MOSAIC code that ran. git$sha/branch keep their meaning (the cwd
# repo, read downstream as the country-repo commit); the MOSAIC code sha is
# added as git$mosaic_sha/mosaic_branch/mosaic_source.
#
# Every git field is always present, and a value that cannot be read is NA,
# written to environment.json as JSON null (2026-12 shelf review: the cwd sha
# was written as the string "NA", read downstream as a captured commit, and
# the MOSAIC sha and branch as "unknown").
# =============================================================================

.make_repo <- function(dir, branch) {
  system2("git", c("-C", shQuote(dir), "init", "-q", "-b", branch), stdout = FALSE, stderr = FALSE)
  writeLines("x", file.path(dir, "f.txt"))
  system2("git", c("-C", shQuote(dir), "add", "f.txt"), stdout = FALSE, stderr = FALSE)
  system2("git", c("-C", shQuote(dir), "-c", "user.email=t@t", "-c", "user.name=t",
                   "commit", "-q", "-m", "init"), stdout = FALSE, stderr = FALSE)
  system2("git", c("-C", shQuote(dir), "rev-parse", "--short", "HEAD"), stdout = TRUE)
}

test_that("git$sha stays the cwd repo; the MOSAIC checkout sha is mosaic_sha", {
  skip_if(!nzchar(Sys.which("git")), "git not available")
  pkg <- withr::local_tempdir(); cwd <- withr::local_tempdir()
  writeLines(c("Package: MOSAIC", "Version: 0.0.1"), file.path(pkg, "DESCRIPTION"))
  dir.create(file.path(pkg, "inst"))
  pkg_sha <- .make_repo(pkg, "pkgbranch"); cwd_sha <- .make_repo(cwd, "country")
  # Under load_all, system.file(package = "MOSAIC") is <src>/inst.
  g <- MOSAIC:::.mosaic_git_provenance(pkg_dir = file.path(pkg, "inst"), cwd = cwd,
                                       desc = list())
  expect_identical(g$sha, cwd_sha)
  expect_identical(g$branch, "country")
  expect_identical(g$mosaic_source, "checkout")
  expect_identical(g$mosaic_sha, pkg_sha)
  expect_identical(g$mosaic_branch, "pkgbranch")
})

test_that("an installed package without a checkout records no MOSAIC sha", {
  skip_if(!nzchar(Sys.which("git")), "git not available")
  pkg <- withr::local_tempdir(); cwd <- withr::local_tempdir()
  cwd_sha <- .make_repo(cwd, "country")
  # An installed library inside some other repo (e.g. an renv project) is not
  # a MOSAIC checkout either.
  lib <- file.path(cwd, "renv", "library", "MOSAIC"); dir.create(lib, recursive = TRUE)
  g <- MOSAIC:::.mosaic_git_provenance(pkg_dir = pkg, cwd = cwd, desc = list())
  g2 <- MOSAIC:::.mosaic_git_provenance(pkg_dir = lib, cwd = cwd, desc = list())
  expect_identical(g2$mosaic_source, "unknown")
  expect_identical(g$mosaic_source, "unknown")
  expect_identical(g$mosaic_sha, NA_character_)
  expect_identical(g$mosaic_branch, NA_character_)
  expect_identical(g$sha, cwd_sha)
  # Written as run_MOSAIC() writes environment.json: null, not "NA" or "unknown".
  f <- file.path(withr::local_tempdir(), "environment.json")
  MOSAIC:::.mosaic_write_json(list(git = g), f, list(), na = "null")
  txt <- readLines(f)
  expect_false(any(grepl('"NA"|"unknown"', txt[!grepl("mosaic_source", txt)])))
  expect_true(any(grepl('"mosaic_sha": null', txt, fixed = TRUE)))
  expect_null(jsonlite::read_json(f)$git$mosaic_sha)
})

test_that("without git on the PATH every git value is NA", {
  skip_if(!nzchar(Sys.which("git")), "git not available")
  cwd <- withr::local_tempdir()
  .make_repo(cwd, "country")
  testthat::local_mocked_bindings(Sys.which = function(names) stats::setNames("", names),
                                  .package = "base")
  g <- MOSAIC:::.mosaic_git_provenance(pkg_dir = "", cwd = cwd, desc = list())
  # git was never called: the early return, with the same fields as any other
  expect_identical(g, list(sha = NA_character_, branch = NA_character_, path = NA_character_,
                           mosaic_sha = NA_character_, mosaic_branch = NA_character_,
                           mosaic_source = "unknown"))
})

test_that("a non-git cwd records git$sha as NA, read back as NULL", {
  skip_if(!nzchar(Sys.which("git")), "git not available")
  g <- MOSAIC:::.mosaic_git_provenance(pkg_dir = "", cwd = withr::local_tempdir(),
                                       desc = list())
  expect_identical(g$sha, NA_character_)
  expect_identical(g$mosaic_source, "unknown")
  # MOSAIC-results scripts/promote_model.R tests !is.null(env$git$sha).
  f <- file.path(withr::local_tempdir(), "environment.json")
  MOSAIC:::.mosaic_write_json(list(git = g), f, list(), na = "null")
  expect_null(jsonlite::fromJSON(f)$git$sha)
})

test_that("a remotes/pak install uses RemoteSha for mosaic_sha", {
  g <- MOSAIC:::.mosaic_git_provenance(
    pkg_dir = "", cwd = withr::local_tempdir(),
    desc = list(RemoteSha = "0123456789abcdef", RemoteRef = "main"))
  expect_identical(g$mosaic_source, "remote")
  expect_identical(g$mosaic_sha, "012345678")
  expect_identical(g$mosaic_branch, "main")
  # A remote install that recorded no ref: the branch is NA (JSON null).
  g <- MOSAIC:::.mosaic_git_provenance(
    pkg_dir = "", cwd = withr::local_tempdir(), desc = list(RemoteSha = "0123456789abcdef"))
  expect_identical(g$mosaic_branch, NA_character_)
})

test_that("run_MOSAIC() writes environment.json with missing values as JSON null", {
  # environment.json wrote NA as the string "NA" while control.json wrote null
  # (2026-12 shelf review).
  skip_on_cran()
  skip_if_not_installed("arrow")
  local_test_root()
  d <- withr::local_tempdir()
  no_git <- list(sha = NA_character_, branch = NA_character_, path = NA_character_,
                 mosaic_sha = NA_character_, mosaic_branch = NA_character_, mosaic_source = "unknown")
  testthat::with_mocked_bindings(
    .stub_run_mosaic(d, mode = "fixed", n_sims = 20L),
    .mosaic_git_provenance = function(...) no_git, .package = "MOSAIC")
  f <- file.path(d, "1_inputs", "environment.json")
  txt <- readLines(f)
  expect_false(any(grepl('"NA"', txt, fixed = TRUE)))
  expect_true(any(grepl('"sha": null', txt, fixed = TRUE)))
  env <- jsonlite::fromJSON(f)
  expect_null(env$git$sha)
  expect_null(env$git$mosaic_sha)
  expect_identical(env$git$mosaic_source, "unknown")
  expect_identical(env$R$MOSAIC, as.character(utils::packageVersion("MOSAIC")))
})
