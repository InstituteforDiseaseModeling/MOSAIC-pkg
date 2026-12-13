#' Read a Tier B replay fixture
#'
#' Fixtures are frozen recordings of the Python laser-cholera oracle: every
#' PRNG call it made, in order, plus the 28 result channels it produced. They
#' were recorded once, during the engine port, by development scripts that were
#' not kept, and are committed so the replay tests run in pure R with no Python
#' installed. See \code{tests/testthat/fixtures/ORACLE.md} for the oracle
#' build, the fixture format and what regenerating them would take.
#'
#' @name sim_fixture
#' @keywords internal
NULL

# Oracle draw sites are `file:line` in the Python source, which is precise and
# stable but meaningless on the R side. This maps each of the 22 active draw
# sites of laser-cholera v0.16.1 (commit 06938c1, the build the replay fixtures
# were recorded from) to the engine's own site label. The fixtures already
# carry the labels; the map is the record of which engine draw sites they
# cover, and the tests check it against the engine's registry
# (.SIM_DRAW_SITES minus .SIM_RNG_ONLY_SITES).
#
# The line numbers belong to that build. A fixture recorded from another
# version needs the map re-derived from its source first (ORACLE.md gives the
# command), and the conversion must stop on a site the map does not name rather
# than pair it with a neighbouring label.
.SIM_ORACLE_SITE_MAP <- c(
     "susceptible.py:135"  = "susceptible/non_disease_deaths",
     "susceptible.py:143"  = "susceptible/births",
     "exposed.py:94"       = "exposed/non_disease_deaths",
     "recovered.py:103"    = "recovered/non_disease_deaths",
     "recovered.py:110"    = "recovered/waning",
     "infectious.py:181"   = "infectious/sym_non_disease_deaths",
     "infectious.py:203"   = "infectious/disease_deaths",
     "infectious.py:210"   = "infectious/reported_deaths",
     "infectious.py:217"   = "infectious/sym_recovery",
     "infectious.py:231"   = "infectious/asym_non_disease_deaths",
     "infectious.py:239"   = "infectious/asym_recovery",
     "infectious.py:249"   = "infectious/progression",
     "infectious.py:267"   = "infectious/reported_cases",
     "vaccinated.py:157"   = "vaccinated/v1_non_disease_deaths",
     "vaccinated.py:163"   = "vaccinated/v2_non_disease_deaths",
     "vaccinated.py:170"   = "vaccinated/v1_waning",
     "vaccinated.py:175"   = "vaccinated/v2_waning",
     "humantohuman.py:165" = "humantohuman/infection",
     "envtohuman.py:133"   = "envtohuman/infection",
     "environmental.py:135"= "environmental/decay",
     "environmental.py:139"= "environmental/shedding_sym",
     "environmental.py:143"= "environmental/shedding_asym"
)

#' @rdname sim_fixture
#' @param path Directory holding \code{replay.rds}, or the \code{.rds} itself.
#' @return A list with \code{calls}, \code{values}, \code{results} and
#'   \code{meta}.
#' @keywords internal
sim_read_fixture <- function(path) {
     file <- if (dir.exists(path)) file.path(path, "replay.rds") else path
     if (!file.exists(file)) {
          stop(sprintf("Replay fixture not found: %s", file), call. = FALSE)
     }
     fixture <- readRDS(file)

     unmapped <- setdiff(unique(fixture$calls$site), .SIM_DRAW_SITES)
     if (length(unmapped)) {
          stop(sprintf(paste0("Fixture contains draw site(s) the engine does not ",
                              "know: %s. Either the fixture predates a rename of an ",
                              "engine site label (rename it in the fixture and in ",
                              ".SIM_ORACLE_SITE_MAP) or a site left .SIM_DRAW_SITES."),
                       paste(unmapped, collapse = ", ")), call. = FALSE)
     }
     fixture
}
