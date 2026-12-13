---
name: shelf-citation-sweep-v200
description: 2.0.0 shelving sweep of tracked-file pointers into the untracked claude/ scratch folder - what the acceptance grep misses, where the specs now live, which leftovers are deliberately out of scope
metadata:
  type: project
---

2026-12-12, branch fix/shelf2-citations (from integrate/shelf-review 5a3dc0ff4):
every tracked pointer into `claude/` either resolves in a clone or says the
thing is not in the repository. Specs copied to `dev/specs/SCHEMA_v2.md` and
`dev/specs/SPEC_CONVERGENCE.md` (header note each); `sim_convert_oracle_dump()`
/ `sim_convert_tier_a_dump()` removed (listed in test-removed_api.R);
`tests/testthat/fixtures/ORACLE.md` now holds the binary dump format, the
rebuild recipe and the draw-site `git grep` (22 sites at laser-cholera v0.16.1).

**Why:** the repo is public and shelved; a returning maintainer must be able
to follow every pointer.

**How to apply (next sweep or review of new citations):**
- The acceptance grep `(^|[^.a-zA-Z_/-])claude/[A-Za-z0-9_]` MISSES
  `MOSAIC-Mozambique/claude/...` (preceded by `/`), bare names
  (`SCHEMA_v2 section 5.9`, `SPEC_CONVERGENCE.md`, `plan_v034_RECOMMENDED`,
  `SYNTHESIS_REPORT sec 3.2`, `PLAN.md Phase 0`, `PLAN D3`), section labels of
  missing docs (`Table 7.A`), and handoff `.py` names. Run a second grep for
  `[A-Za-z0-9_-]/claude/` and a bare-name scan.
- Bare-name scan that works: tokenise tracked text files for `name.ext`, then
  intersect with file names under `claude/` (skip lib/output dirs). A `git grep
  -F` with one `-e` per scratch file name ran 14 CPU-minutes without finishing
  (the scratch folder is ~33 GB). Most hits are output names the package
  writes: ignore those.
- Sibling set: `inst/extdata/calibration_diagnostics_schema.md` is the
  maintained copy of SCHEMA_v2 sections 1-2 (current where they differ);
  `metric_glossary.yml` must name `calibration_diagnostics_schema.md` within
  its first 70 lines (test-calibration_report_contract.R ~299).
- Deliberately left (other owners): `data-raw/make_config_default.R` ~737 and
  `make_priors_default.R` 106 description strings and
  `inst/extdata/priors_default.json` (still cite claude/ AND contain a
  `/Users/<owner>/...` absolute path; md5-pinned, fix at next rebuild, see
  [[project_v0101_pending_rebuild_corrections]]); NEWS.md (history). Done at
  the 2.0.0 merge: CLAUDE.md lesson #15 says the re-derivation script was not
  kept; helper-stub-run.R and test-plot_model_calibration_report.R point at
  `dev/`; `dev/migrate-laser-r.md` no longer carries a colleague's `/home/`
  paths. Still public: every replay fixture's `$meta$oracle$laser_cholera_path`
  embeds one (binary, frozen; left as is).
- Fact for fixture questions: the single-location replay fixture's
  `config_list` has NO `epidemic_peaks` key (oracle skips an absent key); the
  40-location 60-tick ones carry 2 peaks, full-length 54.

Related: [[project_relic_audit_v084]], [[reference_pkgdown_root_md_publish_trap]].
