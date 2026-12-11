---
name: ai-surveillance-snapshot-lags
description: Snapshot/staleness traps between ees WHO AWD extract, ai-cholera-data-mining baselines, and MOSAIC-data processed AI files; AWD scope for MOSAIC countries
metadata:
  type: project
---

These complement [[surveillance-source-provenance]] (origin layers) and were verified on 2026-10-23:

- **WHO AWD extract scope for MOSAIC.** The file is `ees-cholera-mapping/data/cholera/who/awd/cholera_country_weekly.csv`, snapshot
  2026-09-30. It covers only 26 of the 40 MOSAIC countries, has no subnational field, and lists a country only while WHO tracks it (no zero back-fill).
  The 14 missing countries are BEN BFA BWA ERI GAB GIN GMB GNB GNQ LBR MLI MRT SEN SLE.
- **The ai repo's WHO baseline lags ees.** `ai-cholera-data-mining/data/*/cholera_data_who.csv` ended 2026-08-23, and AGO ended
  2026-05-17 even though ees had 2026-08-09. `py/convert_who_to_workflow.py` is not re-run automatically, and it
  appends, so delete the old file before re-running.
- **MOSAIC-data can predate ai-repo audit fixes.** MOSAIC-data `beb95f5` was built from ai repo `dec875e5` (2026-10-06). That is before
  `aa191e2f` (SOM/KEN/ZMB/MWI zero relabels and deletions) and `70061e42` (16 harvested rows). Always compare the ai-repo SHA
  named in the MOSAIC-data commit message with the ai-repo HEAD before calling the processed AI data current.

**Why:** these staleness gaps distort recency claims and data-quality claims, for example in the EDGE WHO-collation deck.
**How to apply:** check both snapshot dates and SHAs before quoting recency, and flag a re-run to `swe` when they lag.
Findings: `MOSAIC-WHO-data/context/primers/agentic_pipeline_findings.md`.
