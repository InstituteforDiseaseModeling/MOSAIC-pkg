---
name: surveillance-source-provenance
description: Hidden origin layers in MOSAIC combined surveillance — "AI" rows are a WHO/JHU/agent merge; JHU direct = OSF archive country rows only; WHO = ArcGIS cholera_adm0_week
metadata:
  type: project
---

Facts verified 2026-10-23 (MOSAIC-data beb95f5, ai-cholera-data-mining 127130f1):

- **"AI" in `cholera_surveillance_weekly_combined.csv` is not pure agent-mined data.** The AI builder
  (`ai-cholera-data-mining/py/build_weekly_timeseries.py`) merges `cholera_data_who.csv`,
  `cholera_data_jhu.csv` (JHU GitHub parquet national rows) and `cholera_data_ai.csv`, and labels each
  week's origin (WHO/JHU/AI/none) in `cholera_weekly_<ISO>.csv$source`. `process_AI_cholera_data()`
  drops that column (its docstring wrongly calls it "collection method"). Recover origin by joining
  on (iso, week_start) to the AI repo at the commit matching the processed file (match is exact).
  At beb95f5: AI[JHU] wins 26,311 weeks, AI[WHO] 0 weeks.
- **Direct "JHU" source = OSF archive** `MOSAIC-data/raw/JHU/osfstorage-archive/Public_surveillance_dataset.rds`,
  country-scale rows only (2010–2023-09). It is NOT `jhu_cholera_data/data/merged_data.parquet`
  (1970–2025, 1,488 UIDs), which reaches MOSAIC only indirectly via the AI builder.
- **WHO weekly = ArcGIS layer `cholera_adm0_week`** (services.arcgis.com/5T5nSi527N4F7luB), ADM0 only,
  2023-01 onward; scraped by `ees-cholera-mapping/who_awd.py`. It can be queried live for verification.
- `DATA_SUPP_WEEKLY` points at `processed/SUPP/daily/`.
- Most pre-2023 case-weeks are `fourier_*` (annual totals spread with a seasonal template); only
  ~18% of pre-2023 case-weeks are direct weekly observations. Say so whenever "history" is quoted.

**Why:** an EDGE deck (MOSAIC-WHO-data) quantified source contribution. Without these layers, the
"AI" and "JHU" shares are misattributed.
**How to apply:** whenever attributing the combined surveillance by source, split AI by origin and by
trust tier. Full analysis: `MOSAIC-WHO-data/context/primers/source_contribution_findings.md`.
Related: [[jhu-overlapping-collections]].
