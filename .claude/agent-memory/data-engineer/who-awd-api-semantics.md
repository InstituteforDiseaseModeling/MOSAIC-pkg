---
name: who-awd-api-semantics
description: WHO AWD ArcGIS API contract and quirks: 2023+ adm0 only, monthly refresh, zero=no-report, deep unversioned revisions, GHO API frozen at 2016
metadata:
  type: reference
---

Verified 2026-10-23 by live read-only queries plus the ees-cholera-mapping git history (35 versions of the AWD CSV).

- **Layer** `services.arcgis.com/5T5nSi527N4F7luB/.../cholera_adm0_week/FeatureServer/0`.
  - Fields: adm0_name, date_wk (Monday), cases, deaths, who_region, iso_3_code, cum_case, cum_death, epiwk, epiyr.
  - There are no adm1 fields, no suspected/confirmed split and no report or vintage date.
  - `?f=json` gives `editingInfo.lastEditDate`, which tells you when WHO last refreshed the layer.
  - Paging is capped at 1,000 rows per request.
- **The weekly history starts 2023-01-02 for every country**, even though the `cholera_report_period` table lists earlier start dates.
- **Defects in the layer.**
  - About 82 rows have a date_wk that is not a Monday.
  - A few country-weeks are duplicated under one epiwk label (SDN 2024-W44/W49, DOM 2023-W51). who_awd.py groups by epiwk/epiyr, so these merge.
- **Refresh cadence is about monthly**, tied to WHO's monthly epidemiological update. The weekly scraper therefore mostly finds no change.
  - Median age of the newest week is about 17 days, with a maximum of 38.
  - A gap between commits in the ees repo is NOT a scraper failure unless `gh run list` shows one.
- **Revisions are deep and unversioned.** The median revised week is about 18 weeks old. Values have been transiently blanked (ZWE/TZA, 2025-03-26).
  - To reconstruct vintages, use `git show <hash>:data/cholera/who/awd/cholera_country_weekly.csv`. It is read-only and safe.
- **Silent country loss.** The `case_adm0_shp` layer lists only currently active countries. Before ees commit d5ce70b (2026-08-18), scrapes dropped up to 15 countries' full history.
- **GHO OData cholera indicators (CHOLERA_0000000001/2/3) end in 2016.** They were last loaded 2017-08-23. Annual data for 2017–2021 is reachable only via the OWiD/WER transcription. Dashboard "annual" files for 2023+ are just AWD weekly sums, not an independent source.

**Why:** needed for the EDGE "invest in WHO collation" deck. Easy to misread as "scraper broken" or "annual = independent WHO source".
**How to apply:** quote these limits when describing WHO data. Re-check lastEditDate and the run list before claiming current lag. Full write-up: `MOSAIC-WHO-data/context/primers/who_awd_api_findings.md`. Related: [[surveillance-source-provenance]].
