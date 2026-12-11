---
name: v151-weekly-aggregation-review
description: 1.5.1 fit.weekly (weekly-summed trajectories) review 2026-10-22 — estimator exact vs brute force; obs draws are weekly-NB blocks apportioned to days (NOT iid daily); multi-loc report panel sums partial observed
metadata:
  type: project
---

Reviewed `.mosaic_calibration_weekly()` (PR #143, f9b0bff2a) on CIV/ZAF v2026-10.09 copies.

- Estimator matches brute force to 1e-12; deaths weekly mean = sum of daily means to 1e-15; daily CSV median reproduces from engine array with rep(w, times=S)/S exactly.
- Obs-level `cases_array` is NOT per-day independent NB: one NB(C_w, k) per reporting-week block (`.mosaic_week_blocks`, location `week_offset`), apportioned to days by systematic sampling, so Mon-Sun sums recover the block totals exactly (z-resid var 0.998). Correct ONLY because every production week_offset is 0 (40/40 continental); a nonzero offset makes calendar weeks straddle blocks and narrows the NB part by f^2+(1-f)^2 (down to 0.5 var).
- In-sample weekly coverage is zero-dominated (CIV 395/437 observed-zero weeks, lo50=0 everywhere) — report coverage on nonzero weeks before reading it.
- Multi-location report panel (plot_model_calibration_report.R ts_plot) sums observed with na.rm and scored=any → partial observed vs full predicted.

Round 2 (b8fb4fff6): ALL row (trajectories summed over locations, then week) exact vs brute force on regional eastern (5 locs); weeks follow per-location week_offset (synthetic offset 3: var z 1.03 on own weeks vs 0.53 on Monday weeks); ALL row uses Monday weeks when offsets differ (latent). SIGNED OFF.

**Why:** next time weekly/obs-level predictive math is touched, these are the invariants and traps.
**How to apply:** check week_offset before aggregating obs draws on any non-reporting-week calendar; never sum per-location medians/partial observed for a multi-location line.
