---
name: location-names-review-v170
description: v1.7.0 non-ISO location names review - the full param-name->location parser sibling set, ISO byte-identity recipe, and the gaps left (convert_matrix_to_config first-match, O(n*L) split perf)
metadata:
  type: project
---

v1.7.0 (branch feature/location-names, reviewed 2026-11-25) replaced every `_[A-Z]{3}$` parser with
R/param_location_names.R (`.mosaic_split_param_names`, longest-location-first, infers locations from
always-per-location bases when not given).

**Parser sibling set NOT routed through the helper** (check these on any future location-name change):
- `convert_matrix_to_config.R` (exported) + its `should_update_parameter`: first-match in config order,
  so locations c("Gaza","MOZ_Gaza") silently drop MOZ_Gaza values (proven).
- `run_MOSAIC_infrastructure.R` ~1573 (regex alternation over all locs; correct only via leftmost match).
- `calc_model_posterior_distributions.R` ~259, `plot_model_posteriors_detail.R` ~1049/1081 (unescaped
  regex built from a location name; "." allowed in names).
- likelihood epidemic_peaks match `iso_code == location_name`.
- Downstream: MOSAIC-Kenya model/R/analysis-mosaic-signal.R parses `_[A-Z]{3}$`; dashboard keys
  models by `national/[A-Z]{3}` paths.

**Perf trap:** the helper's scalar names x locations loop is 3.1 s per call at 290 locations
(Kenya sub-counties, 8,437 names); a per-location vectorised endsWith loop is 0.085 s, identical.

**Why:** these were the open items when the review was handed back; they may be fixed later.
**How to apply:** grep these sites first; for ISO byte-identity use `git archive <base>` into claude/
and run `.stub_run_mosaic()` under both trees, then `cmp` every output file (only paths/version/
timestamps should differ). Related: [[reviewer-checklist]].
