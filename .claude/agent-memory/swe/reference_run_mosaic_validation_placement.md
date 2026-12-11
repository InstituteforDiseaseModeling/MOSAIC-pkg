---
name: run-mosaic-validation-placement
description: config validation in run_MOSAIC must sit before .mosaic_ensure_dir_tree (clean_output wipe), stale-shard quarantine, marker unlink and the 1_inputs writes; plus param-name split ambiguity traps
metadata:
  type: reference
---

run_MOSAIC() side effects run BEFORE the "PARAMETER NAME DETECTION" block (~line 1100):
`.mosaic_ensure_dir_tree()` (wipes dir_output when clean_output=TRUE), `.mosaic_quarantine_stale_shards()`,
unlink of the sampling marker, and writes of 1_inputs/{control,priors,config}.json. A config check placed in
that block (as the location-names change did, 2026-11-25 review) wipes a previous run (clean_output=TRUE) or
overwrites a completed run's config.json + deletes its marker (FALSE) before stopping. Put pure-config checks
next to the `location_name` presence check (~line 819).

Location-suffix split traps (R/param_location_names.R, `<base>_<location>`):
- Ambiguous pairs the name check does not catch: L2 = "<tail of a base>_<L1>" (X + tot_X, j_X, initial_X):
  beta_j0_tot_X -> beta_j0 @ tot_X. run_MOSAIC's unresolved guard stops, with a misleading message.
- Inferred mode (no location_names) splits bookkeeping columns when a location is named sim/iter/best/all/
  valid/deaths... (seed_sim -> seed @ sim); only .MOSAIC_CONFIG_PARAMS_KEEP is protected as "whole".
- Explicit split is O(n_params x n_locations) in R loops: ~2 s per call at Kenya subcounties (290 loc, 8.4k params).

Related: [[psock-export-and-dead-guard-traps]]
