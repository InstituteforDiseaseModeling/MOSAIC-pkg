# Provenance: the production psi in config_default (psi E, MOSAIC 1.9.0)

`config_default` v8.0 carries the environmental-suitability series `psi_jt` of **psi E**: the
model, settings and compile call of the earlier production fits C3 and D, refitted on the
November 2026 data refresh (observations to 2026-11-30) and built on 2026-12-03.
`data-raw/make_config_default.R` builds `psi_jt` from `model/input/pred_psi_suitability_day.csv`,
and v8.0's window, 2018-01-01 to 2027-07-01, is that file's coverage.

The full record is MOSAIC-data `processed/psi_provenance/v1.9.0_E/PROVENANCE.md` (MOSAIC-data
`3260473`), next to the scripts, logs, `MD5SUMS.txt` and the patched ENSO input it describes.
This note summarises it.

**History.** C3 (MOSAIC 0.101.0, re-corrected in 0.102.0; `config_default` v6.2 and v7.0) ->
D (1.1.0, v7.1: C3 retrained on the refreshed AI-enhanced surveillance) -> E (1.9.0, v8.0).
Their bundles are `v0.101.0_C3/`, `v0.102.0_C3_recorrected/`, `v1.1.0_D/` and `v1.9.0_E/` in the
same MOSAIC-data directory.

| file in `model/input/` | md5 |
|---|---|
| `pred_psi_suitability_day.csv` (the source of `psi_jt`) | `6b776f2c6e18bc1b5bcc0510def5f300` |
| `pred_psi_suitability_week.csv` | `2cc936309282a3a7f23c68dcb2c9c0eb` |
| `psi_suitability_config.json` (the run manifest without its per-fold predictions) | `3f87b7cf5f60b8fddfc0afdc242c4d76` |
| `data_psi_suitability.csv` (gitignored, local only) | `a3a5c0554d55f81e3c67a8922a0a4d11` |

The manifest's `provenance.source_csv` gives the panel's path on dugong relative to the home
directory (`~/psi_v190/panel_E/...`). With the absolute path it was written with, its md5 is
`4295651d43ee941565a04e8bba14fb01`, the value in the bundle's `PROVENANCE.md`; no other byte differs.

The `psi_jt` fingerprint of `config_default` v8.0 (md5 of its values as little-endian doubles,
the bundle's `psi_fingerprint.R`) is `cc8a579aac7d3afd332423f656c16e1c`. The other psi files in
`model/input/` (`pred_psi_suitability.csv`, `pred_psi_suitability_day_extended.csv`,
`psi_lstm_best.weights.h5`) are older artifacts, not outputs of psi E.

## The fit

`est_suitability()`, run on dugong with MOSAIC 1.8.0. Its suitability functions deparse to the
same digest as MOSAIC-pkg `data/november-2026`, and no psi code changed between 1.8.0 and 1.9.x.
The bundle's `run_psi.R` makes this call, with seed base 11:

```r
est_suitability(PATHS,
                fit_date_start  = NULL,          # 2015-01-01
                fit_date_stop   = NULL,          # 2026-11-19: last week with cases and complete ENSO
                pred_date_start = "2018-01-01",
                pred_date_stop  = NULL,          # 2027-07-01: last ENSO-complete day
                feature_set     = "v7.3",
                response_var    = "target_D_rate_per_country_floored",
                bias_correct    = TRUE,
                architecture    = "lstm_v2_hierarchical_film",
                arch_control    = list(n_seeds = 10L, region_map = "snf_k5",
                                       parallel_seeds = 10L, seed_base = 11L),
                source_csv      = "<panel E, below>")
```

- **Seeds:** 10 seeds, 11, 22, ..., 110, all of which succeeded, combined by the cross-seed median
  on the logit scale. Confidence weights are on (`use_confidence_weight = TRUE`, the default).
- **Windows:** fit 2015-01-01 to 2026-11-19, with the target anchors computed through 2026-10-22;
  predictions 2018-01-01 to 2027-07-01.
- **Rolling CV:** 12 steps (4-week gap, 1-month step, 5-month test; `rw_subsample` 6).
- **Bias correction:** the run log reports six countries guarded (a slope or offset clamped, or an
  inflated amplitude shrunk toward identity) and three (CAF, ERI, UGA) left at the identity
  correction because their clamped slope was below 0.5.
- **Weak signal:** psi sits at the 0.01 floor of the seed ensemble on 23% of location-days,
  on every day for BFA and SEN and on more than 90% for GIN, GNB, MRT and GMB. Where it does, the
  model has learned no seasonal shape.
- **Replicate:** EB used the disjoint seeds 121..220. Over 2023-01-01 to 2027-07-01 it agrees with
  E at a median per-location r of 0.945 and a median per-location mean |difference| of 0.026.
- **Reproducibility:** psi E cannot be refitted exactly. Up to MOSAIC 1.9.x the LSTM fit seeded
  TensorFlow and NumPy but not Python's `random` module, from which Keras 3 draws its
  initializer and dropout seeds, so a seed did not reproduce its fit. The explanation given
  before, that keras recurrent dropout is non-deterministic, was wrong, and the EB replicate
  measures run-to-run variation as well as seed variation. Since MOSAIC 1.10.0 the fit seeds
  through `keras3::set_random_seed()`, and a seed reproduces its fit, within a process and
  across processes, for the same TensorFlow thread configuration (bitwise identity across
  different thread counts is not guaranteed).

## The panel (panel E)

- **Compiled by** the bundle's `compile_panel_E.R`: `compile_suitability_data(PATHS, cutoff = NULL,
  use_epidemic_peaks = TRUE, date_start = "2000-01-01", date_stop = NULL, forecast_mode = TRUE,
  forecast_horizon = 9, include_lags = TRUE)`, with `PATHS$DATA_ENSO` pointed at the patched
  ENSO input below. These are the arguments `update_mosaic_data()` uses.
- **Inputs:** `update_mosaic_data(skip = c("1A", "1C"))` on the source revisions the bundle lists;
  the combined surveillance ends at the week of 2026-11-22.
- **Output:** `cholera_country_weekly_suitability_data.csv`, md5
  `481acfd1827cff84722f99ff14f6babe`, 57,200 rows x 300 columns, 40 locations, 2000-01-06 to
  2027-07-01. It is not committed (229 MB). Against the canonical compile on the published ENSO,
  only the 68 ENSO-derived columns differ.

## The ENSO patch

enso-data anchors each month on its first day, with priority NOAA > BOM observed > NMME. NOAA ends
at 2026-10-01, so every Nino anchor on 2026-11-01 fell to BOM's *relative* indices, which gave
ENSO4 a spurious dip (1.62 / 0.64 / 2.12 on 1 October / November / December) and ENSO3 a spike.

- **The fix.** The bundle's `nmme_gapfill_anchor_E.py` re-derives each 2026-11-01 anchor from the
  next-priority source, the NMME ensemble mean baselined to NOAA: ENSO4 0.64 -> 2.1935,
  ENSO3 4.26 -> 3.6190, ENSO34 2.94 -> 3.6651. IOD is untouched.
- **The file.** `build_enso_E.R` replaces only the 29 weeks that change, giving
  `enso_E/enso_weekly.csv`, md5 `a1066cc5daf8b3cdbbbad4bd78ddb547`.
- **Precedent.** The same artefact on 2026-09-01 was patched for C3.
- **The canonical file is not patched.** MOSAIC-data `processed/ENSO/enso_weekly.csv` (md5
  `c13f3e6da2fb2eab021e4b86bfa9fc48`) still holds the published values, so a refit from the
  canonical panel does not use psi E's ENSO.

## Rebuilding

Follow the bundle's `PROVENANCE.md`: the patched ENSO input, the panel (`compile_panel_E.R`), then
the fit (`run_psi.R E <panel> 11`). Copy the day file into `model/input/` and run
`data-raw/make_config_default.R`. Do not inject `psi_jt` into a config by hand. Because of the
seeding described above, a rebuild gives a statistical replicate of psi E, not psi E itself.

`model/LAUNCH_sanitized.R` step 4B carries the same `est_suitability()` call. On the canonical
ENSO input it fits psi E's specification, not psi E's psi.

## Training-data fields

- **`confidence_weight`** is a trust weight in (0, 1].
  - Direct WHO/JHU/SUPP weeks carry 1 and AI-mined weeks less: observed and documented-zero
    weeks 0.9, Fourier reconstructions mostly 0.5 (0.33-0.87).
  - A WHO multi-week report spread over its weeks carries 0.7-0.9, set by its window's length,
    and a curated window 0.8-0.9.
  - The LSTM multiplies each sample's loss weight by it (`use_confidence_weight = TRUE`).
  - The calibration reads it as `reported_cases_weight` / `reported_deaths_weight`.
- **`disaggregation_method`** is the trust-tier label.
  - Direct rows (no method), `observed` and `documented_zero` (a confirmed absence) are observed.
  - `who_catchup_*` rows are reconstructed: a WHO multi-week report spread over its weeks.
  - Every other method, `fourier_*` included, is imputed. `fourier_*` rows are synthetic
    seasonal reconstructions of annual or quarterly totals, with no climate input.
  - `process_AI_cholera_data()` drops `assumed_zero` AI rows.
- **The calibration target** has kept `fourier_*` weeks since v0.47.1, down-weighted through
  `confidence_weight`; `config_default` v8.0 has 30,513 imputed location-days (`reported_tier`
  3) in its 2018-01-01 to 2027-07-01 window.
  - Since v0.101.0, `config_default$reported_tier` (1 observed, 2 reconstructed, 3 imputed)
    keeps reconstructed and imputed weeks out of the dispersion estimates.
  - The deaths dispersion falls back to every scored week where the observed weeks are too few.
  - Every week is still scored.
