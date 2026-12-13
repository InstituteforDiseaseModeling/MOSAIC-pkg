# Design spec: best-fit ensemble selection and simulation convergence (proposed MOSAIC 1.4.0)

> **About this copy (added for MOSAIC 2.0.0).** This is the design as approved and amended by the 1.4.0 red-team rounds, copied from the author's working files so the citations in the package resolve. It was implemented in MOSAIC 1.4.0 and has not been updated since: the status rule now lives in `calc_convergence_status()` and its words in `inst/extdata/metric_glossary.yml`, and where this text and the code differ, the code is current. §8 is the 1.4.0 implementation plan, and some files it names have since been removed.
> - The evidence it cites (the weights investigation, the reporting audit, the red-team decision records and analysis scripts, the calibration-report prototype) were working files and are not in the repository. The round-1 and round-2 decisions are summarised in the MOSAIC 1.4.0 entry of `NEWS.md`.
> - The output contract it feeds is `dev/specs/SCHEMA_v2.md`.

**Status:** proposal for review, 2026-10-20. Nothing is implemented. The core-loop changes need approval.
**Amended (red-team round 2, 2026-10-21; the round-2 decision record):** flat also needs an untempered ESS ≥ 20 (BFA still flat 1k–50k, stub toys no longer flat); "fewer than 5 distinct tail ratios" on a plateau of ≥ 10 tied draws is a tied k-hat (green); the k-hat trend is "uncertain" within 2 SE, and when falling the reason quotes the simulations to reach 0.5 against the budget instead of promising it; a run with < 2 valid draws leads with "the run failed"; `sims_projected_for_green` (simulations) is null when the three sampling checks are green and includes one confirming batch; `sims_projected_for_target` is in valid draws. The 50k replay is unchanged: 15/6/6, cost 2.07M (1.48×).
**Amended (red-team round 1, 2026-10-20; decisions D1 and D3-D7 of the round-1 record):** N-invariant informativeness (`ess_untempered_frac`, `flat_ess_frac` = 0.01), k-hat trend in the reasons and no k-hat gate on the projection, MCE worded as a standard error with a 1% batch-weight floor, two consecutive greens to stop, `sims_projected_for_green` / `projection_reliable`, and §6 re-run. Evidence: the round-1 theory analyses 12-15.
**Supersedes:** in MOSAIC 1.3.0, the SIR resample default and the per-parameter-ESS auto gate.
**Evidence** (working files, not in the repository):
- the weights investigation (its audit, the alpha-evaluation report, and analyses 31 and 32);
- the reporting audit (a comparison of reporting platforms, research notes, the calibration-report prototype).

## 1. Purpose

Answer one question per calibration, with a traffic-light label that is supported by the literature and simple to explain: **"Are there enough simulations to represent the model's best-fitting ensemble reliably?"**

Whether the model *fits* the data (R², bias, coverage) is reported separately and is never part of this label.

## 2. Definitions

| Term | Definition |
|---|---|
| Draws | Parameter sets sampled from the priors and simulated during calibration (N in total) |
| Posterior weights | Coarsened generalized-Bayes weights over all draws: w_i ∝ exp(η(ℓ_i − ℓ_max)), η = α / n_obs scored cells (Bissiri et al. 2016; Miller & Dunson 2019) |
| ESS_all | Kish ESS of the posterior weights over all draws: (Σw)² / Σw². It grows in proportion to N (median log–log slope 1.01 over 28 production runs) |
| Best-fit ensemble | The draws taken in descending log-likelihood until the subset's ESS reaches `ratio × ESS_all`, carrying their posterior weights renormalized within the subset |
| ESS_best | Kish ESS of the best-fit ensemble. ESS_best = ratio × ESS_all by construction |
| Posterior mass kept, m | Share of the posterior weight inside the best-fit ensemble. KL(ensemble ‖ posterior) = −ln m exactly |
| Monte Carlo error (MCE) | For each parameter: the SD of the ensemble's posterior mean across the seed batches (draws split by simulation id into 10) that hold ≥ 1% of the members' weight, divided by √B′ and by the posterior SD. A standard error: two independent reruns differ by about √2 × MCE (SD). Its true value is nearly common to all parameters (≈ 1/√ESS_best) |
| k-hat | Pareto k-hat of the tempered importance weights (Vehtari et al. 2024). The tempered weights are bounded, so the true shape is ≤ 0 and k-hat falls as draws accumulate |
| Untempered ESS share, f₁ (`ess_untempered_frac`) | Kish ESS of the η = 1 weights / valid draws. ≈ 1/N when the data inform the model, whatever N; a sizeable share means a flat likelihood |
| η* | The largest η the draws support at the ESS target. A diagnostic only (it grows with N, so it no longer decides flatness) |

## 3. Settings (define the target; not pass/fail)

| Control key | Default | Meaning |
|---|---|---|
| `targets$coarsening_alpha` | 10 | Posterior definition: effective independent observations |
| `targets$best_subset_ratio` | 0.2 | Ensemble = best fits until ESS_best = 0.2 × ESS_all (≈ the top 38% of the posterior on production runs) |
| `targets$ESS_best` | 200 | Required ensemble ESS |
| *(derived)* ESS_all target | `ESS_best / best_subset_ratio` = 1,000 | What the adaptive mode simulates towards |
| `calibration$max_simulations_total` | 150,000 | Budget cap (stopping rule) |
| `calibration$min_batches_adaptive`, `min_draws` | 5 batches, 5,000 draws | Minimum run length before any stop or projection |
| `targets$status_thresholds` | `ess_yellow_frac` 0.5, `mce_green` 0.10, `mce_yellow` 0.15, `khat_green` 0.5, `khat_yellow` 0.7, `slope_stall` 0.8, `flat_ess_frac` 0.01 | Status bands (§5) |
| `targets$min_ensemble_members` / `max_ensemble_members` | 30 / 1,000 (national; set lower for continental) | Resource bounds on the ensemble |

**Removed or deprecated:**
- the saturated `ESS_best`/`A_best`/`CVw_best` tier search;
- `ESS_param` / `ESS_param_prop` as a gate (per-parameter ESS stays as a diagnostic);
- `batch_ratio_max` (replaced by the MCE bands in §5);
- the SIR resample, which remains available as an opt-in scheme.

Deprecation shims must read the raw user control (lesson #13).

## 4. Algorithm

**After each adaptive batch, and once at the end of a fixed-budget run:**
1. Compute the posterior weights over all draws so far, then ESS_all, k-hat and its trend (k-hat on sim-order prefixes from N/4 to N), the untempered ESS share f₁, η* (diagnostic) and the log–log ESS growth slope over the checks at or beyond N/4 (at least 3; a fixed-budget run replays it over log-spaced prefixes).
2. Select the best-fit ensemble: sort by log-likelihood and add draws until subset ESS ≥ `ratio × ESS_all`, bounded by min/max members. Compute ESS_best, m, n members and MCE (per parameter: median, 90th percentile, max).
3. Assign the status (§5).
4. **Adaptive only:**
   - Stop when the three **sampling** checks (ensemble ESS, MCE, k-hat) are green at **two consecutive checks** and the minimum run length is met (`.mosaic_stop_rule()`, history field `sampling_green`), or when `max_simulations_total` is reached. Informativeness does not block the stop (more simulations cannot fix a flat likelihood) but still makes the status yellow, so a flat run stops with `stopping_rule_met = TRUE` and a YELLOW status. One green is not enough: stopping at the first crossing selects a favourable fluctuation (fresh rerun green 73–100%, pooled 89%, on 16 borderline models; 99.9% with two greens, ≥ 98% for each).
   - Otherwise size the next batch from the projection N_needed = N × target ÷ ESS_all (valid because ESS ∝ N). Apply a safety factor (1.1), `max_batch_predictive`, and the remaining budget.
   - Don't project when the growth slope is unknown or < 0.8 (`.mosaic_projection_reliable()`); k-hat does not gate it (bounded weights: the ESS keeps growing linearly while k-hat is high, e.g. ZAF slope 0.95). Fall back to geometric growth, 0.25 × N within [`batch_size_adaptive`, `max_batch_predictive`], also used once ESS_all meets its target while another check is not green.

**After stopping:** the final ensemble is the step-2 selection. Its members are simulated `n_iter_ensemble` times for the predictions. **The parameter posterior is computed from the same members and weights** (the project rule: the posterior equals the prediction members). It is therefore the posterior over the best-fit members, not the full coarsened posterior: on 8 production models (312 parameters) the median 95% interval-width ratio was 0.99, but 9% of parameters lost > 20% of their width (UGA zeta_1 kept 25%), and mean shifts reached 0.40 posterior SD (median 0.04, p90 0.15), more than the MCE that GREEN certifies. These posteriors feed warm-start priors.

## 5. Status labels (simulation convergence only)

The overall status is the **worst** of the four rows. Every row that isn't green produces one plain-language reason.

| Check | GREEN | YELLOW | RED | Literature basis |
|---|---|---|---|---|
| **Ensemble ESS** (ESS_best; equivalently ESS_all ≥ ESS_best ÷ ratio) | ≥ 200 | 100–199 | < 100 | Monte Carlo error of a mean ≈ SD/√ESS (≈ 7% at 200, 10% at 100). Vehtari et al. 2021 recommend ESS > 400, which is the same rule as rstan's "ESS > 100 per chain" over the recommended 4 chains; 200 is half of it, a cost compromise (see open decision D1) |
| **Monte Carlo error of the ensemble's posterior means** (90th percentile over parameters) | ≤ 10% of posterior SD | 10–15% | > 15% | A batch-means standard error relative to posterior SD (Flegal & Jones 2010; Gelman et al. BDA3 §11). It is nearly common to all parameters (≈ 1/√ESS_best); the spread over parameters is mostly estimation noise (9 df), so p90 ≈ 1.28 × the typical value: a conservative summary (user-approved; median/RMS offered as an alternative). Bands match the ESS bands: median over parameters 6.8% at ESS 200 and 9.8% at ESS 100 on the 27 production models. Batches holding < 1% of the members' weight are not counted |
| **Validity guard** (Pareto k-hat of the tempered weights) | < 0.5 | 0.5–0.7, or undefined for any cause other than tied tails ("not assessed") | ≥ 0.7 | Bands of Vehtari et al. 2024 (JMLR). Plain (unsmoothed) IS needs k < 0.5; their "0.5–0.7 usable" refers to PSIS, so here 0.5–0.7 means the largest weights form a heavy tail at this N and the ESS/MCE may be optimistic. The weights are bounded, so k-hat falls with N; the reason states the trend. Undefined k-hat is green only for tied tail ratios (weights nearly flat). At S = 50k the threshold min(1 − 1/log10 S, 0.7) = 0.7 |
| **Data informativeness** (f₁ = `ess_untempered_frac`) | f₁ < 0.01, or untempered ESS < 20 | f₁ ≥ 0.01 and untempered ESS ≥ 20 (flat likelihood; round 2 absolute floor), or not assessed (< 2 valid draws: a failed run) | — | Posterior ≈ prior means the data barely constrain the model (Modrák et al. 2023, SBC misses posterior = prior; priorsense prior-dominance). The sampling can be adequate while the result is uninformative. N-invariant: BFA f₁ = 0.054/0.053/0.052/0.053 at 7k/15k/30k/50k draws; the other 27 ≤ 0.00027 (≈ 1/N). A plateau note when ≥ 10 draws tie at the best log-likelihood (BFA 808 of 50k) |

**Label text (report, `summary.json`, dashboard, assistant):**
- **GREEN, "Converged: enough simulations."** The best-fit ensemble is represented reliably: its posterior means carry a simulation standard error of at most about 10% of the posterior SD (two independent reruns typically differ by up to about 14%, √2 × 10%).
- **YELLOW, "Usable with caution."** Each reason names the issue and its remedy, e.g.:
  - "ensemble ESS 140 of 200: about 20k more simulations would reach the target";
  - "the data carry little information: the posterior is close to the prior".
- **RED, "Not converged: more simulations needed."** With the shortfall and the projected simulations (valid draws ÷ success rate), e.g. "ESS_best 60 of 200; about 90k more simulations needed". Every reason that quotes a projection adds "(unreliable: ESS growth slope 0.29 < 0.8)" when growth has stalled, or "(indicative only: …)" when the slope is not yet known. If growth has stalled: "more simulations alone are inefficient; use a sharper sampler or review the priors". A red or yellow k-hat states its trend: falling ("by about x per doubling: at that rate it would reach 0.5 at about N simulations, within / beyond the max_simulations_total budget"; never a promise), uncertain (within 2 SE of zero), or not falling (the inefficiency remedy). With stalled ESS growth the k-hat reason repeats the inefficiency remedy. A run with fewer than two valid draws leads with "the run failed: … more simulations of the same setup will not help".

**Flags shown beside any status (never change the colour):**
- budget cap reached (`max_simulations_total`);
- stalled ESS growth (log–log slope < 0.8 over the checks at or beyond N/4, or the fixed-mode replay);
- ensemble at the min or max member bound;
- fixed-budget run: the status is assessed, not used to stop.

## 6. Expected outcomes on current production (28 national models, 50k draws, α = 10)

Re-run after red-team round 1 (D1, D3, D5) on the stored draws in simulation order, as a fixed-budget assessment with the replayed slope (round-1 theory analysis 15):

| | GREEN | YELLOW | RED |
|---|---|---|---|
| Ensemble-ESS row at 50k (27 fitted) | **16** | **5** (SSD, COD, AGO, NGA, TCD) | **6** (MWI, SOM, ZAF, CAF, NER, UGA) |
| **Overall status** at 50k (27 fitted) | **15** | **6** (CIV, SSD, COD, AGO, NGA, TCD) | **6** (MWI, SOM, ZAF, CAF, NER, UGA) |
| BFA | | yellow: flat likelihood (f₁ = 0.053, plateau of 808 tied draws) at **every** run length | |

The counts are unchanged from WS1; what changed is that BFA is now yellow at 7k as well as at 50k (it was green at 7–15k under the η*-based rule). The MCE row tracks the ESS row and is never worse than it; for SSD it is one band better (ESS yellow, MCE green). The k-hat row: yellow for CIV (0.61, falling ≈ 0.03 per doubling: > 500k draws to reach 0.5), ZAF (0.57, falling) and UGA (0.60, **not** falling); red for CAF (0.93) and NER (1.01), both falling. CIV is the one model green on ESS but yellow overall.

UGA's ESS_all is 109, so the ESS projection for GREEN is about 457k draws, **but UGA's growth has stalled (slope < 0.8), so that projection is unreliable** and every output that quotes it says so.

With the adaptive mode, a 150k cap and the **two-greens** rule (round-1 controller: batch 500 to 5 batches/5,000 draws, then the slope-gated projection with geometric fallback, 10k batch cap; beyond 50k extrapolated from the projections):
- the 15 models green at 50k stop between 17.6k (KEN) and 60k draws; BFA stops at about 8.9k, reported YELLOW (flat likelihood) with `stopping_rule_met = TRUE`;
- the 5 yellow on ESS reach green at about 64k–107k;
- MWI at about 138k;
- SOM, ZAF, CAF, NER, UGA and CIV end at the cap, flagged, with their shortfall.

**Cost:** about **2.07M draws, 1.48×** the 1.40M of the fixed 50k suite (1.90M, 1.36×, under a single green, matching the red-team P6 estimate; the WS2-era 1.75M/1.25× predates the k-hat, cap and replay corrections). Had informativeness blocked the stop, BFA would run to the cap: 2.22M (1.58×). Two greens add a median of about 7,800 draws per model (+25%, one geometric step) and raise the chance that a fresh rerun at the stop N is green from 89% to 99.9% (bootstrap replay, 16 borderline models × 60 runs, round-1 theory analysis 14).

**Fit of this ensemble** (in-sample, 27 production models; the alpha evaluation's in-sample metrics): G200 median cases R² 0.66, bias 1.03, deaths R² 0.34, bias 0.94. That is the same as the old production ensemble (0.66 / 1.02). Out of sample on the 52 forecast-CV cells it is indistinguishable from all the alternatives tested (skill 0.350 vs 0.346 for the old ensemble; seed-noise floor ±0.003).

## 7. Outputs

`summary.json` fields (replacing the 1.3.0 weight-health block; legacy names kept as aliases for one release):
- **Status:** `convergence_status` (green/yellow/red), `convergence_reasons` [..], `convergence_flags` [..]
- **ESS:** `ess_all`, `ess_all_target`, `ess_best`, `ess_best_target`, `best_subset_ratio`, `best_subset_mass`, `ensemble_members`, `ensemble_members_unique`
- **Precision and validity:** `mce_median`, `mce_p90`, `mce_max`, `khat_tempered`
- **Informativeness and growth:** `ess_untempered_frac`, `flat_likelihood` (null when not assessed), `eta_star`, `eta_star_n_eff` (diagnostics), `ess_growth_slope`, `projection_reliable`
- **Budget:** `sims_used` (valid draws), `sims_projected_for_target` (valid draws, ESS only), `sims_projected_for_green` (simulations, max of the ESS and MCE projections ÷ success rate; null when green), `budget_exhausted`, `coarsening_alpha`, `n_obs_scored`, `n_locations`, `alpha_per_location`

`run_state.json` records the per-batch history of these quantities for adaptive runs. The calibration-diagnostics report (a prototype when this was written) shows the status badge, the four checks with their bands, and the flags. The appendix defines each metric from a single glossary file shared with the dashboard.

## 8. Implementation plan

| Area | Change |
|---|---|
| `R/calc_coarsened_posterior.R` | Best-fit selection by ratio, with member bounds; ESS_best, m, MCE |
| `R/run_MOSAIC.R` | The ensemble and the parameter posterior from the best-fit members; status into summary.json |
| `R/run_MOSAIC_helpers.R` | Adaptive gate on the §5 status; projection and stall detection; deprecations |
| `R/calc_bookend_batch_size.R` | Projection N × target ÷ ESS_all, guarded by the growth slope (round 1: not by k-hat) |
| `R/calc_weight_health.R` | Status assignment (one function, reused by the report and the backfill) |
| `R/run_MOSAIC_infrastructure.R`, control defaults | New keys, summary fields, aliases |
| Calibration report | Replaces `plot_model_convergence_status()` (built from the prototype) |
| Glossary | Single source file for the report appendix, docs and dashboard |
| Tests | Selection (ratio, bounds, ties); status table for every band and row; the adaptive stop and the projection; flat and stalled flags; deprecation shims from raw input; a golden test that `"saturated"` and `"coarsened"` opt-ins are unchanged |
| Validation | Replay the gate on the 28 production runs (expected §6); real adaptive smoke runs; R CMD check; independent maintainer review |
| Docs | NEWS, `05-model-calibration.Rmd`, CLAUDE.md run_MOSAIC section |

## 9. Open decisions

- **D1. Ensemble ESS target: 200 (cost compromise) or 400 (Vehtari et al. 2021).**
  - 400 needs ESS_all 2,000 at ratio 0.2: 7 green at 50k, and a median of about 93k draws.
  - Recommend 200, with GREEN at ≥ 200 and an optional "gold" note at ≥ 400.
  - (rstan's "100 per chain" and Vehtari's 400 are one rule: 100 × 4 chains.)
- **D2. Ratio 0.2 (top ≈ 38%).** Within the range validated out of sample (23–59% of the mass). Ratios below about 0.15 are untested out of sample.
- **D3. Budget cap: 150k national.** A continental cap and member bound need separate memory sizing.
- **D4. Should YELLOW stop an adaptive run?** Recommend no: run to GREEN or the cap.
- **D5. Should the dashboard show the status alone or with its reasons?** Recommend both: the badge plus one line per reason. The assistant raises the status only when it isn't GREEN, or on request.

## References

- Bissiri, Holmes & Walker 2016, JRSS-B 78(5).
- Miller & Dunson 2019, JASA 114(527).
- Vehtari, Gelman, Simpson, Carpenter & Bürkner 2021, Bayesian Analysis 16(2):667, rank-normalised R-hat and ESS (ESS > 400; MCSE).
- Vehtari, Simpson, Gelman, Yao & Gabry 2024, JMLR 25(72), Pareto smoothed importance sampling (k-hat thresholds).
- Flegal & Jones 2010, Annals of Statistics 38(2), batch-means MCSE.
- Gelman et al. 2013, BDA3 §11.
- Modrák et al. 2023, Bayesian Analysis, SBC sensitivity.
- Elvira, Martino & Robert 2022, International Statistical Review, ESS caveats.
- rstan `monitor()` documentation (ESS > 100 per chain, i.e. 400 over the default 4 chains).
