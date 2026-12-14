# Replay fixture provenance

The `replay_*.rds` fixtures in this directory are frozen recordings of the
**Python `laser-cholera` transmission engine**, used to validate the pure-R
port (Tier B parity — see `dev/migrate-laser-r.md` §7, at tag v2.0.0).

Each fixture holds every PRNG call the oracle made, in order — tick, phase,
draw site, kind, trial count, probability/rate, and result — plus the result
channels it produced. Replaying them removes the PRNG from the comparison, so
the R engine can be checked draw-for-draw rather than distributionally.

**These tests require no Python.** `laser-cholera` is not a dependency of this
package and is never imported by the test suite.

## Oracle build

| | |
|---|---|
| `laser-cholera` version | `0.16.1` |
| commit | `06938c1513b1c4d38fc902b62d1954ba4449ebe3` |
| source tree SHA-256 | `af85c17a8b8226254c60e8b56f5195b2d69977a955a713e26ee7574cb34bcb1d` |
| numpy | `2.5.3` |
| Python | `3.13.15` |
| generated | 2026-09-10, local laptop, `mo` conda env at `/software/conda/envs/mo` |

The commit SHA and source SHA-256 are recorded rather than just the tag: a tag
can move, and a local editable checkout can drift from the released wheel
(which `inst/python/environment.yml` pinned until MOSAIC 0.69.0). The entire
correctness argument for the port rests on these fixtures, so "which build
produced this" must stay answerable. Each fixture also carries its own copy of
this metadata under `$meta$oracle`.

## Fixture inventory

| File | Components | Ticks | Patches | Draws | Size | Role |
|---|---|---|---|---|---|---|
| `replay_susceptible_census.rds` | Susceptible, Census | 60 | 40 | 120 | 56 KB | A-0 spike; keeps the two-component subset path exercised |
| `replay_full_pipeline.rds` | all 10 | 60 | 40 | 1,315 | 263 KB | the workhorse: every one of the 22 draw sites fires |
| `replay_single_location.rds` | all 10 | 60 | 1 | 1,315 | 13 KB | `npatches = 1`, which takes different reshaping paths |
| `replay_full_length.rds` | all 10 | 1,398 | 40 | 30,751 | 5.55 MB | the regression anchor |
| `tier_a_default.rds`, `tier_a_single_location.rds` | — | — | 40 / 1 | — | 44 KB | Tier A deterministic precomputation |

The three `all 10` fixtures cover the complete pipeline and all 28 result
channels. They were regenerated when `DerivedValues` was ported (A-3), and the
draw counts came back **identical** to the nine-component versions — 1,315 and
30,751 — which is the check that the component consumes no randomness.

**The full-length fixture earns its 5.55 MB.** Two real port bugs survived the
60-tick fixtures and were caught only at full length: a float32 rounding
difference in the `Vaccinated` dose-one pro-rata split that first moved one
person between `S` and `V1` at **tick 99**, and the environmental reservoir
drift that first breached a naive relative tolerance at **tick 37** of this
config. A short fixture covers every draw *site* but nothing that *accumulates*.

## Regenerating

**The fixtures cannot be regenerated from this repository: they are frozen
references.** The harness that recorded them (Python scripts that wrapped the
oracle's PRNG, truncated the configs, dumped the records and re-derived the
draw sites, with R checks run against them) lived in the author's working
folder during the port and was not kept when the Python engine was retired
(MOSAIC 0.69.0). The two R converters that turned its dumps into these `.rds`
files, `sim_convert_oracle_dump()` and `sim_convert_tier_a_dump()`, were
removed in MOSAIC 2.0.0. The harness's design is in `dev/migrate-laser-r.md` at tag
v2.0.0 (§7, Tier B, and phase A-0 in §8).

Rebuilding a fixture would take:

1. **The oracle build in the table above.** `laser-cholera` 0.16.1 is tag
   `v0.16.1` (commit `06938c1`) of
   <https://github.com/InstituteforDiseaseModeling/laser-cholera>. Check the
   source tree against the SHA-256, and use numpy 2.5.3 and Python 3.13.15.
2. **The same inputs.** Each fixture embeds the config it ran
   (`$meta$config_list`) and its seed (`$meta$seed`, 123 for every fixture).
   Use those, not today's `config_default`. The 60-tick fixtures are the
   40-location default config of September 2026 and its single-location MOZ
   version, cut to 2023-01-01 to 2023-03-01; the full-length fixture runs that
   config's 1,398 ticks, 2023-01-01 to 2026-10-29. A shorter window must still
   contain an epidemic peak or carry no `epidemic_peaks` key (see "Known oracle
   quirk").
3. **A recording harness.** Replace `model.prng` after `Model()` is built and
   before `model.run()` with a shim that passes every call to the real
   `np.random.Generator` and records the tick, the phase (component), the draw
   site (the calling `file.py:line`), the kind (`binomial` or `poisson`) and,
   per element, the trial count, the probability or rate and the result. The
   shim must change nothing else: with the same seed, every result channel
   must be identical with and without it. Dump the record and the result
   channels in the format below and convert them as the removed converters
   did.
4. **The draw-site check** below, before the new fixture is trusted.

## Fixture format

The harness wrote flat little-endian binary files plus a JSON manifest,
`meta.json`, and the converters read them with `readBin()`. That needed no
package on either side: the oracle's environment had no `pyarrow`, and base R
has no HDF5 or parquet reader. The committed `.rds` loads in one call.

**Replay dump** (`replay_*.rds`):

- `meta.json$layout` has one entry per array, keyed `calls/tick`,
  `calls/phase`, `calls/site`, `calls/kind`, `calls/offset`, `calls/length`,
  `values/n`, `values/param` and `values/result`, and
  `meta.json$results_layout` has one per result channel. Each entry gives the
  `file`, the `readBin()` arguments `what`, `n`, `size` and `signed`, and the
  array's `shape`. NumPy is row-major, so a 2-D array of shape `c(a, b)` is
  read into an R matrix of `b` rows and `a` columns and then transposed back
  to `a x b`; getting this backwards gives a plausible-looking transposed
  reference. A missing file or a short read is an error.
- The `calls/*` arrays have one entry per PRNG call. `phase`, `site` and
  `kind` are 0-based codes into `meta.json$codes$phase`, `$site_id` and
  `$kind`. `offset` (0-based) and `length` locate the call's elements in the
  `values/*` arrays.
- The `values/*` arrays have one entry per drawn element: `n`, the trial count
  (NaN for a Poisson draw), `param`, the probability or rate, and `result`.
  Results stay double, because Poisson results reach about 1e12, beyond
  `int32`.
- `meta.json` also holds `config_list`, the config the oracle ran (required,
  so a fixture never depends on a config file that could drift), and the run
  metadata: `label`, `components`, `config`, `seed`, `nticks`, `npatches`,
  `n_prng_calls`, `n_draw_elements`, `sites_covered`, `missing_channels`,
  `channels`, `coverage` (calls per oracle site) and `oracle` (the build table
  above).

The converter decoded the codes, translated each oracle site to the engine's
label through `.SIM_ORACLE_SITE_MAP` (an unmapped site stopped it), and saved
`list(calls, values, results, meta)` with `compress = "xz"`: `calls` with
`phase`, `site` and `kind` as strings, `results` as one array per channel in
the oracle's shape, and `meta` as the manifest without the two layouts.
`sim_read_fixture()` reads a fixture back and checks every site label against
the engine's registry.

**Tier A dump** (`tier_a_*.rds`): the same manifest, with one `layout` entry
per matrix: `pi_ij` (`npatches x npatches`) and `beta_jt_human`, `beta_jt_env`
and `delta_jt` (`nticks x npatches`), all float32 in the oracle. It was saved
as `list(matrices, meta)`, again with `config_list` required.

## Draw sites

The oracle records draw sites as Python `file:line`. `.SIM_ORACLE_SITE_MAP` in
`R/sim_fixture.R` maps each of the 22 active sites of the build above to the
engine's own label, and the tests check it against the engine's registry.
Those line numbers belong to that build: a recording from another version
needs the map re-derived first, and a converter must stop on a site the map
does not name rather than pair it with a neighbouring label.

The site list can be re-derived from the oracle source, in a clone of
`laser-cholera`:

```bash
git grep -n "model\.prng\." v0.16.1 -- 'src/laser/cholera/metapop/*.py' \
    | grep -v -E ':[0-9]+:[[:space:]]*#'
```

On 2026-12-12 this listed exactly the 22 `file:line` names in
`.SIM_ORACLE_SITE_MAP`. It checks the set of sites, not which engine label each
one carries: that pairing has to be checked call by call against the source.
The harness's `verify_draw_sites.py` re-derived the list and diffed it per
site against both R tables (it was not kept either), and the reason it existed
still applies. The first version of these tables was built by pairing an
ordered list of conceptual steps against an ordered list of line numbers: five
`infectious.py` labels ended up on the wrong line, one real site was missing
and one phantom site was invented, and because the two errors cancelled, the
**count still came to 22** and a count-based check passed. See CLAUDE.md
lesson #15.

## The oracle is single-precision, and where that is observable

`params.py` casts most parameters to `np.float32`, and the state arrays `W`,
`Lambda` and `Psi` are float32 too. The R port computes in double. Two
consequences, handled differently and deliberately:

**Where float32 reaches an integer, the port reproduces it.** `round(local_frac
* S_next)`, `round(sigma * progressing)`, `round(phi_1 * comp_doses)`,
`round(nu_*_jt[tick])`, `round(drawn / chi_eff)` and the two `epidemic_threshold`
comparisons all turn a float32 quantity into an integer. There, reproducing the
stored precision is not optional: an integer that differs by one decorrelates
the whole draw sequence. `.sim_f32()` in `R/sim_params.R` does the
round-trip, and the list of affected fields is documented at its definition.

**Where it reaches only a float, the port stays in double** and is the more
accurate of the two. `pi_ij` is the worked example: the oracle's haversine runs
entirely in float32 (`params.py` stores `latitude`/`longitude` as float32 and
`np.radians` of a float32 stays float32), which is why it needs a looser
tolerance than the other precomputed matrices.

`spatial_hazard` is the case where that choice costs the most, and it is worth
recording because the cause is not where it looks. Its own tolerance is 1e-3
against 1e-5 for every other float channel, but nothing in `derivedvalues.py`
is badly conditioned: it inherits the error from `beta_jt_human`. The
two-harmonic seasonal envelope `1 + a1 cos + b1 sin + a2 cos 2 + b2 sin 2`
passes close to zero in the low season, and evaluating it in float32 cancels to
a relative error of 7.0e-4 there. The hazard is linear in beta, so it picks up
the same 7.0e-4 — the two numbers agree to within one percent, which is what
identifies the source. `beta_jt_human` itself still passes at 1e-5 because its
near-zero cells sit under the `max|o|` floor; the hazard's do not, because
hazard magnitude tracks population and prevalence rather than beta.

The largest such difference is the environmental reservoir `W`, and it is the
only one that **feeds back**: the decay draw's rate is `delta_jt * W`, so W's
representation error re-enters as a draw parameter and accumulates. Over the
1,398-tick default config the drift reaches 1.07e8 absolute against a reservoir
of order 1e14 — about 1e-6 of the channel's own scale, exactly float32
accumulation size — which is why `environmental/decay` carries its own replay
tolerance in `.SIM_SITE_TOL`. Nothing integer depends on it: all 19 integer
channels are bit-identical over the full run.

## Known oracle quirk

A config whose `epidemic_peaks` list is **empty** crashes the oracle at
`params.py:584` (`dict_to_propertysetex` builds a column-less DataFrame and
then reads `.iso_code`). This bites when truncating the default config to a
window containing no peak. `laser-cholera` is read-only, so the two 60-tick
40-location fixtures use a window that contains peaks, and the single-location
(MOZ) fixture's config has no `epidemic_peaks` key at all: the harness deleted
it. The R engine must handle zero peaks gracefully regardless — nothing stops a
user configuring a short window.
