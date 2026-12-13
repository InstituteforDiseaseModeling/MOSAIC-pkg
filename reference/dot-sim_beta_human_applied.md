# Human transmission rate the engine applies

`HumanToHuman` computes its force of infection as
`beta_jt_human * I^alpha_1 / N^alpha_2` and clamps a negative value at
zero. The other two factors are never negative, so the clamp binds
exactly where `beta_jt_human` is negative, and the rate in effect is
`max(beta_jt_human, 0)`. The force of infection itself is computed from
the raw matrix as before; this function gives the rate it implies.

## Usage

``` r
.sim_beta_human_applied(beta, mode)
```

## Arguments

- beta:

  A `beta_jt_human` matrix, in either orientation.

- mode:

  Engine mode: `"rng"`, `"replay"` or `"expected"`.

## Value

`beta` with negative cells set to zero, or `beta` unchanged in
`"replay"` mode. Non-negative cells are returned unchanged, bit for bit.

## Details

In `"rng"` and `"expected"` mode the result channel `beta_jt_human` and
the spatial hazard
([`sim_phase_derived_values()`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/sim_derived.md))
use this rate, so neither carries the negative values of a seasonal
envelope that dips below zero; the spec's hazard lies in \[0, 1\], which
a negative rate breaks. `"replay"` returns the raw envelope, as
laser-cholera does (see `.SIM_RNG_ONLY_CORRECTIONS`).
