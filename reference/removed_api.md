# Removed MOSAIC functions and arguments

Names that MOSAIC used to export or accept and no longer does. Each
raises an error saying what it was and what to use instead.

## Usage

``` r
lock_python_env(...)
```

## Arguments

- ...:

  Ignored; present only so the stub accepts any old call shape.

## Details

Nothing is silently absorbed. The alternative – accepting an argument or
a name and quietly doing something else – is precisely the failure mode
of CLAUDE.md lesson \#13, where a back-compat shim silently reverted
user settings to defaults for fifteen versions with no warning. A loud
error is cheaper than a deprecation cycle and far safer than silence.

**Arguments.**
[`run_MOSAIC()`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/run_MOSAIC.md)
and
[`run_simulation()`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/run_simulation.md)
stop with an explanation when given `dask_spec` (simulations run on the
local R parallel cluster), `py_module`, `visualize`, `pdf` or `outdir`
(the engine is pure R and writes no files of its own), and with an
"unknown argument" error for any other name passed through `...`.

**Functions.** `lock_python_env()` stops and points to
[`attach_mosaic_env`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/attach_mosaic_env.md)
and
[`check_dependencies`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/check_dependencies.md).
