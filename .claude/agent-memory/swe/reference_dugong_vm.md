---
name: reference-dugong-vm
description: dugong Azure compute VM — second large MOSAIC run host (176c/1.5TiB, Ubuntu 24.04, deallocated when idle; start/stop via vm/dugong_power.sh); where its skill/docs/setup live and the libexpat-wrapper trap
metadata:
  type: reference
---

**dugong** is the second large Azure compute VM for MOSAIC calibration (alongside
[[project_hedgehog_run_infra]]). Provisioned + brought to laser-cholera 0.16.0 in
the 2026-06-22/23 thread.

- **ssh dugong** — key `~/.ssh/id_ed25519`; the alias is **IP-pinned** (no DNS/PTR resolves; the IP
  has survived deallocate/start so far). IP and user are kept out of this public repo: they live in
  `~/.ssh/config` (owner's copy: `MOSAIC-notes/infra/VMS.md`, laptop only).
  **Deallocated when idle** (since 2026-11-23): `vm/dugong_power.sh status|up|down` drives the admin
  server's `./dugongup` / `./dugongdown` (alias `dugong-admin`, key login). Timeout = deallocated;
  up but key refused = redeploy → `ssh-copy-id` from the Mac.
- **176 cores / 1.5 TiB RAM, Ubuntu 24.04.** Bigger than hedgehog (120c/448GB).
- **R wrapper is mandatory: `~/bin/r-mosaic-Rscript` / `~/bin/r-mosaic-R`.** Reason is
  **libexpat** (NOT hedgehog's GLIBCXX): bare `Rscript` → PSOCK workers die with
  `undefined symbol: XML_SetAllocTrackerActivationThreshold`. `check_dependencies()`
  passes WITHOUT the wrapper (skips the laser worker path), which masks the bug.
- **Backend:** local PSOCK only. The Coiled hybrid path (once validated here as a Dask client,
  see [[project_coiled_dugong_client_validated]]) was REMOVED from the package in the
  laser-to-R migration; `dask_spec` / `check_coiled_workspace()` / `mosaic_dask_presets()` now hard-error.
- **Results:** `~/MOSAIC/output/<DIR>/`; tar then `scp`, or `HEDGEHOG_HOST=dugong
  vm/pull_results.sh` (the helper is parameterized — works for dugong unchanged).

**Where the resources live (mirrors hedgehog):**
- Agent skill: `.claude/skills/dugong-run/SKILL.md` (registered in `.claude/agents/README.md`
  + named in `MOSAIC-pkg/CLAUDE.md`).
- Canonical doc: `vm/DUGONG.md`.
- Provisioning scripts (built this node; laptop only, gitignored): `claude/dugong_setup/`
  (`install_dugong*.sh`, `build_venv_dugong.sh`, `smoke_dugong.R`). The wrapper generator is the
  tracked `vm/make_wrappers.sh`, which supersedes `make_wrappers_dugong.sh`.
- Shared `vm/` helpers (host-agnostic): `launch_mosaic.R`, `launch_mosaic_individual.R`,
  `pull_results.sh`, `presets.R`.

**Provisioning gotchas (from DUGONG.md):** conda must be conda-forge-only (`~/.condarc`
`default_channels:[conda-forge]` + `channel_priority: strict`) or `install_dependencies()`
dies on the Anaconda commercial ToS; build `fs`/`sensitivity`/`shiny` with
`USE_BUNDLED_LIBUV=1` (no `libuv1-dev`, sudo needs a password); `rjags`/`mobility` are
Suggests-only so MOSAIC installs without JAGS.

Engine bump recipe (no full rebuild): `pip install --no-deps --force-reinstall <wheel-url>`
into `~/.virtualenvs/r-mosaic`.
