# dugong — Azure compute VM access

`dugong` is a large Azure VM for MOSAIC calibration runs, **deallocated when idle** and started for
a run (see "Start and stop" below). This file documents how to reach it and move results. **No
secrets here** — keys live in `~/.ssh/`.

Unlike `hedgehog` (see `vm/HEDGEHOG.md`), dugong
runs **Ubuntu 24.04** — so the *GLIBCXX* problem does not apply. BUT a **libexpat** mismatch still
requires the `r-mosaic-*` LD_PRELOAD wrapper (see "Running R on dugong" below): always run MOSAIC via
`~/bin/r-mosaic-Rscript`, not bare `Rscript`.

## Specs
- **176 cores, 1.5 TiB RAM** (Ubuntu 24.04.2 LTS). ~936 GB free on `/`.
- Much larger than hedgehog (120 cores / 448 GB) — good for big multi-country or full-metapop batches.

## Connection

| Field | Value |
|-------|-------|
| SSH alias | `dugong` (defined in `~/.ssh/config`) |
| User | `<vm-user>` |
| Public IP | `<vm-ip>` (no FQDN/PTR resolves; unchanged over 3 deallocate/start cycles, 2026-11-23) |
| Key | `~/.ssh/id_ed25519` |

The user name and IP come from the team and are kept out of this public repo; the commands here and
`vm/dugong_power.sh` use the alias:
```bash
ssh dugong
```

No DNS name resolves for dugong (the `*.cloudapp.azure.com` guess is NXDOMAIN and there is no PTR),
so the SSH config is keyed on the **IP**. It has survived deallocation so far; if it ever changes,
`vm/dugong_power.sh up` will start dugong but SSH will not answer — update `HostName` in your
`~/.ssh/config`. If a DNS name is later assigned, prefer it over the raw IP.

`~/.ssh/config` block:
```sshconfig
Host dugong
  HostName <vm-ip>
  User <vm-user>
  IdentityFile ~/.ssh/id_ed25519
  AddKeysToAgent yes
  ServerAliveInterval 60
  ServerAliveCountMax 3
```

## Start and stop
dugong is started and deallocated through an admin server that holds the Azure login, by its scripts
`./dugongup` (`az vm start`) and `./dugongdown` (`az vm deallocate`) in your home directory there.
Use the tracked wrapper, which checks every step:
```bash
vm/dugong_power.sh status          # exit 0 up, 1 not reachable
vm/dugong_power.sh up              # ~2.3 min to start, then waits for SSH
vm/dugong_power.sh down            # refuses (exit 2) while any R process runs or anyone is logged in
```
**dugong is billed for every hour it runs, busy or idle: stop it as soon as your work is done**
(after pulling results), and never leave it running unused. Whoever starts it, person or agent, stops
it, or hands that on explicitly.

It needs a second alias, `dugong-admin`, in `~/.ssh/config` with key login. The admin server's
address and your user there come from the team and are kept out of this public repo. Details,
failure modes and the troubleshooting table: `.claude/skills/dugong-run/SKILL.md` §0b and §8. Do not
use the `dugongup` / `dugongdown` on the admin server's PATH: they are a broken earlier install.

## Running R on dugong — use the `r-mosaic-*` wrapper
dugong is Ubuntu 24.04 with a modern `libstdc++`, so the **GLIBCXX** problem hedgehog has does NOT
apply. HOWEVER there is a separate **libexpat** trap: R links the older *system* `libexpat`
(`1.9.1`) at startup, so when reticulate later imports the conda env's `pyexpat` (built against the
venv's `libexpat 1.12.1`) the loader reuses the already-loaded system copy and PSOCK workers die with
`undefined symbol: XML_SetAllocTrackerActivationThreshold`. Only `LD_PRELOAD` of the venv libexpat
fixes it. So **always run MOSAIC via the wrapper**:
```bash
~/bin/r-mosaic-Rscript script.R     # batch
~/bin/r-mosaic-R                     # interactive
```
The wrapper `LD_PRELOAD`s the venv `libexpat.so.1` (and `libstdc++.so.6`, harmless here), sets
`R_LIBS_USER=~/R/library` and `RETICULATE_PYTHON`. `check_dependencies()` and TensorFlow-only work
pass without it, which masks the problem — use the wrapper anyway. Simulation and calibration import
no Python, so the conflict can only reach the TensorFlow psi path. Recreate the wrapper with the
tracked `vm/make_wrappers.sh` (`bash vm/make_wrappers.sh` on the VM) if lost.

The wrapper ALSO passes `--max-connections=512`. R fixes its connection table at startup (128 slots,
3 for stdin/stdout/stderr) and each PSOCK worker holds one, so a default R build caps a cluster at
~125 workers however many cores the box has — measured on dugong, `n_cores = 170` silently became
**123** for calibration and the ensemble cluster threw outright. The option is startup-only, so it
has to come from the wrapper; bare `Rscript` costs ~28% of the machine without erroring. A later
flag still wins if you need a different value.

The MOSAIC R package installs to the user library `~/R/library` (set via `~/.Renviron`
`R_LIBS_USER`). conda lives at `~/miniconda`; the MOSAIC Python env is the conda env
`~/.virtualenvs/r-mosaic` built by `MOSAIC::install_dependencies()`.

## Updating MOSAIC on dugong
The repo is public, so no GITHUB_PAT is needed. Run via the wrapper (`~/bin/r-mosaic-R`):
```r
.libPaths(c("~/R/library", .libPaths()))
remotes::install_github("InstituteforDiseaseModeling/MOSAIC-pkg",
                        ref = "main", upgrade = "never", force = TRUE, lib = "~/R/library")
MOSAIC::install_dependencies(force = TRUE)   # rebuilds ~/.virtualenvs/r-mosaic from inst/python/environment.yml
```
NOTE: `install_dependencies()` needs conda configured for **conda-forge only** (see Provisioning
gotchas) or it dies on the Anaconda commercial-channel ToS.

## Results layout
- Home: `~` (`/home/<vm-user>/`)
- Calibration results: `~/MOSAIC/output/<DIR>/` (`1_inputs/`, `2_calibration/`, `3_results/`).
- `vm/pull_results.sh` only **fetches** a pre-existing `*.tar.gz` — it does NOT compress. For a plain
  `run_MOSAIC`, tar first then pull (see hedgehog notes); set `HEDGEHOG_REMOTE_DIR` if not using the
  `individual/` layout.

## Pulling results
```bash
ssh dugong 'tar -czf ~/MOSAIC/output/MOZ.tar.gz -C ~/MOSAIC/output MOZ'
scp dugong:~/MOSAIC/output/MOZ.tar.gz ./output/
```

## Long-running jobs
A multi-hour calibration MUST survive an SSH disconnect:
- **`nohup` + logfile (default for scripted/agent launches):**
  ```bash
  ssh dugong
  nohup ~/bin/r-mosaic-Rscript ~/launch_mosaic.R </dev/null >run.log 2>&1 &
  tail -f run.log
  ```
- **`tmux` (interactive humans):** `tmux new -s mosaic` (detach Ctrl-b d; reattach `tmux attach -t mosaic`).

## Backend
`run_MOSAIC()` runs its simulations on a local PSOCK cluster, and `control$parallel$n_cores` sets its
size. dugong has 176 cores / 1.5 TiB, so you can run very wide (the wrapper's
`--max-connections=512`, above, is what lets a cluster go past ~125 workers).

## Troubleshooting
- **`ssh dugong` times out** → dugong is deallocated (normal when idle): `vm/dugong_power.sh up`.
- **`Permission denied (publickey)` after it worked** → VM redeployed (fresh host key + wiped
  `authorized_keys`). Re-register the key **from your Mac**: `ssh-copy-id -i ~/.ssh/id_ed25519.pub dugong`.
- **`check_dependencies()` reports a Python problem** → rebuild the env via the wrapper:
  `~/bin/r-mosaic-Rscript -e 'MOSAIC::install_dependencies(force = TRUE)'` (uses the existing `~/miniconda`).
- **PSOCK workers die with `undefined symbol: XML_SetAllocTrackerActivationThreshold`** → ran via bare
  `Rscript`. Use `~/bin/r-mosaic-Rscript` (libexpat preload).

## Provisioning gotchas (fresh-install lessons, 2026-06-22)
The install scripts that produced a working node (`install_dugong*.sh`, `build_venv_dugong.sh`,
`make_wrappers_dugong.sh`, `smoke_dugong.R`) are kept with the owner's private VM notes, outside
the repository. Three traps, all resolved:
1. **`fs` 2.1.0 needs libuv** (`uv.h`); dugong lacks `libuv1-dev` and **sudo needs a password**. Build
   `fs` (and its dependents `dtwclust`←`sensitivity`, `shiny`/`ggExtra`) with `export
   USE_BUNDLED_LIBUV=1`. `sensitivity` is a hard Import, so this blocks MOSAIC itself.
2. **conda 26.x ToS block** on Anaconda default channels. Fix (ToS-free, org-clean): write `~/.condarc`
   with `channels: [conda-forge]` AND **`default_channels: [conda-forge]`** + `channel_priority:
   strict`. `nodefaults` alone is NOT enough — conda keeps a built-in `defaults`→repo.anaconda.com.
3. **`rjags`/`mobility` fail** (no JAGS) but are Suggests-only, so MOSAIC still installs. Install JAGS
   (`sudo apt install jags`) only if you need the `mobility` tools.
