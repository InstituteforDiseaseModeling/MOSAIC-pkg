# hedgehog — Azure compute VM access

`hedgehog` is the Azure VM used for large MOSAIC calibration runs. This file documents how to
reach it and move results. **No secrets here** — just the access pattern. Keys live in `~/.ssh/`.

## Specs
- 120 cores, 448 GB RAM (Ubuntu).
- Good for large parallel `run_MOSAIC()` batches.

## Connection

| Field | Value |
|-------|-------|
| SSH alias | `hedgehog` (defined in `~/.ssh/config`) |
| User | `<vm-user>` |
| FQDN | `<vm-fqdn>` |
| Public IP | `<vm-ip>` (dynamic — can change on restart; prefer the FQDN) |
| Key | `~/.ssh/id_ed25519` |

The user name, DNS name and IP come from the team and are kept out of this public repo; the
commands here and `vm/pull_results.sh` use the alias:
```bash
ssh hedgehog
```

Prefer the **FQDN over the IP**: the VM is often deallocated/`TEMP`, and a dynamic public IP can
change on restart while the DNS name follows it.

`~/.ssh/config` block:
```sshconfig
Host hedgehog
  HostName <vm-fqdn>
  User <vm-user>
  IdentityFile ~/.ssh/id_ed25519
  AddKeysToAgent yes
  ServerAliveInterval 60
  ServerAliveCountMax 3
```

## Running R on hedgehog (the wrapper)
hedgehog is Ubuntu 20.04; its system `libstdc++` lacks `GLIBCXX_3.4.29`, which compiled modules in
the Python env (built against conda-forge's newer libstdc++) need. **Always run R through the
wrapper**, which `LD_PRELOAD`s a modern libstdc++:
```bash
~/bin/r-mosaic-Rscript script.R     # batch
~/bin/r-mosaic-R                     # interactive
```
Under plain `Rscript`/`R` those modules can fail to import, and `check_dependencies()` reports
"BROKEN". Simulation and calibration import no Python, so only the suitability model is exposed.

Regenerate the wrappers with the tracked `vm/make_wrappers.sh` (`bash vm/make_wrappers.sh`), which
serves both VMs — every `LD_PRELOAD` is `[ -f ]`-guarded, so the dugong-only libexpat/libssl
preloads are inert here. It also passes `--max-connections=512`, lifting R's 128-slot connection
table. hedgehog does **not** need that for calibration (120 cores -> `n_cores = 118` sits under the
~125-worker default ceiling); it is there so both VMs behave identically and so a future larger
box, or a wider ensemble, does not silently lose workers.
Invoke the wrapper **normally** — the shebang was repaired on 2026-06-16, so no `bash` prefix is
needed. (Historically a hand-edited copy of `r-mosaic-Rscript` had an indented shebang, which made
the kernel fall back to `/bin/sh`/dash and fail with `Syntax error: "(" unexpected`; the setup
scripts now guard against this. If you ever see that error, check `head -1 ~/bin/r-mosaic-Rscript`
is `#!/usr/bin/env bash` at column 0, or prefix `bash` as a stop-gap.)

## Results layout
- Home: `~` (`/home/<vm-user>/`)
- Calibration results: `~/MOSAIC/output/individual/*.tar.gz`
- `vm/launch_mosaic.R` and `vm/launch_mosaic_individual.R` print the exact `scp` pull commands.

## Pulling results
Use the helper (runs from the repo root):
```bash
vm/pull_results.sh              # pull ALL *.tar.gz to ./output/individual
vm/pull_results.sh ZWE ZMB      # pull specific ISO3 archives
vm/pull_results.sh --list       # list remote archives, download nothing
vm/pull_results.sh --dest ~/r   # custom local destination
```
Or by hand:
```bash
scp hedgehog:~/MOSAIC/output/individual/ZWE.tar.gz .
```

## Long-running jobs
A multi-hour calibration MUST survive an SSH disconnect. Two options:

- **`nohup` + logfile (default for scripted/agent launches)** — detach fully and capture all output:
  ```bash
  ssh hedgehog
  nohup ~/bin/r-mosaic-Rscript ~/launch_mosaic.R </dev/null >run.log 2>&1 &
  tail -f run.log        # monitor; safe to Ctrl-C and re-tail / re-connect
  ```
- **`tmux` (interactive humans)** — keep a live session you can reattach:
  ```bash
  ssh hedgehog
  tmux new -s mosaic      # detach: Ctrl-b d   |   reattach later: tmux attach -t mosaic
  ```

## Troubleshooting
- **`Permission denied (publickey)` after it used to work** → the VM was likely redeployed (fresh
  host key + wiped `authorized_keys`). Log in with your password, then re-register the key **from
  your Mac** (not from the VM):
  ```bash
  ssh-copy-id -i ~/.ssh/id_ed25519.pub hedgehog
  ```
- **VM deallocated / not reachable** → start it (needs a current `az login`):
  ```bash
  az vm start -g <resource-group> -n hedgehog
  az vm list-ip-addresses -n hedgehog -o table   # confirm the (possibly new) IP
  ```
