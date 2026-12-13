---
name: feedback-public-repo-machine-details
description: MOSAIC-pkg is PUBLIC, so tracked .claude/ and CLAUDE.md carry no VM IP, DNS name or user and no home paths; agents keep pasting absolute paths into memory notes, so every audit runs the leak grep
metadata:
  type: feedback
---

Tracked AI context in MOSAIC-pkg (PUBLIC per `gh repo view`) names no VM IP, DNS name or user, no
admin-server address and no home directory. Skills use the ssh aliases (`dugong`, `hedgehog`,
`dugong-admin`) and `vm/dugong_power.sh`. Memory notes write `~/MOSAIC/...` plus the machine
("local laptop", "on dugong"). The real values live in each user's `~/.ssh/config`. The owner's copy is
`MOSAIC-notes/infra/VMS.md`, which stays on the laptop because MOSAIC-notes is not a git repo.

**Why:** the owner approved the scrub on 2026-12-12 (SHARING.md S6). Before it, the dugong IP and the
VM user appeared in two skills, a swe note and the swe index. Another 17 notes across six agents' stores
held laptop or VM home paths. All this broke a rule that `.claude/agent-memory/README.md` already stated
("absolute local paths or machine-specific details"). The prose rule did not stop it: agents copy the
absolute path a tool showed them.

**How to apply:** in every audit, run
`git grep -nE "/Users/[A-Za-z0-9._-]+/|/home/[A-Za-z0-9._-]+/|(^|[^0-9.])([0-9]{1,3}[.]){3}[0-9]{1,3}([^0-9.]|$)|[.]azure[.]com" -- .claude CLAUDE.md`
and then grep for the VM user name taken from `~/.ssh/config`. Never write that name into a tracked
file. Expect no hits; treat any hit as WARN. Bare aliases are fine. A deterministic check
(`bootstrap.sh check`, or the warn-only CI of SHARING S6) is better than adding prose. Related:
[[feedback-skill-refs-must-be-on-branch]].
