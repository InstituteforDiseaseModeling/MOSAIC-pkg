#!/bin/sh
# =============================================================================
# run_matrix.sh -- interleaved multi-arm benchmark driver.
#
# Runs every arm inside every block, rotating arm order between blocks, so that
# thermal drift and background load fall on all arms equally. Blocking by arm
# instead (all of arm A, then all of arm B) confounds the comparison with
# machine drift: measured drift on an identical binary reached 7.8% over 20
# minutes, which is larger than most effects worth tracking.
#
#   sh inst/bench/run_matrix.sh [out.csv] [n_blocks] [arm ...]
#
# An arm is "name:library[:source]": the label written to the ledger, the
# library holding the MOSAIC to measure, and optionally the git checkout that
# library was installed from (its commit is recorded as git_sha). No field may
# contain a space or a colon. The arms are the arguments after n_blocks; with
# none, the space-separated list in the environment variable BENCH_ARMS; with
# neither, a single arm "installed": the library that library(MOSAIC) loads
# from, with no source. out.csv defaults to bench_matrix.csv in the working
# directory (the ledger summarise.R reads by default) and is truncated first;
# n_blocks defaults to 4. Block b starts at arm (b - 1) mod n_arms, so every
# n_arms blocks each arm runs once in each position.
# =============================================================================
set -e
OUT=${1:-bench_matrix.csv}
NB=${2:-4}
if [ $# -gt 2 ]; then shift 2; else set --; fi
HERE=$(cd "$(dirname "$0")" && pwd)
RUN="$HERE/run_bench.R"

case $NB in
  ''|*[!0-9]*) echo "run_matrix.sh: n_blocks must be a positive integer, not '$NB'" >&2; exit 1 ;;
esac
if [ "$NB" -lt 1 ]; then
  echo "run_matrix.sh: n_blocks must be a positive integer, not '$NB'" >&2; exit 1
fi

if [ $# -gt 0 ]; then
  ARMS="$*"
elif [ -n "${BENCH_ARMS:-}" ]; then
  ARMS=$BENCH_ARMS
else
  LIB=$(Rscript -e 'cat(dirname(find.package("MOSAIC")))') || {
    echo "run_matrix.sh: MOSAIC is not installed; name the arms to measure" >&2; exit 1
  }
  ARMS="installed:$LIB"
fi

# Check every arm before the first run, so a mistyped library fails now rather
# than leaving one arm without rows in every block.
NARM=0
for spec in $ARMS; do
  arm=$(echo "$spec" | cut -d: -f1)
  lib=$(echo "$spec" | cut -d: -f2)
  case $spec in *:*) ;; *) lib="" ;; esac
  if [ -z "$arm" ] || [ -z "$lib" ] || [ ! -d "$lib" ]; then
    echo "run_matrix.sh: arm '$spec' is not name:library[:source] with an existing library" >&2
    exit 1
  fi
  NARM=$((NARM + 1))
done
if [ "$NARM" -eq 0 ]; then echo "run_matrix.sh: no arms given" >&2; exit 1; fi

: > "$OUT"
b=1
while [ "$b" -le "$NB" ]; do
  k=$(( (b - 1) % NARM ))
  FRONT=""; BACK=""; i=0
  for spec in $ARMS; do
    if [ "$i" -lt "$k" ]; then BACK="$BACK $spec"; else FRONT="$FRONT $spec"; fi
    i=$((i + 1))
  done
  for spec in $FRONT $BACK; do
    arm=$(echo "$spec" | cut -d: -f1)
    lib=$(echo "$spec" | cut -d: -f2)
    src=$(echo "$spec" | cut -d: -f3)
    echo "--- block $b / arm $arm ---"
    Rscript "$RUN" --lib="$lib" --arm="$arm" --src="$src" --block="$b" --out="$OUT" \
      2>&1 | grep -E "min=|SKIP|FAIL|rows" || true
  done
  b=$((b + 1))
done
echo "matrix complete -> $OUT"
