#!/usr/bin/env bash
# Run hopinion over the real repositories and print what it found.
#
# This is a permanent feedback loop over the built tool rather than a planning
# artifact, which is why it lives here and not under plan/. It is a script and
# not a test because it depends on repositories outside the flake.
#
# It is also what gates a check from written to shipped: a number here is either
# explained in plan/context.md or it is a hopinion bug.
#
# Usage: scripts/corpus-run.sh [repo ...]

set -uo pipefail
cd "$(dirname "$0")/.."

REPOS=("$@")
if [ "${#REPOS[@]}" -eq 0 ]; then
  REPOS=(/home/syd/src/nix-ci9 /home/syd/src/sydtest /home/syd/src/centjes .)
fi

HOPINION="${HOPINION:-}"
if [ -z "$HOPINION" ]; then
  HOPINION="$(cabal list-bin -v0 hopinion)" || {
    echo "Build hopinion first, or set HOPINION to its path." >&2
    exit 1
  }
fi

for repo in "${REPOS[@]}"; do
  name="$(basename "$(cd "$repo" && pwd)")"
  echo "=== $name ==="

  start=$(date +%s.%N)
  out="$("$HOPINION" check "$repo" --stats 2>&1)"
  status=$?
  end=$(date +%s.%N)

  # Findings by rule and what was not read, both from --stats, so that a module
  # nothing ran over is visible rather than mistaken for a module with nothing
  # wrong in it.
  printf %s\\n "$out" | grep -E "^(rules run|[A-Za-z]+: [0-9]+ findings|modules not read|adoption debt)"

  failures=$(printf '%s\n' "$out" | grep -c '^\[error HOPINION_FAILED\]' || true)
  unused=$(printf '%s\n' "$out" | grep -c '^\[error UNUSED_SUPPRESSION\]' || true)
  echo "tool failures: $failures"
  echo "unused suppressions: $unused"
  echo "exit code: $status"
  printf 'wall clock: %.2fs\n' "$(echo "$end - $start" | bc)"

  # A tool failure is a different thing from a finding: it means hopinion could
  # not tell, which is what a parse failure or a missing fact file produces.
  # Every module of the corpus must be readable, so any failure fails this run.
  if [ "$failures" != 0 ]; then
    echo "FAIL: hopinion could not read part of $name"
    EXIT=1
  fi
  echo
done

exit "${EXIT:-0}"
