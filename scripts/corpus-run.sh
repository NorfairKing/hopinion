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
# Every number comes out of the rendered report or out of the repository's own
# text, because those are what a person reading a build log has. There is no
# counting flag on the tool to read instead.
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

# The rules this build makes, which is what the per-rule counts below are over.
# Asked of the tool rather than written here, so a rule added to the registry is
# counted without this script learning its name.
RULES=$("$HOPINION" list-rules | awk -F'\t' '$2 == "runs" { print $1 }')

for repo in "${REPOS[@]}"; do
  name="$(basename "$(cd "$repo" && pwd)")"
  echo "=== $name ==="

  start=$(date +%s.%N)
  out="$("$HOPINION" check "$repo" 2>&1)"
  status=$?
  end=$(date +%s.%N)

  echo "rules run: $(printf %s\\n "$RULES" | grep -c .)"
  for rule in $RULES; do
    echo "$rule: $(printf '%s\n' "$out" | grep -c "^\[error $rule\]" || true) findings"
  done

  # The repository's own text rather than a count from the tool: adoption debt is
  # the suppressions written with no reason of their own, and that is what they
  # say.
  debt=$(grep -rn "\[allow:" --include='*.hs' "$repo" 2>/dev/null | grep -c "pre-existing at adoption" || true)
  echo "adoption debt: $debt suppressions with the reason pre-existing at adoption"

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
