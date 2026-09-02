#!/usr/bin/env bash
# The README's rule table against the rules the tool actually runs.
#
# The README is what somebody adopting hopinion reads first, so the one claim in
# it that goes stale on its own is held here instead of by proofreading: a rule
# added to the registry, removed from it, or pointed at a different guide fails
# this until the table says so too.
#
# The tool is asked rather than the source read, so this checks what a build of
# hopinion does and not what its registry appears to say.
#
# Usage: scripts/check-readme.sh [path-to-hopinion]
# Exit 0 when they agree. Every failure names what disagrees.

set -uo pipefail
cd "$(dirname "$0")/.."

FAIL=0
fail() { printf 'FAIL  %s\n' "$1"; FAIL=1; }
ok() { printf 'ok    %s\n' "$1"; }

HOPINION="${1:-}"
if [ -z "$HOPINION" ]; then
  HOPINION="$(cabal list-bin -v0 hopinion)" || {
    echo "Build hopinion first, or pass its path." >&2
    exit 1
  }
fi

# Rule and level, which is what the table claims about each one. list-rules
# writes a tab-separated row per rule, whatever this run makes of it.
"$HOPINION" list-rules | awk -F'\t' '{print $1"\t"$3}' | sort > /tmp/check-readme-tool.$$

# The backticked id in the first column and the backticked guide in the second,
# from the rows of the one table in the README that has three columns.
awk -F'|' '
  NF >= 4 && $2 ~ /^ *`[A-Za-z]+` *$/ {
    id = $2; gsub(/[ `]/, "", id)
    level = $3; gsub(/[ `]/, "", level)
    print id"\t"level
  }
' README.md | sort > /tmp/check-readme-doc.$$

if [ ! -s /tmp/check-readme-doc.$$ ]; then
  fail "README.md has no rule table to check, so nothing here is held to anything"
else
  missing=$(comm -23 /tmp/check-readme-tool.$$ /tmp/check-readme-doc.$$ | tr '\t' ' ' | tr '\n' ';')
  extra=$(comm -13 /tmp/check-readme-tool.$$ /tmp/check-readme-doc.$$ | tr '\t' ' ' | tr '\n' ';')
  [ -n "$missing" ] && fail "the tool runs rules the README does not list, or lists at another level: $missing"
  [ -n "$extra" ] && fail "the README lists rules the tool does not run, or at another level: $extra"
  [ -z "$missing" ] && [ -z "$extra" ] &&
    ok "the README's rule table is the rules this build runs at the levels it runs them ($(wc -l < /tmp/check-readme-tool.$$) rules)"
fi

# Every command the README names, against the ones the tool's own help lists.
#
# Asked of the help rather than by running each one: an unknown command with
# --help exits 0, because the help short-circuits before anything validates the
# command, so probing that way says yes to a name that is gone.
"$HOPINION" --help 2>&1 | awk '
  /^Available commands:/ { inside = 1; next }
  inside && /^  [a-z]/ { print $1 }
  inside && /^[^ ]/ { inside = 0 }
' | sort -u > /tmp/check-readme-commands.$$

# An invocation rather than the word in a sentence: either a line of a code
# block, or backticked inline. "adopting hopinion does not" is prose.
{
  grep -oE '^hopinion [a-z][a-z-]*' README.md
  grep -oE '`hopinion [a-z][a-z-]*' README.md | tr -d '`'
} | awk '{print $2}' | sort -u > /tmp/check-readme-named.$$

for command in $(cat /tmp/check-readme-named.$$); do
  if grep -qx "$command" /tmp/check-readme-commands.$$; then
    ok "hopinion $command is a command the README names and this build lists"
  else
    fail "the README names 'hopinion $command', which this build does not list as a command"
  fi
done

rm -f /tmp/check-readme-commands.$$ /tmp/check-readme-named.$$

rm -f /tmp/check-readme-tool.$$ /tmp/check-readme-doc.$$

if [ "$FAIL" = 0 ]; then
  echo
  echo "check-readme: consistent"
else
  echo
  echo "check-readme: INCONSISTENT"
fi
exit "$FAIL"
