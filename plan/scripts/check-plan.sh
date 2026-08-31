#!/usr/bin/env bash
# Consistency checks over the hopinion design documents.
#
# The plan is the deliverable, so the plan gets a feedback loop. This asserts the
# documents agree with each other and with the committed corpus data, so a change
# to one cannot silently contradict another.
#
# Exit 0 when consistent. Every failure names the file and what disagrees.

set -uo pipefail
cd "$(dirname "$0")/../.."   # repo root

FAIL=0
fail() { printf 'FAIL  %s\n' "$1"; FAIL=1; }
ok()   { printf 'ok    %s\n' "$1"; }

P=plan
TRIAGE=$P/rule-triage.md
SURVEY=$P/corpus/survey.tsv

# The rules a build of the tool runs, for the checks that have to tell a rule
# that shipped from a name nobody chose. Optional: without it those checks fall
# back to the triage alone, which is what a run outside the dev shell gets.
HOPINION="${1:-}"
if [ -z "$HOPINION" ]; then
  HOPINION="$(cabal list-bin -v0 hopinion 2>/dev/null)" || HOPINION=""
fi

# README.md stays at the repo root: it is the entry point and survives the
# eventual deletion of plan/. Everything else is planning material.
DOCS=(README.md $P/context.md $P/rule-triage.md $P/plan.md $P/modularity.md)

# The standards live in home-manager, not in this repo, so references to them are
# expected to be unresolvable here.
GUIDES='^(comments|common-issues|feedback-loops|haskell-style|marginalia|nix-ci|nix-style|process|security|tagref|testing)\.md$'

# A rule id is PascalCase now, so its shape alone does not distinguish it from
# a type name. Anchoring on the area prefixes keeps the reference check able to
# catch a typo or a rename while leaving a backticked type name alone.
ID='(NixCi|Agent|Comment|Hs|Loops|Marg|Nix|Proc|Prose|Security|Sync|Tagref|Test)[A-Z][A-Za-z0-9_]*'

# 1. Every document exists, and every intra-repo reference resolves. A document may
# name a sibling by bare filename, so try both the root and the plan directory.
for d in "${DOCS[@]}"; do
  [ -f "$d" ] || fail "missing document: $d"
done
missing_refs=0
for d in "${DOCS[@]}"; do
  while IFS= read -r ref; do
    printf '%s\n' "$ref" | rg -qN -e "$GUIDES" && continue
    [ -f "$ref" ] || [ -f "$P/$ref" ] || [ -f "$(dirname "$d")/$ref" ] || {
      fail "$d references non-existent $ref"; missing_refs=1; }
  done < <(rg -oN -e '\b[a-z-]+\.md\b' "$d" | sort -u)
done
[ "$missing_refs" = 0 ] && ok "all intra-repo document references resolve"

# 2. Rule ids are unique and well-formed. Only the six-column rows are rule rows;
# the legend tables have two columns and must not be checked as ids.
rule_rows() { awk -F'|' 'NF>=7 && /^\| `/ {id=$2; gsub(/[ `]/,"",id); print id}' "$TRIAGE"; }
ids=$(rule_rows | sort)
dupes=$(printf '%s\n' "$ids" | uniq -d)
if [ -n "$dupes" ]; then fail "duplicate rule ids: $(echo "$dupes" | tr '\n' ' ')"
else ok "rule ids are unique ($(printf '%s\n' "$ids" | wc -l) rows)"; fi

malformed=$(rule_rows | rg -vN -e "^($ID|NixCi\\*)$" | tr '\n' ' ')
if [ -n "$malformed" ]; then fail "malformed rule ids: $malformed"
else ok "all rule ids are well-formed"; fi

# 3. The bucket counts in the prose match the table.
counted=$(awk -F'|' 'NF>=7 && /^\| `/ {b=$4; gsub(/[ `]/,"",b); if (b~/^[ABCDX]$/) c[b]++}
  END {printf "%s %s %s %s %s %s", c["A"], c["B"], c["C"], c["D"], c["X"],
       c["A"]+c["B"]+c["C"]+c["D"]+c["X"]}' "$TRIAGE")
read -r cA cB cC cD cX cTot <<<"$counted"
stated_tot=$(rg -oN -e '^\| \*\*Total\*\* \| \*\*([0-9]+)\*\*' -r '$1' "$TRIAGE")
if [ "$cTot" != "$stated_tot" ]; then
  fail "rule-triage.md states $stated_tot total rules, table has $cTot"
else ok "stated total ($stated_tot) matches the table"; fi

badbucket=0
for pair in "A $cA" "B $cB" "C $cC" "D $cD" "X $cX"; do
  set -- $pair
  stated=$(rg -oN -e "^\| \`$1\` [a-z ]+ \| ([0-9]+) \|" -r '$1' "$TRIAGE")
  if [ "$stated" != "$2" ]; then fail "bucket $1: prose says $stated, table has $2"; badbucket=1; fi
done
[ "$badbucket" = 0 ] && ok "all five bucket counts match the table"

enf=$((cB + cC))
stated_enf=$(rg -oN -e '^([0-9]+) rules \(`B` plus `C`\) are still to be enforced' -r '$1' "$TRIAGE")
if [ "$stated_enf" != "$enf" ]; then
  fail "rule-triage.md says $stated_enf enforceable, buckets give $enf"
else ok "enforceable count ($enf) matches B plus C"; fi

# 4. Tier counts, and the three documents that restate them.
tiers=$(awk -F'|' 'NF>=7 && /^\| `/ {b=$4; gsub(/[ `]/,"",b); t=$5; gsub(/[ `]/,"",t);
  if (b=="B"||b=="C") c[t]++} END {printf "%s %s %s %s %s", c["layout"],
  c["config"], c["syntax"], c["comment"], c["project"]}' "$TRIAGE")
read -r tL tCfg tS tCm tP <<<"$tiers"
stated_tiers=$(rg -oN -e 'Tier split: ([0-9]+) `layout` and ([0-9]+) `config`, ([0-9]+) `syntax` and ([0-9]+) `comment`,' -r '$1 $2 $3 $4' "$TRIAGE")
if [ "$stated_tiers" != "$tL $tCfg $tS $tCm" ]; then
  fail "tier split prose says [$stated_tiers], table gives [$tL $tCfg $tS $tCm]"
else ok "tier split matches the table"; fi


# 5. The corpus data exists and covers both repos.
if [ ! -s "$SURVEY" ]; then fail "$SURVEY is missing or empty"
else
  rows=$(wc -l < "$SURVEY")
  [ "$rows" -gt 50 ] || fail "$SURVEY has only $rows rows, expected 50+"
  ok "$SURVEY present ($rows rows)"
  badrepo=0
  for repo in sydtest nix-ci; do
    rg -qN -e "	$repo	" "$SURVEY" || { fail "no survey rows for $repo"; badrepo=1; }
  done
  [ "$badrepo" = 0 ] && ok "corpus survey covers both repos"
fi

# 6. Every rule named in plan.md or context.md is a rule that exists, which is
# either one still to be done or one the tool already runs. This catches the
# drift where a survey metric name gets mistaken for a rule name.
#
# Two sources because the triage is what is left to build: a rule that shipped
# leaves it, and the corpus table in context.md goes on reporting what that rule
# finds. Asking the tool rather than reading the registry, so this is what a
# build runs.
shipped() {
  if [ -n "$HOPINION" ]; then "$HOPINION" list-rules | awk -F'\t' '{print $1}'; fi
}
known_rules() { { rule_rows; shipped; } | sort -u; }
unknown=0
for doc in $P/plan.md $P/context.md; do
  while IFS= read -r r; do
    known_rules | rg -qxN -e "$r" || { fail "$doc names unknown rule '$r'"; unknown=1; }
  done < <(rg -oN -e "\`($ID)\`" -r '$1' "$doc" | sort -u)
done
[ "$unknown" = 0 ] && ok "every rule named in plan.md and context.md exists"

# 7. Every milestone has a completion criterion.
ms=$(rg -cN -e '^## M[0-9]+:' $P/plan.md)
dones=$(rg -cN -e '^\*\*Done when:\*\*' $P/plan.md)
if [ "$ms" != "$dones" ]; then
  fail "plan.md has $ms milestones but $dones 'Done when' criteria"
else ok "all $ms milestones have a completion criterion"; fi

# 8. Open decisions are split by owner.
if ! rg -qN -e 'Yours to make' $P/context.md || ! rg -qN -e 'Mine to settle' $P/context.md; then
  fail "plan/context.md open decisions are not split into owned groups"
else ok "open decisions are split by owner"; fi

# 10. The family assignment in modularity.md is total and disjoint over the
# enforceable rules. This keeps "hyper-modular" auditable: every rule has a known
# shape and therefore a known per-rule cost. Only the list lines count, which are
# the ones beginning with a backticked id; prose mentions are not assignments.
T=$(mktemp -d)
awk -F'|' 'NF>=7 && /^\| `/ {b=$4; gsub(/[ `]/,"",b); id=$2; gsub(/[ `]/,"",id);
  if (b=="B"||b=="C") print id}' "$TRIAGE" | sort -u > "$T/enforceable"
rg -N -e "^\`$ID\`" $P/modularity.md | rg -oN -e "\`($ID)\`" -r '$1' | sort > "$T/famall"
sort -u "$T/famall" > "$T/fam"

unassigned=$(comm -23 "$T/enforceable" "$T/fam" | tr '\n' ' ')
if [ -n "$unassigned" ]; then fail "rules with no family: $unassigned"
else ok "every enforceable rule has a family ($(wc -l < "$T/enforceable") rules)"; fi

phantom=$(comm -13 "$T/enforceable" "$T/fam" | tr '\n' ' ')
if [ -n "$phantom" ]; then fail "families assigned to non-enforceable rules: $phantom"
else ok "no family assignments outside buckets B and C"; fi

twice=$(uniq -d "$T/famall" | tr '\n' ' ')
if [ -n "$twice" ]; then fail "rules in more than one family: $twice"
else ok "family assignment is disjoint"; fi

awk -v id="$ID" '
  /^\*\*F[0-9]+ / {
    if (fam != "") print fam "\t" stated "\t" n
    fam = $1 " " $2; sub(/^\*\*/, "", fam); sub(/\*\*$/, "", fam)
    stated = $0; sub(/^.*\(/, "", stated); sub(/\).*$/, "", stated)
    n = 0; next
  }
  /^## / { if (fam != "") { print fam "\t" stated "\t" n; fam = "" } ; next }
  fam != "" && /^`/ { n += gsub("`" id "`", "&") }
  END { if (fam != "") print fam "\t" stated "\t" n }
' $P/modularity.md > "$T/famsizes"
badsize=0
while IFS=$'\t' read -r fam stated actual; do
  [ -z "${fam:-}" ] && continue
  if [ "$stated" != "$actual" ]; then
    fail "modularity.md family '$fam' claims $stated rules, lists $actual"; badsize=1
  fi
done < "$T/famsizes"
[ "$badsize" = 0 ] && ok "every family's stated size matches its list ($(wc -l < "$T/famsizes") families)"
rm -rf "$T"

# 11. Style rules the documents impose on themselves. The rule id
# prose/no-verify-word necessarily contains the word, so exclude those lines.
if rg -qN -e '—' "${DOCS[@]}"; then
  fail "em dash present in: $(rg -lN -e '—' "${DOCS[@]}" | tr '\n' ' ')"
else ok "no em dashes in the documents"; fi

# Match whole lines, not just the word, so the exclusions have context to test.
badverify=$(rg -niN -e '\bverif(y|ied|ies|ication)\b' "${DOCS[@]}" \
  | rg -viN -e 'formal verification' -e 'no-verify-word')
if [ -n "$badverify" ]; then
  fail "'verify' used outside formal verification: $(printf '%s' "$badverify" | tr '\n' '; ')"
else ok "no misuse of 'verify'"; fi

echo
if [ "$FAIL" = 0 ]; then echo "check-plan: consistent"; else echo "check-plan: INCONSISTENT"; fi
exit "$FAIL"
