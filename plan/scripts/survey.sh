#!/usr/bin/env bash
# Corpus survey for hopinion.
#
# Sizes the finding volume per rule on real repositories, before any of the tool
# exists, so that shipping class and milestone order are chosen from numbers
# rather than from guesses.
#
# Every measurement here is an approximation by regular expression. The real
# checks parse. Treat these as order-of-magnitude, and note that the errors are
# not symmetric: patterns anchored to line starts undercount, patterns matching
# comment prose overcount.
#
# Usage: scripts/survey.sh [repo ...]
# Output: TSV, one row per (rule, repo): rule<TAB>repo<TAB>count

set -uo pipefail

REPOS=("${@:-/home/syd/src/sydtest /home/syd/src/nix-ci}")
if [ "$#" -gt 0 ]; then REPOS=("$@"); else REPOS=(/home/syd/src/sydtest /home/syd/src/nix-ci); fi

# Generated and build output must stay out of every count. .stack-work holds
# autogen Paths_*.hs, and result is a symlink into the store.
EXCL=(-g '!**/.stack-work/**' -g '!**/dist-newstyle/**' -g '!**/result/**'
      -g '!**/result-*/**' -g '!**/.git/**')
HS=(-g '*.hs' "${EXCL[@]}")
CABAL=(-g '*.cabal' "${EXCL[@]}")

REPO=""

# -e is required throughout: many patterns begin with -- and would otherwise be
# parsed as a flag.
# Total matches, basic regex.
c() { { rg -Io -e "$1" "${HS[@]}" "$REPO" || true; } | wc -l; }
# Total matches, PCRE (lookaround).
p() { { rg -IoP -e "$1" "${HS[@]}" "$REPO" || true; } | wc -l; }
# Total matches in cabal files.
cab() { { rg -IoP -e "$1" "${CABAL[@]}" "$REPO" || true; } | wc -l; }
# Matching files rather than matches.
files() { { rg -lP -e "$1" "${HS[@]}" "$REPO" || true; } | wc -l; }

row() { printf '%s\t%s\t%s\n' "$1" "$(basename "$REPO")" "$2"; }

hs_files() {
  find "$REPO" -name '*.hs' -not -path '*/.stack-work/*' -not -path '*/result/*' \
    -not -path '*/.git/*' -not -path '*/dist-newstyle/*' "$@"
}

for REPO in "${REPOS[@]}"; do
  row scale/haskell-files "$(hs_files | wc -l)"
  row scale/packages "$({ rg -l '' "${CABAL[@]}" "$REPO" || true; } | wc -l)"
  row scale/comment-lines "$(p '^\s*--')"

  # Resolution feasibility. Decides how much of the comment tier can work
  # without types, so it is the most architecturally load-bearing measurement.
  row resolution/imports-total "$(c '^import ')"
  row resolution/imports-open "$(p '^import (?!qualified)[A-Za-z0-9_.]+ *$')"
  row resolution/modules-with-open-import "$(files '^import (?!qualified)[A-Za-z0-9_.]+ *$')"

  # Module tier, greppable.
  row hs/let-over-where "$(p '^ +where\b')"
  row hs/newtype-not-synonym "$(p '^type +[A-Z]\w* *= *(Text|String|Int|Integer|Double|Float|Bool|Word\d*|ByteString) *$')"
  row hs/multiline-record "$(p '\w \{ *\w+ *=[^{}]*, *\w+ *=[^{}]*\}')"
  row hs/no-custom-show-read "$(p '^instance\b[^=]*\b(Show|Read)\b.*\bwhere\b')"
  row hs/lambda-case "$(p '^\w+ +\w+ *= *case +\w+ +of *$')"
  row hs/no-semigroup-on-text-cheap "$(p '("\s*<>|<>\s*")')"
  row hs/no-domain-bool-arg "$(p ':: *Bool *->|-> *Bool *->')"
  row hs/no-domain-bool-field "$(p '^ +\w+ *:: *!?Bool *$')"
  row test/exact-assertions "$(c 'shouldSatisfy')"
  row proc/no-mocking "$(p '\b(Mock|Stub|Fake)[A-Z]\w*')"

  # Comment tier, greppable. These are the v1 error-grade checks.
  row comment/bare-todo "$(p '--.*\bTODO\b(?!.*(#\d+|https?://|[A-Z]{2,}-\d+))')"
  row comment/positional-reference "$(p '--.*\b(below|above|the following line|preceding)\b')"
  row comment/decorative-banner "$(p '^\s*--( ?[-*=#_~]){5,}')"
  row comment/section-header-outside-export "$(p '^\s*-- \*+ ')"
  row comment/one-sentence-per-line "$(p '--.*[a-z]{3}\. +[A-Z]')"
  row comment/wrap-80 "$(p '^\s*--.{79,}$')"
  row comment/changelog-narrative "$(p '--.*\b([Pp]reviously|used to be|we no longer|we changed)\b')"
  row comment/unchecked-claim "$(p "--.*\b(is safe|cannot fail|can't fail|never happens|should never|guaranteed)\b")"
  row prose/no-emdash "$(c '—')"
  row prose/no-verify-word "$(p '(?i)--.*\bverif')"

  # Obligation inputs. The gap between the two numbers in each pair is the
  # finding volume, not either number alone.
  row obligation/tojson-instances "$(p '^\s*(instance\b.*\bToJSON\b.*\bwhere\b|deriving\b.*\bToJSON\b)')"
  row obligation/jsonspec-calls "$(p '\bjsonSpec\b')"
  row obligation/genvalid-instances "$(p '^\s*(instance\b.*\bGenValid\b|deriving\b.*\bGenValid\b)')"
  row obligation/genvalidspec-calls "$(p '\bgenValidSpec\b')"
  row obligation/lawful-instances "$(p '^instance\b.*\b(Semigroup|Monoid|Functor|Applicative|Monad|Ord|Eq)\b.*\bwhere\b')"
  row obligation/deriving-via "$(p '\bderiving\b.*\bvia\b')"

  # Layout tier.
  row hs/genvalid-outside-gen "$( { hs_files -path '*/src/*' | grep -v -- '-gen/' | xargs -r rg -lP '\binstance\b.*\bGenValid\b' 2>/dev/null || true; } | wc -l )"
  row hs/preferred-libraries "$(cab '^\s*,?\s*(hspec|tasty|test-framework|optparse-applicative|lens)\b')"

  # spec-file-per-module, both directions, per package pair.
  missing=0; orphan=0; pairs=0
  while IFS= read -r pkg; do
    case "$pkg" in *-gen) continue;; esac
    gen="$REPO/${pkg}-gen"
    [ -d "$gen" ] || continue
    pairs=$((pairs+1))
    mapfile -t srcs < <(cd "$REPO/$pkg" 2>/dev/null && find src -name '*.hs' 2>/dev/null | sed 's|^src/||; s|\.hs$||' | sort)
    mapfile -t specs < <(cd "$gen" 2>/dev/null && find test -name '*Spec.hs' 2>/dev/null | sed 's|^test/||; s|Spec\.hs$||' | sort)
    for s in "${srcs[@]:-}"; do
      [ -z "$s" ] && continue
      found=0
      for t in "${specs[@]:-}"; do [ "$s" = "$t" ] && found=1 && break; done
      [ "$found" = 0 ] && missing=$((missing+1))
    done
    for t in "${specs[@]:-}"; do
      [ -z "$t" ] && continue
      found=0
      for s in "${srcs[@]:-}"; do [ "$s" = "$t" ] && found=1 && break; done
      [ "$found" = 0 ] && orphan=$((orphan+1))
    done
  done < <(cd "$REPO" && find . -maxdepth 1 -type d -printf '%f\n' | sort)
  row hs/spec-file-per-module-missing "$missing"
  row hs/spec-file-per-module-orphan "$orphan"
  row scale/package-pairs "$pairs"

  # Test module shape.
  row test/no-test-helpers "$( { rg -IoP -e '^[a-z]\w* *::' -g '*Spec.hs' "${EXCL[@]}" "$REPO" || true; } | { grep -cv '^spec *::' || true; } )"
  row hs/few-extensions-distinct "$( { rg -IoP '^\{-# +LANGUAGE +(\w+)' -r '$1' "${HS[@]}" "$REPO" || true; } | sort -u | wc -l )"
  row hs/language-pragma-lines "$(p '^\{-# +LANGUAGE')"
done
