# Corpus survey

Measured on `~/src/sydtest` and `~/src/nix-ci` with `plan/scripts/survey.sh`, before
any of hopinion exists. Raw output is committed at `plan/corpus/survey.tsv` so the
numbers here are reproducible and checkable.

Every measurement is a regular expression approximation of a check that will
eventually parse. The errors are not symmetric, and each rule below carries a
confidence note. Patterns anchored to line starts undercount; patterns matching
comment prose overcount.

## Scale

| | sydtest | nix-ci | total |
|---|---|---|---|
| Haskell modules | 241 | 789 | 1030 |
| Packages | 29 | 23 | 52 |
| `<pkg>` / `<pkg>-gen` pairs | 2 | 8 | 10 |
| Comment lines | 4,173 | 16,279 | 20,452 |
| Imports | 1,583 | 8,562 | 10,145 |
| `LANGUAGE` pragma lines | 565 | 1,933 | 2,498 |
| Distinct extensions used | 39 | 37 | 43 combined |

A 1030-module corpus is enough to settle shipping classes, and small enough that
a whole-project run stays inside the pre-commit budget.

## Headline: about 6,300 findings

Summing the 22 surveyed rules that produce findings, and correcting the
section-header count down to its column-zero subset, the corpus carries roughly
**6,300 findings, about six per module**.

Three consequences, and the first two change earlier decisions.

**Adoption is a project, so `--annotate` is not optional.** Nobody hand-fixes
6,300 findings before switching a tool on. The annotation-based adoption path in
annotations.md is load-bearing rather than a convenience, and `--annotate` belongs
in M0 rather than late.

**Sixty percent of the debt is in three rules**, and two of those three are
comment formatting:

| Rule | Findings | Share |
|---|---|---|
| `hs/no-semigroup-on-text` | 1,481 | 23% |
| `comment/one-sentence-per-line` | 1,418 | 22% |
| `comment/wrap-80` | 884 | 14% |
| Everything else (19 rules) | ~2,500 | 40% |

**Comment formatting wants a fixer, not annotations.** Reflowing prose to one
sentence per line and to 80 columns is mechanical and safe, unlike reordering
declarations. 2,302 findings, a third of all debt, should be repaired by
`hopinion fix` rather than annotated, and then they never generate an annotation
at all. This is a new decision the survey forces: the earlier position that
`--fix` is only for `annotate` was wrong, and comment reflow is the exception
that justifies itself. Prose rewriting stays out of it, so `prose/no-emdash`
is not fixable.

## Per-rule results

Confidence is in the pattern, not in the rule.

| Rule | sydtest | nix-ci | Total | Confidence | Reading |
|---|---|---|---|---|---|
| `hs/no-semigroup-on-text` | 92 | 1,389 | 1,481 | high | Every sample inspected was a genuine `"literal" <> x`. See below |
| `comment/one-sentence-per-line` | 268 | 1,150 | 1,418 | high | Samples confirmed as genuine two-sentence lines |
| `comment/wrap-80` | 262 | 622 | 884 | high | Line length is exact; only the comment-line test is approximate |
| `hs/multiline-record` | 13 | 741 | 754 | medium | Pattern may catch non-record braces. nix-ci is 57x sydtest, worth understanding |
| `hs/let-over-where` | 97 | 268 | 365 | high | `where` at line start is unambiguous |
| `prose/no-emdash` | 69 | 206 | 275 | exact | Across 90 files, so roughly 3 each |
| `hs/no-section-headers-in-code` | 21 | 68 | 89 | medium | Column-zero only. The 172 indented hits are mostly legitimate export-list headers |
| `comment/positional-reference` | 19 | 205 | 224 | medium | Mostly genuine. See the refinement below |
| `test/no-test-helpers` | 27 | 175 | 202 | medium | Top-level bindings other than `spec` in a `*Spec.hs` |
| `hs/spec-file-per-module` (missing) | 4 | 147 | 151 | high | Only across the 10 package pairs |
| `test/exact-assertions` | 29 | 90 | 119 | exact | `shouldSatisfy` occurrences |
| `hs/no-domain-bool` (arg + field) | 20 | 50 | 70 | low | Predicates inflate this. The reason it is filed `ratchet` |
| `prose/no-verify-word` | 6 | 40 | 46 | high | In comments only |
| `hs/spec-file-per-module` (orphan) | 0 | 40 | 40 | high | Spec with no corresponding source module |
| `comment/bare-todo` | 3 | 33 | 36 | high | No issue ref, no URL |
| `comment/decorative-banner` | 31 | 0 | 31 | high | Entirely in sydtest |
| `hs/no-custom-show-read` | 2 | 22 | 24 | high | Hand-written `Show`/`Read` instances |
| `comment/unchecked-claim` | 2 | 22 | 24 | medium | Phrase list, will need tuning |
| `comment/changelog-narrative` | 7 | 9 | 16 | high | Phrase list |
| `hs/genvalid-in-gen-package` | 7 | 0 | 7 | high | Files, not instances. All in sydtest |
| `hs/lambda-case` | 2 | 4 | 6 | low | Only the single-equation form is greppable |
| `hs/preferred-libraries` | 3 | 1 | 4 | high | Denylisted deps in cabal files |
| `hs/newtype-not-synonym` | 0 | 3 | 3 | high | Nearly clean already |
| `proc/no-mocking` | 0 | 0 | 0 | high | Standard already fully honoured |

Not surveyable by regular expression, so their volume is unknown until the parser
exists: every declaration-order rule, `hs/record-field-prefix`,
`hs/strict-fields`, `hs/one-let-per-binding`, `hs/test-describe-order`,
`comment/restates-code`, `comment/duplicates-signature`,
`comment/copy-pasted-twin`, `hs/local-type-signatures`. **Producing those numbers
is the first job after M1 lands a parser**, and it may reorder later milestones.

## The `<>` on text finding deserves its own paragraph

1,481 occurrences, and every sample inspected was exactly what the rule bans:

```
"Fetching commit " <> renderCommitHash …
"http://localhost:" <> show @Word16 …
"unknown result: " <> Text.unpack …
```

This is the single largest cleanup implied by the standards, and it is entirely
in the `hs/no-semigroup-on-text` rule that architecture.md filed as needing types.
The measurement above is the cheap literal-operand approximation, which needs no
types at all, so the pre-commit loop can carry it from M2 and the HIE tier only
widens coverage later.

Worth flagging plainly: a rule with 1,481 violations in its author's own code is
either an aspiration or a large refactoring project. Nothing about the tool
depends on which, since `--annotate` handles either, but it is a decision worth
making deliberately rather than discovering during adoption.

## Resolution feasibility, and a correction

architecture.md claimed that the standards' explicit-import rule makes syntactic
name resolution nearly exact, and called that "a real architectural gift". The
corpus says otherwise:

| | sydtest | nix-ci |
|---|---|---|
| Imports | 1,583 | 8,562 |
| Fully open (unqualified, no list) | 766 (48%) | 3,642 (43%) |
| Modules with at least one open import | 194 of 241 (80%) | 731 of 789 (93%) |

So `hs/explicit-imports` is itself widely unsatisfied, and the assumption built on
it does not hold. Abstaining whenever a module has an open import would abstain in
80 to 93 percent of modules, which makes any resolution-dependent check useless.

**The fix is to reformulate the checks so they do not need resolution**, and it
works for every affected rule:

- `comment/dangling-name` becomes module-local. The property that matters is
  whether the annotated declaration references the identifier the comment names,
  and that is answered by the declaration's own occurrence set. Whether the name
  belongs to this project or to a library does not change the hazard, so no name
  table and no resolution is needed. The rule moves from `project` tier to
  `module` tier, which also removes it from the cross-module set.
- `hs/record-syntax-for-products` and `hs/classes-only-for-polymorphism` keep
  needing the project index, but they match on constructor and class names, which
  are distinctive enough that ambiguity is rare. They keep abstention.
- The obligation rules were never resolution-dependent. They match instance heads
  against type-application arguments, both syntactic.

Net effect on levels.md: the project tier drops from 12 rules to 11, and the one
rule that would have been most damaged by open imports is no longer in it.

## Haddock identifier references, and guard rules

Comments in this corpus contain 2,439 Haddock `'name'` references and 61
backtick references. That is a large population of machine-readable claims about
identifiers, and it is the highest-confidence input the comment tier has.

Testing the obvious check on it produced an informative negative result. Of 1,351
distinct referenced identifiers, **two match no token anywhere in their
repository**: `leaderAPISpecWith` and `leaderEnvSpecWith`, both in nix-ci, both
genuine stale comments left by a rename. That is the loosest possible test, so it
is an upper bound on cleanliness rather than a precise count, and the strict
in-scope version will find somewhat more.

Two conclusions:

**A new rule.** `comment/dangling-haddock-ref` was not in the triage. A Haddock
`'name'` reference that resolves to nothing is unambiguously a stale comment, it
implements `comment/truth` more precisely than anything else in the set, and
nothing currently catches it. Haddock itself only complains during a docs build
that nobody runs.

**A rule category the plan was missing: guards.** Rules with near-zero current
volume are not cleanup, they are regression prevention. `proc/no-mocking` at 0,
`hs/newtype-not-synonym` at 3, `comment/dangling-haddock-ref` at 2 and
`hs/lambda-case` at 6 all fall here. Guards ship immediately at `error` with no
adoption debt and no annotation traffic, and they are the cheapest possible value
the tool can deliver. They should be front-loaded in the milestone plan, which
the earlier v1 slice did not do because it was ordered by machinery rather than by
volume.

## Where the two repos differ

The two corpora disagree in ways worth keeping, because a rule that behaves
differently across them is a rule whose class is not yet settled.

| | sydtest | nix-ci |
|---|---|---|
| `GenValid` instances vs `genValidSpec` calls | 25 / 24 | 321 / 207 |
| `ToJSON` instances vs `jsonSpec` calls | 16 / 15 | 133 / 112 |
| Missing spec modules | 4 | 147 |
| `deriving ... via` | 16 | 161 |
| Decorative banners | 31 | 0 |
| `hs/multiline-record` | 13 | 741 |

sydtest is close to satisfying its obligations and nix-ci is not, which is the
expected shape for a library that grew under these standards versus a larger
application that grew faster. Both should be in the fixture corpus for exactly
that reason: sydtest proves the checks stay quiet on compliant code, nix-ci proves
they find things.

The `deriving ... via` counts confirm the obligation engine's main risk. 177
instances arrive through `DerivingVia`, mostly the autodocodec idiom, so an
obligation engine that only understands `instance C T where` would miss the
majority of the JSON instances it is supposed to be checking.

## Pattern refinements the samples showed

Concrete, and worth carrying into the fixtures:

- `comment/positional-reference` must exclude comparative use. Genuine hits look
  like "the tests below", "Re-exported below", "the branches above". False hits
  are "is below its VM share" and "Bigger than the 20 below". Requiring the
  direction word to end a clause, or to follow a determiner and noun, separates
  them.
- `comment/one-sentence-per-line` needs the abbreviation exclusion list to cover
  at least `e.g.`, `i.e.`, `vs.`, `etc.`, and Haskell module names in prose
  (`Data.Text.` mid-sentence).
- `hs/no-section-headers-in-code` should test column zero, or better,
  test whether the comment is inside the export list, which the parser knows and
  the regex cannot.

## Re-running

```
plan/scripts/survey.sh [repo ...] > plan/corpus/survey.tsv
```

Re-run it when the standards change or when either repo moves substantially. The
committed TSV is what `plan/scripts/check-plan.sh` reads to assert that every rule
scheduled for a milestone has a real number behind it.

## Measured by the tool, at the bootstrap

The survey above is regular expressions. This section is the same corpus read by
hopinion itself, which parses, and it is what `scripts/corpus-run.sh` prints. The
example repository is the `~/src/nix-ci9` checkout.

| Rule | nix-ci | sydtest | hopinion | Survey said |
|---|---|---|---|---|
| `comment/bare-todo` | 33 | 2 | 0 | 33 and 3 |
| `hs/genvalid-in-gen-package` | 0 | 7 | 0 | 0 and 7 |
| `test/genvalidspec-per-genvalid` | 122 | 0 | 0 | about 115 and about 1 |

Three numbers need saying.

**`comment/bare-todo` on sydtest is 2, not 3.** The one hopinion stays quiet
about is in `sydtest-hedis/src/Test/Syd/Redis.hs`, where the marker heads a
five-line block whose later lines carry two documentation URLs. The survey's
pattern looks for a reference on the marker's own line; hopinion looks in the
whole comment block, because a reason spanning three lines is one comment. On
that reading the comment is not bare, and holding the block together is the same
decision comment-attachment.md makes everywhere else. nix-ci agrees exactly at
33, so this is one disagreement in 36 rather than a systematic gap.

**`test/genvalidspec-per-genvalid` is 122 against a survey estimate of about
115.** The survey subtracted call sites from instances, which double counts
neither and misses two things hopinion sees: an instance whose type is tested at
one instantiation and not another still counts once, and instances arriving
through `DerivingVia` are in hopinion's count and only partly in the survey's.
The direction is what obligations.md predicted.

**114 modules abstained, against a bootstrap estimate of about 100.** hopinion
counts a module as splicing when GHC's own lexer produces a splice or quasiquote
token in it, which is exact where the estimate was a pattern. Two patterns
bracket the answer: 98 library modules contain a literal `$(`, and 125 enable a
Template Haskell extension and contain something splice-shaped. The exact count
sits between them, as it should.

`hs/genvalid-in-gen-package` reports nothing on the primary target, so its
positive evidence comes from the two other places bootstrap.md named: its own
fixture pair, and sydtest, where all 7 findings are distinct modules of
`sydtest-mutation-runtime`, a package with no gen package to hold them.

## False positive rate

Audited by hand: 7 of the 33 `comment/bare-todo` findings on nix-ci, drawn across
the file list rather than from the front; 25 of the 122
`test/genvalidspec-per-genvalid` findings, each checked by searching every test
directory in the repository for the combinator applied to that type; and all 7
`hs/genvalid-in-gen-package` findings on sydtest.

**39 findings audited, 0 false positives.** Every sampled TODO is bare, every
sampled type has no `genValidSpec` anywhere, and every sampled generator sits
outside a gen package.

## Timings

Measured on the development machine, over the 22 packages of nix-ci.

| | |
|---|---|
| Whole project, one process | 3.9s |
| All 23 Nix check derivations, cold | 122s to 188s |
| All 23, warm | 0.15s |
| One package's source changed | 12.3s, rebuilding 3 derivations |

The last row is the number levels.md committed to per-package granularity on
without having measured. Changing one module re-parses one package and re-runs
the project aggregation, and leaves the other 21 packages cached. The cold run is
dominated by derivation setup rather than by parsing, which is the arithmetic
that argued against a per-module derivation and still does.
