# hopinion: project plan

Milestones, each with a command that decides whether it is done. Ordering is
driven by corpus.md rather than by which machinery is interesting, which changed
the sequence: guards with near-zero adoption debt come before the heuristic
comment checks, and the comment fixer comes before the comment rules because it
deletes a third of the total debt without generating a single annotation.

## Feedback loops

Per the standards, stated before the work starts, cheapest first.

1. `stack build hopinion --pedantic`
2. `stack test hopinion --pedantic`
3. `nix flake check`
4. `scripts/corpus-run.sh`, which runs the built tool over `~/src/sydtest` and
   `~/src/nix-ci` and prints findings and abstentions per rule. Not a test, since
   it depends on repos outside the flake, and the numbers are the input to every
   shipping-class decision.
5. `plan/scripts/check-plan.sh`, which asserts these documents stay internally
   consistent. Runs in `nix flake check` once the flake exists.

Of these, only loop 5 exists today, along with `plan/scripts/survey.sh` which produced
corpus.md. Loops 1 to 4 arrive with M0, and `corpus-run.sh` is the one to write
first inside M0, because every later milestone's completion criterion cites it.

Loop 4 is the one that distinguishes this project. A rule is not done when it
compiles, it is done when its finding count on the corpus is understood.

## M0: The spine

Everything except rules. The risk in this project is concentrated here, so it all
lands before rule volume arrives.

- `flake.nix`, `stack.yaml`, `hopinion/` and `hopinion-gen/` per the layout rules,
  `app/Main.hs` containing only `main = hopinionMain`.
- `RuleId` as a closed enum carrying **all** rule ids from rule-triage.md,
  including the unimplemented ones, so the registry meta-check is meaningful from
  day one. `ruleLevel`, `ruleClass`, `ruleGuideFile`, `ruleText`.
- Project discovery: walk for `.cabal`, read with `Cabal-syntax`, resolve
  per-module extension sets.
- Parse with `ghc-lib-parser`. Comment attachment per comment-attachment.md.
- `Finding`, `Annotation`, `ScopeKey`, `ModuleFacts`, `ProjectIndex` per
  data-model.md, with `HasCodec` instances and a format version.
- Annotation parsing, matching, and unused-annotation reporting.
- Commands: `check`, `module`, `package`, `project`, `annotate`, `explain`,
  `list-rules`. Output contract per architecture.md.
- Nix: one derivation per package, one project derivation, both wired into
  `checks`.
- **Two rules only**, chosen to exercise both attachment paths and nothing else:
  `hs/newtype-not-synonym` (declaration-attached, 3 findings on the corpus) and
  `comment/bare-todo` (comment-attached, 36 findings).

**Done when:** `nix flake check` passes, and `scripts/corpus-run.sh` reports
exactly 3 and 36 findings for those two rules with zero abstentions, and
`annotate` on a scratch copy of nix-ci reaches a fixed point on the second run.

The three properties that must be live at the end of M0, because everything after
depends on them: `annotate` idempotence, split-equals-`check` equivalence, and
ormolu invariance.

## M1: Guards

The rules with near-zero current volume. Not cleanup, regression prevention. This
milestone delivers real enforcement at essentially zero adoption cost, which is
why it goes first.

| Rule | Corpus findings |
|---|---|
| `proc/no-mocking` | 0 |
| `hs/newtype-not-synonym` | 3 (M0) |
| `comment/dangling-haddock-ref` | 2 |
| `hs/preferred-libraries` | 4 |
| `hs/lambda-case` | 6 |
| `hs/genvalid-in-gen-package` | 7 |
| `comment/changelog-narrative` | 16 |
| `hs/no-custom-show-read` | 24 |
| `comment/unchecked-claim` | 24 |
| `comment/decorative-banner` | 31 |
| `comment/bare-todo` | 36 (M0) |
| `prose/no-verify-word` | 46 |
| `prose/no-emdash` | 275 |

**Done when:** `nix flake check` passes and the corpus run's total for this set is
within 20% of the survey's 474, with every divergence explained in a note. A
divergence is expected and is information: the regex undercounted or the parser
sees something the regex could not.

`prose/no-emdash` at 275 is the outlier and may need to ship as `ratchet`. The
corpus run decides.

## M2: The comment fixer

`comment/one-sentence-per-line` (1,418) and `comment/wrap-80` (884) are 36% of all
adoption debt and are pure formatting. Repair them instead of annotating them.

- `hopinion fix`, which reflows comment prose only. Never touches code, never
  rewrites words, never merges or splits a comment block.
- Abbreviation exclusion list, at minimum `e.g.`, `i.e.`, `vs.`, `etc.`, and
  module-qualified names in prose.
- `fix` is opt-in and never runs in CI, per the fix-mode policy.

**Done when:** running `fix` on scratch copies of both repos leaves those two
rules at zero findings, `fix` is idempotent, and `git diff` on the result contains
no change outside comment lines. That last assertion is the one that matters and
it is mechanical: a diff touching a non-comment line is a bug.

## M3: Layout and config

No new machinery, so this is cheap, and it is where the standards are most
mechanically true.

`hs/stack-yaml-at-root`, `hs/package-dir-matches-name`, `hs/src-and-test-dirs`,
`hs/app-only-main`, `hs/test-suite-naming`, `hs/spec-file-per-module`,
`hs/hlint-bans-partial`, `hs/no-weeder-exceptions`, `hs/few-extensions`,
`hs/no-lenses`, `loops/documented-per-project`, `nix/use-flakes`.

`hs/spec-file-per-module` carries 151 missing plus 40 orphan and ships as
`ratchet`. Note that the survey only covered the 10 `<pkg>`/`<pkg>-gen` pairs, so
the real number is higher once packages without a gen package are handled, and
deciding what the rule means for a package that has no gen package is part of this
milestone.

**Done when:** `nix flake check` passes and the corpus run produces a per-package
table of layout findings that can be read as a to-do list.

## M4: The comment tier

The bulk of the comment rules, now that the fixer has removed the formatting
noise and M1 has proved the attachment pass on easy cases.

`comment/positional-reference` (224, with the comparative-use refinement from
corpus.md), `hs/no-section-headers-in-code` (89),
`comment/restated-literal`, `comment/argument-position`,
`comment/dangling-name` (now module-local, see below),
`comment/duplicates-signature`, `comment/haddock-restates-constant`,
`comment/workaround-upstream-reason`, `hs/strict-fields`,
`comment/haddock-lists-callers`, `comment/section-label-in-function`.

**Done when:** `nix flake check` passes, and every rule in this set has a measured
false positive rate on a hand-audited sample of 50 corpus findings, recorded in
corpus.md. A rule above 10% goes back to `warn` and does not ship.

The hand audit is the only part of this plan that cannot be automated, and it is
what earns these rules the right to fail CI.

## M5: Declaration structure

Everything that needs the module-local declaration list and call graph.

`hs/types-above-uses`, `hs/instance-adjacent-to-type`,
`hs/instance-priority-order`, `hs/one-let-per-binding`, `hs/multiline-record`
(754), `hs/let-over-where` (365), `hs/local-type-signatures`,
`hs/record-field-prefix`, `hs/test-one-spec-per-file`, `hs/test-spec-topmost`,
`test/no-test-helpers` (202), `test/exact-assertions` (119),
`test/assert-whole-values`, `hs/where-holding-logic`, `hs/text-via-pack`,
`hs/no-domain-bool` (70, `ratchet`).

**Blocked on a measurement first.** Six of these were not surveyable by regular
expression, so their volume is unknown. The first task of M5 is to implement the
cheapest of them and re-run the corpus, because a rule with four thousand findings
changes this milestone's shape. `hs/record-field-prefix` and `hs/strict-fields`
are the two most likely to be large.

`hs/order-entrypoint-first` is explicitly **not** in this milestone. It needs a
partial order over the call graph, it is the one check tempted into auto-fix, and
it should wait until the rest of the structure tier is settled.

**Done when:** `nix flake check` passes and every rule in the set has a corpus
number recorded.

## M6: The obligation engine

The highest-value milestone and the one with the most machinery, which is why it
is late rather than early despite the value.

- The `ProjectIndex`, built from per-package facts.
- Instance discovery across all five syntactic forms. **177 instances in the
  corpus arrive through `deriving ... via`**, mostly the autodocodec idiom, so an
  engine that only understands `instance C T where` would miss most of the JSON
  instances it exists to check. See obligations.md.
- `test/genvalidspec-per-genvalid`, `test/jsonspec-per-json-type`,
  `test/roundtrip-for-serialisation`, `test/golden-for-external-output`,
  `hs/instances-law-abiding`, `test/test-laws`.
- Then the remaining project-tier rules: `hs/test-describe-order`,
  `comment/copy-pasted-twin`, `hs/classes-only-for-polymorphism`,
  `hs/record-syntax-for-products`.

Expected volume from the survey's instance-versus-call gaps: roughly 114 missing
`genValidSpec` and 21 missing `jsonSpec` in nix-ci, against 1 and 1 in sydtest.

**Done when:** `nix flake check` passes, the split-equals-`check` property holds
over a multi-package fixture, and the corpus run's obligation findings are
reconciled against the survey's gap estimate with every difference explained.

## M7: The types tier

`hs/no-semigroup-on-text`, `hs/no-catch-all-own-sum`,
`hs/monomorphic-over-constraints`, `hs/prefer-text`, via `.hie` files.

Note from the survey that the cheap literal-operand approximation of
`hs/no-semigroup-on-text` already finds 1,481 occurrences with no types at all, so
it belongs in M5 as a syntactic check and M7 only widens it. That reordering means
M7 is smaller than architecture.md implied.

Enable `-fwrite-ide-info` in the normal build rather than a variant, accepting the
one-time cache invalidation.

**Done when:** `nix flake check` passes with the types tier active, and the tool
without `--hie-dir` states which rules it skipped.

## Not planned

Deliberately, with the reason:

- **`comment/restates-code` and `comment/test-narration`.** The heuristic core.
  They need the tool to have earned trust, and they are the clearest case for a
  language model review pass rather than a linter.
- **The Nix rules.** A Haskell tool has no business parsing Nix. Separate small
  checker, later.
- **A query DSL for checks.** Only worth it if the check count makes one-module-per-rule
  painful, which it has not yet.
- **Editor integration.** The `module` command is the seam it would use, so
  nothing needs designing now.

## Sequencing risks

**Comment attachment is the critical path.** M0, M1, M2 and M4 all stand on it,
and it fails silently when wrong. It is the reason M0 carries a comment rule
rather than only a declaration rule.

**M5 is unsized.** Six of its rules have no corpus number. It could be twice the
size it looks.

**The `<>` on text decision is outside the tool.** 1,481 violations is either an
aspiration or a refactoring project, and that is a call to make deliberately
rather than during adoption.

**Two decisions still block work**, both listed in README.md: the guide files
moving into this repo (cheaper before M0 than after, because `ruleGuideFile` and
the golden test against the guides are M0 work), and whether any rule may opt out
of suppressibility (`prose/no-emdash` at 275 findings makes this concrete rather
than theoretical).
