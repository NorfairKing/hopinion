# Plan

One milestone per group of rules, each with the command that decides whether it
is done. The ordering is driven by adoption cost rather than by which machinery
is interesting: guards with near-zero current volume come before the heuristic
comment checks, and the comment fixer comes before the comment rules because it
would delete a third of the total debt without generating a single suppression.

The counts in brackets are what the corpus survey measured or estimated. See
rule-triage.md for every rule, modularity.md for the shape each one takes, and
context.md for the invariants and for what the numbers currently are.

**The spine is built, and five rules with it**, one per level and then some.
What it settled, and what it cost, is in context.md. The milestones below are
what is left.

Three rules, one per level, running over three real
repositories and over this one. What it settled, and what it cost, is in
context.md.

## M1: Guards

The rules with near-zero current volume. Not cleanup, regression prevention. This
milestone delivers real enforcement at essentially zero adoption cost, which is
why it goes first.

| Rule | Corpus findings |
|---|---|
| `ProcNoMocking` | 0 |
| `HsNewtypeNotSynonym` | 3 (M0) |
| `CommentDanglingHaddockRef` | 2 |
| `HsPreferredLibraries` | 4 |
| `HsLambdaCase` | 6 |
| `CommentChangelogNarrative` | 16 |
| `CommentUncheckedClaim` | 24 |
| `CommentDecorativeBanner` | 31 |
| `ProseNoVerifyWord` | 46 |
| `ProseNoEmdash` | 275 |

**Done when:** `nix flake check` passes and the corpus run's total for this set is
within 20% of the survey's 474, with every divergence explained in a note. A
divergence is expected and is information: the regex undercounted or the parser
sees something the regex could not.

`ProseNoEmdash` at 275 is the outlier and may need to ship as `ratchet`. The
corpus run decides.

## M2: The comment fixer

`CommentOneSentencePerLine` (1,418) and `CommentWrap80` (884) are 36% of all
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

`HsStackYamlAtRoot`, `HsPackageDirMatchesName`, `HsSrcAndTestDirs`,
`HsAppOnlyMain`, `HsTestSuiteNaming`, `HsSpecFilePerModule`,
`HsHlintBansPartial`, `HsNoWeederExceptions`, `HsFewExtensions`,
`HsNoLenses`, `LoopsDocumentedPerProject`, `NixUseFlakes`.

`HsSpecFilePerModule` carries 151 missing plus 40 orphan and ships as
`ratchet`. Note that the survey only covered the 10 `<pkg>`/`<pkg>-gen` pairs, so
the real number is higher once packages without a gen package are handled, and
deciding what the rule means for a package that has no gen package is part of this
milestone.

**Done when:** `nix flake check` passes and the corpus run produces a per-package
table of layout findings that can be read as a to-do list.

## M4: The comment tier

The bulk of the comment rules, now that the fixer has removed the formatting
noise and M1 has proved the attachment pass on easy cases.

`CommentPositionalReference` (224, with the comparative-use refinement the
survey found), `HsNoSectionHeadersInCode` (89),
`CommentRestatedLiteral`, `CommentArgumentPosition`,
`CommentDanglingName` (now module-local, see below),
`CommentDuplicatesSignature`, `CommentHaddockRestatesConstant`,
`CommentWorkaroundUpstreamReason`, `HsStrictFields`,
`CommentHaddockListsCallers`, `CommentSectionLabelInFunction`.

**Done when:** `nix flake check` passes, and every rule in this set has a measured
false positive rate on a hand-audited sample of 50 corpus findings, recorded in
context.md. A rule above 10% goes back to `warn` and does not ship.

The hand audit is the only part of this plan that cannot be automated, and it is
what earns these rules the right to fail CI.

## M5: Declaration structure

Everything that needs the module-local declaration list and call graph.

`HsTypesAboveUses`, `HsInstanceAdjacentToType`,
`HsInstancePriorityOrder`, `HsOneLetPerBinding`, `HsMultilineRecord`
(754), `HsLetOverWhere` (365), `HsLocalTypeSignatures`,
`HsRecordFieldPrefix`, `HsTestOneSpecPerFile`, `HsTestSpecTopmost`,
`TestNoTestHelpers` (202), `TestExactAssertions` (119),
`TestAssertWholeValues`, `HsWhereHoldingLogic`, `HsTextViaPack`,
`HsNoDomainBool` (70, `ratchet`).

**Blocked on a measurement first.** Six of these were not surveyable by regular
expression, so their volume is unknown. The first task of M5 is to implement the
cheapest of them and re-run the corpus, because a rule with four thousand findings
changes this milestone's shape. `HsRecordFieldPrefix` and `HsStrictFields`
are the two most likely to be large.

`HsOrderEntrypointFirst` is explicitly **not** in this milestone. It needs a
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
  instances it exists to check. See context.md.
- `TestJsonSpecPerJsonType`,
  `TestRoundtripForSerialisation`, `TestGoldenForExternalOutput`,
  `HsInstancesLawAbiding`, `TestTestLaws`.
- Then the remaining project-tier rules: `HsTestDescribeOrder`,
  `CommentCopyPastedTwin`, `HsClassesOnlyForPolymorphism`,
  `HsRecordSyntaxForProducts`.

Expected volume from the survey's instance-versus-call gaps: roughly 114 missing
`genValidSpec` and 21 missing `jsonSpec` in nix-ci, against 1 and 1 in sydtest.

**Done when:** `nix flake check` passes, the split-equals-`check` property holds
over a multi-package fixture, and the corpus run's obligation findings are
reconciled against the survey's gap estimate with every difference explained.

## M7: The types tier

`HsNoSemigroupOnText`, `HsNoCatchAllOwnSum`,
`HsMonomorphicOverConstraints`, `HsPreferText`, via `.hie` files.

Note from the survey that the cheap literal-operand approximation of
`HsNoSemigroupOnText` already finds 1,481 occurrences with no types at all, so
it belongs in M5 as a syntactic check and M7 only widens it. That reordering means
M7 is smaller than the survey implied.

Enable `-fwrite-ide-info` in the normal build rather than a variant, accepting the
one-time cache invalidation.

**Done when:** `nix flake check` passes with the types tier active, and the tool
without `--hie-dir` states which rules it skipped.

## Not planned

Deliberately, with the reason:

- **`CommentRestatesCode` and `CommentTestNarration`.** The heuristic core.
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

**Both decisions that blocked work are settled**, and one of them is work now.
A rule may opt out of being suppressible, so `ProseNoEmdash` at 275 findings
ships as one that cannot be refused rather than as 275 suppressions nobody would
write. What that needs is a way for a rule to say so, a report that says why the
finding cannot be refused, and a suppression naming such a rule reported as the
mistake it is. It is M1 work, because `ProseNoEmdash` is an M1 rule and nothing
else wants it.

Note that the tool has no severities to add this to. It had a class field that
`list-rules` printed and nothing acted on, and it is gone: every rule fails the
run, and a repository that does not want a rule's findings turns the rule off.
So this is a property of its own rather than a third value of something.

The guide files stay where they are. A rule does not have to cite a guide, which
is what the other decision came to, so `ruleGuide` becomes optional rather than
the guides moving here to make every citation resolvable.
