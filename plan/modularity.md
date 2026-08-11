# Modularity

Requirement: adding a rule must be really easy, and the per-rule code must be
tiny compared to the whole project.

That is a design constraint on the fact schema, not a coding style. A rule is
small exactly when the facts it needs are already extracted and the shape it fits
already has a combinator. So this document is mostly about grouping the 80
enforceable rules by *shape* rather than by topic, because shape is what can be
factored out.

## The budget

| | Target |
|---|---|
| Haskell for a rule in an existing family | 3 to 15 lines |
| Haskell for a rule needing bespoke logic | under 40 lines |
| Test code per rule | **zero** |
| Resource files per rule | 2, one clean and one dirty |
| Central lines touched | 3, two of them demanded by the compiler |
| Files touched outside the rule's own module | 1 |

If adding a rule needs more than that, either it belongs to a family that has no
combinator yet, or it needs a fact that extraction does not produce. Both are
real costs, and both are one-time costs paid on behalf of every later rule of the
same shape.

## The three central touch points

Hyper-modular does not mean zero central registration. It means the central
registration is one line, in one place, and mechanically checked.

```haskell
-- 1. Hopinion.Rule.Id
data RuleId = ... | CommentBareTodo | ...

-- 2. Hopinion.Rule.Registry
ruleFor :: RuleId -> Rule
ruleFor = \case
  CommentBareTodo -> BareTodo.rule
  ...

-- 3. hopinion.cabal, via hpack: the new module in exposed-modules
```

`ruleFor` as a `LambdaCase` over the closed enum is the important choice. It keeps
registration to one line per rule while making completeness a **compile-time**
guarantee through `-Wincomplete-patterns`, so a registered-but-forgotten rule
cannot exist. A `Map RuleId Rule` built from a list would have made this a
runtime lookup returning `Maybe`, which would weaken `ruleLevel` from total to
partial and undermine the level-based annotation judging in levels.md.

Everything else about a rule lives in the rule's own module, including its
metadata. There is no central table of levels, classes, guide references or
messages:

```haskell
module Hopinion.Check.Comment.BareTodo (rule) where

rule :: Rule
rule = Rule
  { ruleId = CommentBareTodo
  , ruleLevel = LevelModule
  , ruleClass = ClassError
  , ruleGuide = GuideRef "comments.md" "A bare TODO"
  , ruleImpl = ImplModule check
  }

check :: ModuleFacts -> CheckResult
check = commentPatternRule bareTodo "A TODO needs an issue reference or a concrete statement of what is missing"
  where bareTodo = ...
```

`ruleLevel` and `ruleClass` then become field accessors through `ruleFor` rather
than central pattern matches, which removes three files that would otherwise be
edited for every single rule.

## Rich facts, thin checks

The lever that makes checks small is that `ModuleFacts` already carries the
derived information, so a check is usually a list comprehension over it. From
data-model.md, extraction already produces declarations in source order, the
identifier occurrence set per declaration, comments with attachment and their
Haddock identifier references, instances with their origin, and fields with their
strictness.

That is why `HsNewtypeNotSynonym` is six lines and not sixty:

```haskell
check facts = findings
  [ finding (declFactSpan d) "Use a newtype, not a type synonym, for a domain scalar"
  | d <- moduleFactsDecls facts
  , declFactKind d == DeclTypeSynonym
  , synonymTargetIsScalar d
  ]
```

The corollary is the one real cost in the design: a rule needing a fact that
extraction does not produce must extend the extractor, and that is a change to
shared code with shared consequences. Extraction is therefore the part to design
generously and the part to review hardest.

## The families

Every enforceable rule assigned to exactly one family. `plan/scripts/check-plan.sh`
asserts this assignment is total and disjoint against rule-triage.md, so the
claim stays true as rules are added.

**F1 CommentPattern** (7). A pattern list over comment text plus a message. Roughly
3 lines each.
`CommentChangelogNarrative`, `CommentUncheckedClaim`,
`CommentPositionalReference`, `CommentWorkaroundUpstreamReason`,
`ProseNoVerifyWord`, `ProseNoNotXButY`, `ProseNoEmdash`

**F2 CommentShape** (5). A predicate on one comment block's text or geometry.
`CommentWrap80`, `CommentOneSentencePerLine`, `CommentDecorativeBanner`,
`CommentCommentedOutCode`, `CommentBareTodo`

**F3 CommentVersusCode** (8). Compares a comment block against the declaration it
is attached to. The refactor-safety family, and the one that most repays a good
combinator.
`CommentDanglingName`, `CommentHaddockListsCallers`,
`CommentRestatedLiteral`, `CommentArgumentPosition`,
`CommentDuplicatesSignature`, `CommentHaddockRestatesConstant`,
`CommentRestatesCode`, `CommentTestNarration`

**F4 CommentPlacement** (3). A predicate on attachment rather than on text.
`CommentSectionLabelInFunction`, `HsNoSectionHeadersInCode`,
`HsStrictFields`

**F5 DeclPredicate** (18). A predicate on one declaration. The largest family, so
its combinator matters most.
`HsNewtypeNotSynonym`, `HsNoCustomShowRead`, `HsMultilineRecord`,
`HsRecordFieldPrefix`, `HsLambdaCase`, `HsLetOverWhere`,
`HsOneLetPerBinding`, `HsLocalTypeSignatures`, `HsWhereHoldingLogic`,
`HsNoDomainBool`, `HsTextViaPack`, `HsNoSemigroupOnText`,
`HsAppOnlyMain`, `HsTestOneSpecPerFile`, `TestExactAssertions`,
`TestAssertWholeValues`, `TestNoTestHelpers`, `TestTestableTopLevel`

**F6 DeclOrder** (5). A relation over positions in the declaration list. One
combinator taking a comparator covers all of them.
`HsTypesAboveUses`, `HsInstanceAdjacentToType`,
`HsInstancePriorityOrder`, `HsTestSpecTopmost`,
`HsOrderEntrypointFirst`

**F7 Obligation** (7). A table row. **Zero lines of code each**, per
obligations.md.
`TestGenValidSpecPerGenValid`, `TestJsonSpecPerJsonType`,
`TestRoundtripForSerialisation`, `TestGoldenForExternalOutput`,
`TestTestLaws`, `HsInstancesLawAbiding`, `HsSpecFilePerModule`

**F8 Layout** (12). A predicate on the project model. No Haskell parsing.
`HsStackYamlAtRoot`, `HsPackageDirMatchesName`, `HsSrcAndTestDirs`,
`HsTestSuiteNaming`, `HsGenValidInGenPackage`, `HsPreferredLibraries`,
`HsNoLenses`, `ProcNoMocking`, `LoopsDocumentedPerProject`,
`NixUseFlakes`, `NixOverlayLocation`, `NixModuleNaming`

**F9 ConfigContent** (6). A predicate on a config file's contents.
`HsHlintBansPartial`, `HsNoWeederExceptions`, `HsFewExtensions`,
`NixNoFlakeUtils`, `NixAgenixSecrets`, `NixX86_64Only`

**F10 ProjectIndex** (5). Needs cross-package tables. Bespoke, around 25 lines
each.
`CommentDanglingHaddockRef`, `CommentCopyPastedTwin`,
`HsTestDescribeOrder`, `HsClassesOnlyForPolymorphism`,
`HsRecordSyntaxForProducts`

**F11 Types** (3). Needs `.hie` enrichment.
`HsNoCatchAllOwnSum`, `HsMonomorphicOverConstraints`, `HsPreferText`

**F0 Parent** (1). No implementation; satisfied by its subchecks.
`CommentRefactorSafe`

## What the distribution says

| Family | Rules | Per-rule cost |
|---|---|---|
| F7 Obligation | 7 | a table row |
| F1 CommentPattern | 7 | ~3 lines |
| F8 Layout | 12 | ~5 lines |
| F2, F4, F9 | 14 | ~8 lines |
| F5 DeclPredicate | 18 | ~12 lines |
| F6 DeclOrder | 5 | ~10 lines |
| F3 CommentVersusCode | 8 | ~15 lines |
| F10, F11 | 8 | ~25 lines |

**63 of 80 rules cost 12 lines or fewer**, and 26 of those cost 5 or fewer. Eleven
combinators carry the whole rule set, and the two largest families are also the
two cheapest per rule.

This also reorders effort inside the milestones: **build the family combinator
before the second rule of that family, never before the first.** A combinator
written speculatively for one rule is a guess; written for the second, it is
factored from two real cases.

Those numbers count the rule, and a rule above the module level is now its query
as well as its table: the joins happen in SQL, so what a rule is made of is a
`persistLowerCase` block, an esqueleto query, and what to say about the rows it
returns. That does not change the budget, because the query is the part a family
combinator factors out, which is what makes an obligation rule a table row once
the second one exists.

What the first two rules that own a table showed
is that a rule pays for its file as well: fourteen `LANGUAGE` pragmas apiece,
every one of them for what persistent's quasi-quoter generates, which over
eighty rules is a thousand lines of pragma against a budget of twelve lines of
rule. They are `default-extensions` on the library now, and a rule module starts
at one or two. `TemplateHaskell` and `QuasiQuotes` are deliberately not among
them: they change how a file is parsed, and a module that generates code should
say so at the top of itself.

## Zero test code per rule

The other half of "per-rule code is tiny" is that the test suite must not grow
per rule either.

One generic spec enumerates `[minBound .. maxBound] :: [RuleId]` and, for each,
discovers `hopinion-gen/test_resources/Rule/<RuleId>/`, runs the rule over every
module there, and compares against a golden findings file. Adding a rule adds two
resource files and no test code.

The same spec asserts the meta-properties, so they also cost nothing per rule:

- Every `RuleId` has a resource directory, or is `ImplUnimplemented` with a
  milestone.
- Every resource directory names a real `RuleId`, so a renamed rule cannot leave
  orphaned resources.
- Every rule finds nothing in its `good.hs` and something in its `bad.hs`. This
  one catches the most embarrassing possible bug, a rule that never fires, and it
  is free.
- Ormolu invariance, for every rule not flagged format-sensitive.

This satisfies the standards' own test rules without effort, since there is one
`spec` per file, no per-rule test helpers, and no duplication to avoid.

## Adding a rule, end to end

The whole procedure, for a rule in an existing family:

1. Add the constructor to `RuleId`. The build now fails, which is the point.
2. Write `Hopinion/Check/<Area>/<Name>.hs`, exporting only `rule`.
3. Add one line to `ruleFor`. The build passes again.
4. Add `test_resources/Rule/<RuleId>/good.hs` and `bad.hs`. A `scenarioDir`
   runs one test per file, so a further case is a further file named `good*` or
   `bad*`, and still no test code.
5. Run `stack test hopinion --pedantic --test-arguments "--golden-start"`.
6. Run `scripts/corpus-run.sh` and record the finding count in corpus.md.

Steps 1 and 3 are the only edits outside the rule's own module and its
resources,
and the compiler demands both. Step 6 is the one that decides the shipping class,
and it is the only step that needs judgement.

## Anti-goals

**No plugin system, no dynamic loading, no rule DSL.** The user of this
extensibility is the author of the standards, working inside the repository, so
the extension point is a Haskell module and a recompile. A DSL would only pay off
if non-Haskell users needed to add rules, and they do not.

**No type class for rules.** A class with one instance per rule would be the
obvious object-oriented shape and it buys nothing here: there is no generic code
polymorphic in a rule type, so a record of functions is the right encoding. This
is the standards' own rule about writing a function before writing an instance.

**No abstraction over the families themselves.** Eleven combinators with
different signatures is correct. Unifying them behind one interface would add a
layer that every rule has to be understood through, which is the opposite of the
requirement.
