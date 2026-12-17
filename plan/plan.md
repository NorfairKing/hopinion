# Plan

What is left to build, and what constrains how it gets built. rules.md is the
catalogue of rules not yet written; this is the order to write them in.

## What exists

Rules at each of the four levels; rules.md lists every one that ships. Among
them:
`CommentBareTodo`, `CommentCouplingConnection`, `HsLambdaCase`,
`HsNoCustomEq`, `HsNoCustomOrd`, `HsNoCustomShowRead`, `HsNoFilePath`,
`HsNoSemigroupOnText`, `HsNoStringError`, `HsPrefixNaming`,
`HsRecordFieldPerLine`, `HsTestOneSpecPerFile` and
`TestNoTestHelpers` at the module level, `HsAppOnlyMain`
and `HsGenValidInGenPackage` at the package level,
`TestGenValidSpecPerGenValid`, `TestJsonSpecPerJsonType` and the law specs
`TestEqSpecPerWrittenOutEq`, `TestOrdSpecPerWrittenOutOrd`,
`TestMonoidSpecPerWrittenOutMonoid` and
`TestHashableSpecPerWrittenOutHashable` at the project level, and `HsUseHlint`
at the repository level.

Under them: extension resolution and two parser passes, comment attachment,
declaration, instance and expression extraction, a fact store per package in
SQLite, a project layer that answers from those stores alone, a repository
phase over the repository's own files, suppression
parsing and matching, a report that draws findings against the source they point
at, and Nix builders that turn all of it into one derivation per package plus
one for the repository.

`.hie` and `.hi` artifacts are read, but only for what a splice generated. The
types tier is not built.

## What must stay true

Break one of these and the tool stops being worth running.

**A rule says there is something to fix, or there is not.** There is no third
answer. `CheckResult` carries findings and nothing else, and it must stay that
way: a checker that can say "I cannot tell" about code somebody has to decide
about is a checker whose silence means nothing.

**A suppression that answers for nothing is an error.** That is what makes
on-by-default with unlimited local escapes safe. Three ways one stops being
relevant, and each fails the run: it suppresses nothing, it suppresses more than
one finding at once, or it is written somewhere it cannot attach. Remove any of
those three and suppressions start accumulating silently, which is the failure
mode every ratchet has.

The first has two ways of being true and one complaint. A rule can run over a
file and report nothing the suppression could answer for, and a rule can be one
that is never run over that file at all: a file under a source directory no
component claims, or a preprocessor's input, whose Haskell only exists at build
time. The second is the quieter, since nothing there is parsed and so nothing
there is judged, but the verdict is the same one and the report does not
distinguish them. Which file it happened to be written in is the tool's problem;
what the reader is owed is which suppression suppresses nothing.

Reaching that verdict without a parser is a scan, and every step the scan can
share with the parser it shares: what announces a suppression, how the rule is
read out of it, and whether this run makes that rule. One the scan finds and
cannot name a rule for fails the way it would in a file that is read. A file
under no source directory at all is outside what a package run reads and is
therefore not covered.

**A suppression the report offers must be one the parser accepts.** The report
tells a reader what to write and where; if the parser then rejects it, the tool
has lied. `suppressionIsFileScoped` is the one place that decides, and both the
hint and the text it offers ask it.

**The artifacts are not optional, and coverage is asserted.** hopinion only
runs as part of a Nix check, over code that build compiled, so at least one
`--hie-directory` is required, and every module read must have both a `.hie`
and a `.hi` file, or the run fails naming the module. An artifact tree missing one module is
indistinguishable at the point of use from no artifacts at all: both say
nothing.

**A module that does not parse fails the run.** It is not a module with no
declarations. The parse outcome is kept in the facts and the project layer
treats it as an error.

**Facts cross a process boundary; source does not.** A package is read once into
a store, and the project layer answers from those stores alone. That is what
makes the Nix side one derivation per package plus one for the repository.
`Hopinion.Report` is the half that crosses; `Hopinion.Report.Render` is the half
that needs source. Keep them apart.

**A rule owns its own table.** The migration, what it writes out of one module,
and the query it answers with. The envelope never learns what is in that table,
which is why adding a rule adds no case to anything central.

The obligation family is the one exception, and it is a family rather than a
rule: one set of tables with the rule id as a column, so a row still belongs to
exactly one rule and no rule can read another's. What each rule would
otherwise own privately is the same three columns, the same join and the same
two questions put to the compiler, and restating all of that per rule would be
four hundred lines of agreement waiting to drift.

**A rule never needs a change to the `hopinion` library.** A repository writing a
rule of its own cannot edit the library it depends on, so nothing a shipped
rule does may need that either. The shipped rules live in the
`hopinion-rules` package and the framework in `hopinion`, so the compiler
holds the core to knowing no rule: a shipped rule can only reach what any other package can.
What makes that possible without paying for it twice is that every source is
read once and handed to every rule whole. A module is parsed once, and a
module rule and a carry get the parse as well as the shared facts, so a fact
only one rule reads is extracted by that rule. A `.hie` or `.hi` file is read
once, memoised, and handed over as the compiler's own value, so a rule that
wants something no helper reads out of it reads it for itself.

**A type belongs to whatever gives it meaning.** A rule's own fact is in that
rule's directory; what more than one rule reads is under `Hopinion.Facts`, one
type per module, and no module re-exports another. That is what makes a
module's imports a statement of what it is about, and what makes a dependency
nobody meant to take show up as a line nobody meant to write.

**An enum-shaped fact goes to the database as the spelling it already has**,
rather than through `Show` and `Read`, so a stored row stays readable and a
renamed constructor cannot silently change what was written. The text and its
parser are one table rather than two, which is why the spellings a person can
type at `--component` are the spellings the store uses.

**The rule set is a value, and rule ids are open.** A repository runs these
rules, plus rules of its own, minus the ones it has decided against, so no
module can hold the list and no enum can hold the names. `ruleSet` refuses two
rules by one id and an id that is not one. A suppression naming a rule that has
been turned off is reported rather than left, which is the same rule as every
other kind of suppression that answers for nothing.

## The four levels

| Level | Sees | Nix |
|---|---|---|
| module | one module's source | inside the package derivation |
| package | every module of one package | one derivation per package |
| project | every module of every package | one derivation over the fact outputs |
| repository | the repository's own files, by path | one derivation over the whole tree |

## M1: Guards

The rules with near-zero volume in the repositories they were surveyed against.
Not cleanup, regression prevention. This milestone delivers real enforcement at
essentially zero adoption cost, which is why it goes first.

`ProcNoMocking`, `HsNewtypeNotSynonym`, `CommentDanglingHaddockRef`,
`HsPreferredLibraries`, `CommentChangelogNarrative`,
`CommentUncheckedClaim`, `CommentDecorativeBanner`, `ProseNoVerifyWord`,
`ProseNoEmdash`.

`ProseNoEmdash` is the outlier: an em dash is common enough in prose that a
repository adopting this rule has hundreds. `[allow:ProseNoEmdash]` is more
absurd than fixing the character, so this milestone also carries **a rule's
right to refuse suppression**: a way for a rule to say so, a report that says
why the finding cannot be refused, and a suppression naming such a rule reported
as the mistake it is. Nothing else wants it, so it arrives with the rule that
does.

There are no severities to add that to. Every rule fails the run, and a
repository that does not want a rule's findings turns the rule off, so this is a
property of its own rather than a third value of something.

**Done when:** `nix flake check` passes and each rule has a finding count
recorded, with any divergence from the survey explained. A divergence is
expected and is information: the survey's regular expression undercounted, or
the parser sees something a regular expression could not.

## M2: The comment fixer

`CommentOneSentencePerLine` and `CommentWrap80` are the largest block of
adoption debt in the whole catalogue and are pure formatting. Repair them
instead of annotating them.

- `hopinion fix`, which reflows comment prose only. Never touches code, never
  rewrites words, never merges or splits a comment block.
- An abbreviation exclusion list, at minimum `e.g.`, `i.e.`, `vs.`, `etc.`, and
  module-qualified names in prose.
- `fix` is opt-in and never runs in CI.

**Done when:** running `fix` on a scratch copy of a repository leaves those two
rules at zero findings, `fix` is idempotent, and `git diff` on the result
contains no change outside comment lines. That last assertion is the one that
matters and it is mechanical: a diff touching a non-comment line is a bug.

## M3: Layout and config

No new machinery, so this is cheap, and it is where the standards are most
mechanically true. A rule about a file at the repository root is a repository
rule, as `HsUseHlint` is.

`HsStackYamlAtRoot`, `HsPackageDirMatchesName`, `HsSrcAndTestDirs`,
`HsTestSuiteNaming`, `HsSpecFilePerModule`,
`HsNoWeederExceptions`, `HsFewExtensions`, `HsNoLenses`,
`LoopsDocumentedPerProject`, `NixUseFlakes`.

`HsSpecFilePerModule` ships as `ratchet`, and deciding what it means for a
package with no gen package is part of this milestone.

**Done when:** `nix flake check` passes and a run produces a per-package table
of layout findings that reads as a to-do list.

## M4: The comment tier

The bulk of the comment rules, once the fixer has removed the formatting noise
and M1 has proved the attachment pass on easy cases.

`CommentPositionalReference`, `HsNoSectionHeadersInCode`,
`CommentRestatedLiteral`, `CommentArgumentPosition`, `CommentDanglingName`,
`CommentDuplicatesSignature`, `CommentHaddockRestatesConstant`,
`CommentWorkaroundUpstreamReason`, `HsStrictFields`,
`CommentHaddockListsCallers`, `CommentSectionLabelInFunction`.

**Done when:** `nix flake check` passes, and every rule in this set has a
measured false positive rate on a hand-audited sample of 50 findings. A rule
above 10% goes back to `warn` and does not ship.

The hand audit is the only part of this plan that cannot be automated, and it is
what earns these rules the right to fail a build.

## M5: Declaration structure

Everything that needs the module-local declaration list and call graph.

`HsTypesAboveUses`, `HsInstanceAdjacentToType`, `HsInstancePriorityOrder`,
`HsOneLetPerBinding`, `HsMultilineRecord`, `HsLetOverWhere`,
`HsLocalTypeSignatures`,
`HsTestSpecTopmost`, `TestExactAssertions`,
`TestAssertWholeValues`, `HsWhereHoldingLogic`, `HsTextViaPack`,
`HsNoDomainBool`.

`HsTestOneSpecPerFile` and `TestNoTestHelpers` shipped ahead of the rest of this
milestone. Both read the top-level declaration list and neither walks the module
itself, so they cost two facts, the shared declarations and the export list the
export rule reads for itself, and nothing more. Their measurement is recorded: zero findings
for the export rule against this repository, and sixty-one for the helper rule,
every one of them in this repository's own test suite and every one of them
fixed rather than suppressed: the helpers that hid what a test asserts became
let-bindings in the spec that uses them, and the ones that build a Spec became
functions in `Hopinion.TestUtils`, which is the fix the rule names.

`HsPrefixNaming` shipped ahead of the rest of this milestone as well, covering
what this file called `HsRecordFieldPrefix` and the constructor half beside it.
It reads the constructors and fields of a data declaration, which is a walk over
the type declarations alone rather than over the whole module. Its measurement
is recorded: ten fields and one hundred and twenty-four constructors against
this repository, every one of them renamed rather than suppressed. The fields
carried an abbreviation of their type's name. The constructors carried a shared
prefix that was not the type's name, which reads as the convention it is only to
someone who already knows it.

**Blocked on a measurement first.** Several of these were not surveyable by
regular expression, so their volume is unknown, and a rule with four thousand
findings changes this milestone's shape. The first task is to implement the
cheapest of them and count. `HsStrictFields` is the one most likely to be
large.

**One walk, not one per fact.** `HsNoSemigroupOnText` brought the first
expression-level fact, and with it a `listify` over the whole module: a generic
traversal of every node, annotations and spans included, to find one kind of
expression. A second such fact is a second traversal, and this milestone is
sixteen rules that want declarations and expressions. So the walking is
centralised: one pass that visits each node once and hands it to whichever
collectors asked for that shape of node, rather than a traversal per fact.
A collector is something a rule brings, never a case in the pass, because a
rule outside this repository has to be able to bring one too.

Done: a module rule written as `ModuleCheckOverNodes` names the type of node it
wants by the type of its argument, and `Hopinion.Nodes` collects every wanted
type in one walk per module.
On the `hopinion` package, the five rules that walked for themselves went from
0.145 s to 0.071 s together, and a further such rule adds no walk.

Still open: the walk visits about 877,000 nodes on the `hopinion` package, and
most are characters of strings and exact-print annotations that no rule asks
for. Skipping a subtree whose type cannot hold a wanted type would cut that by
about three quarters. Working that out needs each type's field types, which
`gunfold` gives without building a value, and a `dataTypeOf` over a value never
forced, which `.hlint.yaml` bans today.

Three things that rule had to work out belong to that pass rather than to it,
because every rule about an expression needs them and each is a way to be
quietly wrong:

- Which node of a nest is the one to report, so a chain is one finding rather
  than one per operator.
- Parentheses and type signatures peeled, since neither changes what an
  expression is.
- Source order rather than the tree's shape. `GhcPs` carries no resolved
  fixity and nests every infix application to the left whatever the real
  associativity is, so a rule reading operands off the tree is reading a
  grouping the compiler will not use.

`HsOrderEntrypointFirst` is deliberately **not** here. It needs a partial order
over the call graph, it is the one check tempted into auto-fix, and it should
wait until the rest of the structure tier is settled.

**Done when:** `nix flake check` passes, every rule in the set has a finding
count recorded, and no rule in it walks the module itself.

## M6: The obligation engine

The highest-value milestone and the one with the most machinery, which is why it
is late rather than early despite the value.

- A project index built from per-package facts.
- Instance discovery across all five syntactic forms. Most instances in a
  codebase that uses generic deriving arrive through `deriving ... via`, so an
  engine that only understands `instance C T where` would miss most of the JSON
  instances it exists to check.
- `TestRoundtripForSerialisation`, `TestGoldenForExternalOutput`,
  `HsInstancesLawAbiding`, `TestTestLaws`. What they share is written and six
  rules use it already, four of them the law specs, so what is left per rule
  is its tables and a copy of the pipeline.
- Instance discovery through `.hie` for the classes those rules name, which is
  the half of the engine that abstains rather than concludes today.
- Then the remaining project-tier rules: `HsTestDescribeOrder`,
  `CommentCopyPastedTwin`, `HsClassesOnlyForPolymorphism`,
  `HsRecordSyntaxForProducts`.

**Done when:** `nix flake check` passes, the property that a split run and a
whole-project run agree holds over a multi-package fixture, and the obligation
findings are reconciled against a hand count with every difference explained.

## M7: The types tier

`HsNoSemigroupOnText`, `HsNoCatchAllOwnSum`, `HsMonomorphicOverConstraints`,
`HsPreferText`, through the type information in `.hie` files.

What `HsNoSemigroupOnText` still wants from types is the concatenations with no
literal in them, which is where `T.pack x <> y` and `show x <> y` live, and
telling a `Builder` from a `Text` so it stops asking at the one place `<>` is
the right operator.

**Done when:** `nix flake check` passes with the types tier active.

## Not planned

Deliberately, with the reason:

- **`CommentRestatesCode` and `CommentTestNarration`.** The heuristic core. They
  need the tool to have earned trust, and they are the clearest case for a
  language model review pass rather than a linter.
- **The Nix rules.** A Haskell tool has no business parsing Nix. A separate
  small checker, later.
- **A query DSL for checks.** Only worth it if the rule count makes
  one-module-per-rule painful, which it has not yet.
- **Editor integration.** The `module` command is the seam it would use, so
  nothing needs designing now.

## Adding a rule

For a rule in a family that already has a combinator:

1. Write `Hopinion/Check/<Area>/<Name>/Rule.hs`, exporting only `rule`, with its
   id written as a literal in it. A rule is a directory, so anything else only
   that rule needs goes beside it: `Fact.hs` for a fact nothing else reads,
   `Extract.hs` for the reading of the parse tree that produces it, from the
   `ParsedModule` the check is handed. A rule that needs neither is the one
   module.
2. Add one line to `builtinRules`.
3. Add `test_resources/Rule/<RuleId>/good.hs` and `bad.hs`. A `scenarioDir` runs
   one test per file, so a further case is a further file named `good*` or
   `bad*`, and still no test code.
4. Run the suite with `--golden-start`, which writes the golden of what the rule
   says about each of them: the finding's span, what it is about, and its
   message.
5. Run the tool over a corpus and record the finding count, which is what decides
   the shipping class.

Step 2 is the only edit outside the rule's own directory and its resources,
and none of it is in the `hopinion` library. A fact a second rule starts reading may
move into `Hopinion.Facts` so the two share it, which is a choice made for
sharing rather than a step a rule cannot do without. Adding the module
and not the line leaves a rule nothing runs, which the resource listing test
catches in both directions. Step 5 is the only step that needs judgement.

A rule in the obligation family writes out its whole pipeline over tables of
its own, a copy of the other obligation rules' with its own classes and
combinator, and shares with them only what touches no table, in
`Hopinion.Check.Obligation`. Its resources are a repository per case rather
than a module, since the level is project.

A rule a repository writes for itself takes the same steps minus the second: it
goes in that repository's own library, which depends on `hopinion` and on
`hopinion-rules`, in a function that calls `hopinionWith` with `builtinRules` and its
own rules, and that its executable's `main` names.

### The budget

| | Target |
|---|---|
| Haskell for a rule in an existing family | 3 to 15 lines |
| Haskell for a rule needing bespoke logic | under 40 lines |
| Test code per rule | **zero** |
| Resource files per rule | 2, one clean and one dirty |
| Files touched outside the rule's own module | 1 |

If adding a rule needs more than that, either it belongs to a family with no
combinator yet, or it needs a fact no rule has extracted yet. Both are
real costs, and both are paid once on behalf of every later rule of the same
shape.

The current ratio is against the budget: 7,258 lines of infrastructure carrying
1,162 lines of rules over thirteen rules, where the design predicted roughly
1,300 carrying 55. What the spread says is that the budget holds exactly where
a family has a combinator and nowhere else. The two obligation rules are 30 and
33 lines, which is the row the family predicted, and they are the cheapest
things here because the engine under them is counted as infrastructure. The two
cheapest rules that walk the parse tree are 35 lines each, which is the budget
holding once the facts they need are already extracted. The dear ones are the
rules that brought their own reading of the parse tree, at 178, 209 and 225,
and that reading is what the centralised walk in M5 exists to stop paying for
twice.

A rule's cost is now its whole directory rather than one module, which is what
makes it comparable. `HsNoSemigroupOnText` is 178 lines: 30 of rule, 44 of fact,
104 of reading the parse tree for that fact. The reading is the part a later
rule about expressions should not have to pay again.

The two test-file rules are the other end of that: 67 and 56 lines, both of them
rule and neither of them extraction, because the declaration list was already
read for comment attachment and the export list is twenty-five lines of fact and
thirty of reading, paid once. Most of what is left in each is the sentence a
reader is owed, which the budget never counted and which is the part worth
spending on.

## Anti-goals

**No plugin system, no dynamic loading, no rule DSL.** The extension point is a
Haskell module and a recompile, because the person adding a rule is the person
who wrote the standard and works inside the repository.

**No type class for rules.** A class with one instance per rule buys nothing:
there is no generic code polymorphic in a rule type, so a record of functions is
the right encoding.

**No abstraction over the families themselves.** Combinators with different
signatures is correct. Unifying them behind one interface would add a layer that
every rule has to be understood through.

## Risks

**Comment attachment is the critical path.** M1, M2 and M4 all stand on it, and
it fails silently when wrong.

**M5 is unsized.** Several of its rules have no count. It could be twice the
size it looks.

**`HsInstancesLawAbiding` is only partly reachable.** A law test is a
genvalidity-sydtest law spec, and `Eq`, `Ord`, `Monoid` and `Hashable` ship as
obligations on written-out instances. `Semigroup` has no law spec to look for,
so it is blocked until one exists upstream. `Functor`, `Applicative` and
`Monad` have specs, but they take a type constructor, and whether the engine's
join on type heads holds for them has not been tried.
