# hopinion

Static analysis that mechanically enforces the Haskell code review standards:
the comment, style, testing and process guides.

The bootstrap exists: the whole spine, carrying three checks, running over three
real repositories and over itself. Everything under `plan/` is still the design
and the plan for the other 77 rules, plus the corpus survey that grounds both.

```
hopinion check <dir>                  the whole project in one process
hopinion module <file>                one module, for an editor
hopinion package <dir> --out DIR       one package: its findings, and its facts
hopinion project --package DIR ...     the project phase, over those
hopinion annotate <dir>               a suppression for every current finding
hopinion judge <report dir> ...       fail if any of those reports has anything in it
hopinion list-rules                   the registry
hopinion explain <RuleId>             a rule's text and where it comes from
```

Every command either **produces** a report or **judges** one, and only judging
can fail. `package` and `project` write theirs to `--out DIR`, as `facts.db` for
the next phase, `report.json` for a later command and `report.txt` for a person,
and succeed whatever is in them. That is what keeps a report readable: a derivation that fails
takes its output with it, so a checker that failed by failing would be a checker
whose report you cannot read. `check` and `module` are the interactive commands
and decide for themselves, because a person running one wants the shell to know
the answer.

There are two exit codes, 0 and 1, and which kind of complaint it was lives in
the report where it can be read rather than in a number that has to be looked
up.

Feedback loops are in CLAUDE.md.

Working name, so every package name, module prefix and flake output in the plan
says `hopinion` and would need a rename together if that changes.

**Everything under `plan/` is planning material and is meant to be deleted once
the thing it describes exists.** Only this file and CLAUDE.md are expected to
outlive it, and cleanup is `rm -r plan/` plus trimming the two tables below, since
those pointers are the only things outside `plan/` that reach into it. No code or
tooling outside `plan/` may depend on it.

| Document | Contents |
|---|---|
| plan/bootstrap.md | **Start here.** The concrete M0: every piece of infra, three checks, wired into nix-ci |
| plan/plan.md | Milestones M0 to M7, each with a completion criterion |
| plan/rule-triage.md | All 125 rules, bucketed by how they can be enforced. The spec |
| plan/corpus.md | What the standards actually cost, measured on sydtest, nix-ci and centjes |
| plan/modularity.md | How adding a rule stays tiny. Every rule assigned to a family |
| plan/annotations.md | `[allow:...]` suppression annotations, and what they replace |
| plan/annotation-syntax.md | The syntax options, measured against marginalia and tagref. Undecided |
| plan/architecture.md | Substrate choice, the pipeline, rule identity, output contract |
| plan/levels.md | Module, package and project levels, and how Nix caches them |
| plan/data-model.md | The types. Everything else is a function between them |
| plan/comment-attachment.md | The critical path. What a comment is about |
| plan/obligations.md | The engine that finds missing code rather than bad code |
| plan/generated-code.md | Reading what Template Haskell generated, so a rule need not switch itself off |
| plan/simplification.md | What the tool carried and did not need, and what pays for itself |

Documents inside `plan/` reference each other by bare filename.

| Script | Purpose |
|---|---|
| `plan/scripts/survey.sh` | Re-measure the corpus. Writes `plan/corpus/survey.tsv` |
| `plan/scripts/check-plan.sh` | Assert these documents stay consistent with each other |

`plan/scripts/check-plan.sh` is the feedback loop for the plan itself. It catches rule
renames that break cross-references, counts that drift from their tables, family
assignments that go stale, and the two prose rules the standards impose on
themselves. It passes as of this writing.

## Requirements

As given, in order:

1. Enforce the code review standards automatically, so review attention goes to
   what a checker cannot see.
2. **Every rule is on by default.** No per-project rule selection, no path
   exclusions, no report-only mode.
3. **The only escape is an annotation** at the site of the finding, a comment with
   a marker, and it must say why.
4. **The tool is project-wide**, because cross-module information is needed. A GHC
   plugin alone cannot do it.
5. **Split by level** so Nix caches per package and re-runs only what changed.
6. **Hyper-modular.** Adding a rule must be really easy, and per-rule code tiny
   against the whole. Budget and family assignment in modularity.md: 63 of 80
   rules cost 12 lines or fewer, and test code per rule is zero.

Added since, in the order they were settled. These came from building the thing
and are as binding as the six above:

7. **Only Nix has to be able to run it.** Running by hand stays possible where it
   costs nothing, and the interactive commands rely on it, but no design decision
   is made to keep a non-Nix path working.
8. **A rule says there is something to fix or there is not.** "I cannot tell" is
   not an answer it may give. Where the source cannot say, hopinion asks what
   the compiler wrote down; where that cannot say either, the question is
   narrowed until it can be answered, or the run fails for want of an input.
   This replaced abstentions, which were the polite form of not knowing and are
   gone: see generated-code.md for what each unknown became.
9. **A build's answers must be complete.** Given any `.hie` directories they have
   to cover every module read, both its `.hie` and its `.hi`, because a module a
   build left out is indistinguishable at the point of use from a run with no
   build, and that silence reads as compliance. See generated-code.md.
10. **A rule's logic belongs in its query.** Facts are relational and the joins
    happen in SQL, so a rule is its query plus what to say about the rows, and
    the parts that are not joins stay Haskell.

## Why a new tool

The four existing tools own four territories, and almost none of the standards
live in them. hlint owns expression-level rewrites, weeder owns dead code and
unused instances, GHC warnings own partiality and exhaustiveness, ormolu owns
whitespace. What is left over, and unowned:

1. Comments as analysable artifacts. hlint essentially ignores them, and 23 rules
   are comment rules.
2. Declaration order and adjacency.
3. Cross-artifact obligations, which find missing code rather than bad code.
4. Repo and package layout.
5. Type-aware idioms hlint structurally cannot reach, such as `<>` at `Text`.

This is not a case for more hlint configuration. hlint's rule language is
expression rewrites, so it cannot express declaration order, comment attachment, a
cross-file obligation, or "this class has one instance", and it has no plugin API.

Measured against the triage: 14 of 125 rules are enforced today, 80 are
enforceable, so the tool takes the enforced share from 11% to 75%.

## Self-hosting

The guide files are the spec, so keep them wired to the implementation rather than
merely aligned with it:

- Every rule has a stable id, and `RuleId` is a closed enum, so registry
  completeness is a compile-time property through an exhaustive `LambdaCase`.
- Every check module cites its rule id and owns its own metadata. Connect the rule
  text and its check with a `[check:tag]` / `[check:ref]` pair so changing either
  surfaces the other in review.
- The rule inventory is golden-tested against the guide files, so a rule cannot be
  added to the standards without the tool noticing it is unimplemented, ratcheted,
  or explicitly human-only.
- The tool's documentation of what it checks is generated from the registry.

hopinion is also its own first subject: a Haskell project under these standards,
running against itself in CI.

## Loose design notes

**Refactor-safety has a metamorphic formulation.** `CommentDanglingName` can be
defined operationally: apply a mechanical refactor, and ask whether any comment now
names something absent. Same predicate as the static check, and the better way to
test it, since it generates cases from real refactors instead of hand-written
fixtures.

**Fix mode is opt-in and never runs in CI**, with one exception the corpus forced.
Reordering declarations stays manual because it fights `git blame`. But comment
reflow is mechanical and safe, and it accounts for 2,302 of about 6,300 corpus
findings, so `hopinion fix` repairs comment formatting rather than making anyone
annotate a third of the debt. Prose rewriting stays out of it.

## Open decisions

Yours to make, since they turn on preference or on things outside the repo:

1. **Do the guide files move into this repo**, with home-manager reading them from
   here? This is what makes the self-hosting property real rather than
   aspirational, and it is M0 work because `ruleGuide` and the golden test against
   the guides both depend on it.
2. **Is `HsNoSemigroupOnText` an aspiration or a refactoring project?** The
   corpus has **1,481 violations**, every sampled one genuine. Nothing in the tool
   depends on the answer, since `--annotate` handles either, but discovering this
   during adoption would be worse than deciding it now.
3. **What does a law test look like in this stack?** `eqSpec`, `ordSpec`,
   `semigroupSpec`, `monoidSpec`, `validitySpec`: each called **zero** times across
   1030 modules, against 16 `Semigroup`/`Monoid` and 106 `Validity` instances. So
   `HsInstancesLawAbiding` has no target and cannot ship until the combinator is
   chosen. Blocked, not merely unimplemented.
4. **Does the comment tier belong here or in marginalia**, which already parses
   comments in every repo? My reading is here, for fidelity and for mode.
5. **Can a rule opt out of being suppressible at all?** `[allow:ProseNoEmdash]` is
   more absurd than fixing the character, and at 275 findings this is concrete
   rather than theoretical.
6. **There is no secret scanner anywhere in the documented toolchain**, though the
   standards require one.

Mine to settle by trying things out, recorded so they are not forgotten:

7. Does hlint already cover the function-equation and multi-equation forms of the
   LambdaCase rule? If so, `HsLambdaCase` moves to bucket A.
8. Hand-audited false positive rates for the M4 comment rules, which decide their
   shipping class. The plan gates M4 on this.
9. The volume of the nine rules no regular expression could survey. First job after
   a parser exists.
10. What obligation means for a package with no gen package.
    **Settled twice.** First as one abstention per package, so the missing
    container was reported once. Then, when "I cannot tell" stopped being an
    allowed answer, as a finding at every instance: the package has nowhere to
    put any of these tests, each one is a thing to fix, and each is somewhere a
    suppression can be written, which a cabal file is not. On sydtest that is 22
    findings in one package where it used to be one abstention.
11. Whether `PersistField`'s 53 instances have a roundtrip spec under a name the
    survey missed, or are genuinely untested.
12. Discover packages by walking for `.cabal` files or by reading `stack.yaml`.
    **Settled:** walk, and stop descending at a package.
13. Should the tool refuse to run when one module fails to parse?
    **Settled:** yes. The failure is kept in the facts, and the project layer
    treats it as an error rather than as a module with no declarations.
14. Per-package check derivations failing individually, versus one aggregate.
    **Settled:** per package, plus a project derivation over the fact outputs.
    On nix-ci that is 22 package checks and one project check, and changing one
    package's source rebuilds three derivations rather than all 23.
15. Whether `hopinion check` shares the split path's code, and how to keep the
    equivalence property from being trivially true.
    **Settled:** shared layers, distinct plumbing. `check` round-trips facts
    through the codec in memory, and `SplitSpec` compares it against facts
    written to disk and read back by the `project` command.
16. Whether a suppression reason should be rejected for being too thin.
    Still open. Non-empty is all that is enforced.
17. Whether a file-scope annotation must sit at the top of its file.
    **Settled:** no, `[allow:file:...]` reaches the whole file wherever it is
    written, since its reach comes from its syntax rather than its attachment.
18. Whether the `module` command's context is a file or flags.
    **Settled:** flags, so the command never has to discover anything.

## Generated code, which the source cannot see

The corpus generates a lot of it: 9 persistent quasiquote blocks, 159 splices,
**113 of 1030 modules affected**. A parser reading those modules sees the splice
and not what it produces, and both sides of an obligation can be produced by
one: an instance that creates the obligation, and the call that meets it.

For a while the answer was to abstain, and to count the abstentions. That is the
polite form of not knowing, and it is gone. **A rule says there is something to
fix or there is not**, so each half is put to the compiler instead:

- **What a module declares** comes from its `.hi` interface, which lists every
  instance it defines, written or derived or generated, and records them the
  same way. A generated `GenValid` instance is an obligation like any other, and
  its finding points at the file because a generated instance is at no line.
- **What a module generated a call to** comes from its `.hie` file. A splice's
  whole expansion arrives as one node carrying the union of every name it
  produced, so the shape is gone but the names are not, and two names in one
  expansion is the strongest evidence available that one was applied to the
  other. A test suite whose generated code never names the type did not test it,
  which is what makes the finding safe to report.

`checksFor` takes the package set that built the code and hands both files over,
so a run through the Nix builders always has them and there is no source-only
path to fall into by forgetting a flag.

**Given any, they must cover every module read**, both files for each. A build
that left one out says nothing about it, which is what a build with nothing to
say looks like too, so that hole would be a rule answering from ignorance
without saying so. The project phase fails the run instead, and the builders make
coverage achievable: test and benchmark code is compiled whether or not the
package set runs it, since cabal does not build it otherwise and the test suite
is where an obligation is met, and each component's files are kept apart, since
every component with a `main-is` has a module called `Main` and one tree can hold
only one of them.

A run with no build behind it, which is `hopinion module` and `hopinion check` by
hand, answers from the source alone and says how many modules a build spoke for,
which is none. See generated-code.md for what each of GHC's three artifacts can
and cannot answer.

**The cost of that, stated plainly:** adopting hopinion requires a repository's
test and benchmark code to compile. Cabal does not build either unless it is
told to, so both had gone uncompiled in the first repository this was pointed at
and both had rotted, in a benchmark, in two separate ways. Finding that is
arguably the tool working, but it lands as a compiler error inside a check named
after a package, which is not how anyone wants to hear it.

## What the bootstrap settled

Answers that came from contact with real code rather than from argument. The
numbers are in plan/corpus.md.

1. **`ghc-lib-parser` 9.12 against `lts-24.38` works**, from the nixpkgs cache,
   and parses all 789 nix-ci modules with no failures. That was the risk that
   could have changed the substrate decision.
2. **Comments, type applications and Template Haskell use come from the token
   stream**, not the parse tree. The lexer gives a flat, complete list with exact
   spans and needs no traversal, and GHC's whitespace-sensitive lexing separates
   a splice's prefix `$` from the `$` operator for free.
3. **CPP is preprocessed by blanking directive lines**, keeping line numbers and
   both branches of every conditional. hopinion has no build, so it cannot know
   what `MIN_VERSION_foo` expands to. Without this, sydtest has two modules that
   do not parse.
4. **A deriving clause with no strategy is a seventh instance origin.** Which
   strategy GHC picks depends on the extensions in force, so recording it as
   stock would have been a guess. obligations.md listed six.
5. **`AttachedToStatement` has to carry the enclosing declaration**, not only the
   statement's span, or the portable scope key is not recoverable for a comment
   inside a declaration.
6. **A suppression marker starts a comment block.** Without that rule, a
   suppression written under the comment it is about is swallowed into that
   comment and stops being a suppression.
7. **An inserted suppression goes below any comment already there and directly
   above the code.** Above an existing comment its reason runs on into that
   comment, and above an existing Haddock comment ormolu inserts a blank line
   that detaches it. This is the answer to annotations.md's question about
   whether annotations survive ormolu: in that one position, they do.
8. **A comment at the end of a `do` block falls outside its declaration's span**,
   because a span ends at the last token. Indentation is what a person reads
   there, and it is what attachment now uses.
9. **Descending for packages stops at a package**, or a repository whose test
   resources are miniature repositories has them discovered as its own packages.
10. **ormolu moves an end-of-block comment to column zero with a blank line above
    it**, which changes what the comment is about. That module is marked
    format-sensitive rather than asserted invariant, because the invariance would
    be false.

## Suppression syntax

`-- [allow:RuleId] reason`, with `[allow:file:RuleId] reason` for a whole file.
Rule ids are PascalCase and contain no colon, so the bracket can grow a second
colon-separated field later without the id ever being where the ambiguity
lands.

The reason runs to the end of its comment, and a `--` comment is the whole run
of `--` lines, so a reason simply continues onto them. An empty `--` line ends
one, which is what separates a reason from a comment written under it:

```haskell
-- [allow:HsLetOverWhere] The guards need to see both bindings, and a let
-- inside each guard would duplicate the lookup.
--
-- An ordinary comment again, which every rule can still see.
```

Only a suppression is ended that way. Ordinary prose keeps its paragraph
breaks, which the corpus has 1,352 of.

The options this was chosen from, and the measurement that neither marginalia
nor tagref notices this form, are in plan/annotation-syntax.md.

## What a finding looks like

Findings are rendered with [diagnose](https://hackage.haskell.org/package/diagnose),
against the code they are about:

```
[error CommentBareTodo]: A bare TODO. Reference an issue or a URL, or do it.
     ╭──▶ thing/src/Thing.hs@3:1-3:39
     │
   3 │ -- TODO a finding nothing answers for.
     • ┬─────────────────────────────────────
     • ╰╸ A bare TODO: do it, reference an issue, or say concretely what is missing
     •
     │ Note: From comments.md. A TODO needs an issue reference or a URL saying where the follow-up is tracked.
     │ Hint: To suppress, put this against the code it concerns and say why: -- [allow:CommentBareTodo] <reason>
─────╯
```

Four things are deliberate. The code is the rule id, because it is also what
has to be typed to suppress the finding. The marker carries the line from the
standards, so the answer to "says who" is next to the code rather than in a
document nobody opens. The hint carries the exact annotation to paste, because
whether the suppression mechanism gets used depends on it being in front of the
reader at the moment they decide to suppress. And it goes to stderr, as a
compiler's diagnostics do, so `--stats` stays capturable on its own.

Showing the code means having the code, which the project layer does not: it
runs on fact files alone. `hopinion project` therefore takes `--source
PREFIX=DIR` per package, which `nix/checks.nix` passes. That costs nothing in
rebuilds, since a fact file already changes whenever its package's sources do.

Every one of these renderings is pinned as a golden file under
`hopinion-gen/test_resources/Report/`, so a change to what a person sees is a
change to a reviewable artifact.

## Test resources

Everything the suite reads from disk lives under `hopinion-gen/test_resources/`,
one directory per spec, named after it.

| Directory | Spec | Holds |
|---|---|---|
| `Comment/` | `Hopinion.CommentSpec` | One module per attachment case, each beside a golden of what hopinion makes of it |
| `Rule/<RuleId>/` | `Hopinion.RuleSpec` | Per rule, `good*` cases it must stay quiet about and `bad*` cases it must report on |
| `Annotation/` | `Hopinion.AnnotationSpec` | One repository per state a suppression can be in: `suppressed`, `to-annotate`, `self-weeding`, each beside the golden of what the tool makes of it |
| `Annotation/to-annotate.golden/` | `Hopinion.AnnotationSpec` | The same tree after `annotate`, module for module |
| `Example/` | `Hopinion.ExampleSpec` | The `clean` and `dirty` repositories `nix/e2e.nix` drives through the derivations, and the golden of the dirty one |
| `Project/` | `Hopinion.ProjectSpec` | A repository declaring a module that is not there, and one declaring a source directory that is not there |
| `Report/` | `Hopinion.ReportSpec` | A repository with one of every kind of report, and the goldens of how they render |

A spec may have no directory: `DeferredSpec`, `CompiledSpec` and `HieSpec` are
about behaviour with nothing on disk to point at, and `HieSpec` compiles its
fixture with the `ghc` that built the suite, because what it tests is what a
compiler makes of a module.

Nothing may sit there unread, which takes a check at each level.
`Hopinion.TestResourcesSpec` asserts that every directory names a spec that
exists, so both a directory nobody reads and a directory whose spec was deleted
fail. Each spec then asserts the same of its own contents: `RuleSpec` compares
the directory listing against the rule enum, so a renamed rule cannot leave
resources behind; `CommentSpec` runs off `scenarioDir`, so every file in the
directory gets a test, and a golden whose module was deleted fails with it.

`Example/` is the one directory two things read, and deliberately so.
`ExampleSpec` asserts, in one process and in about a second, every property the
Nix checks below rest on: which packages the dirty repository holds, that it
fails at all three levels, and that the finding the path check greps for is
where the grep looks. A change to an example fails there rather than after a Nix
build.

## End to end tests over the Nix machinery

The Haskell suite exercises the layers. `nix/e2e.nix` exercises the derivations
that wire them together, on the same example projects, because several things
are specific to running under Nix and invisible to `hopinion check`: eval-time
package discovery, the source filter, `--rel-prefix` turning a store path back
into a repository-relative one, and `--expect-packages` refusing to run on a
fact file that was not supplied.

| Check | Asserts |
|---|---|
| `e2e-clean-*` | Every builder a consuming flake calls passes on a clean project |
| `e2e-discovers-every-package` | Eval-time discovery finds the packages a person would name |
| `e2e-dirty-report-is-readable` | The report of a dirty project is a build that succeeded |
| `e2e-dirty-package-is-judged-failing` | Judging that report fails |
| `e2e-dirty-project-is-judged-failing` | Judging the project's report fails |
| `e2e-paths-are-repository-relative` | A finding names `thing/src/Thing.hs` |
| `e2e-no-store-paths-in-findings` | No finding names a store path |
| `e2e-withheld-facts-fail` | Withholding one package's facts names that package |
| `e2e-no-packages-is-judged-failing` | The project layer refuses to conclude anything from nothing |
| `e2e-wrong-source-mapping-is-a-complaint` | A `--source` that maps nothing is reported, not shrugged off |
| `e2e-artifacts-are-read` | A build's artifacts change what the run knows, so a check that reads none of them fails |

The assertions come in pairs, because the shape under test is that producing a
report always succeeds and only judging one fails: the report of a dirty project
is built and read, and the judgement over it is watched failing. A builder
nobody has watched fail is a builder that might not be able to. The first
version of the harness made that point against itself: it read the exit status
of a redirection rather than of the tool, so it would have passed whatever the
tool did.

## Self-weeding

An `[allow:...]` that has stopped being relevant fails the run. That is what makes
on-by-default with unlimited local escapes safe, so it is worth being exact
about every way one can stop being relevant.

| | Reported as |
|---|---|
| It suppresses no finding | an unused suppression |
| Another suppression already answers for its finding | an unused suppression |
| It names a rule that no longer exists | a broken suppression |
| It names no rule, or several | a broken suppression |
| It has no reason | a broken suppression |
| It sits in a documentation comment | a broken suppression |
| It is attached to nothing | a broken suppression |
| It is in a file no cabal component claims | a broken suppression |
| It answers for more than one finding | an over-broad suppression, and the findings it answers for stay suppressed |

The second row is the one that is easy to miss and the reason the matcher is
written the way it is. **Exactly one suppression answers for each finding**: the
most precisely placed, then the nearest, then the earlier. Asking instead
whether a suppression covers any finding at all would let a second suppression
over the same code ride along on the first one's back forever, which is exactly
the silent accumulation the mechanism exists to prevent.

The last row is deliberately not an error, per annotations.md: a coarse
placement is sometimes what the author wants, so it is reported rather than
rejected.

Six of these rows meet in one repository,
`hopinion-gen/test_resources/Annotation/self-weeding`, and what the tool says
about it is a golden beside it. That is the table above made checkable: each row
appears in the golden against the line that provoked it, and the one suppression
in that module which does answer for a finding is the one absent from it.

Each level judges exactly the suppressions naming its own rules, which is what
keeps this sound without a global pass and what makes `ruleLevel` needing to be
total load-bearing rather than decorative. One consequence: `hopinion module`
judges only module-rule suppressions, so it is not the command that weeds.
`check`, `package` and `project` between them cover all three levels.

## Deferred from the plan, deliberately

- Fact fields no bootstrap rule reads: imports, exports, per-declaration
  reference sets, signatures, fields, Haddock identifier references, the
  declaration list, and the effective extension set. Adding a field nothing
  reads would be dead code by the standards the tool enforces. They come back
  with the rules that need them, which for the last two are the
  declaration-order family and `HsFewExtensions`.
- `RuleId` carries three rules rather than all 125, and there is no
  `ImplUnimplemented`, since with three implemented rules it would have no
  inhabitant. Both arrive with the codegen, which is the first follow-on.
- `GuideRef` is a citation rather than a resolvable path, pending the decision
  about moving the guide files into this repository.
