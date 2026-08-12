# Enforcement architecture

## Recommendation

A standalone binary over `ghc-lib-parser` that parses the whole project in one
process, in the shape of hlint and ormolu. No GHC plugin. The parse needs no
build. What the compiler wrote down comes from `.hie` files beside it.

**Amended by the bootstrap:** those files began as an optional enrichment for
four rules and are not optional any more. Only Nix has to be able to run this
tool, the builders it ships always pass them, and a build that covers less than
was read from it fails the run rather than leaving a rule to answer from
ignorance. See generated-code.md. The substrate argument below is unaffected,
because it is about what the parser needs, not about what the checks want: the
tool is still not in the build's dependency closure, and a module can still be
read with no build at all.

The reason cross-module information does not force a heavyweight design is that
**none of the cross-module rules need types. They need a global symbol table.**
Those are very different costs.

## Why not the alternatives

| Substrate | Gets you | Costs |
|---|---|---|
| GHC source plugin | Parsed, renamed and typechecked AST, comments included | Puts the checker in the build's dependency closure, so adding a rule rebuilds every package. See levels.md section 2, which is the decisive argument. One module at a time, so cross-module still needs a separate aggregation binary. Findings only for modules GHC recompiles. Locked to the project's exact GHC. Cannot see cabal files, config files, or the file tree, which is 16 rules. Rewriting source to insert annotations from inside a compiler is grotesque. |
| HIE files first | Full name resolution and types | Contains no comments at all, and 21 rules are comment rules, so a parser pass is needed anyway. Requires a successful build before any analysis, which kills the pre-commit loop. Format is GHC-version-specific, and stan's history with GHC support is the cautionary example. |
| `hie-bios` plus GHC API in process | Everything, in one process | You become a build system. Needs the exact GHC and all dependencies built. Cradle discovery across stack plus nix plus a multi-package repo is a standing support burden. Same information as HIE files with worse ergonomics. |
| `ghc-lib-parser`, whole project | Exact parse, comments with spans, every file type, no build, milliseconds per module, decoupled from the project's GHC | No name resolution, no types |

The plugin's only unique advantage over the recommendation is types, and HIE
files supply those without putting the tool in the build path.

## What cross-module actually requires

Eleven rules are `project` tier. Sorted by what they need:

**Six are obligations**, and they need no resolution at all, only token-level
queries over the whole project: `HsInstancesLawAbiding`, `TestTestLaws`,
`TestGenValidSpecPerGenValid`, `TestJsonSpecPerJsonType`,
`TestRoundtripForSerialisation`, `TestGoldenForExternalOutput`. The query is "an
instance head names type `T` in package `P`, so a call `combinator @T` must
appear in `P-gen`". Both halves are syntax.

**One needs a project-wide name table**: `CommentDanglingHaddockRef` asks
whether a Haddock `'name'` reference resolves to anything at all.
`CommentDanglingName` and `CommentHaddockListsCallers` were in this group
until the corpus measurement moved them to the module tier, since the property
they need is answered by the annotated declaration's own occurrence set.

**Two need a project-wide declaration index**: `HsTestDescribeOrder` maps
`describe` string literals to the declaration order of the corresponding source
module. `HsRecordSyntaxForProducts` needs to know whether a constructor used
positionally in module B has field names in module A.

**One needs a project-wide instance and constraint index**:
`HsClassesOnlyForPolymorphism` counts instances of a project-defined class
and checks whether any signature in the project carries it as a constraint.

**One is pure aggregation**: `CommentCopyPastedTwin` compares normalised
comment blocks across files.

So the cross-module requirement is: every top-level name and where it is defined,
every instance head, every constructor's fields, every declaration's position,
every comment. All of that is visible in a parse. What a parse cannot give is the
instantiated type at a use site, and exactly four rules want that.

## The pipeline

Four phases. They run in one process for `tool check`, and are split across Nix
derivations at the package and project boundary for CI. See levels.md.

**1. Discover.** Read `stack.yaml` for the package list, then each `.cabal` with
`Cabal-syntax` for components, `hs-source-dirs`, `default-extensions`,
dependencies, and module lists. Read `package.yaml`, `.hlint.yaml`,
`weeder.toml` and the pre-commit config as data. This phase alone answers the 16
`layout` and `config` rules, and it needs no Haskell parsing whatsoever.

Use `.cabal` as canonical rather than `package.yaml`, since it is what the build
reads and the standards already require the two to be in sync. Read
`package.yaml` only for the rules whose subject is `package.yaml`.

**2. Parse.** For each module, resolve its effective extension set from cabal
`default-extensions` plus in-file `LANGUAGE` pragmas, then parse with
`ghc-lib-parser`. Getting the extension set wrong means parse failures, and
hlint's handling of this is the thing to copy. Embarrassingly parallel.

Comments arrive as exact-print annotations with real spans. Do not rely on where
EPA chooses to attach them, since that placement serves exact-printing rather
than semantics. Compute attachment in a small explicit pass over declaration
spans and comment spans, so the rule "which declaration does this comment belong
to" is one predictable function that the comment rules and the annotation matcher
both share. This is also the concrete advantage over tree-sitter for the comment
tier: real spans for Haddock, block comments and pragmas, from GHC's own parser.

**3. Index.** Fold the per-module facts into a project index: name table,
instance table, constructor and field table, declaration positions, comment
blocks. In `tool check` this stays in memory; across the Nix split it is read
back from the per-package fact files.

**4. Check, suppress, report.**

```haskell
data Rule
  = LocalRule !RuleId (ModuleFacts -> [Finding])
  | GlobalRule !RuleId (ProjectIndex -> [Finding])
```

Local rules are 43, global rules are 12, the discovery rules are 16 more against
the project model. Suppression matches findings against `[allow:...]` annotations
and reports unused ones, as in annotations.md.

## Caching: Nix owns it, at package granularity

Superseded by levels.md. The short version.

Do not hand-roll a fact cache. Split the pipeline so each layer is a Nix
derivation and let Nix's input hashing do the invalidation, because it is sound
by construction: a fact derivation depends on the sources it came from, so it
cannot go stale. One derivation per package for extraction and package-local
checks, one project derivation over the fact outputs. The module level is a
command for editors, not a derivation, because a Nix derivation costs more in
overhead than parsing a module costs in work.

This does make facts a serialisation format, which the in-memory design avoided.
The cost is real and it lands inside the existing standards: facts get a
`HasCodec`, a roundtrip test, golden tests, and a version stamp.

The false-negative worry that argued against a hand-rolled cache does not
disappear, it moves. A missing or version-mismatched fact file makes the project
layer conclude that an obligation is satisfied when the code that creates it was
never read. So the project command takes the expected package list explicitly and
fails on any absent fact file, any version mismatch, any module list that does not
match the cabal component, and any recorded parse failure. **Absent input is an
error, never an empty set.**

## Approximate resolution, with explicit abstention

Syntactic name resolution in Haskell is normally the hard part, because of open
imports, re-exports and instance visibility.

**An earlier draft of this section claimed the standards' explicit-import rule
makes resolution nearly exact. The corpus measurement refutes that.** 43 to 48
percent of imports in sydtest and nix-ci are fully open, and 80 to 93 percent of
modules contain at least one. `HsExplicitImports` is itself widely unsatisfied,
so nothing can be built on it. See corpus.md.

The response is not better resolution, it is fewer rules that need it. The two
comment rules that depended on a project-wide name table were reformulated to be
module-local, asking only whether the annotated declaration references the
identifier the comment names, which its own occurrence set answers exactly. That
leaves resolution needed only by `HsRecordSyntaxForProducts` and
`HsClassesOnlyForPolymorphism`, which match on constructor and class names
distinctive enough that ambiguity is rare.

For those two, the design rule that keeps the approximation honest: **when
resolution is ambiguous or fails, produce no finding.** Never guess. That is a
false negative, which is the acceptable failure direction for a tool that fails
CI.

**Amended by the bootstrap: "record an abstention" is no longer available.** A
rule says there is something to fix or there is not, so a rule that cannot
resolve has to decide which way it is wrong and say so in this document rather
than in a count. What replaced the abstention as the measurement is the count of
modules a build answered for, which says whether a quiet run was an informed one,
and the rule-level judgement calls are written down in generated-code.md. A rule
that turns out to need the types tier is one whose recorded judgement is wrong
too often, which is a hand audit rather than a number.

## The types tier

Four rules need instantiated types: `HsNoSemigroupOnText`,
`HsNoCatchAllOwnSum`, `HsMonomorphicOverConstraints`, `HsPreferText`.

Design them as an enrichment: without `--hie-dir` the tool runs and states in its
output that those four rules were skipped, so a skip is never silent. In
`nix flake check` the HIE files exist because the build already happened. This is
the two-loop structure the standards already describe: the cheap loop is the
plain binary in pre-commit, the expensive loop adds the types tier in CI.

For `HsNoSemigroupOnText` there is a cheap approximation worth having in the
first loop: flag `<>` where either operand is a string literal. Zero false
positives, catches the common case, and the full check stays in CI. That is the
feedback-loop doctrine applied literally: when the expensive loop catches
something, invent a cheap check for it.

## Rule identity is a closed type

```haskell
newtype RuleId = RuleId Text   -- no
data RuleId = CommentBareTodo | CommentPositionalReference | ...  -- yes
```

A closed enum of all 79 rule ids, deriving `Eq`, `Ord`, `Enum`, `Bounded`, with
`ruleIdText` and `parseRuleId`. This buys four things at once:

- The registry completeness meta-check is total: compare `[minBound .. maxBound]`
  against the registered rules and the compiler makes the comparison honest.
- An annotation naming an unknown rule fails to parse, so typos and stale rule
  names are caught at the annotation site rather than silently suppressing
  nothing.
- The rule text and its source guide file hang off the same enum, so
  `--explain <rule-id>` and the guide-file audit are one function each.
- Roundtrip property test for free, per the testing standards.
- `ruleLevel :: RuleId -> Level` is total, which is what makes the split in
  levels.md sound: each layer judges the annotations naming its own rules, so
  unused-annotation detection needs no global pass.

On the guide files themselves: they currently live in the home-manager store, so
the tool cannot depend on them. The clean direction is to invert that and let the
tool own the rule text, with home-manager reading it, which is what makes the
"a rule cannot be added to the guide without the tool noticing" property real
rather than aspirational. Worth deciding early, since it is a small change now
and a migration later.

## Output contract

Findings go to stdout as `file:line:col: rule-id` followed by the message, which
is GHC's format so that editors and CI already know how to parse it, plus the
paste-ready annotation described in annotations.md. `--json` emits the same
findings structurally for anything that wants to consume them.

Superseded. There are two exit codes and not four, and the distinctions that
matter to a caller live in the report rather than in a number: a command either
produces a report and succeeds, or judges one and fails. Losing a report with
the derivation that would have failed is what the split avoids.

`--explain <rule-id>` prints the rule text and the guide file it comes from.
`--list-rules` prints the registry with each rule's level and class. Both fall
out of the closed `RuleId` enum for nearly no work, and they are what make a rule
id in a finding self-describing.

## Package layout

Per the standards, self-hosted:

```
<tool>/src/Tool/Project.hs      discovery, cabal and config reading
<tool>/src/Tool/Parse.hs        extension resolution, ghc-lib-parser
<tool>/src/Tool/Facts.hs        ModuleFacts, ProjectIndex
<tool>/src/Tool/Resolve.hs      symbol table, abstention
<tool>/src/Tool/Rule.hs         RuleId, Rule, registry
<tool>/src/Tool/Check/*.hs      one module per rule, citing its id
<tool>/src/Tool/Annotation.hs   parse, attach, match, unused
<tool>/src/Tool/Report.hs
<tool>-hie/                     reading .hie, in its own package: see generated-code.md
<tool>/app/Main.hs              main = toolMain
<tool>-gen/                     generators plus <tool>-test
```

Checks are values in a registry, not instances of a class. There is no generic
code polymorphic in a check type, so there is no class to define.

## Feedback loops

1. `stack build <tool> --pedantic`
2. `stack test <tool> --pedantic`, which is:
   - Golden resources per rule: `test_resources/Rule/<RuleId>/{good,bad}.hs` with
     golden findings. This is also the false positive corpus.
   - Property: findings are invariant under ormolu, for every rule not marked
     format-sensitive.
   - Property: `--annotate` reaches a fixed point. Running the tool after
     `--annotate` yields zero findings, and a second `--annotate` is a no-op.

     **Void: `annotate` was removed once adoption was done.** It held for a
     finding whose comment attaches to a declaration and failed for one that
     attaches to the file or to nothing, where it wrote a suppression that
     could not attach, left the finding standing, and inserted another on every
     run. What replaced the property is narrower and true: the suppression the
     report offers is one the parser accepts, which is
     'suppressionIsFileScoped' and the misplaced fixture in AnnotationSpec.
     This is the strongest single test in the suite, because it exercises
     finding spans, annotation attachment and unused-annotation detection
     together.
   - Property: `RuleId` text roundtrip.
   - Meta: every `RuleId` is registered, and every registered rule has resources.
3. `nix flake check`, which adds the tool run against itself with the types tier
   on.
4. The corpus run: the tool against the real repos, reporting findings per rule
   and what it could not read. This is what gates a check from `warn` to shipped, and
   it is a script rather than a test since it depends on repos outside the flake.

## What this design drops

**Diff mode.** Restricting findings to changed files is wrong once global rules
exist, because deleting a test in one package creates a finding at an instance in
another, and renaming a function creates a stale comment three modules away.
Filtering by changed file would hide exactly the findings that are hardest to
notice by hand. Writing the suppressions covers the adoption case that diff mode
was for, so
there is no reason to keep a mode that can be silently wrong.

## Risks

**Instance discovery is the main correctness risk in the obligation engine.**
Instances arrive syntactically in at least five forms: `instance C T where`,
standalone `deriving instance C T`, and `deriving` clauses in `stock`, `newtype`,
`anyclass` and `via` flavours. The autodocodec idiom the standards prescribe is
itself a `DerivingVia` clause, so `deriving (FromJSON, ToJSON) via (Autodocodec Foo)`
has to be understood on day one. A missed form is a silently unsatisfied
obligation. Every form gets a golden.

**`ghc-lib-parser` version churn** is the standing maintenance cost, roughly
yearly. hlint and ormolu both pay it, which also means the upgrade path is
well-trodden.

**Comment attachment is the quiet difficulty**, not the parsing. Haddock before
versus after, comments between a signature and its binding, comments inside a
`where`, a comment at the end of a `do` block. This is worth building first and
testing hardest, because both the comment rules and the annotation matcher stand
on it.

## Open questions

1. Whether to read `stack.yaml` or the flake for the package list. Reading
   `stack.yaml` matches the standards, but discovering `*.cabal` files by walking
   the tree is more robust and needs no stack knowledge. My inclination is to
   walk the tree for `.cabal` files and use `stack.yaml` only for the rule whose
   subject is `stack.yaml`.
2. Whether the tool should refuse to run on a project it cannot fully parse. A
   parse failure in one module makes the name table incomplete, which weakens the
   global rules silently. Failing loudly on any parse error is the honest
   default, at the cost of being unusable on a repo with one exotic module.
3. Whether the guide files move into this repo, per the note above.
