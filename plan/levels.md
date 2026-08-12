# Levels and caching

Splitting the analysis so Nix caches it is the right call, and it changes one
earlier decision: facts become a real serialisation format rather than an
in-memory structure. That is a cost worth paying, because Nix's invalidation is
sound by construction where a hand-rolled cache is not.

The earlier objection to caching was that a stale fact produces an invisible
false negative. Nix removes that objection: a fact derivation depends on the
sources it was derived from, so it cannot be stale. The objection does not
disappear entirely though. It moves, and section 6 is where it lands.

## 1. Three levels in the tool, two in the derivations

These are separate decisions and should stay separate. The tool's decomposition
is about code and about entry points. The derivation granularity is a tuning
knob chosen from measurement.

**In the tool**, three levels plus two dev commands, all one binary sharing one
implementation:

| Command | Input | Output |
|---|---|---|
| `tool module <file> --context <ctx>` | One source file, plus a small context (effective extension set, component kind, rule parameters) | Module findings, module facts |
| `tool package <dir>` | One package's sources and its `.cabal` | Module findings for its modules, package findings, package facts |
| `tool project --facts <dirs> --config <f>` | Package facts, repo-root config files | Project findings |
| `tool check` | Everything, in one process, no serialisation | All findings. The dev loop |
| `tool annotate` | Everything, mutates sources | Inserted annotations |

Every command except `module` also takes `--hie-directory`, and the two the Nix
layer runs, `package` and `project`, always get one per component of every
package in scope. What that adds is what the compiler wrote down, which is how a
rule answers about generated code instead of guessing. Given any, they must
cover every module read: see generated-code.md.

**In Nix**, two derivation layers: one per package, one for the project. The
module level exists as a command (it is what an editor integration wants) but not
as a derivation, and the reason is arithmetic.

Parsing a module is single-digit milliseconds. A Nix derivation costs tens to low
hundreds of milliseconds in sandbox setup and store operations. A per-module
derivation therefore spends an order of magnitude more on overhead than on the
work it caches, and a cold run of three hundred of them is far slower than a
single whole-project run. Per-package is the sweet spot: tens of modules per
derivation puts the work at hundreds of milliseconds, comparable to the overhead,
and packages are already the unit Nix builds and the unit the standards define.

Worth being clear about what the package layer actually saves under the default
input-addressed model. Changing one module invalidates that package's fact
derivation and everything downstream of it, so you re-parse that one package and
re-run the project aggregation. You do not re-parse the other packages. That is
the whole win, and it is a good one: the expensive, parallel, per-file work is
cached at package granularity while only the cheap aggregation reruns.

What you do not get by default is early cutoff. A comment-only change that leaves
a package's project-relevant facts bit-identical still changes the fact
derivation's output path, so the project derivation reruns anyway. Content-
addressed derivations would fix that, and it is not worth adopting an
experimental Nix feature for it, because the project layer's work is small by
design.

Per-module derivations stay possible later, but they need the module import graph
known at Nix evaluation time, which means import-from-derivation or a committed
generated file. That is the same complexity that makes incremental haskell.nix
builds hard, and it is not worth it while a full package run is a few hundred
milliseconds.

**Asked again, and answered no twice over.** Enumerating a package's `.hs` files
at evaluation time is easy: `builtins.readDir` finds them without reading a cabal
file at all. What cannot be had that way is which component claims each file and
what its `default-extensions` are, and both change what the parser does. Those
live in the cabal file, and parsing a cabal file in Nix means
import-from-derivation, which this layer is written to avoid.

The arithmetic has also moved the wrong way for it. Reading a module is now
parallel across cores, so nix-ci's 789 modules take 1.4 seconds in one process,
while asking Nix for 789 derivations costs about 0.4 seconds each, or five
minutes of asking for one and a half seconds of work. Per-module derivations
would need the per-derivation cost to fall by two orders of magnitude before the
granularity paid for itself.

### Every store carries every rule's tables

A store is migrated for the envelope and for every rule that brought a schema,
whether or not that rule writes anything into it, and that is what keeps merging
two stores and querying one rule-agnostic: `mergeStore` asks the other database
what tables it has and what their columns are called, and knows no rule's schema
at all.

What it does know, and has to, is that a row identifier means nothing outside
the store that assigned it. So it leaves them behind and lets each row arrive as
a new one. That is what a fact is: an appended row, not a keyed entry. The
alternative was tried and cost a false positive on the flagship rule, because
inventing a key for a fact is inventing a way for two facts to be one.

The cost is per store opened, which is once per package derivation and once for
the project. Measured with three rules, by opening a store, running every
migration and concluding nothing: **5 milliseconds**. Against a per-derivation
overhead of about 400 milliseconds it does not register, and it is worth
re-measuring at twenty rules rather than pre-empting now.

## 2. The module level should not be a plugin, for caching reasons

This is the argument that settles it, and it is specifically a caching argument.

A GHC plugin puts the checker into the build's dependency closure. Every time a
rule is added or a check is fixed, the plugin changes, so every Haskell package
in the repo rebuilds. Given that adding rules is the entire point of this tool
and will happen constantly for years, that is the worst possible caching
property.

With separate check derivations the dependency runs the other way. Changing the
checker reruns only the checks. The sources are untouched, so nothing else
rebuilds, and a full re-check of every package is seconds.

The plugin also loses on granularity in practice. A Haskell package built through
`callCabal2nix` or `stack` is one derivation, so the plugin's per-module work is
already cached at package granularity, which is exactly what the standalone tool
gets without being in the build. And a plugin cannot write suppressions, cannot see
cabal or config files, produces findings only for modules GHC recompiles, and
turns a checker bug into a build failure.

## 3. Level assignment is already done

The Tier column in rule-triage.md is the level assignment, which is a pleasant
consistency check on both documents:

| Tier | Level | Count |
|---|---|---|
| `syntax`, `comment` | module | 45 |
| `layout` (per package) | package | 10 |
| `layout` (repo subject), `config` | project | 6 |
| `project` | project | 11 |
| `types` | package, plus one project | 4 |
| `nix` | out of scope | 3 |

Two assignments need a note. The six obligation rules are project level because
an obligation spans package `foo` and package `foo-gen`, which are two packages.
A package-group level would cache better, since an obligation only ever needs a
pair, but twelve rules doing token queries over small fact files is not worth a
third layer. Revisit only if the project layer shows up in a measurement.

`HsMonomorphicOverConstraints` asks whether every call site instantiates a
constraint at one type, and call sites live in other packages, so it is project
level and needs types. It is the only rule in that awkward corner.

## 4. `ruleLevel` must be total, and that is what makes suppression sound

The closed `RuleId` enum pays off again here. Because

```haskell
ruleLevel :: RuleId -> Level
```

is total and known statically, each level can judge the annotations that name its
own rules, and unused-annotation detection needs no global pass. An annotation
naming a module rule is judged by the module pass; one naming a project rule is
judged by the project pass. No level has to reason about annotations it cannot
evaluate, and no annotation falls between two levels and gets reported as unused
by one while being used by another.

Without a closed enum this does not work, because a level could not tell whether
an unrecognised rule id belongs to it or to someone else, and the safe answers in
both directions are wrong: staying quiet loses unused-annotation detection, and
complaining produces spurious failures.

One consequence: the project level has facts but no source, so **annotations must
be part of the emitted facts**, with their attachment scope keys. Package-level
extraction serialises every `[allow:...]` it finds, whether or not it names a rule
that level runs.

## 5. The fact boundary is now a serialisation format

This is the real cost of the split, and it lands squarely inside the existing
standards, which is convenient.

- Facts get an autodocodec `HasCodec` instance, per the preferred-libraries rule.
- Facts get a `jsonSpec` and roundtrip test, per `test/jsonproperty` and
  `TestRoundtripForSerialisation`. The tool's own rules apply to the tool.
- Facts get golden tests, since they are external output.
- Facts carry a format version and the tool version.

The fact type can still evolve freely, because both producer and consumer are
always the same binary within a single Nix evaluation. There is no compatibility
window to maintain, only an obligation to detect a mismatch rather than
misinterpret one.

## 6. Absent input is an error, never an empty set

Here is where the old staleness objection reappears in the split design, and it
needs one hard rule.

The project level's inputs are fact files. If a fact file is missing, or has a
mismatched format version, or covers fewer modules than the package actually
contains, the failure mode is a silently satisfied obligation. The name table
lacks a name so `CommentDanglingName` passes. A `jsonSpec` is not found in
facts that were never produced, or worse, an obligation is not raised at all
because the instance that creates it was in the package whose facts went missing.

So:

- The project command takes the expected package list explicitly, from the
  project model, and fails if any package's facts are absent.
- A format or tool version mismatch on any fact file is an error, never a
  best-effort read.
- Each fact file records the module list it covers, and the project level asserts
  that against the cabal component's module list.
- Any parse failure recorded in facts is an error at the project level too, since
  an unparsed module means an incomplete name table.

Every one of these turns a false negative into a loud failure, which is the only
acceptable direction for a tool that gates CI.

## 7. Nix shape

Per-package checks become their own flake checks, which matches the existing
idiom of `checks.x86_64-linux.weeder-check` and means a failure names the package
while unchanged packages stay green from cache.

```nix
# Facts and package-local findings, one derivation per package.
factsFor = name: src: runCommand "${name}-standards-facts" { } ''
  ${tool}/bin/tool package ${src} --facts-out $out
'';

# Project-wide findings, over facts only. Never sees source.
projectCheck = runCommand "standards-project-check" { } ''
  ${tool}/bin/tool project \
    ${concatMapStringsSep " " (p: "--facts ${factsFor p.name p.src}") packages} \
    --config ${../.standards.yaml} \
    --expect-packages ${expectedPackageList}
  touch $out
'';
```

Two things to get right in the Nix, both about keeping inputs narrow so that
touching an unrelated file invalidates nothing:

- Use `lib.fileset` to pass each package derivation only its own sources and
  cabal file. Never pass the repo root.
- The project derivation takes fact outputs and repo-root config, and no source
  at all. That keeps its input set small and its work small.

`annotate` mutates sources, so it is not a derivation. It is a dev command, run
by hand or from pre-commit.

## 8. The types tier under this split

HIE files come out of the build, so types-tier checks belong in a third kind of
derivation that depends on the built package rather than on its sources.

One caching consequence worth deciding early: enable `-fwrite-ide-info` in the
normal build rather than in a variant. Turning it on invalidates the entire
Haskell build cache exactly once, whereas maintaining a separate HIE-producing
build means keeping two build trees warm forever.

## 9. The property that keeps the split honest

**The split pipeline and `tool check` must produce identical findings.**

This is the single most valuable test in the design, in the same way the
`annotate` fixed point is for annotations. It catches the whole class of bug the
split introduces: a fact that a project rule needs but that extraction does not
serialise. In the all-in-one path that rule works, because the data is sitting in
memory; through the split it silently finds nothing.

Property test it over generated multi-package fixtures, and assert equality of
the full finding sets, not just counts.

## 10. Measure before committing to the layout

Three numbers decide whether the two-layer split is right, and all three are
cheap to get once a parse phase exists:

1. Whole-project run time on the real repos. If a cold full run is under a
   second, the project layer can absorb more and the package layer matters less.
2. Nix derivation overhead on this machine, measured rather than assumed. It sets
   the floor under which splitting finer loses.
3. Fact size per package. If facts approach source size, the serialisation is
   carrying the AST rather than a designed summary, and the project layer stops
   being cheap.

## Open questions

1. Whether package-level checks should fail their own derivation or only report,
   with a single aggregate check deciding pass or fail. Failing per package gives
   better cache reuse and names the culprit; a single aggregate gives one place to
   look. My inclination is per-package failure plus an aggregate that depends on
   all of them.
2. Whether `tool check` should be implemented as the split pipeline in one
   process, or as a genuinely separate path. Sharing the code makes the
   equivalence property trivially true and therefore worthless as a test. Keeping
   the paths distinct at the serialisation boundary only, so that `check` still
   round-trips facts through the codec in memory, is probably the right middle.
3. Whether the module command's context should be a file or flags. A file is
   nicer for editors and reproducibility; flags are nicer to script.
