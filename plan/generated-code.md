# Reading generated code

Template Haskell is the one place a syntactic engine is structurally blind: 113
of 1030 corpus modules generate code, and a rule that switches itself off for 11
percent of a codebase is a rule that has been half turned off. This document is
how it stops switching itself off, and what that costs.

It began as a way to discharge abstentions and ended as the reason there are
none. A rule says there is something to fix or there is not, so every question
here is answered by an artifact, narrowed until it can be answered, or turned
into a demand on the build that fails the run.

Everything here is measured against GHC 9.10.3 on hopinion's own modules and on
a two-module probe, not argued from the manual.

## What GHC will tell you

Three artifacts, and they are not close to equivalent.

| | Carries | Needs | Version-locked |
|---|---|---|---|
| `-ddump-splices` | the generated code as pretty-printed text | a build | no |
| `.hi` interface | every instance in the module | a build | yes |
| `.hie` | the typechecked tree, names resolved | a build | yes |

All three need a build, which hopinion deliberately does not have, so whichever
is used has to be an input that a Nix layer supplies.

**Corrected by doing it:** "and the tool works without" is how this was written
and it is not how it ended up. Working without means abstaining, and a check that
abstains for 114 modules has told you nothing about 114 modules. So the input is
optional only in the sense that there is no build in a bare source tree: the
builders always pass it, and passing it is a promise to cover every module, held
to at the end of the run.

### The splice dump does not survive being read back

`-ddump-splices -ddump-to-file` writes one `Module.dump-splices` beside the
object file, keeping the `hs-source-dirs` prefix in its path, with a header line
naming the source span and the kind of splice, the input, a `======>` line, and
the output indented by four spaces. Structurally it is exactly what is wanted,
and its output is unusable as Haskell: hopinion's own parser rejects the
declarations persistent generates for `Hopinion.Store`, because a pretty-printed
name carries the package it came from, as in
`aeson-2.2.3.0-9KjGdDwGoT5HrQuJR4OMmk:Data.Aeson.Types.ToJSON.ToJSON`, and a
colon is not part of a qualified name. Unboxed literals and internal helpers
come through the same way.

That leaves reading it with something other than the parser, which means a
second, weaker reader for pretty-printed Haskell. The whole point of parsing
with GHC's own parser is that there is exactly one reader and it is the one the
compiler uses, so this is rejected on the same grounds the regular expressions
in the survey were.

### The interface file answers the made side exactly

An interface lists every instance a module defines, generated ones included,
which is exactly what the made side of an obligation needs and nothing the met
side needs: an interface records no calls.

**This is the half that is not an approximation.** Read `mi_insts` out of a
`.hi` and a generated instance is a row like any other, with its class and its
head type constructor, indistinguishable from one written out by hand, which is
the point. Measured on `Hopinion.Store`, whose `persistLowerCase` block declares
nothing visible: the interface names `AtLeastOneUniqueKey StoredAnnotation`,
`Eq (Key StoredModule)` and eight more. No source-level analysis of any kind
recovers that.

It is read with the `ghc` library rather than by parsing `ghc --show-iface`,
because a second reader for a pretty-printed format is the thing this document
rejects `-ddump-splices` for. `readBinIface` needs a platform profile it never
looks at, which a generic one satisfies, and the way tag is ignored so that a
profiled build's interface reads like any other.

### The `.hie` file knows every name and forgets every shape

This is the one that pays, with a limitation that has to be stated first,
because it is the whole design.

**A splice's output collapses into one leaf.** Measured on
`Hopinion.Store`, whose `share [mkPersist ...] [persistLowerCase| ... |]` block
generates ten `PersistEntity`, `PersistField` and `PersistFieldSql` instances:
the entire expansion is a single `HieAST` node spanning the splice, with
`kids=0`, carrying the union of every annotation and every name. Ordinary code
in the same file keeps its full tree. So the file says that instance
declarations were generated, and which names took part, and never which class
went with which type.

**Every name is there, and resolved.** That same node names
`PersistEntity@persistent`, `ToJSON@aeson`, `EntityField`, `SymbolToField` and
every entity type, none of which appears anywhere in `Store.hs`. Names come with
their defining module and package, which is strictly better than the class-name
text matching the source side does.

**Both sides of an obligation show up.** A probe that splices
`instance Gennable Widget` and `genValidSpec @Widget` produces, at the two splice
spans, a node naming `Gennable` and `Widget`, and a node naming `genValidSpec`
and `Widget` with an `HsAppType` annotation. So a generated instance and a
generated call are both visible as name sets.

## The design: enumerate one side, prove a negative on the other

The two halves of an obligation are answered by the two files, and differently,
because the questions are not the same shape.

**Made: enumerate.** Which instances a module declares is what an interface
records, so the rule reads them, subtracts the ones the source already accounted
for, and writes what is left into the same table as an obligation like any other.
Nothing is approximated and nothing is claimed about ignorance. The finding for a
generated instance points at the file, because a generated instance is at no
line and the splice that produced it says nothing about which of its outputs went
where.

**Met: prove a negative.** A call is not in an interface at all, so it has to
come from the `.hie` file, where the shape is gone and the names are not:

> If neither the combinator nor the type is named in any one expansion of the
> test suite, no call of that combinator at that type was generated there.

Sound in the direction that matters. An expansion's name set over-approximates
what it produced, since a name may occur in a constraint or a helper rather than
in a call, so its absence is conclusive and its presence is not. Presence is
therefore the one place a judgement had to be made rather than measured, and the
judgement is that a mention counts as a call: an obligation whose type is named
in the same expansion as the combinator is treated as met. It errs towards
silence, which for a `ratchet` rule is the direction that does not accuse code
of being untested on the strength of two names in a bag. Nothing in the corpus
reaches it: no gen package's test suite splices at all.

The togetherness is what makes it worth asking. A module-wide name set would say
only that both names occur somewhere in the file, which a test module that
mentions the type in one test and calls the combinator in another satisfies
without having tested anything.

## What a rule is handed

Nothing about this is specific to Template Haskell, and the plumbing takes no
view on what a compiled module is good for. Every rule is handed what a build
said, at the scope its level already has:

| Level | Sees |
|---|---|
| module | its own module's, on the context it already gets |
| package | every module of that package's |
| project | every module of every package's |

A rule decides for itself what that is worth, which is why the abstention above
is the rule's own reasoning and not a fact computed on its behalf. The first
version of this did compute one, a three-valued "could this module have
generated the class", carried in the rule's own table; it went away the moment
the material itself was available where the rule concludes.

A module missing from what a rule is handed is one nothing was read for, which
is what a run given no directories looks like for every module at once. That is
not the same as a module the compiler saw nothing in, and a rule that treats the
two alike concludes something from a build that never happened.

Nothing is read until a rule asks. What each scope holds is the read, deferred:
`compiledModuleOf` runs it the first time anything asks and remembers the
answer, including when the answer is that there is nothing to say. One deferred
read per module is shared by all three scopes, so a module several rules ask
about costs one read between them and a module nothing asks about is never
opened. That is worth having rather than tuning: a `.hie` file is large, and a
run that read all of hopinion's own spent a fifth of its whole time on files
nothing looked at.

The deferring itself is `Hopinion.Deferred`, which is `defer` and `demand` over
an `MVar` and knows nothing about any of this. It is what a lazy value would be
if the work were pure, and it is that rather than `unsafeInterleaveIO` so that
the effect happens where it is demanded, in the order the demands happen. Its
two properties are invisible from outside, since an action that ran when it
should not have and one that ran twice both produce the answers a correct one
produces, so `Hopinion.DeferredSpec` counts the runs.

A module rule is a pure function, so it cannot ask. It says so in its type
instead: `FromSource` takes the parser's answer, `FromSourceAndCompiler` takes
the compiler's as well, and the phase reads a file only when some module rule is
the second kind. A rule cannot be wrong about this in silence, because taking
the argument is the only way to have it, and nothing had to be made lazy or
unsafe to arrange it.

Measured on hopinion itself, given its own artifacts, with three modules that
generate code out of nineteen:

| | |
|---|---|
| `.hie` files opened | 3 |
| Run from source | 0.225s |
| Run with artifacts | 0.237s |

against 0.306s and every file opened when the read was eager. The count comes
from `strace -f -e trace=openat`, and it is the property to re-measure if this
ever looks slow again, since the cost is all in how many files were opened
rather than in the reading itself. It is also the only way to see this go wrong:
a file that was never opened and a file whose read found nothing are the same
answer to every rule, so nothing in a report distinguishes them.

The layered path reads again in the project process, which never saw the source
and has to look the modules up from the facts. Only the ones a project rule asks
about, on the same terms.

## What the obligation rule does with it

Per module of the library that generates code:

| | Then |
|---|---|
| No build answered for it | the source is all there is, and the run says a build answered for nothing |
| The interface names instances of the class the source did not | each is an obligation, at the file |
| It names none the source missed | nothing to add, and nothing was unknown |

And per obligation left unmet, before it is reported:

| | Then |
|---|---|
| No test module of the gen package splices | report it |
| No splicing test module names both the combinator and the type together | report it |
| One does | treat it as met |

Neither table has a row for not knowing, which is the whole change. The
questions are asked by the rule that cares about that class and combinator,
because they are questions about a class and a combinator; the plumbing takes no
view.

Nothing here depends on how GHC marks generated code, which turned out to be
worth avoiding, since the marking is not uniform: a declaration splice's
expansion arrives under the source origin with a generated sibling at the same
span, and an expression splice's arrives under the source origin with no
generated marker at all. What is used instead is the shape a splice leaves, a
childless node naming more than one thing, which ordinary code does not produce.

## Where the code lives

`.hie` is a binary format read by the `ghc` library, at the version that wrote
it. hopinion parses with `ghc-lib-parser` precisely so it is not tied to a
compiler, and both packages expose modules under `GHC.*`, so they cannot be
imported by one component.

So the reader is its own package, `hopinion-hie`, depending on `ghc` and
exporting plain data, and `hopinion` depends on it without ever importing a
`GHC.*` module of the compiler's. The version coupling is then contained: it
binds the reader to the compiler that built the project under check, and the
Nix layer takes both from one `haskellPackages` set, which is what makes them
agree by construction. This is what weeder does, and the coupling has not
stopped weeder being usable.

## The Nix shape

weeder-nix already solves the artifact half, and the shape carries over, though
the code is hopinion's own rather than a dependency on it. A consuming flake
passes a package set as well as its source tree:

```nix
hopinion.lib.x86_64-linux.checksFor {
  src = ./.;
  haskellPackages = pkgs.haskellPackages;
}
```

The set is not optional, and only Nix has to be able to run this tool, so there
is no source-only entry point to reach for by accident. The tree is what hopinion
reads, so that a finding's path is the path its reader has, and the same package
overridden with `-fwrite-ide-info` and an extra output gives the `.hie` files for
the code that tree generates. Optimisation is off, since only the artifacts are
wanted.

The transforms are separate for the same reason weeder-nix separates them, and
three of the four are its: `addHieOutput`, `buildTestsWithoutRunning`,
`disableOptimisation`, and `withArtifacts`, which applies all three across a
package set. A repository already building with ide info takes only the piece it
lacks.

**Given any artifacts, they must account for every module read.** That is the
whole of what makes them worth having: a lookup that finds nothing is
indistinguishable, at the point of use, from a run with no directory at all,
since both say nothing and a rule told nothing abstains. So a collection that
goes wrong would pass quietly forever. The project phase fails on an uncovered
module instead, and three things had to be true before that requirement was
satisfiable:

- **Test code has to be compiled.** Cabal does not build it with `doCheck =
  false`, which is the ordinary package set, and the test suite is where the met
  side of every obligation lives. Measured on this repository:
  `dontCheck` leaves 2 files where 16 are wanted, and the 13 missing ones are
  the spec modules. `buildTestsWithoutRunning` compiles them without running
  them, since only the files are wanted.

  Benchmarks come with them, because hopinion reads those modules too and every
  rule is on for them. The price is that adopting hopinion requires a
  repository's test and benchmark code to compile, and the first repository it
  was pointed at failed there: `nix-ci-cache-gen`'s benchmark referred to
  `NoContent` without importing it, and had done for as long as nobody compiled
  it. That is a defect worth surfacing, but it surfaces as a compiler error
  inside a check named after a package, which is a poor way to hear it.
- **Each component's files are kept apart.** Every component with a `main-is`
  declares a module called `Main`, cabal writes each to `Main.hie`, and one
  merged tree can hold one of them. Eighteen packages in the corpus have more
  than one such component. So a package's `hie` output holds one tree per
  component and the builders pass one `--hie-directory` each.
- **The files are gathered where a module's own name starts**, so that `A.B.C`
  is `A/B/C.hie`. Cabal writes them under a per-component
  `extra-compilation-artifacts/hie` directory, and a collection that keeps that
  prefix leaves every lookup missing.

Two checks hold that up, because nothing else would notice either going wrong:
`e2e-artifacts-are-read` runs the same package twice and fails unless the run
given artifacts says a build answered for more modules than the run given none,
and `e2e-incomplete-artifacts-are-a-failure` deletes one module's answer from a
complete tree and fails unless the run says so.

The source path stays supported, because it is what the module command and a tree
nobody compiled have: without directories nothing is promised, the rules answer
from the source alone, and the report says a build answered for no modules at
all, which is the number that keeps that run from reading like an informed one.

## What it is worth

Before this, the obligation rule abstained once per generating module: 3 times on
hopinion, 114 on nix-ci, 15 on centjes, 11 on sydtest. Every one of those was a
module the rule had been asked about and had declined to answer for.

There are none, on any of them, because there is no longer an answer of that
kind. What replaced them, measured on nix-ci through the builders:

| | |
|---|---|
| Modules a build answered for | 786, which is every module read |
| Obligations added from interfaces | 0 |
| Findings changed | 0 |
| Suppressions that stopped answering for something | 0 |

Zero added obligations is the answer being right rather than the machinery being
idle: nix-ci's generating modules quasiquote persistent schemas, which declare
`PersistEntity`, `PersistField` and `PersistFieldSql` instances and no `GenValid`
at all. The difference is that this is now read off the interfaces rather than
assumed, and a repository that does generate a `GenValid` instance gets an
obligation for it.

## What is decided rather than known

Nothing is unknown any more, which is not the same as everything being known.
Three places answer by a decision, and each is written down here because a
decision that lives only in code is one nobody can disagree with:

- **A splice that names the combinator and the type together counts as a call.**
  The shape is gone, so the two names in one expansion are all there is. Treating
  it as met can miss a genuinely untested type; treating it as unmet would accuse
  code on the strength of two names in a bag. For a `ratchet` rule the first is
  the direction to err in. No corpus repository reaches this case.
- **A preprocessor's input is out of scope.** A `.hsc` file holds no Haskell, so
  the Haskell rules have nothing to say about it and say nothing. What keeps that
  from reading as compliance is the count of modules not read, which `--stats`
  prints and `corpus-run.sh` records: 2 on centjes.
- **A package with no gen package has unmet obligations**, reported at each
  instance rather than once at the cabal file. The tidier report has nowhere to
  write a suppression, since a cabal file carries no annotations, and requirement
  3 says the escape is at the site.

And one thing genuinely outside the scheme: anything in a package that is not
built, which is anything outside the package set that was passed. That is not an
unknown the tool tolerates, since a build that covers less than was read from it
fails the run.
