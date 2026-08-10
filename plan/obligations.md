# The obligation engine

Six rules share one mechanism: something in the code creates a requirement, and
the requirement must be met somewhere else or annotated where it arose. This is
the only family that finds missing code rather than bad code, and it is the
highest-value part of the tool.

Everything below is calibrated against measured practice in sydtest and nix-ci
rather than against what the standards imply, because the two differ in ways that
change the design.

## Shape

For each instance of a class in set `C` on type `T` in package `P`, a call
`combinator @T` must appear in the test suite of `P`'s gen package. Otherwise a
finding at the instance, annotatable there.

The finding is reported at the instance, not at the missing test. That is where a
reviewer wants it, it is where the annotation belongs, and it means the reporting
location and the annotation location coincide so the whole design stays uniform.

## The table, from measured practice

| Class set | Required combinator | Instances in corpus | Calls in corpus | Apparent gap |
|---|---|---|---|---|
| `GenValid` | `genValidSpec @T` | 346 | 231 | ~115 |
| `HasCodec` | `jsonSpec @T` | 306 | 127 | ~179 |
| `ToJSON` + `FromJSON` | `jsonSpec @T` | 149 | (same) | subsumed |
| `PersistField` | roundtrip spec | 53 | none identified | 53 |
| `Semigroup`, `Monoid` | law spec | 16 | **0** | blocked, see below |

Three corrections to earlier assumptions, all from the measurement:

**The serialisation class is `HasCodec`, not `ToJSON`.** 306 `HasCodec` instances
against 149 `ToJSON`, because autodocodec derives `ToJSON` and `FromJSON` from
`HasCodec` through `DerivingVia`. Keying the obligation on `ToJSON` would miss half
the population and would double-count the rest. `HasCodec` is the primary key and
a bare `ToJSON` without `HasCodec` is a separate, smaller case.

**`PersistField` has 53 instances and no identifiable roundtrip spec.** Either the
combinator exists under a name the survey did not find, or these are genuinely
untested. This needs one look before the rule ships, and it is the kind of thing
the tool exists to surface.

**The law obligation is blocked, not merely unimplemented.** `eqSpec`, `ordSpec`,
`semigroupSpec`, `monoidSpec`, `functorSpec`, `validitySpec`: every one of them is
called **zero** times across 1030 modules. There are 16 `Semigroup` and `Monoid`
instances and 106 `Validity` instances, and no law test anywhere for any of them.

So `HsInstancesLawAbiding` and `TestTestLaws` cannot ship from M6, because
the obligation has no target. What a law test for `Semigroup` looks like in this
stack is a decision, not an implementation detail, and until it is made the rule
would demand a combinator nobody calls. Moved out of M6 and into the blocked list.

## Instance discovery

The engine's correctness rests here. Five syntactic forms, and the corpus uses at
least four of them.

```haskell
instance ToJSON Foo where ...                          -- OriginInstanceDecl
deriving instance ToJSON Foo                           -- OriginStandaloneDeriving
data Foo = ... deriving stock (Show)                   -- OriginDerivingStock
newtype Foo = ... deriving newtype (Num)               -- OriginDerivingNewtype
data Foo = ... deriving anyclass (NFData)              -- OriginDerivingAnyclass
data Foo = ...
  deriving (FromJSON, ToJSON) via (Autodocodec Foo)    -- OriginDerivingVia
```

**177 instances in the corpus arrive through `DerivingVia`**, almost all the
autodocodec idiom. An engine understanding only `instance C T where` would miss the
majority of the JSON instances it exists to check, and would do so silently, which
is the worst available failure.

One trap in that form, worth stating because it is easy to get backwards:

```haskell
data AllowedJobSettings = ...
  deriving (FromJSON, ToJSON) via (Autodocodec AllowedJobSettings)
```

The instance head type is `AllowedJobSettings`, the enclosing declaration. The type
in the `via` clause is the *representation*, and reading it as the subject would
produce obligations for `Autodocodec X` that can never be satisfied.

`InstanceOrigin` is a closed sum for exactly this reason: a seventh form forces
every site to be reconsidered rather than falling into a catch-all.

## Matching the call site

Calls use `TypeApplications`, and the argument is not always a bare name:

```haskell
genValidSpec @AccessToken
genValidSpec @(AccountOverviewResponse Text)
genValidSpec @(Allowed (Set Int))
```

Match on the head type constructor with arguments dropped, which is what
`TypeHead` in data-model.md is for. `genValidSpec @(Allowed (Set Int))` satisfies
the obligation arising from `instance GenValid (Allowed a)`.

This is deliberately lossy. It answers "is this type tested at all" rather than
"is this instantiation tested", and the stricter question would produce findings
nobody wants.

## The Template Haskell blind spot

The engine cannot see instances that Template Haskell generates, and the corpus
uses TH: 9 `mkPersist` blocks with `persistLowerCase` quasiquotes, 159 splices,
**113 of 1030 modules affected**.

`PersistEntity` instances measure as zero in the corpus for exactly this reason.
They exist, persistent generates them, and no parser will ever see them. The 62
`persistEntitySpec` calls are testing entities the tool cannot enumerate.

This is the one place where a syntactic engine is structurally blind, so it must be
loud about it rather than quiet:

- A module containing a splice or a quasiquote records that fact, and which of
  the two it is.
- Instance-derived obligations **abstain** for that module rather than concluding
  the instance set is empty.
- `--stats` reports the abstention, so 113 modules showing up as "not analysed for
  obligations" is visible rather than mistaken for compliance.

Reading the `persistLowerCase` quasiquote as text to recover entity names is
possible, since it is a known DSL, and it is explicitly out of scope for now. It
is recorded here so the option is not lost.

### What the abstention may not do

Generated code threatens completeness, not truth, and an obligation is a join
with two sides that are threatened differently. Getting this backwards costs
either soundness or the whole rule, and the first version of the check managed
both at once by dropping a generating module from the analysis entirely.

**Where the obligation is made**, an instance written out in a generating module
is still an instance. Its obligation is derived and reported as any other is.
The abstention says what the module might add on top of what is written in it,
and it says nothing about what is written in it. Dropping the module instead
discards visible instances, and does it silently, since the abstention that
replaces them looks exactly like the honest report of a gap.

**Where the obligation is met** is the fragile side, because absence is
concluded once and over a whole component: no `combinator @T` anywhere in the
gen package's test suite. Code generated in that test suite can make the call,
so an obligation left unmet there is downgraded to an abstention rather than
reported. Nothing about this needs a new fact: the same table already records
which component each generating module belongs to.

The two sides also read different forms of Template Haskell, and this is the one
part of the design that is calibrated rather than derived:

| | Splice | Quasiquote |
|---|---|---|
| Can hide an instance from the made side | yes | yes |
| Can hide a call from the met side | yes | not counted |

A quasiquote expands a body that is written in the file, through a quoter named
beside it, so a test suite whose only Template Haskell is `[relfile|foo.txt|]` is
one whose calls are all written down. Every quasiquote in a gen package's test
suite across the corpus is a `path` literal of exactly that kind, and there is no
splice in any of them, so counting quasiquotes as blinding on the met side
silences all 23 of the rule's findings on centjes and downgrades 65 already
suppressed ones on nix-ci, and buys nothing measurable. The counts are in
corpus.md.

This is a judgement about what quoters do in practice and not a theorem: a quoter
may expand to anything, including a spec call. If one ever does, the met side
should count quasiquotes too, and the cost of that is the same measurement run
again.

### Seeing what the splice generates

Abstaining is a floor, not the goal. Turning a rule off for 113 modules is the
thing the tool exists to avoid, so the ways out are worth writing down even
though none is in the bootstrap. They divide by whether they need a build, and
that is the whole of the design question, because hopinion deliberately has no
build: it reads source and nothing else, which is what makes it fast, hermetic
and able to run on a tree that does not compile.

**Without a build.** Read the known DSLs as text. `persistLowerCase` is a
documented entity syntax, and its block names every type it will generate an
instance for, so the entity names are recoverable by parsing the quasiquote body.
That is 9 blocks in the corpus and the whole of the `PersistEntity` gap. It
generalises badly, since each quoter needs its own reader, and it is exact for
the one that matters most. Recorded above as out of scope, and it is the first
thing to reach for.

**With a build, as an optional input.** GHC already knows the answer and will
write it down:

| | Gives | Misses |
|---|---|---|
| `ghc --show-iface Foo.hi` | every instance in the module, generated ones included | calls, which no interface file records |
| `-ddump-splices -ddump-to-file` | a rendered copy of what each splice produced, so both sides | nothing, but see below |
| `-fwrite-ide-info` | the typechecked tree with source spans | generated code has no source span to point at |

The interface file is exactly what the made side needs and nothing the met side
needs. The splice dump covers both, at the cost of being pretty-printed output
rather than source: names come out qualified, layout is GHC's, and the result is
not always re-parseable by the same parser that reads the module. A finding
derived from it also has nowhere to point except the splice, which is the right
place to report it anyway.

The shape this has to take is an optional input rather than a dependency: a flag
naming a directory of dumps, which the Nix layer can wire from a project's own
build where one exists, with the abstention staying exactly as it is whenever the
input is absent. That keeps the no-build guarantee for the default path and gives
full fidelity to a project that already compiles under Nix, which every project
in the corpus does.

**Assume the generated code hides nothing.** The third option, and the costs are
asymmetric enough to be worth stating rather than dismissing. On the made side it
produces false negatives, which are silent, and silence is the failure this
family of rules exists to prevent. On the met side it produces false positives,
which are loud, annotatable, and no worse than the rule's existing lossiness
about calls made through a helper. So it is defensible on the met side and not on
the made side, and it is what the met side already does for quasiquotes.

## Package pairing

Obligations span `foo` and `foo-gen`, which is why they are project-level. Two
facts from the corpus complicate the pairing:

- Only **10 of 52 packages** have a gen package (2 in sydtest, 8 in nix-ci).
- 13 of nix-ci's 23 packages have no gen package at all.

So the pairing type must represent "no gen package" as a case rather than dropping
it. The open question is what an obligation means for a package with no gen
package: the instance creates a requirement, and there is nowhere for the test to
live. Three answers, and this needs deciding in M6 rather than discovering:

1. The obligation does not arise. Quiet, and wrong, because it means adding a gen
   package retroactively creates a hundred findings.
2. The obligation arises and the finding says "no gen package exists". Honest, and
   it would fire for every instance in 42 packages, which is unusable without
   `--annotate`.
3. The obligation arises only for packages that have a gen package, and a separate
   package-level rule reports that a package with instances has no gen package.
   One finding per package instead of hundreds.

Three is clearly right, and it is a good illustration of a general principle worth
following: when an obligation would fire en masse because of a missing container,
report the missing container once instead.

## Fixtures

The fixture corpus for this engine needs one module per instance form, since a
missed form is a silent false negative:

1. `instance HasCodec Foo where`, with and without the spec.
2. `deriving instance ToJSON Foo`.
3. `deriving stock`, `newtype`, `anyclass` clauses.
4. `deriving (FromJSON, ToJSON) via (Autodocodec Foo)`, asserting the subject is
   `Foo` and not `Autodocodec Foo`.
5. A parameterised type, `instance GenValid (Allowed a)`, satisfied by
   `genValidSpec @(Allowed (Set Int))`.
6. A module that generates code and writes an instance out as well, asserting the
   abstention and the visible instance's obligation both.
7. A gen package whose test suite splices, asserting an abstention rather than a
   finding, and one whose test suite only quasiquotes, asserting the finding.
8. A package with no gen package, asserting one package-level finding rather than
   many.
9. An annotation at the instance, asserting suppression from the project layer with
   no source in hand. This is the one that exercises the fact boundary.

Fixture 9 is the important one, because it is the only test that proves annotations
survive serialisation, and annotations-that-do-not-survive would silently reintroduce
findings the author already dismissed.
