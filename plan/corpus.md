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

**Adoption is a project, so writing the suppressions has to be mechanical.**
Nobody hand-fixes
6,300 findings before switching a tool on. The annotation-based adoption path in
annotations.md is load-bearing rather than a convenience, and `--annotate` belongs
in M0 rather than late.

**Sixty percent of the debt is in three rules**, and two of those three are
comment formatting:

| Rule | Findings | Share |
|---|---|---|
| `HsNoSemigroupOnText` | 1,481 | 23% |
| `CommentOneSentencePerLine` | 1,418 | 22% |
| `CommentWrap80` | 884 | 14% |
| Everything else (19 rules) | ~2,500 | 40% |

**Comment formatting wants a fixer, not annotations.** Reflowing prose to one
sentence per line and to 80 columns is mechanical and safe, unlike reordering
declarations. 2,302 findings, a third of all debt, should be repaired by
`hopinion fix` rather than annotated, and then they never generate an annotation
at all. This is a new decision the survey forces: the earlier position that
`--fix` is only for `annotate` was wrong, and comment reflow is the exception
that justifies itself. Prose rewriting stays out of it, so `ProseNoEmdash`
is not fixable.

## Per-rule results

Confidence is in the pattern, not in the rule.

| Rule | sydtest | nix-ci | Total | Confidence | Reading |
|---|---|---|---|---|---|
| `HsNoSemigroupOnText` | 92 | 1,389 | 1,481 | high | Every sample inspected was a genuine `"literal" <> x`. See below |
| `CommentOneSentencePerLine` | 268 | 1,150 | 1,418 | high | Samples confirmed as genuine two-sentence lines |
| `CommentWrap80` | 262 | 622 | 884 | high | Line length is exact; only the comment-line test is approximate |
| `HsMultilineRecord` | 13 | 741 | 754 | medium | Pattern may catch non-record braces. nix-ci is 57x sydtest, worth understanding |
| `HsLetOverWhere` | 97 | 268 | 365 | high | `where` at line start is unambiguous |
| `ProseNoEmdash` | 69 | 206 | 275 | exact | Across 90 files, so roughly 3 each |
| `HsNoSectionHeadersInCode` | 21 | 68 | 89 | medium | Column-zero only. The 172 indented hits are mostly legitimate export-list headers |
| `CommentPositionalReference` | 19 | 205 | 224 | medium | Mostly genuine. See the refinement below |
| `TestNoTestHelpers` | 27 | 175 | 202 | medium | Top-level bindings other than `spec` in a `*Spec.hs` |
| `HsSpecFilePerModule` (missing) | 4 | 147 | 151 | high | Only across the 10 package pairs |
| `TestExactAssertions` | 29 | 90 | 119 | exact | `shouldSatisfy` occurrences |
| `HsNoDomainBool` (arg + field) | 20 | 50 | 70 | low | Predicates inflate this. The reason it is filed `ratchet` |
| `ProseNoVerifyWord` | 6 | 40 | 46 | high | In comments only |
| `HsSpecFilePerModule` (orphan) | 0 | 40 | 40 | high | Spec with no corresponding source module |
| `CommentBareTodo` | 3 | 33 | 36 | high | No issue ref, no URL |
| `CommentDecorativeBanner` | 31 | 0 | 31 | high | Entirely in sydtest |
| `HsNoCustomShowRead` | 2 | 22 | 24 | high | Hand-written `Show`/`Read` instances |
| `CommentUncheckedClaim` | 2 | 22 | 24 | medium | Phrase list, will need tuning |
| `CommentChangelogNarrative` | 7 | 9 | 16 | high | Phrase list |
| `HsGenValidInGenPackage` | 7 | 0 | 7 | high | Files, not instances. All in sydtest |
| `HsLambdaCase` | 2 | 4 | 6 | low | Only the single-equation form is greppable |
| `HsPreferredLibraries` | 3 | 1 | 4 | high | Denylisted deps in cabal files |
| `HsNewtypeNotSynonym` | 0 | 3 | 3 | high | Nearly clean already |
| `ProcNoMocking` | 0 | 0 | 0 | high | Standard already fully honoured |

Not surveyable by regular expression, so their volume is unknown until the parser
exists: every declaration-order rule, `HsRecordFieldPrefix`,
`HsStrictFields`, `HsOneLetPerBinding`, `HsTestDescribeOrder`,
`CommentRestatesCode`, `CommentDuplicatesSignature`,
`CommentCopyPastedTwin`, `HsLocalTypeSignatures`. **Producing those numbers
is the first job after M1 lands a parser**, and it may reorder later milestones.

## The `<>` on text finding deserves its own paragraph

1,481 occurrences, and every sample inspected was exactly what the rule bans:

```
"Fetching commit " <> renderCommitHash …
"http://localhost:" <> show @Word16 …
"unknown result: " <> Text.unpack …
```

This is the single largest cleanup implied by the standards, and it is entirely
in the `HsNoSemigroupOnText` rule that architecture.md filed as needing types.
The measurement above is the cheap literal-operand approximation, which needs no
types at all, so the pre-commit loop can carry it from M2 and the HIE tier only
widens coverage later.

Worth flagging plainly: a rule with 1,481 violations in its author's own code is
either an aspiration or a large refactoring project. Nothing about the tool
depends on which, since a suppression handles either, but it is a decision worth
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

So `HsExplicitImports` is itself widely unsatisfied, and the assumption built on
it does not hold. Declining to answer whenever a module has an open import would decline in
80 to 93 percent of modules, which makes any resolution-dependent check useless.

**The fix is to reformulate the checks so they do not need resolution**, and it
works for every affected rule:

- `CommentDanglingName` becomes module-local. The property that matters is
  whether the annotated declaration references the identifier the comment names,
  and that is answered by the declaration's own occurrence set. Whether the name
  belongs to this project or to a library does not change the hazard, so no name
  table and no resolution is needed. The rule moves from `project` tier to
  `module` tier, which also removes it from the cross-module set.
- `HsRecordSyntaxForProducts` and `HsClassesOnlyForPolymorphism` keep
  needing the project index, but they match on constructor and class names, which
  are distinctive enough that ambiguity is rare. They report nothing where the match is ambiguous, which generated-code.md records as a decision rather than as an unknown.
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

**A new rule.** `CommentDanglingHaddockRef` was not in the triage. A Haddock
`'name'` reference that resolves to nothing is unambiguously a stale comment, it
implements `CommentTruth` more precisely than anything else in the set, and
nothing currently catches it. Haddock itself only complains during a docs build
that nobody runs.

**A rule category the plan was missing: guards.** Rules with near-zero current
volume are not cleanup, they are regression prevention. `ProcNoMocking` at 0,
`HsNewtypeNotSynonym` at 3, `CommentDanglingHaddockRef` at 2 and
`HsLambdaCase` at 6 all fall here. Guards ship immediately at `error` with no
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
| `HsMultilineRecord` | 13 | 741 |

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

- `CommentPositionalReference` must exclude comparative use. Genuine hits look
  like "the tests below", "Re-exported below", "the branches above". False hits
  are "is below its VM share" and "Bigger than the 20 below". Requiring the
  direction word to end a clause, or to follow a determiner and noun, separates
  them.
- `CommentOneSentencePerLine` needs the abbreviation exclusion list to cover
  at least `e.g.`, `i.e.`, `vs.`, `etc.`, and Haskell module names in prose
  (`Data.Text.` mid-sentence).
- `HsNoSectionHeadersInCode` should test column zero, or better,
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
| `CommentBareTodo` | 33 | 2 | 0 | 33 and 3 |
| `HsGenValidInGenPackage` | 0 | 7 | 0 | 0 and 7 |
| `TestGenValidSpecPerGenValid` | 122 | 0 | 0 | about 115 and about 1 |

Three numbers need saying.

**`CommentBareTodo` on sydtest is 2, not 3.** The one hopinion stays quiet
about is in `sydtest-hedis/src/Test/Syd/Redis.hs`, where the marker heads a
five-line block whose later lines carry two documentation URLs. The survey's
pattern looks for a reference on the marker's own line; hopinion looks in the
whole comment block, because a reason spanning three lines is one comment. On
that reading the comment is not bare, and holding the block together is the same
decision comment-attachment.md makes everywhere else. nix-ci agrees exactly at
33, so this is one disagreement in 36 rather than a systematic gap.

**`TestGenValidSpecPerGenValid` is 122 against a survey estimate of about
115.** The survey subtracted call sites from instances, which double counts
neither and misses two things hopinion sees: an instance whose type is tested at
one instantiation and not another still counts once, and instances arriving
through `DerivingVia` are in hopinion's count and only partly in the survey's.
The direction is what obligations.md predicted.

**114 modules generate code, against a bootstrap estimate of about 100.**
hopinion counts a module as splicing when GHC's own lexer produces a splice or
quasiquote token in it, which is exact where the estimate was a pattern. Two
patterns bracket the answer: 98 library modules contain a literal `$(`, and 125
enable a Template Haskell extension and contain something splice-shaped. The
exact count sits between them, as it should.

Each of those 114 was one abstention, and each is now a question put to the
module's interface. Running nix-ci's own `checks.hopinion` with the package set
passed in, over all 786 modules a build answered for, the answer is that they
declare no instance any obligation is about, so nothing is added and nothing was
ever unknown. Every one of the 155 adoption suppressions still answers for a finding, so nothing was quietly resolved by the
change either.

`HsGenValidInGenPackage` reports nothing on the primary target, so its
positive evidence comes from the two other places bootstrap.md named: its own
fixture pair, and sydtest, where all 7 findings are distinct modules of
`sydtest-mutation-runtime`, a package with no gen package to hold them.

## What the corpus does not exercise

Worth writing down, because a number that does not move is easy to read as a
number that cannot.

**Eighteen of the corpus's packages have more than one component with a
`main-is`**, and four of them are in `nix-ci-cache-gen` alone. Every one of those
components has a module called `Main`, so before modules were identified by
their component as well as their name, one of them stood in for the others:
their facts overwrote each other and a suppression in one answered for a finding
in another. Fixing it moved no number here, because no `Main` in the corpus
carries an obligation or a suppression. The two-test-suite case under
`test_resources/Rule/TestGenValidSpecPerGenValid` is what catches it instead, and
it is a false positive of the flagship rule when it goes wrong: a
`genValidSpec @B` written in the second test suite, reported as missing.

## A third repository: centjes

`~/src/centjes` was added to `scripts/corpus-run.sh` after the bootstrap. It is
worth having because it is unlike the other two: an application with a parser,
so it is the first repository in the corpus that has modules generated by alex
and happy.

| Rule | centjes |
|---|---|
| `CommentBareTodo` | 35 |
| `HsGenValidInGenPackage` | 0 |
| `TestGenValidSpecPerGenValid` | 23 |

| Abstention | centjes |
|---|---|
| the module generates code | 15 |
| the module's source is a preprocessor input | 2 |

Adding it found one bug. `Centjes.Parse.Alex` is declared in the cabal file and
has no `.hs` on disk, because the `.x` beside it is what the build reads, and
hopinion reported that as a package declaring a module its facts do not cover.
That was the right report for the case it was written for, a module deleted from
the tree, and the wrong one here. A declared module whose only source is an
alex, happy or hsc2hs input is now a third parse outcome rather than either a
missing module or a parse failure. The Haskell rules have nothing to say about a
file with no Haskell in it, so they say nothing, and `--stats` counts the module
as not read so that the gap is a number rather than a silence.

The 23 obligation findings all sit in `centjes-gen` itself, which is a gen
package and therefore its own test home. Sampled by hand: `SourceSpan`,
`Commented` and `Import` have `GenValid` instances there and no `genValidSpec`
anywhere in the repository, against eleven types in the same module that do.

## What Template Haskell costs the obligation rule

The rule reads generated code on both sides of its join, and the corpus decided
where the line goes on each. The reasoning is in obligations.md; these are the
numbers behind it.

Where the obligation is **made**, treating a generating module as unreadable and
dropping it costs nothing here and everything in principle: no library module in
the corpus both generates code and writes out a `GenValid` instance, so removing
that exclusion moved no number, and the three modules of hopinion's own that
generate code went from unread to read. The two sydtest modules that come
closest are in `sydtest-mutation-runtime`, which has no gen package and is
already reported once for that.

Where the obligation is **met**, the line is calibrated rather than derived, and
the two candidates are far apart:

| The met side treats as blinding | nix-ci | sydtest | centjes | hopinion |
|---|---|---|---|---|
| any Template Haskell in the test suite | 65 downgraded | 0 | 23 downgraded | 0 |
| a splice in the test suite | 0 | 0 | 0 | 0 |

The first row is every finding the rule has on centjes, including the three
confirmed by hand above, and 65 findings on nix-ci that were suppressed at
adoption and would have become unused suppressions. It buys nothing: there is no
`$(` in any gen package's test suite anywhere in the corpus, and every
quasiquote in one is a `path` literal, `[relfile|...|]` or its siblings, which
cannot expand to a call. So the met side counts splices and the made side counts
both, which is why the fact records which of the two a module uses.

Both rows are zero for the second candidate, and that is now the whole cost:
where a splicing test module exists, the compiler is asked whether its generated
code named the combinator and the type together, and only that answer silences a
finding. The calibration above is what decides which modules are worth asking
about at all.

## Is the fact layer earning its keep

levels.md set three numbers to measure before trusting the split, and named the
threshold for the third: "if facts approach source size, the serialisation is
carrying the AST rather than a designed summary, and the project layer stops
being cheap." Measured, on the current tool:

| Package | Facts | Source | Ratio |
|---|---|---|---|
| nix-ci-common | 510 KB | 271 KB | 1.88 |
| nix-ci-leader | 2,205 KB | 1,800 KB | 1.22 |
| nix-ci-worker | 267 KB | 182 KB | 1.46 |
| nix-ci-cache | 379 KB | 265 KB | 1.42 |

Facts were larger than the source they summarise, everywhere. That was measured
before each rule owned what it carries. Now that a fact a module rule turns
straight into a finding never reaches a file:

| Package | Facts before | Facts after | Ratio to source |
|---|---|---|---|
| nix-ci-common | 510 KB | 9 KB | 0.03 |
| nix-ci-leader | 2,205 KB | 75 KB | 0.04 |
| nix-ci-worker | 267 KB | 4 KB | 0.02 |
| nix-ci-cache | 379 KB | 10 KB | 0.03 |

Twenty-nine times smaller on the largest package, and the answer to the
threshold question is no longer close. The rest of this section is the
measurement that led there, kept because the timing half of it still stands.

**Half of a fact file is spans, and a quarter of it is one path.**
nix-ci-leader's facts hold 8,345 spans taking 1,083 KB, 49 percent of the file.
Of that, 520 KB is the `file` field, 23 percent of the whole file, and there are
248 distinct paths among those 8,345 spans. Every span inside a module names
that module's own file, over and over. The redundancy is also a representable
disagreement: nothing stops a span inside one module's facts from naming
another module's file.

**The overhead is about four tenths of a second per derivation.**

| | |
|---|---|
| An empty derivation, built | 0.39s |
| One package's output, built, for nix-ci-leader | 2.01s |
| `hopinion check` over all of nix-ci, one process | 3.85s |

## Where the time goes

The 3.85s above was a third garbage collection nobody asked for. The executable
asked the runtime for `-N`, which is every core, and the work is sequential, so
the only thing all those capabilities did was collect in parallel: 6.0s of CPU
in generation 1 to save two tenths of a second of elapsed time, at 31 percent
work balance. Over nix-ci:

| Runtime | Wall clock |
|---|---|
| `-N`, on 64 cores | 3.85s |
| `-N1` | 2.83s |
| `-N4` | 2.60s |
| `-N4 -A64m` | 2.62s |

A bigger allocation area buys nothing on top, which says the cost is the
collections themselves rather than their frequency.

Then the reading was made parallel, since modules do not depend on each other
and reading them is the whole of a run. In as many chunks as there are
capabilities rather than one thread per module: a thread per module is a parse
per module in flight, and the residency of a run becomes the residency of a
repository. It did not move: 175 MB against 180 MB.

| | Wall clock |
|---|---|
| Sequential, `-N4` | 2.50s |
| Parallel, `-N2` | 1.88s |
| Parallel, `-N4` | 1.51s |
| Parallel, `-N8` | 1.36s |
| Parallel, `-N16` | 1.35s |

So the executable asks for `-N8`, where the two pull against each other evenly:
more capabilities read faster and collect slower, and past eight the two cancel.
The last of it is the module text, which was decoded to `Text`, unpacked to a
`String` for the parser and packed back again; the parser makes its own `String`
now and the text that spans refer to is the text that came in. Together that is
**3.85s to 1.31s**, a third of what it was.

What is left to attack is what is being collected. Reading nix-ci's 7.7 MB of
source allocates 13.1 GB, about 1,700 bytes per byte of source, and parallelism
did not change that number at all. Where it goes, over the same modules:

| | |
|---|---|
| Reading the bytes and unpacking them | 0.42s |
| Lexing | 0.95s |
| Parsing | 2.21s |
| Both, which is what hopinion does | 3.05s |

**The separate lexing pass costs about a third of the front end, and it stays.**
It is what comments, type applications and Template Haskell use are read from,
which is 23 rules and the whole annotation mechanism, and bootstrap.md's second
finding is why: exact-print annotations answer "where must this be reprinted",
not "what is this about". A third of the front end is what that fidelity costs,
and now it is a measured price rather than an assumed one.

Since the facts moved into SQLite, hopinion itself generates code in three of its
own modules: the fact store and the two rule modules that own tables all use
persistent's quasi-quoter. It abstained about those three, then stopped
abstaining about anything.

**There are no abstentions anywhere any more**, and the counts this page used to
carry are gone rather than lowered. A rule says there is something to fix or
there is not, so a generating module is put to its interface, which lists what it
declares whether a splice wrote it or a person did, and an unmet obligation is
put to the .hie file before it is reported. generated-code.md has the whole of
it.

**What `scripts/corpus-run.sh` measures is still source alone.** It runs the
built tool over four checked-out repositories that nothing here builds, in about
two seconds total, so the findings on this page are what the standards cost
against source with no build behind it. Such a run says so: `--stats` prints how
many modules a build answered for, which is none. Building nix-ci, sydtest and
centjes with `-fwrite-ide-info` would cost minutes per run and buy the fast loop
nothing, so what the artifacts change is measured where the build already exists,
on hopinion itself and on nix-ci through its own flake.

Measured with `--post-build-hook true` and `--no-substitute`, and with a salt in
the derivation name so that every timed run is a real build. Without the first,
the cache upload is counted as build time: the number first written here was
5.4s for one package, and about three and a half seconds of that was uploading.
Without the last, `nix build` quietly substitutes what a previous run uploaded
and times a download.

nix-ci-leader is 248 of nix-ci's 789 modules, so about a third of the work: 1.6s
of build after the 0.4s floor, against a bit over a second for that share in one
process. Nix costs roughly 0.4s per derivation to ask, and nix-ci has 23
packages, so a cold layered run pays about nine seconds of overhead for a job
that takes under four seconds outright.

So the split pays only when one package changes and the rest stay cached, and
even then Nix charges to ask. That is not an argument that levels.md was wrong,
because the argument there was about soundness and about scale: a hand-rolled
cache can go stale and a Nix one cannot, and a corpus large enough for a full
run to take a minute would be a different calculation. It is an argument that
the size where the trade pays has not been reached.

The size half of this is settled: each rule owning what it carries took the
largest package's facts from 2,205 KB to 75 KB, so the boundary is no longer
expensive to cross. What is left is the overhead, and two things could follow:

1. **Drop the fact boundary**, and run one derivation per repository. The
   overhead goes with it, and so does everything the boundary needs.
2. **Keep it**, on the bet that the corpus grows and the 80 remaining rules make
   a full run much slower than four seconds, at which point 0.4s per package to
   skip unchanged work is cheap.

Which one is a decision rather than a measurement.

## False positive rate

Audited by hand: 7 of the 33 `CommentBareTodo` findings on nix-ci, drawn across
the file list rather than from the front; 25 of the 122
`TestGenValidSpecPerGenValid` findings, each checked by searching every test
directory in the repository for the combinator applied to that type; and all 7
`HsGenValidInGenPackage` findings on sydtest.

**39 findings audited, 0 false positives.** Every sampled TODO is bare, every
sampled type has no `genValidSpec` anywhere, and every sampled generator sits
outside a gen package.

### Re-measured over the whole population

The sample above was drawn before the artifacts arrived, when the obligation
rule was still abstaining about 114 modules. It has since been settled the only
way a rate can be settled properly, which is by acting on everything the rule
said rather than on a draw from it.

All **122** `TestGenValidSpecPerGenValid` findings on nix-ci are now written
`genValidSpec` calls in the package that declares the instance, across five gen
packages, and those suites compile and pass. **0 false positives out of 122.**

Three of the types did have a `genValidSpec` somewhere: `CompressionType`,
`CurrencySymbol` and `CanonicalRepoUrl`, each in a different package's test
suite. They are not false positives, they are the case the rule is for. A spec
written next door covers the instance for exactly as long as that other package
happens to mention the type, and on the day it stops the coverage goes with it
and nothing says so. `CompressionType` is the sharpest of the three: the
instance is declared in nix-ci-common-gen and the only thing exercising it lived
in nix-ci-cache-gen. The other 119 had no `genValidSpec` anywhere in the
repository.

All **33** `CommentBareTodo` findings were read as well, which takes that rule's
audit from a sample of 7 to the whole set: every one is a bare marker with
nothing pointing at it. **0 false positives out of 33.**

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

### What it costs a consuming repository

The table above times hopinion reading source. It is not what nix-ci pays. The
shipped path builds every package again to get the artifacts: `-O0`,
`-fwrite-ide-info`, and test and benchmark code compiled. Those are different
derivations from the release build's, so nothing is shared between them, and the
question is what that second build adds to a repository that was already paying
for the first.

Measured by salting one source file and timing both checks from the same state,
on the development machine, with every external dependency already in the store.

| What changed | `checks.hopinion` | `checks.release` |
|---|---|---|
| Nothing | 0s | 0s |
| A module in nix-ci-common, at the bottom of the graph | 152s | 194s |
| A module in nix-ci-leader | 97s | 98s |

So it roughly doubles the wall clock of a build that was happening anyway. Not a
rounding error, and not the order-of-magnitude cost that would argue for running
it on a schedule instead of on every check.

Worth naming, because it is the opposite of what the flag list suggests: the
artifact build is no slower than the release build beside it, and on the
bottom-of-the-graph change it is faster. `-O0` is cheaper per module than `-O2`
by more than the extra test and benchmark modules cost.

## Fact size

The third number levels.md asked for before committing to the layout, and the
one that was wrong. Measured on nix-ci-leader, the largest package: 248 modules,
1.78 MB of Haskell.

| | Facts | Against source |
|---|---|---|
| As first written | 2.80 MB | 157% |
| File on the span rather than on each end | 2.21 MB | 124% |

levels.md set the test: "if facts approach source size, the serialisation is
carrying the AST rather than a designed summary". They exceeded it. Over a third
of the file was one repeated path, because every location carried its own copy
and a span has two. Both ends of a span are always in the same file, so the
second copy was never information; it was a disagreement made representable
without being made meaningful. Moving the path onto the span cut 21 percent
without dropping a fact.

What remains is comment text and declaration names, which is what a summary of
comments and declarations is made of. The ratio is still above one because a
fact file carries every comment's text as well as its position, and the corpus
is 24 percent comment lines.
