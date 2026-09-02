# Context

What a new session needs to know before touching this, and nothing else. The
design documents this replaces are in the history: the bootstrap is built, so
what was argued is now either code or wrong, and the code is the better record of
whichever it turned out to be.

Read this, then rule-triage.md for what is left to build and modularity.md for
what shape each one takes.

## The invariants

Break one of these and the tool stops being worth running.

**A rule says there is something to fix, or there is not.** There is no third
answer. What used to be an abstention is now either a demand on the build, which
fails the run, or a question narrowed until it is answerable. `CheckResult`
carries findings and nothing else, and it must stay that way: a checker that can
say "I cannot tell" about code somebody has to decide about is a checker whose
silence means nothing.

**A suppression that answers for nothing is an error.** That is what makes
on-by-default with unlimited local escapes safe. Three ways one stops being
relevant, and each fails the run: it suppresses nothing, it suppresses more than
one finding at once, or it is written somewhere it cannot attach. Remove any of
those three and suppressions start accumulating silently, which is the failure
mode every ratchet has.

**A suppression the report offers must be one the parser accepts.** The report
tells a reader what to write and where; if the parser then rejects it, the tool
has lied. `suppressionIsFileScoped` is the one place that decides, and both the
hint and the text it offers ask it. This was a real bug, not a hypothetical.

**The artifacts are not optional, and coverage is asserted.** Given any
`--hie-directory`, every module read must have both a `.hie` and a `.hi` file, or
the run fails naming the module. A rule that cannot see generated code cannot
answer about the 114 modules on the primary target that generate some, and an
artifact tree missing one module is indistinguishable at the point of use from no
artifacts at all: both say nothing. Every silent hole this tool has had cost a
false answer before anyone noticed.

**A module that does not parse fails the run.** It is not a module with no
declarations. The parse outcome is kept in the facts and the project layer treats
it as an error.

**Facts cross a process boundary; source does not.** A package is read once into
a SQLite store, and the project layer answers from those stores alone. That is
what makes the Nix side one derivation per package plus one for the repository,
so changing one package rebuilds three derivations rather than all of them.
`Hopinion.Report` is the half that crosses; `Hopinion.Report.Render` is the half
that needs source. Keep them apart.

**A rule owns its own table.** The migration, what it writes out of one module,
and the query it answers with. The envelope never learns what is in that table,
which is why adding a rule adds no case to anything central.

**The rule set is a value, and rule ids are open.** A repository runs these
rules, plus rules of its own, minus the ones it has decided against, so no
module can hold the list and no enum can hold the names. What the closed enum
used to guarantee at compile time is now `ruleSet`, which refuses two rules by
one id and an id that is not one, and a test that the shipped rules are a set.
A suppression naming a rule that has been turned off is reported rather than
left, which is the same rule as every other kind of suppression that answers for
nothing.

## The three levels

| Level | Sees | Nix |
|---|---|---|
| module | one module's source | inside the package derivation |
| package | every module of one package | one derivation per package |
| project | every module of every package | one derivation over the fact outputs |

## What is deliberately not built

- `fix`. Comment reflow is the one case the corpus argued for, at 2,302 of about
  6,300 findings, and it is still not built.
- The types tier, which is `F11` in modularity.md. `.hie` files are read, but for
  what a splice generated rather than for types.
- `annotate`, which existed to write a repository's suppressions once, did that
  for nix-ci, and was removed. If a second repository adopts this, it wants
  writing again, and it wants the file-scope case right this time.

## Numbers worth knowing

Measured, not estimated, but not all of them can be taken again, so they are
split by whether a command still answers for them.

These a command reproduces, and the command is named:

| | | |
|---|---|---|
| Whole project, one process | under 2s on nix-ci | `scripts/corpus-run.sh` prints a wall clock per repository |
| One leaf package changed | 4 derivations | `nix build --dry-run` on a consuming flake after touching one file |
| Findings per rule | the table below | `scripts/corpus-run.sh` |

The four derivations are that package's facts, the project that merges them, the
judge that reads the report, and the check that ties the three together. It is
four only for a package nothing else depends on. Touching `nix-ci-common`, which
every other nix-ci package depends on, rebuilds 69: every dependent package's
facts derivation is a different derivation once its sources differ. So the split
makes a leaf cheap rather than making every change cheap, which is the honest
version of this row.

These were measured once, against a tree that has since moved, and nothing here
takes them again:

| | |
|---|---|
| Corpus size | nix-ci 789 modules, sydtest 241 |
| The Nix check, warm | 0s |
| The Nix check, cold | 152s against 194s for the release build beside it |
| Facts against source | 124% for the largest package |

The corpus sizes came from a counting flag the tool no longer has, which is the
same removal the corpus table below notes. Re-taking them needs either that flag
back or a count from outside the tool, and neither is worth a flag nobody would
otherwise run.

The obligation rate is the one that matters most, because it is the flagship
rule and it was measured by acting on every finding rather than sampling: all
122 on nix-ci are written `genValidSpec` calls now, and the suites pass. Three of
the types did have a spec elsewhere, in another package's test suite, which is
the case the rule is for rather than a mistake by it.

### What the corpus run says now

This is what `scripts/corpus-run.sh` prints, which is the number to compare a
change against. It is not the adoption measurement above: nix-ci has been
adopted, so its findings are paid off and show up as suppressions instead, and
these are all source-only runs with no `.hie` files behind them.

Every row is counted out of the rendered report or out of the repository's own
text, because those are what a person reading a build log has. Which modules
held no Haskell to read was a row here and is not any more: it came from a
counting flag on the tool, and the tool no longer has one.

| | nix-ci | sydtest | centjes | hopinion |
|---|---|---|---|---|
| `CommentBareTodo` | 0 | 2 | 35 | 0 |
| `HsNoCustomShowRead` | 0 | 2 | 1 | 0 |
| `HsGenValidInGenPackage` | 0 | 7 | 0 | 0 |
| `TestGenValidSpecPerGenValid` | 0 | 22 | 23 | 0 |
| `HsNoFilePath` | 0 | 47 | 10 | 0 |
| adoption debt | 25 | 0 | 0 | 0 |

Every number in it is accounted for, one at a time and by hand.

`HsNoFilePath` is the first rule adopting costs work rather than a suppression.
sydtest's 47 and centjes's 10 are signatures naming `FilePath` where a `Path`
would say what the path is, and none of them is the exception the rule stays
quiet about: converting at the edge with `toFilePath` is not reported. Neither
repository has adopted the tool, so those two rows are what a run finds rather
than what is left over after adopting.

nix-ci reads 0 because it has turned the rule off. It has 57 of them, which is a
change to review on its own, and turning the rule off in `hopinion.yaml` until
that happens is what that file is for. Fifty-seven suppressions would be the
dishonest way to reach the same number: a suppression says this one is
deliberate, and none of these is. It is not adoption debt either, which counts
only the suppressions written with no reason of their own.

This repository reads 0 because it was converted along with the rule.

nix-ci's debt is 25 `CommentBareTodo` suppressions, which is what adopting the
tool on a repository with 25 bare TODOs costs. Its 22 `HsNoCustomShowRead`
findings are paid off and so are not in the table: every one was a `Show`
written to hide a secret rather than to print it, which is the exception
`haskell-style.md` names, so every one became a suppression naming the secret it
hides rather than an instance to change. They are not adoption debt, which
counts only the suppressions written with no reason of their own.

sydtest's 2 `HsNoCustomShowRead` findings are a `Show (Route (E2E site))` that
strips a newtype wrapper and a `Show Contextual` that folds an exception's
message in, neither of which a derived instance can produce. centjes's 1 is
`show = show . toString`, which `GeneralizedNewtypeDeriving` or a `deriving via`
would give. All three are real.

sydtest's other three non-zero rows are one fact: `sydtest-mutation-runtime` has no
`sydtest-mutation-runtime-gen`. Seven of its library modules hold the `GenValid`
instances a gen package would hold, which is the `HsGenValidInGenPackage` row,
and those instances make 22 obligations with nowhere to be met, which is the
`TestGenValidSpecPerGenValid` row. 21 of those 22 types do have a
`genValidSpec`, written next door in `sydtest-mutation`'s test suite, which is
the case the rule exists for rather than a mistake by it. Nothing anywhere has
one for `AugmentedMutationGroup`. The survey's estimate of about 1 was counting
packages that are missing a gen package, and 22 is what one such package costs.
The other 2 findings are bare TODOs in `sydtest-hedgehog` and `sydtest-hspec`.

centjes's 23 obligations are types declared in `centjes-gen`'s own library with
no `genValidSpec` anywhere in the repository. Its 35 bare TODOs are bare TODOs.
Two of its modules are read by nothing, `Centjes/Parse/Alex.x` and
`Centjes/Parse/Happy.y`, whose source is a preprocessor's input and holds no
Haskell. That is measured by hand and no longer by the corpus run, which is the
cost of the tool having no counting flag.

Artifacts would not move either column, so these are answers rather than floors.
A build changes what this rule concludes only where Template Haskell is in play,
and the only Template Haskell in either place is `[relfile|...|]` and
`[reldir|...|]` path literals, which produce a value and never an instance or a
call. Neither `centjes-gen`'s library nor `sydtest-mutation-runtime`'s declares
anything through a splice, and no test suite that could have generated a
`genValidSpec` call exists to have generated one.

## The bet, and what it is now costing

modularity.md's claim is that infrastructure is paid once and a rule is a module
and a line. The bootstrap predicted about 1,300 lines of infrastructure carrying
55 lines of rules.

It is now **6,542 lines of infrastructure carrying 645 lines of rules**, over
four rules. Infrastructure grew 5 times; the rules grew 12 times, and average
161 lines each rather than the predicted 18.

The fourth rule is the cheapest evidence for the claim: `HsNoCustomShowRead` is
46 lines, because everything it needs was already paid for.

Some of that last growth is the rule set becoming a value rather than a
constant, which is infrastructure paid once so that a repository can add rules
and turn them off. It changes nothing about what a rule costs.

That is the number to check before writing rule four. Either the three chosen
were the expensive ones, which is plausible since the obligation rule was
deliberately the hardest thing in the design, or the per-rule cost is real and
the family sizes in modularity.md are optimistic by an order. The next rule
settles it, and it is worth picking a cheap one to find out.

## Open decisions

Yours to make, since they turn on preference or on things outside the repo:

1. **Is `HsNoSemigroupOnText` an aspiration or a refactoring project?** The
   corpus has 1,481 violations, every sampled one genuine.
3. **What does a law test look like in this stack?** `eqSpec`, `ordSpec`,
   `semigroupSpec`, `monoidSpec`, `validitySpec`: each called zero times across
   1,030 modules, against 16 `Semigroup`/`Monoid` and 106 `Validity` instances.
   So `HsInstancesLawAbiding` has no target and cannot ship until the combinator
   is chosen. Blocked, not merely unimplemented.
4. **Does the comment tier belong here or in marginalia**, which already parses
   comments in every repository? My reading is here, for fidelity and for mode.
5. **There is no secret scanner anywhere in the documented toolchain**, though
   the standards require one.

Mine to settle by trying things out:

7. Does hlint already cover the function-equation and multi-equation forms of the
   LambdaCase rule? If so, `HsLambdaCase` moves to bucket A.
8. Hand-audited false positive rates for the M4 comment rules, which decide their
   shipping class.
9. The volume of the nine rules no regular expression could survey. First job
   after a parser exists, and the parser exists.
10. Whether `PersistField`'s 53 instances have a roundtrip spec under a name the
    survey missed, or are genuinely untested. Partly answered: the store's own
    `StoredPath` and `PackageRole` were untested in both directions, which a
    review found and `StoreSpec` now covers, so the survey was not missing a
    name for those two.

## Decisions that were open and are not

**A rule may opt out of being suppressible.** `[allow:ProseNoEmdash]` is more
absurd than fixing the character, so a rule may say that refusing its findings
makes no sense. What it needs is in plan.md, under M1, with `ProseNoEmdash`:
nothing else wants it, so it arrives with the rule that does.

**A rule does not cite a guide, and has no class.** Both were fields the tool
carried and nothing acted on. The guide was a citation, and for `HsNoFilePath`
it pointed at a section that does not say it; what a rule asks for and why is
already in the rule, and the report said it twice, once in the guide's words and
once in the rule's. The class was the shipping gate this document describes,
printed by `list-rules` as though it were a runtime setting. Both are gone. The
class column here stays, because it is a gate on shipping rather than something
the tool was ever meant to distinguish.

The guide files therefore stay where they are, rather than moving here to make
every citation resolvable.

**`weeder.toml` keeps `type-class-roots = true`.** An instance nothing reaches
is therefore not reported, which is a gap this repository cannot close: with them
off, weeder reports 193 instances here and almost all of them are written by
persistent's quasi-quoter or reached only through `Generic`. The cost is that
unused instances are found by reading rather than by the build, which is how the
four dependencies and thirty-five instances that a review took out of the
FilePath work were found. `weeder.toml` says the same thing at the setting.
