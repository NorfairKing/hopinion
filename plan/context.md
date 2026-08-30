# Context

What a new session needs to know before touching this, and nothing else. The
design documents this replaces are in the history: the bootstrap is built, so
what was argued is now either code or wrong, and the code is the better record of
whichever it turned out to be.

Read this, then rule-triage.md for what is left to build and modularity.md for
what shape each one takes. CLAUDE.md has the feedback loops.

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

Measured, not estimated. The full workings are in the history: this file replaced
eleven design documents, and the corpus measurements were the largest of them.

| | |
|---|---|
| Corpus | nix-ci (789 modules), sydtest (241), centjes, and this repository |
| Whole project, one process | 3.9s |
| The Nix check, warm | 0s |
| The Nix check, cold | 152s against 194s for the release build beside it |
| One package changed | rebuilds three derivations |
| Facts against source | 124% for the largest package |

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

| | nix-ci | sydtest | centjes | hopinion |
|---|---|---|---|---|
| `CommentBareTodo` | 0 | 2 | 35 | 0 |
| `HsGenValidInGenPackage` | 0 | 7 | 0 | 0 |
| `TestGenValidSpecPerGenValid` | 0 | 22 | 23 | 0 |
| adoption debt | 25 | 0 | 0 | 0 |
| modules with no Haskell in them | 0 | 0 | 2 | 0 |

Every number in it is accounted for, one at a time and by hand.

nix-ci's debt is 25 `CommentBareTodo` suppressions and nothing else, which is
what adopting the tool on a repository with 25 bare TODOs costs.

sydtest's three non-zero rows are one fact: `sydtest-mutation-runtime` has no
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
Its 2 unread modules are `Centjes/Parse/Alex.x` and `Centjes/Parse/Happy.y`,
whose source is a preprocessor's input and holds no Haskell.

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

It is now **6,542 lines of infrastructure carrying 599 lines of rules**, over
three rules. Infrastructure grew 5 times; the rules grew 11 times, and average
200 lines each rather than the predicted 18.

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

1. **Do the guide files move into this repo**, with home-manager reading them
   from here? This is what makes the self-hosting property real rather than
   aspirational, and `ruleGuide` plus a golden test against the guides both
   depend on it.
2. **Is `HsNoSemigroupOnText` an aspiration or a refactoring project?** The
   corpus has 1,481 violations, every sampled one genuine.
3. **What does a law test look like in this stack?** `eqSpec`, `ordSpec`,
   `semigroupSpec`, `monoidSpec`, `validitySpec`: each called zero times across
   1,030 modules, against 16 `Semigroup`/`Monoid` and 106 `Validity` instances.
   So `HsInstancesLawAbiding` has no target and cannot ship until the combinator
   is chosen. Blocked, not merely unimplemented.
4. **Can a rule opt out of being suppressible at all?** `[allow:ProseNoEmdash]`
   is more absurd than fixing the character, and at 275 findings this is concrete.
5. **Does the comment tier belong here or in marginalia**, which already parses
   comments in every repository? My reading is here, for fidelity and for mode.
6. **There is no secret scanner anywhere in the documented toolchain**, though
   the standards require one.

Mine to settle by trying things out:

7. Does hlint already cover the function-equation and multi-equation forms of the
   LambdaCase rule? If so, `HsLambdaCase` moves to bucket A.
8. Hand-audited false positive rates for the M4 comment rules, which decide their
   shipping class.
9. The volume of the nine rules no regular expression could survey. First job
   after a parser exists, and the parser exists.
10. Whether `PersistField`'s 53 instances have a roundtrip spec under a name the
    survey missed, or are genuinely untested.
