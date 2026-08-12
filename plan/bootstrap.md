# Bootstrap

The concrete version of M0. Build every piece of infrastructure that hopinion
needs, carrying exactly three checks, and wire it into one real repository until
`nix flake check` there runs hopinion and fails on genuine findings.

The point is not the three checks. It is that after this, adding the fourth is a
module and a line, and every architectural claim in the other documents has either
held up or been corrected by contact with a real repository.

## Non-goals

Deliberately absent, so the bootstrap stays small enough to finish:

- The other 77 rules.
- The `RuleId` enum for all 125 rules, and the codegen that will produce it. See
  the follow-ons: the shape of a `Rule` value is what the bootstrap discovers, and
  generating it before knowing the shape is backwards.
- The types tier. **`.hie` files came in anyway**, which was not the plan: the
  obligation rule abstained for every module that generated code, 114 of them on
  the primary target, and a rate like that made the check's silence worth
  nothing. Reading what the compiler wrote down is what discharged them, and it
  turned out to be the smaller job. Types are still not read. generated-code.md
  has the whole of it.
- `fix`. `annotate` is in, because adoption depends on it and because on this
  target it is the only way the integration ever goes green.

  **It went again once it had done that.** It wrote the 155 suppressions nix-ci
  adopted with, which was the whole job, and it was the only broken thing in the
  first review: for a comment attaching to the file or to nothing it wrote a
  suppression that could not attach, and a second run inserted another rather
  than nothing. Nothing else needed it, so removing it was cheaper than fixing
  a writer with no remaining caller. The half of that bug which outlived it, in
  the suppression the report offers a reader, is fixed rather than deleted.

## The example repo: nix-ci

nix-ci, not sydtest. The deciding factor is not size, it is that nix-ci exercises
four things sydtest would leave completely untested:

| | nix-ci | sydtest |
|---|---|---|
| Modules | 789 | 241 |
| Package pairs | **8** | 2 |
| `deriving ... via` instances | **161** | 16 |
| Modules with a TH splice | **100** | 13 |
| `GenValid` instances vs `genValidSpec` calls | 321 / 207 | 25 / 24 |
| `CommentBareTodo` findings | 33 | 3 |

Concretely, choosing sydtest would mean shipping a bootstrap in which the
`DerivingVia` path is barely touched, the generated-code path never fires,
package pairing is tested against two pairs, and `annotate` runs on eleven
findings. Every one of those is a place obligations.md predicts trouble, so every
one of them should be under load in the bootstrap rather than after it.

The cost is that the numbers are large. About 150 findings from three checks, and
the obligation check alone accounts for most of them. That changes two things: the
hand-audit becomes a sample rather than an enumeration, and `annotate` moves from a
late nicety to the mechanism the integration depends on. Both are more honest tests
of the design than the small-numbers version would have been.

sydtest stays in the loop as a **secondary target**, because running a second repo
is nearly free once `corpus-run.sh` exists and because it is the compliant corpus:
it is what proves the checks stay quiet on code that already follows the standards.

hopinion also runs on itself from the first commit, which costs nothing since the
flake already has the builders.

Practical note: nix-ci is a private working repository, so the integration happens
on a branch and `annotate` never runs on a dirty tree.

## The three checks: one per level, one per family shape

Chosen so each of the three Nix layers and three of the eleven combinator families
are exercised, and nothing is exercised twice.

| Rule | Level | Family | nix-ci | What it proves |
|---|---|---|---|---|
| `CommentBareTodo` | module | F2 CommentShape | 33 | Parse, comment blocking, attachment, annotation matching at declaration and statement scope |
| `HsGenValidInGenPackage` | package | F8 Layout | **0** | Cabal reading, package role, module facts aggregated across a package |
| `TestGenValidSpecPerGenValid` | project | F7 Obligation | ~114 | The fact boundary, 8-way package pairing, instance discovery including `DerivingVia`, type-application matching, generated code, and annotations that survive serialisation |

`CommentBareTodo` is the module-level choice rather than a declaration rule
because comment attachment is the critical path, per comment-attachment.md.

`TestGenValidSpecPerGenValid` is deliberately the hardest thing in the whole
design. It is in the bootstrap because it is the only check that exercises the fact
boundary, and a fact boundary that is not exercised is a fact boundary that is
wrong.

**`HsGenValidInGenPackage` reporting zero on nix-ci needs saying plainly.**
nix-ci already satisfies the layout rules, so the package layer is genuinely quiet
there. A criterion of "reports 0" would be satisfied by a check that always returns
nothing, so the positive case comes from two other places instead: the per-rule
fixture requirement in modularity.md, which asserts every rule finds something in
its `bad.hs` and nothing in its `good.hs`, and the secondary run on sydtest, where
this check must report 7. Between them the check is pinned in both directions
without weakening the primary target.

This is worth internalising as a general point about the milestones: on a compliant
repository, a correct check is silent, so silence must never be the only evidence a
check works.

## Files

Following `~/src/template-cli` and `~/src/nix-ci` conventions exactly.

```
flake.nix                       inputs, overlay, packages, checks, devShell, lib
flake.lock
nix/overlay.nix                 hopinionPackages, hopinionRelease
nix/checks.nix                  the reusable check builders, consumed by other flakes
stack.yaml                      resolver lts-24.38, both packages
cabal.project
.hlint.yaml                     with the partial-function bans, since hs/hlint-bans-partial exists
weeder.toml                     empty, since hs/no-weeder-exceptions exists
.gitignore
.envrc
CLAUDE.md                       exists as a pointer; gains the real feedback loops once they run

hopinion/package.yaml
hopinion/hopinion.cabal         hpack-generated, checked in
hopinion/default.nix            cabal2nix-generated, checked in
hopinion/app/Main.hs            main = hopinion, nothing else
hopinion/src/Hopinion.hs                        the entry point, wires OptParse to Run
hopinion/src/Hopinion/OptParse.hs               opt-env-conf settings for every command
hopinion/src/Hopinion/Project.hs                discovery, Cabal-syntax, package pairing
hopinion/src/Hopinion/Parse.hs                  extension resolution, ghc-lib-parser
hopinion/src/Hopinion/Facts.hs                  the types from data-model.md, with HasCodec
hopinion/src/Hopinion/Extract.hs                AST to ModuleFacts
hopinion/src/Hopinion/Comment.hs                blocking and attachment
hopinion/src/Hopinion/Annotation.hs             parse, match, unused, insert
hopinion/src/Hopinion/Rule.hs                   RuleId, Level, Class, Rule, ruleFor
hopinion/src/Hopinion/Index.hs                  PackageFacts to ProjectIndex
hopinion/src/Hopinion/Report.hs                 output contract, exit codes
hopinion/src/Hopinion/Run.hs                    the four commands over the above
hopinion/src/Hopinion/Check/Comment/BareTodo.hs
hopinion/src/Hopinion/Check/Package/GenValidInGenPackage.hs
hopinion/src/Hopinion/Check/Project/GenValidSpecPerGenValid.hs

hopinion-gen/package.yaml
hopinion-gen/hopinion-gen.cabal
hopinion-gen/default.nix
hopinion-gen/src/Hopinion/Facts/Gen.hs          GenValid instances for the fact types
hopinion-gen/test/Main.hs                       sydtest-discover
hopinion-gen/test/Hopinion/FactsSpec.hs         genValidSpec, jsonSpec, golden
hopinion-gen/test/Hopinion/CommentSpec.hs       the 20 attachment fixtures
hopinion-gen/test/Hopinion/AnnotationSpec.hs    matching, unused, annotate round trip
hopinion-gen/test/Hopinion/RuleSpec.hs          the generic per-rule fixture spec
hopinion-gen/test/Hopinion/SplitSpec.hs         split equals check
hopinion-gen/test/fixtures/attachment/*.hs
hopinion-gen/test/fixtures/comment~bare-todo/{good,bad}.hs
hopinion-gen/test/fixtures/hs~genvalid-in-gen-package/...
hopinion-gen/test/fixtures/test~genvalidspec-per-genvalid/...

scripts/corpus-run.sh           build, then run over nix-ci and sydtest, print per-rule counts
plan/                           planning material, deleted when this is done
plan/scripts/survey.sh          exists
plan/scripts/check-plan.sh      exists
```

Note that `scripts/corpus-run.sh` lives at the root rather than under `plan/`,
because it is a permanent feedback loop over the built tool, not a planning
artifact. `plan/` must stay independently deletable.

Fixture directories use `~` where the rule id has `/`, since a rule id contains a
path separator and the directory name must not.

## Nix

Dependencies come from the same non-flake inputs nix-ci uses, since hopinion needs
the same libraries: `opt-env-conf`, `autodocodec`, `validity`, `sydtest`,
`safe-coloured-text`. Plus `pre-commit-hooks` and `weeder-nix`.

`ghc-lib-parser` and `Cabal-syntax` come from the resolver. `ghc-lib-parser` is a
large build and is the one dependency worth checking on day one, since a version
mismatch against `lts-24.38` would be discovered at the worst possible time.

The novel part is `nix/checks.nix`, which must be consumable by *another* flake so
that nix-ci can call it. That shape is what makes the integration additive:

```nix
# nix/checks.nix
{ pkgs, hopinion }:
let
  inherit (pkgs) lib runCommand;

  # Every directory holding a .cabal file. Eval-time, no import-from-derivation.
  discoverPackages = src:
    let entries = builtins.readDir src;
        isPkg = name: entries.${name} == "directory"
          && builtins.any (lib.hasSuffix ".cabal")
               (builtins.attrNames (builtins.readDir (src + "/${name}")));
    in lib.filter isPkg (builtins.attrNames entries);

  factsFor = src: name: runCommand "${name}-hopinion-facts" { } ''
    ${hopinion}/bin/hopinion package ${src}/${name} --facts-out $out
  '';

  packageCheck = src: name: runCommand "${name}-hopinion" { } ''
    ${hopinion}/bin/hopinion package ${src}/${name} --facts-out /dev/null
    touch $out
  '';
in
{
  # checksFor { src = ./.; inherit (pkgs) haskellPackages; } is the call.
  checksFor = { src, haskellPackages, packages ? discoverPackages src }:
    let facts = map (factsFor src) packages;
    in lib.listToAttrs (map (n: lib.nameValuePair "hopinion-${n}" (packageCheck src n)) packages)
    // {
      hopinion-project = runCommand "hopinion-project" { } ''
        ${hopinion}/bin/hopinion project \
          ${lib.concatMapStringsSep " " (f: "--facts ${f}") facts} \
          --expect-packages ${lib.concatStringsSep "," packages}
        touch $out
      '';
    };
}
```

Two properties this must have, both from levels.md. The project derivation takes
fact outputs and never source, so its input set stays small. And
`--expect-packages` is passed explicitly, so a missing fact file is a loud failure
rather than a silently smaller check.

On nix-ci this produces 23 package derivations plus one project derivation, which
is also the first real measurement of whether per-package granularity was the right
call. Time the cold and warm runs and record them in corpus.md, since levels.md
committed to per-package on an argument about derivation overhead that nobody has
measured yet.

hopinion's own `flake.nix` then exports both the tool and the builders:

```nix
packages.${system}.default = pkgs.hopinionRelease;
lib.${system} = import ./nix/checks.nix {
  inherit pkgs;
  hopinion = self.packages.${system}.default;
};
checks.${system} = {
  release = self.packages.${system}.default;
  shell = self.devShells.${system}.default;
  weeder-check = pkgs.weeder-nix.makeWeederCheck { ... };
  plan = pkgs.runCommand "check-plan" { } "${./plan/scripts/check-plan.sh} && touch $out";
  pre-commit = pre-commit-hooks.lib.${system}.run {
    src = ./.;
    hooks = { hlint.enable = true; hpack.enable = true; ormolu.enable = true;
              nixpkgs-fmt.enable = true; nixpkgs-fmt.excludes = [ ".*/default.nix" ];
              cabal2nix.enable = true; };
  };
} // self.lib.${system}.checksFor {                # hopinion on itself
  src = ./.;
  inherit (pkgs) haskellPackages;
};
```

`check-plan.sh` becoming a flake check is worth doing now: the plan already has a
feedback loop, and this puts it in the same command as everything else.

## Haskell, and how small each piece is

Rough sizes, to make the shape concrete and to catch it early if something is
ballooning.

| Module | Lines | Notes |
|---|---|---|
| `Facts` | 250 | Mostly types and `HasCodec`. The biggest module, and correctly so |
| `Extract` | 200 | AST to facts. Grows with every new fact, never with a new rule |
| `Comment` | 150 | Blocking and the eight attachment cases. The critical path |
| `Parse` | 80 | Extension resolution is most of it |
| `Project` | 100 | `Cabal-syntax`, package roles, pairing |
| `Annotation` | 120 | Parse, match, unused, insertion point |
| `Rule` | 60 | Three ids in the bootstrap, plus `ruleFor` |
| `Index` | 60 | Folds `PackageFacts` into tables |
| `Report` | 80 | Output contract and exit codes |
| `Run` | 100 | Four commands |
| `OptParse` | 100 | `opt-env-conf` |
| `Check/Comment/BareTodo` | **10** | |
| `Check/Package/GenValidInGenPackage` | **15** | |
| `Check/Project/GenValidSpecPerGenValid` | **30** | The obligation table plus matching |

About 1,300 lines of infrastructure carrying 55 lines of rules. That ratio is the
requirement from modularity.md made visible: infrastructure is 96% of the
bootstrap and will be a shrinking fraction of every commit after it.

Two things must not be cut even though they look like they could be.

**Abstentions**, because `CheckResult` carrying them is what makes the Template
Haskell blind spot honest, and on this target that path fires for **100 modules**,
so it is load-bearing from the first run rather than theoretical.

**Amended by the bootstrap: abstentions were cut, and `CheckResult` carries
findings alone.** The blind spot they were honest about is the one `.hie` files
closed, so what was load-bearing was the blind spot, not the way of admitting to
it. What remains of the requirement is that a module nothing could read must not
be mistaken for a module with nothing wrong in it, and that is now the artifact
coverage requirement plus the unread count, not a per-rule verdict. A rule says
there is something to fix or there is not.

**`ParseOutcome` in the facts**, because the project layer must treat an unparsed
module as an error, and that is not expressible if extraction throws the failure
away.

## Integrating with nix-ci

Additive, on a branch, and reviewable as a diff of about fifteen lines:

```nix
# ~/src/nix-ci/flake.nix
inputs.hopinion.url = "path:/home/syd/src/hopinion";   # git+ssh later
...
checks.${system} = { ... }
  // hopinion.lib.${system}.checksFor { src = ./.; inherit (pkgs) haskellPackages; };
```

The package set is passed as well as the sources, and that is what makes the
difference between a check that abstained for 114 modules and one that answers.
It also means the check waits for a build of every package under it, with test
code compiled, and holds that build to covering every module read.

Then, in order:

1. `nix flake check` in nix-ci. Expect it to fail with roughly 150 findings. That
   failure is the deliverable.

   Expect the first failures to be about coverage rather than about code: a
   package whose modules the build did not account for fails the project phase by
   name. That is the requirement working, and each one is either a builder bug or
   a repository that cannot be covered as it stands.
2. Audit a **sample of 30**, drawn across all three checks, not the first 30. Every
   one is either genuine, or it is a hopinion bug. Record the false positive rate
   per check in corpus.md, since that is what decides shipping class.
3. Check what was not read. Every module the compiler answered for is a module
   the obligation check could decide about; the rest are counted and named. If
   nothing is unread and nothing was compiled, the artifacts are not arriving and
   the numbers are lies.
4. `hopinion annotate` on a **clean branch of nix-ci**. Confirm the diff contains
   only comment insertions, at roughly 150 sites.
5. `nix flake check` again. Green.
6. `hopinion annotate` again. No diff.
7. Repeat 1 and 2 on sydtest as the secondary target, expecting 3 and 7 and a small
   obligation number.

Step 3 is the one most likely to be skipped and least safe to skip. A module that
was silently never read looks exactly like a module with nothing wrong in it.

Step 4's guardrail matters: `annotate` mutates a private working repository that is
not this one. Clean branch, diff reviewed, nothing committed on its behalf.

## Done criteria

The bootstrap is finished when all of these pass:

1. `nix flake check` in `~/src/hopinion` is green, including `weeder-check`,
   `pre-commit`, `plan`, and hopinion on itself.
2. `stack test hopinion --pedantic` green, with the five property tests live: fact
   codec round trip, attachment ormolu-invariance, attachment totality over all
   1030 corpus modules, `annotate` fixed point, and split-equals-`check`.

   Four of the five. The `annotate` fixed point went with `annotate`; what
   stands in its place is that a suppression written at every finding makes the
   tree clean, and that the form the report offers is one the parser accepts.

3. Every rule has a `good.hs` finding nothing and a `bad.hs` finding something, via
   the generic per-rule spec. This is what pins `HsGenValidInGenPackage`, whose
   primary-target count is zero.
4. `scripts/corpus-run.sh` prints per-rule findings, **what it could not read**
   and the adoption debt, for both repos, and every number is either explained in
   corpus.md or has become a hopinion bug.
5. `CommentBareTodo` reports **33** on nix-ci and **3** on sydtest, matching the
   survey. These are the numbers the survey measured with high confidence, so
   disagreement means the parser or the attachment is wrong.
6. `HsGenValidInGenPackage` reports **0** on nix-ci and **7** on sydtest.
7. `TestGenValidSpecPerGenValid` reports a number near 114 on nix-ci, with the
   gap against the survey's estimate explained and a sampled false positive rate
   recorded. The clause about roughly 100 abstained modules is void: with the
   artifacts in, every one of them is answered instead.
8. `nix flake check` in a branch of `~/src/nix-ci` is green after
   `hopinion annotate`, and the annotate diff touches only comments.

   **Done, on `hopinion-bootstrap` in `~/src/nix-ci9`**, with two riders. The
   annotate diff is comments only and the 155 suppressions it wrote all still
   answer for a finding. The riders are that the flake passes the package set as
   well as the sources, and that getting there meant repairing three benchmark
   components that had rotted while nothing compiled them: `doBenchmark` is off
   by default, so hopinion asking for artifacts is what compiled them for the
   first time in a long time. Six defects, none of them hopinion's, all of them
   real.

   **The debt is being paid down rather than carried.** 122 of the 155 were
   `TestGenValidSpecPerGenValid`, and every one of them is now a written
   `genValidSpec` instead of a suppression: 12 in nix-ci-common-gen, 3 in
   nix-ci-cache-gen, 17 in nix-ci-leader-gen, 33 in nix-ci-leader-api-gen and 55
   in nix-ci-leader-data-gen, which is every persisted entity. The remaining 31
   are all `CommentBareTodo`, and they stay suppressed because the work each one
   names is not done. Rewriting a TODO into prose is not doing it, and a run that
   did so was reverted for exactly that reason.

Criteria 5 and 6 are the sharp ones. Criterion 7 is deliberately a range, because
the survey's number is an approximation and replacing it with a real one is part of
the job.

## Build order

Each step ends with something that compiles and runs, so the loop is never longer
than an hour.

1. Skeleton: flake, two packages, `hopinion --version`. `nix flake check` green
   with no checks of substance. Proves the Nix and hpack and cabal2nix loop.
2. `Project`: `hopinion project --list-packages` on nix-ci prints 23 packages and 8
   pairs. Proves discovery before any parsing exists.
3. `Parse`: `hopinion module <file> --dump-comments`. Run it over all 789 nix-ci
   modules and then all 1030 across both repos, asserting nothing fails to parse.
   This is where a `ghc-lib-parser` extension-resolution bug surfaces, and it
   surfaces cheaply.
4. `Comment` plus the 20 attachment fixtures. No rules yet.
5. `Rule`, `Report`, and `CommentBareTodo`. First real finding, first `--explain`.
   Check it against 33 immediately.
6. `Annotation`, then `annotate`. Fixed point on a nix-ci branch.
7. `Facts` codecs and the `package` command writing facts. Round trip tests.
8. `HsGenValidInGenPackage`. Package layer done, pinned by fixtures and by
   sydtest.
9. `Index`, the `project` command, and `TestGenValidSpecPerGenValid`. Fact
   boundary done, split equivalence test live, TH abstention observable.
10. `nix/checks.nix` and the nix-ci integration. Time the cold and warm runs.

Step 3 is the one to do early even though it feels like plumbing. Parsing 789 real
modules with correct extension sets is the highest-risk unknown in the whole
bootstrap, and it is answerable in an afternoon. nix-ci uses 37 distinct extensions
across 1,933 pragma lines, so this is not a formality.

## Immediate follow-ons

Not in the bootstrap, but next, and in this order:

1. **The `RuleId` codegen.** Once a `Rule` value's shape is known, generate the
   enum and metadata for all 125 rules from rule-triage.md, check the result in,
   and add a pre-commit hook asserting it is in sync. This fits the existing hpack
   and cabal2nix idiom exactly, and it is what makes rule-triage.md load-bearing
   rather than decorative.
2. **The nine unsurveyable rules**, measured now that a parser exists. corpus.md
   says this may reorder M5.
3. **M1 guards**, which are cheap once the spine exists and which nix-ci will
   exercise properly: `ProseNoEmdash` alone has 206 findings there.

## Risks specific to the bootstrap

**`ghc-lib-parser` against `lts-24.38`.** Version availability and build time.
Check on day one, before writing anything else, because it is the only risk that
could change the substrate decision.

**Extension resolution.** Getting `default-extensions` plus in-file pragmas wrong
means parse failures on real code, and hlint's handling is the reference to copy.
Step 3 exists to find this early.

**The obligation check is a third of the bootstrap's difficulty** concentrated in
one of its three checks: five instance forms, the `DerivingVia` enclosing-type
trap, type-application head matching, 8-way package pairing, and TH abstention.
That is the right trade, since the alternative is discovering the fact boundary is
wrong after twenty rules are built on it.

**nix-ci has 13 packages with no gen package.** Open decision 10 in README.md, and
the bootstrap cannot avoid it: the obligation check will meet those packages on its
first run. obligations.md argues for reporting the missing container once per
package instead of once per instance, and the bootstrap is where that gets
implemented rather than debated.

**`annotate` on a private working repository.** Clean branch, reviewed diff, and it
is about 150 insertions rather than a handful, so review it as a real change.
