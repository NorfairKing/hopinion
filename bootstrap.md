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
- The types tier and `.hie` files.
- `fix`. `annotate` is in, because adoption depends on it and it exercises spans.
- Per-package Nix derivations for the *example* repo's many packages. The builders
  are written to be general, and the bootstrap exercises them on a few packages.

## The example repo: sydtest

Of the two corpora, sydtest is the right first target:

| | sydtest | nix-ci |
|---|---|---|
| Modules | 241 | 789 |
| Package pairs | 2 | 8 |
| Obligation gaps | 1 and 1 | ~115 and ~179 |
| Findings from the three bootstrap checks | ~11 | hundreds |

Two reasons beyond size. It is nearly compliant on obligations, so the project-level
check produces a number a person can read and hand-audit in an afternoon rather
than a wall of output. And a first integration that finds eleven real things is far
more convincing than one that finds nine hundred.

nix-ci becomes the second target once the numbers on sydtest are understood. Both
stay in the corpus survey either way.

hopinion also runs on itself from the first commit, which costs nothing extra since
the flake already has the builders.

## The three checks: one per level, one per family shape

Chosen so that each of the three Nix layers and three of the eleven combinator
families are exercised, and nothing is exercised twice.

| Rule | Level | Family | sydtest findings | What it proves |
|---|---|---|---|---|
| `comment/bare-todo` | module | F2 CommentShape | 3 | Parse, comment blocking, attachment, annotation matching at declaration and statement scope |
| `hs/genvalid-in-gen-package` | package | F8 Layout | 7 files | Cabal reading, package role, module facts aggregated within a package |
| `test/genvalidspec-per-genvalid` | project | F7 Obligation | small, single digit | The fact boundary, package pairing, instance discovery including `DerivingVia`, type-application matching, and annotations that survive serialisation |

The third is deliberately the hardest thing in the whole design. It is in the
bootstrap because it is the only check that exercises the fact boundary, and a fact
boundary that is not exercised is a fact boundary that is wrong.

`comment/bare-todo` is the module-level choice rather than a declaration rule
because comment attachment is the critical path, per comment-attachment.md.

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

scripts/corpus-run.sh           build, then run over sydtest and nix-ci, print per-rule counts
scripts/survey.sh               exists
scripts/check-plan.sh           exists
```

Fixture directories use `~` where the rule id has `/`, since a rule id contains a
path separator and the directory name must not.

## Nix

Dependencies come from the same non-flake inputs nix-ci uses, since hopinion needs
the same libraries: `opt-env-conf`, `autodocodec`, `validity`, `sydtest`,
`safe-coloured-text`. Plus `pre-commit-hooks` and `weeder-nix`.

`ghc-lib-parser` and `Cabal-syntax` come from the resolver. `ghc-lib-parser` is a
large build and is the one dependency worth checking early, since a version
mismatch against `lts-24.38` would be discovered at the worst possible time.

The novel part is `nix/checks.nix`, which must be consumable by *another* flake so
that sydtest can call it. That shape is what makes the integration additive:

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
  # checksFor { src = ./.; } is what a consuming flake calls.
  checksFor = { src, packages ? discoverPackages src }:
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

Two properties this must have, both from levels.md:

The project derivation takes fact outputs and never source, so its input set stays
small. And `--expect-packages` is passed explicitly, so a missing fact file is a
loud failure rather than a silently smaller check.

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
  plan = pkgs.runCommand "check-plan" { } "${./scripts/check-plan.sh} && touch $out";
  pre-commit = pre-commit-hooks.lib.${system}.run {
    src = ./.;
    hooks = { hlint.enable = true; hpack.enable = true; ormolu.enable = true;
              nixpkgs-fmt.enable = true; nixpkgs-fmt.excludes = [ ".*/default.nix" ];
              cabal2nix.enable = true; };
  };
} // self.lib.${system}.checksFor { src = ./.; };   # hopinion on itself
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

Two things must not be cut even though they look like they could be:

**Abstentions**, because `CheckResult` carrying them is what makes the Template
Haskell blind spot honest, and retrofitting an output channel is worse than having
it from the start.

**`ParseOutcome` in the facts**, because the project layer must treat an unparsed
module as an error, and that is not expressible if extraction throws the failure
away.

## Integrating with sydtest

Additive, on a branch, and reviewable as a diff of about fifteen lines:

```nix
# ~/src/sydtest/flake.nix
inputs.hopinion.url = "path:/home/syd/src/hopinion";   # git+ssh later
...
checks.${system} = { ... } // hopinion.lib.${system}.checksFor { src = ./.; };
```

Then, in order:

1. `nix flake check` in sydtest. Expect it to fail on the three checks' findings.
   That failure is the deliverable.
2. Hand-audit every finding. There should be about eleven. Every one is either
   genuine, which means fixing it or annotating it, or a false positive, which
   means fixing hopinion.
3. `hopinion annotate` on a **branch of sydtest**, never on a dirty tree, since it
   rewrites source files. Confirm the diff contains only comment insertions.
4. `nix flake check` again. Green.
5. `hopinion annotate` again. No diff.

Step 3's guardrail matters: `annotate` mutates a repository that is not this one.
It runs on a clean branch, and the diff is reviewed before anything is committed.

## Done criteria

The bootstrap is finished when all of these pass:

1. `nix flake check` in `~/src/hopinion` is green, including `weeder-check`,
   `pre-commit`, and hopinion on itself.
2. `stack test hopinion --pedantic` green, with the five property tests live:
   fact codec round trip, attachment ormolu-invariance, attachment totality over
   all 1030 corpus modules, `annotate` fixed point, and split-equals-`check`.
3. `scripts/corpus-run.sh` prints per-rule findings and abstentions for both
   repos, and every number is either explained in corpus.md or has become a
   hopinion bug.
4. `comment/bare-todo` reports **3** findings on sydtest, matching the survey.
   This is the one number the survey measured with high confidence, so a
   disagreement here means the parser or the attachment is wrong.
5. The other two checks report a non-zero number, every finding hand-audited as
   genuine, and the real counts recorded in corpus.md replacing the survey's
   approximations.
6. `nix flake check` in a branch of `~/src/sydtest` is green after
   `hopinion annotate`, and the annotate diff touches only comments.

Criterion 4 is the sharp one. Criterion 5 is deliberately not a number, because
the survey's numbers for those two are approximations and replacing them with real
ones is part of the job.

## Build order

Each step ends with something that compiles and runs, so the loop is never longer
than an hour.

1. Skeleton: flake, two packages, `hopinion --version`. `nix flake check` green
   with no checks of substance. Proves the Nix and hpack and cabal2nix loop.
2. `Project`: `hopinion project --list-packages` on sydtest prints 29 packages and
   2 pairs. Proves discovery before any parsing exists.
3. `Parse`: `hopinion module <file> --dump-comments`. Run it over all 1030 corpus
   modules and assert nothing fails to parse. This is where a `ghc-lib-parser`
   extension-resolution bug surfaces, and it surfaces cheaply.
4. `Comment` plus the 20 attachment fixtures. No rules yet.
5. `Rule`, `Report`, and `comment/bare-todo`. First real finding. First
   `--explain`.
6. `Annotation`, then `annotate`. Fixed point on sydtest.
7. `Facts` codecs and the `package` command writing facts. Round trip tests.
8. `hs/genvalid-in-gen-package`. Package layer done.
9. `Index`, the `project` command, and `test/genvalidspec-per-genvalid`. Fact
   boundary done, split equivalence test live.
10. `nix/checks.nix` and the sydtest integration.

Step 3 is the one to do early even though it feels like plumbing. Parsing 1030
real modules with correct extension sets is the highest-risk unknown in the whole
bootstrap, and it is answerable in an afternoon.

## Immediate follow-ons

Not in the bootstrap, but next, and in this order:

1. **The `RuleId` codegen.** Once a `Rule` value's shape is known, generate the
   enum and metadata for all 125 rules from rule-triage.md, check the result in,
   and add a pre-commit hook asserting it is in sync. This fits the existing hpack
   and cabal2nix idiom exactly, and it is what makes rule-triage.md load-bearing
   rather than decorative.
2. **The nine unsurveyable rules**, measured now that a parser exists. corpus.md
   says this may reorder M5.
3. **nix-ci as the second integration**, where the numbers are hundreds and
   `annotate` earns its place.

## Risks specific to the bootstrap

**`ghc-lib-parser` against `lts-24.38`.** Version availability and build time.
Check this on day one, before writing anything else, because it is the only risk
that could change the substrate decision.

**Extension resolution.** Getting `default-extensions` plus in-file pragmas wrong
means parse failures on real code, and hlint's handling is the reference to copy.
Step 3 exists to find this early.

**`opt-env-conf` for six commands with different arguments.** Fine, but it is more
argument-parsing surface than a normal tool has, and worth keeping in one module.

**The obligation check in the bootstrap is a real project.** Instance discovery
across five forms, `DerivingVia` with the enclosing-type trap, type-application
head matching, and package pairing. It is a third of the bootstrap's difficulty in
one of its three checks. That is the right trade, since the alternative is
discovering the fact boundary is wrong after twenty rules are built on it.
