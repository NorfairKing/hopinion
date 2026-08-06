# hopinion

Static analysis that mechanically enforces the code review standards from the
home-manager rule files.

**Status: design only. No code exists yet.** Everything here is documents, a corpus
survey, and two shell scripts. Do not assume a build, a package, or a flake.

## Where to start

Read README.md for the map, then `plan/bootstrap.md`, which is the concrete first
milestone: all the infrastructure, three checks, wired into nix-ci.

Everything under `plan/` is planning material, meant to be deleted once what it
describes exists. Only README.md and this file are expected to outlive it.

Do not start by adding rules. The risk in this project is concentrated in the spine
(comment attachment, annotation matching, the fact boundary), and bootstrap.md is
ordered so the spine is proven before rule volume arrives.

## Feedback loops

Only these two exist today:

1. `./plan/scripts/check-plan.sh` asserts the design documents stay consistent with each
   other and with the committed corpus data. Run it after editing any document. It
   catches rule renames that break cross-references, counts that drift from their
   tables, family assignments that go stale, and two prose rules.
2. `./plan/scripts/survey.sh > plan/corpus/survey.tsv` re-measures the corpus. Re-run when the
   standards change or when either example repo moves substantially.

These arrive with the bootstrap, in this order:

3. `stack build hopinion --pedantic`
4. `stack test hopinion --pedantic`
5. `nix flake check`
6. `scripts/corpus-run.sh`, which runs the built tool over nix-ci and sydtest and
   prints findings and abstentions per rule.

Loop 6 is the one that distinguishes this project. A rule is not done when it
compiles, it is done when its finding count on the corpus is understood. Write
`corpus-run.sh` first inside the bootstrap, because every later milestone's
completion criterion cites it.

## Layout

| Path | What |
|---|---|
| README.md | The map, the requirements, the open decisions. Survives |
| CLAUDE.md | This file. Survives |
| plan/bootstrap.md | The concrete first milestone. Start here after README |
| plan/plan.md | Milestones M0 to M7 |
| plan/rule-triage.md | All 125 rules and how each can be enforced. The spec |
| plan/corpus.md | What the standards cost, measured |
| plan/modularity.md | Rule families, and the per-rule budget |
| plan/architecture.md, plan/levels.md, plan/data-model.md | The design |
| plan/annotations.md, plan/comment-attachment.md, plan/obligations.md | The three hard parts |
| plan/corpus/survey.tsv | Committed survey output, read by check-plan.sh |
| plan/scripts/ | The two working scripts |

Code, when it exists, goes in `hopinion/` and `hopinion-gen/` at the root, with
`scripts/corpus-run.sh` alongside them. Nothing outside `plan/` should ever
reference something inside it.

## The standards themselves are not in this repo

They live in the home-manager store and reach a session through the global
CLAUDE.md. Documents here reference them by filename (`comments.md`,
`haskell-style.md`, `testing.md` and so on), and `check-plan.sh` knows those
references are expected not to resolve locally.

Whether they should move into this repo is open decision 1 in README.md, and it is
bootstrap work if the answer is yes, because `ruleGuide` and the golden test against
the guides both depend on it.

## Decisions that are settled, and easy to undo by accident

Each of these was argued for somewhere and reversing one silently would break
something non-local:

- **Every rule is on by default.** No config switches, no path exclusions, no
  report-only mode. The only escape is an `[ok:<rule-id>] <reason>` annotation at
  the finding, and an unused annotation is an error. See annotations.md.
- **`RuleId` is a closed enum and the registry is an exhaustive `LambdaCase`**, not
  a `Map`. This keeps `ruleLevel` total, which is what makes per-level annotation
  judging sound across the Nix split. See modularity.md and levels.md.
- **Facts cross a process boundary**, so absent or version-mismatched input is a
  hard error, never an empty set. A missing fact file otherwise reads as a satisfied
  obligation. See levels.md.
- **Abstention is a first-class output.** When a check cannot tell, it says so and
  produces no finding. Template Haskell hides instances in 100 nix-ci modules, and a
  silently absent abstention looks exactly like compliance.
- **`fix` is opt-in and never runs in CI**, and applies only to comment reflow.
  Declaration reordering stays manual because it fights `git blame`.
- **Per-package Nix derivations, not per-module.** Derivation overhead exceeds the
  cost of parsing one module. Unmeasured, and the bootstrap measures it.

## Things not to do

- Do not hand-write the 125-rule `RuleId` enum. It is generated from
  rule-triage.md, and the codegen is the first follow-on after the bootstrap,
  once a `Rule` value's shape is known.
- Do not run `hopinion annotate` on a dirty tree, and never on nix-ci's main
  branch. It rewrites source files in a private working repository.
- Do not add a rule without a corpus number. The number decides its shipping class.
- Do not weaken `check-plan.sh` to make it pass. It has been negative-tested and it
  catches real drift.

## Blocking open decisions

Full list in README.md. These three block or reshape work rather than merely being
unresolved:

1. Do the guide files move into this repo? Bootstrap work either way.
2. Is `hs/no-semigroup-on-text` an aspiration or a refactoring project? 1,481
   violations in the corpus.
3. What does a law test look like in this stack? No law-test combinator is called
   anywhere in 1030 modules, so `hs/instances-law-abiding` has no target and cannot
   ship.
