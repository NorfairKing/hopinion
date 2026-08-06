# hopinion

Static analysis that mechanically enforces the code review standards in the
home-manager rule files.

Nothing is implemented yet. This is the design and the plan, plus a corpus survey
that grounds both in measurements from two real repositories.

Working name, so every package name, module prefix and flake output in the plan
says `hopinion` and would need a rename together if that changes.

**Everything under `plan/` is planning material and is meant to be deleted once
the thing it describes exists.** Only this file and CLAUDE.md are expected to
outlive it, and cleanup is `rm -r plan/` plus trimming the two tables below, since
those pointers are the only things outside `plan/` that reach into it. No code or
tooling outside `plan/` may depend on it.

| Document | Contents |
|---|---|
| plan/bootstrap.md | **Start here.** The concrete M0: every piece of infra, three checks, wired into nix-ci |
| plan/plan.md | Milestones M0 to M7, each with a completion criterion |
| plan/rule-triage.md | All 125 rules, bucketed by how they can be enforced. The spec |
| plan/corpus.md | What the standards actually cost, measured on sydtest and nix-ci |
| plan/modularity.md | How adding a rule stays tiny. Every rule assigned to a family |
| plan/annotations.md | `[ok:...]` suppression annotations, and what they replace |
| plan/architecture.md | Substrate choice, the pipeline, rule identity, output contract |
| plan/levels.md | Module, package and project levels, and how Nix caches them |
| plan/data-model.md | The types. Everything else is a function between them |
| plan/comment-attachment.md | The critical path. What a comment is about |
| plan/obligations.md | The engine that finds missing code rather than bad code |

Documents inside `plan/` reference each other by bare filename.

| Script | Purpose |
|---|---|
| `plan/scripts/survey.sh` | Re-measure the corpus. Writes `plan/corpus/survey.tsv` |
| `plan/scripts/check-plan.sh` | Assert these documents stay consistent with each other |

`plan/scripts/check-plan.sh` is the feedback loop for the plan itself. It catches rule
renames that break cross-references, counts that drift from their tables, family
assignments that go stale, and the two prose rules the standards impose on
themselves. It passes as of this writing.

## Requirements

As given, in order:

1. Enforce the code review standards automatically, so review attention goes to
   what a checker cannot see.
2. **Every rule is on by default.** No per-project rule selection, no path
   exclusions, no report-only mode.
3. **The only escape is an annotation** at the site of the finding, a comment with
   a marker, and it must say why.
4. **The tool is project-wide**, because cross-module information is needed. A GHC
   plugin alone cannot do it.
5. **Split by level** so Nix caches per package and re-runs only what changed.
6. **Hyper-modular.** Adding a rule must be really easy, and per-rule code tiny
   against the whole. Budget and family assignment in modularity.md: 63 of 80
   rules cost 12 lines or fewer, and test code per rule is zero.

## Why a new tool

The four existing tools own four territories, and almost none of the standards
live in them. hlint owns expression-level rewrites, weeder owns dead code and
unused instances, GHC warnings own partiality and exhaustiveness, ormolu owns
whitespace. What is left over, and unowned:

1. Comments as analysable artifacts. hlint essentially ignores them, and 23 rules
   are comment rules.
2. Declaration order and adjacency.
3. Cross-artifact obligations, which find missing code rather than bad code.
4. Repo and package layout.
5. Type-aware idioms hlint structurally cannot reach, such as `<>` at `Text`.

This is not a case for more hlint configuration. hlint's rule language is
expression rewrites, so it cannot express declaration order, comment attachment, a
cross-file obligation, or "this class has one instance", and it has no plugin API.

Measured against the triage: 14 of 125 rules are enforced today, 80 are
enforceable, so the tool takes the enforced share from 11% to 75%.

## Self-hosting

The guide files are the spec, so keep them wired to the implementation rather than
merely aligned with it:

- Every rule has a stable id, and `RuleId` is a closed enum, so registry
  completeness is a compile-time property through an exhaustive `LambdaCase`.
- Every check module cites its rule id and owns its own metadata. Connect the rule
  text and its check with a `[check:tag]` / `[check:ref]` pair so changing either
  surfaces the other in review.
- The rule inventory is golden-tested against the guide files, so a rule cannot be
  added to the standards without the tool noticing it is unimplemented, ratcheted,
  or explicitly human-only.
- The tool's documentation of what it checks is generated from the registry.

hopinion is also its own first subject: a Haskell project under these standards,
running against itself in CI.

## Loose design notes

**Refactor-safety has a metamorphic formulation.** `comment/dangling-name` can be
defined operationally: apply a mechanical refactor, and ask whether any comment now
names something absent. Same predicate as the static check, and the better way to
test it, since it generates cases from real refactors instead of hand-written
fixtures.

**Fix mode is opt-in and never runs in CI**, with one exception the corpus forced.
Reordering declarations stays manual because it fights `git blame`. But comment
reflow is mechanical and safe, and it accounts for 2,302 of about 6,300 corpus
findings, so `hopinion fix` repairs comment formatting rather than making anyone
annotate a third of the debt. Prose rewriting stays out of it.

## Open decisions

Yours to make, since they turn on preference or on things outside the repo:

1. **Do the guide files move into this repo**, with home-manager reading them from
   here? This is what makes the self-hosting property real rather than
   aspirational, and it is M0 work because `ruleGuide` and the golden test against
   the guides both depend on it.
2. **Is `hs/no-semigroup-on-text` an aspiration or a refactoring project?** The
   corpus has **1,481 violations**, every sampled one genuine. Nothing in the tool
   depends on the answer, since `--annotate` handles either, but discovering this
   during adoption would be worse than deciding it now.
3. **What does a law test look like in this stack?** `eqSpec`, `ordSpec`,
   `semigroupSpec`, `monoidSpec`, `validitySpec`: each called **zero** times across
   1030 modules, against 16 `Semigroup`/`Monoid` and 106 `Validity` instances. So
   `hs/instances-law-abiding` has no target and cannot ship until the combinator is
   chosen. Blocked, not merely unimplemented.
4. **Does the comment tier belong here or in marginalia**, which already parses
   comments in every repo? My reading is here, for fidelity and for mode.
5. **Can a rule opt out of being suppressible at all?** `[ok:prose/no-emdash]` is
   more absurd than fixing the character, and at 275 findings this is concrete
   rather than theoretical.
6. **There is no secret scanner anywhere in the documented toolchain**, though the
   standards require one.

Mine to settle by trying things out, recorded so they are not forgotten:

7. Does hlint already cover the function-equation and multi-equation forms of the
   LambdaCase rule? If so, `hs/lambda-case` moves to bucket A.
8. Hand-audited false positive rates for the M4 comment rules, which decide their
   shipping class. The plan gates M4 on this.
9. The volume of the nine rules no regular expression could survey. First job after
   a parser exists.
10. What obligation means for a package with no gen package. 42 of 52 packages have
    none, so the naive answer produces hundreds of findings. obligations.md argues
    for reporting the missing container once instead.
11. Whether `PersistField`'s 53 instances have a roundtrip spec under a name the
    survey missed, or are genuinely untested.
12. Discover packages by walking for `.cabal` files or by reading `stack.yaml`.
13. Should the tool refuse to run when one module fails to parse, since an
    incomplete index weakens the project rules silently?
14. Per-package check derivations failing individually, versus one aggregate.
15. Whether `hopinion check` shares the split path's code, and how to keep the
    equivalence property from being trivially true.
16. Whether a suppression reason should be rejected for being too thin.
17. Whether a file-scope annotation must sit at the top of its file.
18. Whether the `module` command's context is a file or flags.

## Known limitation

The engine cannot see instances that Template Haskell generates, and the corpus
uses it: 9 persistent quasiquote blocks, 159 splices, **113 of 1030 modules
affected**. Obligations abstain for those modules and say so, rather than
concluding the instance set is empty. See obligations.md.
