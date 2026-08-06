# Rule triage

Every rule in the standards, sorted by how it can be enforced.

This table is the spec for the static analysis tool. It is also the audit trail
in the other direction: a rule that exists in the guides and not in this table
is a gap, and a check in the tool without a rule id here is a check nobody asked
for.

## How to read this

**Bucket**, what kind of enforcement the rule admits:

| | |
|---|---|
| `A` | Already enforced by an existing tool. Do not reimplement. |
| `B` | Mechanizable as a direct check. |
| `C` | Not decidable as stated, but enforceable as an obligation: required code must exist, or the site that creates the requirement carries an annotation saying why not. |
| `D` | Irreducibly human judgement. Candidate for a marginalia `[check]` annotation instead. |
| `X` | Not a code rule (agent behaviour, process, deployment facts). Out of scope. |

**Tier**, how much information the check needs, in increasing order of cost:

| | |
|---|---|
| `layout` | File tree, cabal / package.yaml, config files. No Haskell parsing. |
| `config` | Contents of `.hlint.yaml`, `weeder.toml`, `.pre-commit-config.yaml`. |
| `syntax` | `ghc-lib-parser` AST, one module at a time. |
| `comment` | AST plus attached comments. |
| `project` | Union of per-module facts across the repo. |
| `types` | Needs `.hie` type information. |
| `nix` | Nix files. Deliberately out of v1. |

**Class**, the confidence gate a check must clear before it ships. Every rule is
on by default and every finding fails, so this is not a runtime setting. It says
how much annotation traffic the check is expected to generate, which determines
whether it is ready to ship and in what order. See annotations.md.

| | |
|---|---|
| `error` | Expected to reach zero false positives on the existing repo corpus. Ship freely. |
| `warn` | Needs judgement, so expect a standing population of annotations. Ships only once the false positive rate makes annotating the residue honest. |
| `ratchet` | High finding volume at adoption. Ships with `--annotate` and the population counted down. |

Rule ids are stable. They are what a check module cites, what the completeness
meta-check enumerates, and what an `[ok:...]` annotation names.

## comments.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `comment/default-none` | Default to no comment | D | | | The framing for everything below, not itself a check |
| `comment/name-instead-of-comment` | Ask whether a better name or extraction removes the need | D | | | The judgement call a checker cannot make |
| `comment/truth` | Keep every comment true | D | | | Undecidable in general. Approached by `restated-literal` and `dangling-name` |
| `comment/refactor-safe` | A comment must survive rename, reorder, extract, inline, move | B | | | Parent rule. Implemented as the five subchecks below |
| `comment/length-proportional` | As long as its subject was hard to figure out | D | | | |
| `comment/why-not-what` | Record why, not what | D | | | Also stated in haskell-style.md |
| `comment/hazard` | Hazards not visible from the code in front of you | D | | | Prescribes a comment, cannot be checked |
| `comment/workaround-upstream-reason` | A workaround must carry the upstream reason | B | comment | warn | Comment matching workaround / hack / bug in must contain a URL or issue ref |
| `comment/correctness-argument` | Subtle races, orderings, timing windows earn a comment | D | | | |
| `comment/annotations-load-bearing` | `[check]`, `[check:tag]`, `[check:ref]`, tagref | A | | | marginalia and tagref own their own grammars |
| `comment/haddock-when-unclear` | Haddock when name and type do not carry the contract | D | | | Positive direction is not checkable |
| `comment/restates-code` | No restating the code | B | comment | warn | Word bag of the comment against split identifiers of the annotated decl |
| `comment/test-narration` | No obvious test narration (`-- Run the query`) | B | comment | warn | Phrase list plus do-statement position, scoped to `*Spec.hs`. Higher confidence than the general case |
| `comment/dangling-name` | No mentioning a variable or function name | B | comment | error | Comment names an identifier the annotated decl does not reference. Module-local: needs no name table, so open imports do not weaken it. See corpus.md |
| `comment/dangling-haddock-ref` | A Haddock `'name'` reference must resolve | B | project | error | Discovered by the corpus survey, not in the guides. 2 findings in 1030 modules, so a guard. Implements `comment/truth` |
| `comment/argument-position` | No mentioning an argument position | B | comment | error | Phrases like first argument, second arg, third parameter |
| `comment/restated-literal` | No restating a literal value | B | comment | error | Literal in the comment also appears in the annotated code |
| `comment/positional-reference` | No location references (`-- see the loop below`) | B | comment | error | below / above / following / preceding / line N |
| `comment/haddock-restates-constant` | Haddock states the policy, not the constant's value | B | comment | warn | `restated-literal` scoped to Haddock on a constant |
| `comment/haddock-lists-callers` | Haddock names callees, not callers or return shape | B | comment | warn | `dangling-name` scoped to Haddock. Module-local for the same reason |
| `comment/section-label-in-function` | No section labels inside a function | B | comment | warn | Comment at do-statement position. Suggest extraction |
| `comment/duplicates-signature` | No duplicating a type signature or a name | B | comment | warn | Comment word bag is a subset of the name and type words |
| `comment/copy-pasted-twin` | No comment block copy-pasted next to its twin | B | project | warn | Identical normalised comment blocks |
| `comment/changelog-narrative` | No changelog or narrative (`-- Previously we used X`) | B | comment | error | Phrase list |
| `comment/commented-out-code` | No commented-out code | B | comment | error | Comment body parses as a Haskell decl or expression. Escape hatch for a labelled inactive path |
| `comment/bare-todo` | No bare TODO | B | comment | error | TODO without an issue ref, URL, or concrete follow-up |
| `comment/unchecked-claim` | No reassuring-but-unchecked claims | B | comment | warn | Phrase list: this is safe, cannot fail, never happens, guaranteed |
| `comment/decorative-banner` | No decorative separators or banners | B | comment | error | |
| `comment/one-sentence-per-line` | One sentence per line | B | comment | error | Needs an abbreviation exclusion list |
| `comment/wrap-80` | Wrap at 80 columns where reasonable | B | comment | warn | Comments only. The rule already hedges |

## security.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `security/no-plaintext-secrets` | Never commit secrets in plaintext | A | | | Delegate to a secret scanner. See open question 4: no such hook appears in the documented toolchain |

## haskell-style.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `hs/no-partial-functions` | Avoid partial functions | A | | | hlint, plus GHC `-Wincomplete-patterns` |
| `hs/hlint-bans-partial` | Ban them by default, using hlint | B | config | error | Meta-check: the ban rules are actually present in `.hlint.yaml` |
| `hs/no-unused-instances` | Remove every instance you do not use | A | | | weeder |
| `hs/no-weeder-exceptions` | Avoid adding exceptions to `weeder.toml` | B | config | error | Every entry in `weeder.toml` must carry an adjacent annotation giving its reason |
| `hs/function-before-instance` | Before writing an instance, write a function | D | | | Operationalised by `hs/classes-only-for-polymorphism` |
| `hs/classes-only-for-polymorphism` | Only define type-classes for generic polymorphic code | B | project | warn | Class defined in the project with a single instance and no constrained-polymorphic use site |
| `hs/instances-law-abiding` | Every instance must be law-abiding | C | project | error | Obligation: a law test exists for each instance of a law-bearing class |
| `hs/record-field-prefix` | Prefix naming for record fields | B | syntax | error | Field name starts with the lowercased type or constructor name |
| `hs/no-lenses` | Do not use lenses if you can help it | B | layout | warn | lens in build-depends, or a `Control.Lens` import |
| `hs/few-extensions` | Use few language extensions | B | config | error | Extension outside the project allowlist. The allowlist is a config parameter; a one-off extension is annotated at its pragma |
| `hs/prefer-text` | Prefer `Text`; `String` for errors and interop only | C | types | ratchet | Per-occurrence, annotated at the `String` it concerns. High volume at adoption |
| `hs/no-semigroup-on-text` | Do not use `<>` to concatenate strings or text | B | types | error | Needs the instantiated type at the use site. hlint structurally cannot do this |
| `hs/text-via-pack` | Build `Text` with `unwords` on `String`s, then pack | B | syntax | warn | Flag `Data.Text.unwords` / `Data.Text.unlines` uses |
| `hs/strict-fields` | Strict fields by default; document any lazy one | B | comment | error | Lazy field with no attached comment. Nice interplay with the comment tier |
| `hs/explicit-imports` | Explicit import lists or qualified imports | A | | | GHC `-Wmissing-import-lists`, hlint |
| `hs/no-custom-show-read` | Never implement a custom `Show` or `Read` | B | syntax | error | Escape hatch needed for secret data |
| `hs/monomorphic-over-constraints` | Monomorphic functions over type-class constraints | B | types | warn | Constraint instantiated at exactly one type across all call sites |
| `hs/polymorphic-without-constraints` | Polymorphic functions if you do not need constraints | A | | | GHC `-Wredundant-constraints` covers the unused case |
| `hs/lambda-case` | `LambdaCase` over naming an argument to case on it | B | syntax | error | Both `f x = case x of` and the multi-equation form. See open question 1 |
| `hs/multiline-record` | Multi-line record values with multiple fields | B | syntax | error | ormolu preserves the author's choice, so this is unenforced today |
| `hs/let-over-where` | Prefer let-bindings over where bindings | B | syntax | warn | Exceptions for guards and multi-equation functions |
| `hs/where-holding-logic` | A where-bound helper with real logic becomes top-level | B | syntax | warn | Size and control-flow heuristic |
| `hs/one-let-per-binding` | One let-binding per variable bound, in do-blocks | B | syntax | error | Stated reason (accidental mutual recursion) is a correctness argument |
| `hs/order-entrypoint-first` | Order entrypoint to implementation detail | B | syntax | warn | Module-local call graph. Flag a callee defined above its first caller |
| `hs/types-above-uses` | Define types above the functions that use them | B | syntax | error | |
| `hs/instance-adjacent-to-type` | Instances immediately after the type they are for | B | syntax | error | Subsumes the Validity-close-to-the-type rule |
| `hs/instance-priority-order` | `Validity` first, `NFData` next, the rest after | B | syntax | error | Config-driven priority list |
| `hs/test-one-spec-per-file` | One `spec :: Spec` per file, only `spec` exported | B | syntax | error | |
| `hs/test-spec-topmost` | `spec` is the top-most function in a test file | B | syntax | error | |
| `hs/test-order-granular-first` | Order tests granular to less granular | D | | | |
| `hs/test-describe-order` | `describe` groups follow definition-module order | B | project | warn | Resolve `describe` string literals against the source module's decl order |
| `hs/local-type-signatures` | Type signatures on let- and where-bound functions | B | syntax | warn | Only where the types are nameable |
| `hs/illegal-states-unrepresentable` | Make illegal states unrepresentable | D | | | The parent principle |
| `hs/newtype-not-synonym` | `newtype`s, not `type` synonyms, for domain scalars | B | syntax | error | `type X = Text / Int / String / Double` |
| `hs/no-domain-bool` | Named two-constructor type over `Bool` for domain flags | C | syntax | ratchet | Scope to record fields and non-final argument positions. A predicate returning `Bool` is fine |
| `hs/no-catch-all-own-sum` | No catch-all `_ ->` on your own sum types | B | types | error | Needs to know the scrutinee type is project-defined |
| `hs/nonempty` | `NonEmpty` for collections that must not be empty | D | | | |
| `hs/undefined-trick` | Use the undefined trick when every field must be considered | D | | | Cannot tell where it is warranted |
| `hs/preferred-libraries` | sydtest, genvalidity, opt-env-conf, autodocodec, servant, yesod, persistent, monad-logger | B | layout | warn | Denylist the alternatives in build-depends |
| `hs/stack-yaml-at-root` | `stack.yaml` at the repository root | B | layout | error | |
| `hs/package-dir-matches-name` | Each package in a directory matching its name, at the root | B | layout | error | |
| `hs/src-and-test-dirs` | Library code in `src/`, tests in `test/` | B | layout | error | |
| `hs/app-only-main` | `app/` contains only `main = specificMainHere` | B | syntax | error | Nothing in `app/` can be imported or tested |
| `hs/genvalid-in-gen-package` | Generators live in `<package>-gen` | B | layout | error | No `GenValid` instance outside a `-gen` package |
| `hs/test-suite-naming` | Test suite `<package>-test`, in `<package>-gen` | B | layout | error | Cabal metadata only |
| `hs/spec-file-per-module` | `src/Foo/Bar.hs` is tested in `test/Foo/BarSpec.hs` | C | layout | ratchet | Both directions. An untested module carries a file-scope annotation. High volume at adoption |
| `hs/no-section-headers-in-code` | No `-- * section header` outside the export list | B | comment | error | |
| `hs/ormolu` | Use ormolu for formatting | A | | | |
| `hs/record-syntax-for-products` | Prefer record syntax when using a product type | B | project | warn | Positional construction of a constructor that has field names |

## marginalia.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `marg/ref-has-tag` | Every `[check:ref]` has a matching `[check:tag]` | A | | | marginalia errors already |
| `marg/when-to-annotate` | Annotate when types, tests and linters cannot enforce it | D | | | This tool shrinks the set of cases where that is true |
| `marg/prefer-check-over-tagref` | Prefer `[check:tag]` when you want a review checklist | D | | | |

## process.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `proc/simpler-solutions` | Prefer simpler solutions | D | | | |
| `proc/choose-feedback-loops` | Choose feedback loops before starting work | X | | | Process |
| `proc/regression-test-before-fix` | Write a regression test before fixing a bug | X | | | Visible only in git history, and only by intent |
| `proc/test-fails-before-fix` | Check the test fails before the fix | X | | | |
| `proc/no-mocking` | NO MOCKING | B | layout | warn | Mocking libraries in build-depends, plus `Mock` / `Stub` / `Fake` identifiers |
| `proc/pr-ready-before-done` | A PR is ready to merge before the work is done | X | | | |

## nix-ci.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `nixci/*` | Deployment endpoints, staging credentials, page instructions | X | | | Operational reference, no code rules |

## common-issues.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `sync/cabal-matches-hpack` | `.cabal` in sync with `package.yaml` | A | | | hpack pre-commit hook |
| `sync/nix-matches-cabal` | `default.nix` in sync with `.cabal` | A | | | cabal2nix pre-commit hook |
| `sync/dekking-nocover` | `nocover` annotation for coverage build failures | X | | | Workaround recipe |

## testing.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `test/roundtrip-for-serialisation` | Roundtrip tests for any serialisation | C | project | error | Obligation, per instance-class-set table: `HasCodec`, `Binary`, `PersistField`, `ToHttpApiData` |
| `test/golden-for-external-output` | Golden tests for any external output | C | project | warn | Cannot tell what leaves the system. Approximate by module location |
| `test/property-over-dummy-values` | Property testing instead of dummy values | D | | | Retired by the annotation model: a ratio has no site to annotate. See the note under Counts |
| `test/prefer-property-testing` | Prefer property testing in general | D | | | |
| `test/testable-top-level` | A helper with real logic becomes an exported top-level function | B | syntax | warn | Same check as `hs/where-holding-logic` |
| `test/parallel-no-pollution` | All tests run in parallel, avoid test pollution | D | | | Not statically decidable |
| `test/genvalidspec-per-genvalid` | `genValidSpec @T` for every `GenValid` instance | C | project | error | Obligation |
| `test/jsonspec-per-json-type` | `jsonSpec @T` for every `ToJSON` plus `FromJSON` type | C | project | error | Obligation |
| `test/test-laws` | If code has laws, test them | C | project | error | Same engine as `hs/instances-law-abiding` |
| `test/exact-assertions` | `shouldBe` over `shouldSatisfy` | B | syntax | warn | |
| `test/assert-whole-values` | Assert whole values, not picked-out fields | B | syntax | warn | Two or more `shouldBe` on field selectors of the same expression in one do-block |
| `test/no-test-helpers` | Avoid helper functions in test modules | B | syntax | error | Overlaps `hs/test-one-spec-per-file` |
| `test/sydtest-invocation` | `--ai-executor`, `--golden-start`, `--debug`, `--iterations` | X | | | How to run a suite, not what the code looks like |

## nix-style.md

Listed for completeness. Out of v1 scope: a Haskell tool has no business
parsing Nix, and these want a separate small checker.

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `nix/use-flakes` | Use flakes | B | layout | error | `flake.nix` exists |
| `nix/agenix-secrets` | Use agenix for secrets | B | nix | warn | |
| `nix/overlay-location` | Most packaging code in `nix/overlay.nix` | B | layout | warn | |
| `nix/module-naming` | Modules in `nix/<service>-module.nix` | B | layout | warn | |
| `nix/no-flake-utils` | Do not use flake-utils | B | nix | error | Flake inputs |
| `nix/x86_64-only` | Stick to x86_64-linux unless required | B | nix | warn | |
| `nix/nixpkgs-fmt` | nixpkgs-fmt via pre-commit | A | config | error | Plus a meta-check that the hook is configured |
| `nix/statix` | statix via pre-commit | A | config | error | Plus hook meta-check |
| `nix/deadnix` | deadnix via pre-commit | A | config | error | Plus hook meta-check |

## feedback-loops.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `loops/documented-per-project` | Each project has well-documented feedback loops | B | layout | warn | A documented loops section exists in the repo |
| `loops/no-permission-needed` | Never ask permission to run a feedback loop | X | | | Agent behaviour |
| `loops/not-parallel` | Feedback loops cannot run in parallel | X | | | |

## tagref.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `tagref/integrity` | Tags and refs pair up | A | | | tagref |
| `tagref/connect-coupled-code` | Connect code that must change together | D | | | Knowing two things are coupled is the human part |

## CLAUDE.md

The prose rules apply to comments and documentation, so they are in scope. The
rest is agent behaviour.

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `prose/no-verify-word` | Do not say verify unless it is formal verification | B | comment | error | Say try out, test, or assert |
| `prose/no-emdash` | Avoid emdashes | B | comment | error | |
| `prose/no-not-x-but-y` | Avoid `It's not X, it's Y` phrasings | B | comment | warn | Phrase pattern |
| `agent/answer-questions` | Answer the question asked | X | | | |
| `agent/bash-no-pipes` | Do not pipe output through head, tail, less, more | X | | | Agent behaviour, not repo content |

## Counts

| Bucket | Count | Share |
|---|---|---|
| `A` already enforced | 14 | 11% |
| `B` mechanizable | 71 | 57% |
| `C` obligation | 9 | 7% |
| `D` human judgement | 20 | 16% |
| `X` out of scope | 11 | 9% |
| **Total** | **125** | |

80 rules (`B` plus `C`) are enforceable and 14 are already enforced, so the tool
would take the enforced share of the standards from 11% to 75%.

Class split across those 80: 44 `error`, 32 `warn`, 3 `ratchet`, and
`comment/refactor-safe`, which is a parent rule implemented by its subchecks.

Tier split: 13 `layout` and 3 `config`, 22 `syntax` and 23 `comment`,
11 `project`, 4 `types`, 3 `nix`.

**The corpus survey changed three of these entries**, which is the point of having
run it before building anything. `comment/dangling-name` and
`comment/haddock-lists-callers` moved from `project` to `comment` tier, because
their reformulated module-local form needs no name table and is therefore immune
to the open-import problem measured in corpus.md. And
`comment/dangling-haddock-ref` is a new rule that no guide file states, found by
looking at what the corpus's 2,500 Haddock identifier references make checkable.

**One rule was retired by the annotation model.** Requiring that every finding
have a site an annotation can attach to rules out aggregate and ratio checks,
because there is nothing to annotate: `test/property-over-dummy-values` was an
`it` versus `prop` ratio per package, and it moves to bucket `D`. Every other
`C` rule survived because its finding has a natural site (the instance that
creates a test obligation, the `String` occurrence, the untested module).

**One rule was improved by it.** `hs/no-weeder-exceptions` was a count that may
not increase; it becomes a plain check that every entry in `weeder.toml` carries
an adjacent annotation giving its reason, which is what the rule actually wants.

## Clusters: five passes cover 49 of the 80

The triage's main finding. The mechanizable rules are not 71 separate pieces of
work, because they group onto a handful of shared extractions.

1. **Comment token analysis** (one comment-attachment pass, then token and
   phrase queries): `dangling-name`, `restated-literal`, `argument-position`,
   `positional-reference`, `changelog-narrative`, `unchecked-claim`,
   `bare-todo`, `commented-out-code`, `decorative-banner`,
   `one-sentence-per-line`, `wrap-80`, `restates-code`, `test-narration`,
   `duplicates-signature`, `haddock-restates-constant`, `haddock-lists-callers`,
   `section-label-in-function`, `copy-pasted-twin`, `workaround-upstream-reason`,
   `no-section-headers-in-code`, `strict-fields`, and all three `prose/` rules.
   **24 rules.**

2. **Declaration order and adjacency** (one module-local decl list plus a call
   graph): `types-above-uses`, `instance-adjacent-to-type`,
   `instance-priority-order`, `order-entrypoint-first`, `test-spec-topmost`.
   **5 rules.**

3. **The obligation engine** (one config-driven table of the form: for each
   instance of class set C on type T in package P, a call `combinator @T` must
   exist in P-gen): `instances-law-abiding`, `test-laws`,
   `genvalidspec-per-genvalid`, `jsonspec-per-json-type`,
   `roundtrip-for-serialisation`, `golden-for-external-output`,
   `spec-file-per-module`. **7 rules.** Highest value per unit of effort in the
   whole design, and the only family that finds missing code rather than bad
   code.

4. **Layout pass** (file tree plus cabal metadata, no Haskell parsing):
   `stack-yaml-at-root`, `package-dir-matches-name`, `src-and-test-dirs`,
   `genvalid-in-gen-package`, `test-suite-naming`, `preferred-libraries`,
   `no-lenses`, `no-mocking`, `loops/documented-per-project`, `nix/use-flakes`.
   **10 rules.**

5. **Config meta-checks** (read `.hlint.yaml`, `weeder.toml`,
   `.pre-commit-config.yaml`, cabal default-extensions): `hlint-bans-partial`,
   `no-weeder-exceptions`, `few-extensions`. **3 rules**, plus hook-presence
   checks derived from six bucket `A` rules (ormolu, hpack, cabal2nix,
   nixpkgs-fmt, statix, deadnix).

Worth noting what cluster 5 means: several bucket `A` rules are only enforced if
the hook is actually configured, and nothing currently asserts that. The tool
should check that the other tools are switched on.

## The 19 human rules

These stay human and are the natural home for marginalia `[check]` annotations.
They cluster into three kinds:

- **Parent principles** that the checks below them serve:
  `comment/default-none`, `comment/truth`, `comment/why-not-what`,
  `hs/illegal-states-unrepresentable`, `proc/simpler-solutions`.
- **Rules that prescribe** the presence of judgement (a comment for a hazard, a
  subtle correctness argument, Haddock where the type is not enough, a tagref
  between coupled code): `comment/hazard`, `comment/correctness-argument`,
  `comment/haddock-when-unclear`, `comment/length-proportional`,
  `tagref/connect-coupled-code`, `marg/when-to-annotate`,
  `marg/prefer-check-over-tagref`, `hs/nonempty`, `hs/undefined-trick`.
- **Rules about taste in structure**: `comment/name-instead-of-comment`,
  `hs/function-before-instance`, `hs/test-order-granular-first`,
  `test/prefer-property-testing`, `test/parallel-no-pollution`.

`comment/name-instead-of-comment` deserves a note. It is the single most
load-bearing rule in comments.md and it is the least mechanizable one. A
deterministic checker should not attempt it. It is the clearest case in the
whole table for a review pass by a language model rather than a linter.

## Proposed v1 slice

Clusters 4 and 5 plus the error-grade half of cluster 1, then cluster 3.

- Cluster 4 and 5 need no Haskell parsing at all, so they ship first and give
  the tool a reason to exist before any AST work.
- The error-grade comment checks (`positional-reference`, `bare-todo`,
  `commented-out-code`, `restated-literal`, `one-sentence-per-line`,
  `decorative-banner`, `changelog-narrative`, plus the `prose/` three) are
  zero-false-positive by construction and need only the comment attachment pass.
- Cluster 3 lands next because it needs the project fact database, which is the
  architecture everything else later depends on.

Deferred: `types` tier entirely (6 rules), `order-entrypoint-first` (the call
graph plus a partial order, and the only check tempted to offer an auto-fix),
`restates-code` and `test-narration` (the heuristic core, ship once the tool has
earned trust), and all of `nix`.

## Open questions

1. Does hlint already cover the function-equation form of `hs/lambda-case`? It
   covers `\x -> case x of`. The `f x = case x of` and multi-equation forms need
   checking before writing the check, since a duplicate would move the rule to
   bucket `A`.
2. `hs/no-domain-bool` is filed `ratchet` because the false positive rate on
   predicates is unknown. Measuring it on the repo corpus should settle whether
   it ships as `warn` instead.
3. `comment/dangling-name` is filed `error` on the assumption that the project
   name table makes it precise. If comment prose routinely mentions names for
   good reasons the check does not model, its class drops to `warn` and it waits
   for a lower false positive rate before shipping.
4. `security/no-plaintext-secrets` is bucket `A` by delegation, but no secret
   scanner appears anywhere in the documented toolchain. Either a hook is
   missing from the standards or from the repos.
5. Whether the `comment` tier belongs in this tool or in marginalia, which
   already parses comments across every repo with tree-sitter scope detection.
   The argument for keeping it here is fidelity (`ghc-lib-parser` knows what a
   Haddock is and which declaration a comment attaches to) and mode (this fails
   CI, marginalia surfaces a checklist on a diff).
