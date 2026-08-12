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
| `ratchet` | High finding volume at adoption. Ships suppressed at every site, with the population counted down. |

Rule ids are stable. They are what a check module cites, what the completeness
meta-check enumerates, and what an `[allow:...]` annotation names.

## comments.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `CommentDefaultNone` | Default to no comment | D | | | The framing for everything below, not itself a check |
| `CommentNameInsteadOfComment` | Ask whether a better name or extraction removes the need | D | | | The judgement call a checker cannot make |
| `CommentTruth` | Keep every comment true | D | | | Undecidable in general. Approached by `CommentRestatedLiteral` and `CommentDanglingName` |
| `CommentRefactorSafe` | A comment must survive rename, reorder, extract, inline, move | B | | | Parent rule. Implemented as the five subchecks below |
| `CommentLengthProportional` | As long as its subject was hard to figure out | D | | | |
| `CommentWhyNotWhat` | Record why, not what | D | | | Also stated in haskell-style.md |
| `CommentHazard` | Hazards not visible from the code in front of you | D | | | Prescribes a comment, cannot be checked |
| `CommentWorkaroundUpstreamReason` | A workaround must carry the upstream reason | B | comment | warn | Comment matching workaround / hack / bug in must contain a URL or issue ref |
| `CommentCorrectnessArgument` | Subtle races, orderings, timing windows earn a comment | D | | | |
| `CommentAnnotationsLoadBearing` | `[check]`, `[check:tag]`, `[check:ref]`, tagref | A | | | marginalia and tagref own their own grammars |
| `CommentHaddockWhenUnclear` | Haddock when name and type do not carry the contract | D | | | Positive direction is not checkable |
| `CommentRestatesCode` | No restating the code | B | comment | warn | Word bag of the comment against split identifiers of the annotated decl |
| `CommentTestNarration` | No obvious test narration (`-- Run the query`) | B | comment | warn | Phrase list plus do-statement position, scoped to `*Spec.hs`. Higher confidence than the general case |
| `CommentDanglingName` | No mentioning a variable or function name | B | comment | error | Comment names an identifier the annotated decl does not reference. Module-local: needs no name table, so open imports do not weaken it. See corpus.md |
| `CommentDanglingHaddockRef` | A Haddock `'name'` reference must resolve | B | project | error | Discovered by the corpus survey, not in the guides. 2 findings in 1030 modules, so a guard. Implements `CommentTruth` |
| `CommentArgumentPosition` | No mentioning an argument position | B | comment | error | Phrases like first argument, second arg, third parameter |
| `CommentRestatedLiteral` | No restating a literal value | B | comment | error | Literal in the comment also appears in the annotated code |
| `CommentPositionalReference` | No location references (`-- see the loop below`) | B | comment | error | below / above / following / preceding / line N |
| `CommentHaddockRestatesConstant` | Haddock states the policy, not the constant's value | B | comment | warn | `CommentRestatedLiteral` scoped to Haddock on a constant |
| `CommentHaddockListsCallers` | Haddock names callees, not callers or return shape | B | comment | warn | `CommentDanglingName` scoped to Haddock. Module-local for the same reason |
| `CommentSectionLabelInFunction` | No section labels inside a function | B | comment | warn | Comment at do-statement position. Suggest extraction |
| `CommentDuplicatesSignature` | No duplicating a type signature or a name | B | comment | warn | Comment word bag is a subset of the name and type words |
| `CommentCopyPastedTwin` | No comment block copy-pasted next to its twin | B | project | warn | Identical normalised comment blocks |
| `CommentChangelogNarrative` | No changelog or narrative (`-- Previously we used X`) | B | comment | error | Phrase list |
| `CommentCommentedOutCode` | No commented-out code | B | comment | error | Comment body parses as a Haskell decl or expression. Escape hatch for a labelled inactive path |
| `CommentBareTodo` | No bare TODO | B | comment | error | TODO without an issue ref, URL, or concrete follow-up |
| `CommentUncheckedClaim` | No reassuring-but-unchecked claims | B | comment | warn | Phrase list: this is safe, cannot fail, never happens, guaranteed |
| `CommentDecorativeBanner` | No decorative separators or banners | B | comment | error | |
| `CommentOneSentencePerLine` | One sentence per line | B | comment | error | Needs an abbreviation exclusion list |
| `CommentWrap80` | Wrap at 80 columns where reasonable | B | comment | warn | Comments only. The rule already hedges |

## security.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `SecurityNoPlaintextSecrets` | Never commit secrets in plaintext | A | | | Delegate to a secret scanner. See open question 4: no such hook appears in the documented toolchain |

## haskell-style.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `HsNoPartialFunctions` | Avoid partial functions | A | | | hlint, plus GHC `-Wincomplete-patterns` |
| `HsHlintBansPartial` | Ban them by default, using hlint | B | config | error | Meta-check: the ban rules are actually present in `.hlint.yaml` |
| `HsNoUnusedInstances` | Remove every instance you do not use | A | | | weeder |
| `HsNoWeederExceptions` | Avoid adding exceptions to `weeder.toml` | B | config | error | Every entry in `weeder.toml` must carry an adjacent annotation giving its reason |
| `HsFunctionBeforeInstance` | Before writing an instance, write a function | D | | | Operationalised by `HsClassesOnlyForPolymorphism` |
| `HsClassesOnlyForPolymorphism` | Only define type-classes for generic polymorphic code | B | project | warn | Class defined in the project with a single instance and no constrained-polymorphic use site |
| `HsInstancesLawAbiding` | Every instance must be law-abiding | C | project | error | Obligation: a law test exists for each instance of a law-bearing class |
| `HsRecordFieldPrefix` | Prefix naming for record fields | B | syntax | error | Field name starts with the lowercased type or constructor name |
| `HsNoLenses` | Do not use lenses if you can help it | B | layout | warn | lens in build-depends, or a `Control.Lens` import |
| `HsFewExtensions` | Use few language extensions | B | config | error | Extension outside the project allowlist. The allowlist is a config parameter; a one-off extension is annotated at its pragma |
| `HsPreferText` | Prefer `Text`; `String` for errors and interop only | C | types | ratchet | Per-occurrence, annotated at the `String` it concerns. High volume at adoption |
| `HsNoSemigroupOnText` | Do not use `<>` to concatenate strings or text | B | types | error | Needs the instantiated type at the use site. hlint structurally cannot do this |
| `HsTextViaPack` | Build `Text` with `unwords` on `String`s, then pack | B | syntax | warn | Flag `Data.Text.unwords` / `Data.Text.unlines` uses |
| `HsStrictFields` | Strict fields by default; document any lazy one | B | comment | error | Lazy field with no attached comment. Nice interplay with the comment tier |
| `HsExplicitImports` | Explicit import lists or qualified imports | A | | | GHC `-Wmissing-import-lists`, hlint |
| `HsNoCustomShowRead` | Never implement a custom `Show` or `Read` | B | syntax | error | Escape hatch needed for secret data |
| `HsMonomorphicOverConstraints` | Monomorphic functions over type-class constraints | B | types | warn | Constraint instantiated at exactly one type across all call sites |
| `HsPolymorphicWithoutConstraints` | Polymorphic functions if you do not need constraints | A | | | GHC `-Wredundant-constraints` covers the unused case |
| `HsLambdaCase` | `LambdaCase` over naming an argument to case on it | B | syntax | error | Both `f x = case x of` and the multi-equation form. See open question 1 |
| `HsMultilineRecord` | Multi-line record values with multiple fields | B | syntax | error | ormolu preserves the author's choice, so this is unenforced today |
| `HsLetOverWhere` | Prefer let-bindings over where bindings | B | syntax | warn | Exceptions for guards and multi-equation functions |
| `HsWhereHoldingLogic` | A where-bound helper with real logic becomes top-level | B | syntax | warn | Size and control-flow heuristic |
| `HsOneLetPerBinding` | One let-binding per variable bound, in do-blocks | B | syntax | error | Stated reason (accidental mutual recursion) is a correctness argument |
| `HsOrderEntrypointFirst` | Order entrypoint to implementation detail | B | syntax | warn | Module-local call graph. Flag a callee defined above its first caller |
| `HsTypesAboveUses` | Define types above the functions that use them | B | syntax | error | |
| `HsInstanceAdjacentToType` | Instances immediately after the type they are for | B | syntax | error | Subsumes the Validity-close-to-the-type rule |
| `HsInstancePriorityOrder` | `Validity` first, `NFData` next, the rest after | B | syntax | error | Config-driven priority list |
| `HsTestOneSpecPerFile` | One `spec :: Spec` per file, only `spec` exported | B | syntax | error | |
| `HsTestSpecTopmost` | `spec` is the top-most function in a test file | B | syntax | error | |
| `HsTestOrderGranularFirst` | Order tests granular to less granular | D | | | |
| `HsTestDescribeOrder` | `describe` groups follow definition-module order | B | project | warn | Resolve `describe` string literals against the source module's decl order |
| `HsLocalTypeSignatures` | Type signatures on let- and where-bound functions | B | syntax | warn | Only where the types are nameable |
| `HsIllegalStatesUnrepresentable` | Make illegal states unrepresentable | D | | | The parent principle |
| `HsNewtypeNotSynonym` | `newtype`s, not `type` synonyms, for domain scalars | B | syntax | error | `type X = Text / Int / String / Double` |
| `HsNoDomainBool` | Named two-constructor type over `Bool` for domain flags | C | syntax | ratchet | Scope to record fields and non-final argument positions. A predicate returning `Bool` is fine |
| `HsNoCatchAllOwnSum` | No catch-all `_ ->` on your own sum types | B | types | error | Needs to know the scrutinee type is project-defined |
| `HsNonempty` | `NonEmpty` for collections that must not be empty | D | | | |
| `HsUndefinedTrick` | Use the undefined trick when every field must be considered | D | | | Cannot tell where it is warranted |
| `HsPreferredLibraries` | sydtest, genvalidity, opt-env-conf, autodocodec, servant, yesod, persistent, monad-logger | B | layout | warn | Denylist the alternatives in build-depends |
| `HsStackYamlAtRoot` | `stack.yaml` at the repository root | B | layout | error | |
| `HsPackageDirMatchesName` | Each package in a directory matching its name, at the root | B | layout | error | |
| `HsSrcAndTestDirs` | Library code in `src/`, tests in `test/` | B | layout | error | |
| `HsAppOnlyMain` | `app/` contains only `main = specificMainHere` | B | syntax | error | Nothing in `app/` can be imported or tested |
| `HsGenValidInGenPackage` | Generators live in `<package>-gen` | B | layout | error | No `GenValid` instance outside a `-gen` package |
| `HsTestSuiteNaming` | Test suite `<package>-test`, in `<package>-gen` | B | layout | error | Cabal metadata only |
| `HsSpecFilePerModule` | `src/Foo/Bar.hs` is tested in `test/Foo/BarSpec.hs` | C | layout | ratchet | Both directions. An untested module carries a file-scope annotation. High volume at adoption |
| `HsNoSectionHeadersInCode` | No `-- * section header` outside the export list | B | comment | error | |
| `HsOrmolu` | Use ormolu for formatting | A | | | |
| `HsRecordSyntaxForProducts` | Prefer record syntax when using a product type | B | project | warn | Positional construction of a constructor that has field names |

## marginalia.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `MargRefHasTag` | Every `[check:ref]` has a matching `[check:tag]` | A | | | marginalia errors already |
| `MargWhenToAnnotate` | Annotate when types, tests and linters cannot enforce it | D | | | This tool shrinks the set of cases where that is true |
| `MargPreferCheckOverTagref` | Prefer `[check:tag]` when you want a review checklist | D | | | |

## process.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `ProcSimplerSolutions` | Prefer simpler solutions | D | | | |
| `ProcChooseFeedbackLoops` | Choose feedback loops before starting work | X | | | Process |
| `ProcRegressionTestBeforeFix` | Write a regression test before fixing a bug | X | | | Visible only in git history, and only by intent |
| `ProcTestFailsBeforeFix` | Check the test fails before the fix | X | | | |
| `ProcNoMocking` | NO MOCKING | B | layout | warn | Mocking libraries in build-depends, plus `Mock` / `Stub` / `Fake` identifiers |
| `ProcPrReadyBeforeDone` | A PR is ready to merge before the work is done | X | | | |

## nix-ci.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `NixCi*` | Deployment endpoints, staging credentials, page instructions | X | | | Operational reference, no code rules |

## common-issues.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `SyncCabalMatchesHpack` | `.cabal` in sync with `package.yaml` | A | | | hpack pre-commit hook |
| `SyncNixMatchesCabal` | `default.nix` in sync with `.cabal` | A | | | cabal2nix pre-commit hook |
| `SyncDekkingNocover` | `nocover` annotation for coverage build failures | X | | | Workaround recipe |

## testing.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `TestRoundtripForSerialisation` | Roundtrip tests for any serialisation | C | project | error | Obligation, per instance-class-set table: `HasCodec`, `Binary`, `PersistField`, `ToHttpApiData` |
| `TestGoldenForExternalOutput` | Golden tests for any external output | C | project | warn | Cannot tell what leaves the system. Approximate by module location |
| `TestPropertyOverDummyValues` | Property testing instead of dummy values | D | | | Retired by the annotation model: a ratio has no site to annotate. See the note under Counts |
| `TestPreferPropertyTesting` | Prefer property testing in general | D | | | |
| `TestTestableTopLevel` | A helper with real logic becomes an exported top-level function | B | syntax | warn | Same check as `HsWhereHoldingLogic` |
| `TestParallelNoPollution` | All tests run in parallel, avoid test pollution | D | | | Not statically decidable |
| `TestGenValidSpecPerGenValid` | `genValidSpec @T` for every `GenValid` instance | C | project | error | Obligation |
| `TestJsonSpecPerJsonType` | `jsonSpec @T` for every `ToJSON` plus `FromJSON` type | C | project | error | Obligation |
| `TestTestLaws` | If code has laws, test them | C | project | error | Same engine as `HsInstancesLawAbiding` |
| `TestExactAssertions` | `shouldBe` over `shouldSatisfy` | B | syntax | warn | |
| `TestAssertWholeValues` | Assert whole values, not picked-out fields | B | syntax | warn | Two or more `shouldBe` on field selectors of the same expression in one do-block |
| `TestNoTestHelpers` | Avoid helper functions in test modules | B | syntax | error | Overlaps `HsTestOneSpecPerFile` |
| `TestSydtestInvocation` | `--ai-executor`, `--golden-start`, `--debug`, `--iterations` | X | | | How to run a suite, not what the code looks like |

## nix-style.md

Listed for completeness. Out of v1 scope: a Haskell tool has no business
parsing Nix, and these want a separate small checker.

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `NixUseFlakes` | Use flakes | B | layout | error | `flake.nix` exists |
| `NixAgenixSecrets` | Use agenix for secrets | B | nix | warn | |
| `NixOverlayLocation` | Most packaging code in `nix/overlay.nix` | B | layout | warn | |
| `NixModuleNaming` | Modules in `nix/<service>-module.nix` | B | layout | warn | |
| `NixNoFlakeUtils` | Do not use flake-utils | B | nix | error | Flake inputs |
| `NixX86_64Only` | Stick to x86_64-linux unless required | B | nix | warn | |
| `NixNixpkgsFmt` | nixpkgs-fmt via pre-commit | A | config | error | Plus a meta-check that the hook is configured |
| `NixStatix` | statix via pre-commit | A | config | error | Plus hook meta-check |
| `NixDeadnix` | deadnix via pre-commit | A | config | error | Plus hook meta-check |

## feedback-loops.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `LoopsDocumentedPerProject` | Each project has well-documented feedback loops | B | layout | warn | A documented loops section exists in the repo |
| `LoopsNoPermissionNeeded` | Never ask permission to run a feedback loop | X | | | Agent behaviour |
| `LoopsNotParallel` | Feedback loops cannot run in parallel | X | | | |

## tagref.md

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `TagrefIntegrity` | Tags and refs pair up | A | | | tagref |
| `TagrefConnectCoupledCode` | Connect code that must change together | D | | | Knowing two things are coupled is the human part |

## CLAUDE.md

The prose rules apply to comments and documentation, so they are in scope. The
rest is agent behaviour.

| ID | Rule | Bucket | Tier | Class | Note |
|---|---|---|---|---|---|
| `ProseNoVerifyWord` | Do not say verify unless it is formal verification | B | comment | error | Say try out, test, or assert |
| `ProseNoEmdash` | Avoid emdashes | B | comment | error | |
| `ProseNoNotXButY` | Avoid `It's not X, it's Y` phrasings | B | comment | warn | Phrase pattern |
| `AgentAnswerQuestions` | Answer the question asked | X | | | |
| `AgentBashNoPipes` | Do not pipe output through head, tail, less, more | X | | | Agent behaviour, not repo content |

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
`CommentRefactorSafe`, which is a parent rule implemented by its subchecks.

Tier split: 13 `layout` and 3 `config`, 22 `syntax` and 23 `comment`,
11 `project`, 4 `types`, 3 `nix`.

**The corpus survey changed three of these entries**, which is the point of having
run it before building anything. `CommentDanglingName` and
`CommentHaddockListsCallers` moved from `project` to `comment` tier, because
their reformulated module-local form needs no name table and is therefore immune
to the open-import problem measured in corpus.md. And
`CommentDanglingHaddockRef` is a new rule that no guide file states, found by
looking at what the corpus's 2,500 Haddock identifier references make checkable.

**One rule was retired by the annotation model.** Requiring that every finding
have a site an annotation can attach to rules out aggregate and ratio checks,
because there is nothing to annotate: `TestPropertyOverDummyValues` was an
`it` versus `prop` ratio per package, and it moves to bucket `D`. Every other
`C` rule survived because its finding has a natural site (the instance that
creates a test obligation, the `String` occurrence, the untested module).

**One rule was improved by it.** `HsNoWeederExceptions` was a count that may
not increase; it becomes a plain check that every entry in `weeder.toml` carries
an adjacent annotation giving its reason, which is what the rule actually wants.

## Clusters: five passes cover 49 of the 80

The triage's main finding. The mechanizable rules are not 71 separate pieces of
work, because they group onto a handful of shared extractions.

1. **Comment token analysis** (one comment-attachment pass, then token and
   phrase queries): `CommentDanglingName`, `CommentRestatedLiteral`, `CommentArgumentPosition`,
   `CommentPositionalReference`, `CommentChangelogNarrative`, `CommentUncheckedClaim`,
   `CommentBareTodo`, `CommentCommentedOutCode`, `CommentDecorativeBanner`,
   `CommentOneSentencePerLine`, `CommentWrap80`, `CommentRestatesCode`, `CommentTestNarration`,
   `CommentDuplicatesSignature`, `CommentHaddockRestatesConstant`, `CommentHaddockListsCallers`,
   `CommentSectionLabelInFunction`, `CommentCopyPastedTwin`, `CommentWorkaroundUpstreamReason`,
   `HsNoSectionHeadersInCode`, `HsStrictFields`, and all three `prose/` rules.
   **24 rules.**

2. **Declaration order and adjacency** (one module-local decl list plus a call
   graph): `HsTypesAboveUses`, `HsInstanceAdjacentToType`,
   `HsInstancePriorityOrder`, `HsOrderEntrypointFirst`, `HsTestSpecTopmost`.
   **5 rules.**

3. **The obligation engine** (one config-driven table of the form: for each
   instance of class set C on type T in package P, a call `combinator @T` must
   exist in P-gen): `HsInstancesLawAbiding`, `TestTestLaws`,
   `TestGenValidSpecPerGenValid`, `TestJsonSpecPerJsonType`,
   `TestRoundtripForSerialisation`, `TestGoldenForExternalOutput`,
   `HsSpecFilePerModule`. **7 rules.** Highest value per unit of effort in the
   whole design, and the only family that finds missing code rather than bad
   code.

4. **Layout pass** (file tree plus cabal metadata, no Haskell parsing):
   `HsStackYamlAtRoot`, `HsPackageDirMatchesName`, `HsSrcAndTestDirs`,
   `HsGenValidInGenPackage`, `HsTestSuiteNaming`, `HsPreferredLibraries`,
   `HsNoLenses`, `ProcNoMocking`, `LoopsDocumentedPerProject`, `NixUseFlakes`.
   **10 rules.**

5. **Config meta-checks** (read `.hlint.yaml`, `weeder.toml`,
   `.pre-commit-config.yaml`, cabal default-extensions): `HsHlintBansPartial`,
   `HsNoWeederExceptions`, `HsFewExtensions`. **3 rules**, plus hook-presence
   checks derived from six bucket `A` rules (ormolu, hpack, cabal2nix,
   nixpkgs-fmt, statix, deadnix).

Worth noting what cluster 5 means: several bucket `A` rules are only enforced if
the hook is actually configured, and nothing currently asserts that. The tool
should check that the other tools are switched on.

## The 19 human rules

These stay human and are the natural home for marginalia `[check]` annotations.
They cluster into three kinds:

- **Parent principles** that the checks below them serve:
  `CommentDefaultNone`, `CommentTruth`, `CommentWhyNotWhat`,
  `HsIllegalStatesUnrepresentable`, `ProcSimplerSolutions`.
- **Rules that prescribe** the presence of judgement (a comment for a hazard, a
  subtle correctness argument, Haddock where the type is not enough, a tagref
  between coupled code): `CommentHazard`, `CommentCorrectnessArgument`,
  `CommentHaddockWhenUnclear`, `CommentLengthProportional`,
  `TagrefConnectCoupledCode`, `MargWhenToAnnotate`,
  `MargPreferCheckOverTagref`, `HsNonempty`, `HsUndefinedTrick`.
- **Rules about taste in structure**: `CommentNameInsteadOfComment`,
  `HsFunctionBeforeInstance`, `HsTestOrderGranularFirst`,
  `TestPreferPropertyTesting`, `TestParallelNoPollution`.

`CommentNameInsteadOfComment` deserves a note. It is the single most
load-bearing rule in comments.md and it is the least mechanizable one. A
deterministic checker should not attempt it. It is the clearest case in the
whole table for a review pass by a language model rather than a linter.

## Proposed v1 slice

Clusters 4 and 5 plus the error-grade half of cluster 1, then cluster 3.

- Cluster 4 and 5 need no Haskell parsing at all, so they ship first and give
  the tool a reason to exist before any AST work.
- The error-grade comment checks (`CommentPositionalReference`, `CommentBareTodo`,
  `CommentCommentedOutCode`, `CommentRestatedLiteral`, `CommentOneSentencePerLine`,
  `CommentDecorativeBanner`, `CommentChangelogNarrative`, plus the `prose/` three) are
  zero-false-positive by construction and need only the comment attachment pass.
- Cluster 3 lands next because it needs the project fact database, which is the
  architecture everything else later depends on.

Deferred: `types` tier entirely (6 rules), `HsOrderEntrypointFirst` (the call
graph plus a partial order, and the only check tempted to offer an auto-fix),
`CommentRestatesCode` and `CommentTestNarration` (the heuristic core, ship once the tool has
earned trust), and all of `nix`.

## Open questions

1. Does hlint already cover the function-equation form of `HsLambdaCase`? It
   covers `\x -> case x of`. The `f x = case x of` and multi-equation forms need
   checking before writing the check, since a duplicate would move the rule to
   bucket `A`.
2. `HsNoDomainBool` is filed `ratchet` because the false positive rate on
   predicates is unknown. Measuring it on the repo corpus should settle whether
   it ships as `warn` instead.
3. `CommentDanglingName` is filed `error` on the assumption that the project
   name table makes it precise. If comment prose routinely mentions names for
   good reasons the check does not model, its class drops to `warn` and it waits
   for a lower false positive rate before shipping.
4. `SecurityNoPlaintextSecrets` is bucket `A` by delegation, but no secret
   scanner appears anywhere in the documented toolchain. Either a hook is
   missing from the standards or from the repos.
5. Whether the `comment` tier belongs in this tool or in marginalia, which
   already parses comments across every repo with tree-sitter scope detection.
   The argument for keeping it here is fidelity (`ghc-lib-parser` knows what a
   Haddock is and which declaration a comment attaches to) and mode (this fails
   CI, marginalia surfaces a checklist on a diff).
