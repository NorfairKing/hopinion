# What could go away

A survey of what the tool carries that it does not need, made after the store
rework. Nothing here is done: each item is a proposal with its cost, its risk,
and what it would take back if it turns out to be wrong. As simple as it can be
and no simpler, so an item that pays for itself stays and says why.

Every one of these is compiler-checked or covered by an existing test, so the
risk column is mostly about judgement rather than about breakage.

## A. Two fact fields nothing reads

`moduleContextDecls` and `moduleContextExtensions` are written by extraction and
read by nobody. The declarations are used inside extraction to build the comment
context, as a local, and the field is set beside it out of habit.

The README already states the rule this breaks: *"Adding a field nothing reads
would be dead code by the standards the tool enforces."* It lists the fields
deferred for exactly that reason. These two slipped through the same net.

**Cost:** six lines. **Risk:** none, the compiler finds every reader.
**Comes back with:** the declaration-order family needs the declarations, and a
rule about extensions needs the extensions. Both are in rule-triage.md, and
both should bring the field with them rather than find it waiting.

## B. Two tables of the same four strings

`componentKindText` and `parseComponentKind` are exported from `Hopinion.Facts`
and used by nothing outside it, and the same is true of `packageRoleText` and
`parsePackageRole`: their only callers are the `PersistField` instances beside
them. Meanwhile `Hopinion.OptParse` writes its own `componentKindOf` mapping of
`lib`, `app`, `test` and `bench` for the `--component` flag.

So the four strings a person can type exist twice, and the copy the person
actually types is the one with no test over it.

**Proposal:** unexport `componentKindText`, `packageRoleText` and
`parsePackageRole`; keep `parseComponentKind` exported and have the flag use it.
**Cost:** one table instead of two, three fewer exports. **Risk:** none.

## C. Every pair, to answer one question

The obligation rule asks `packagePairs` for every main-package and gen-package
pair in the repository, then `testHome` scans that list for the package it is
looking at, once per package. What it wants to know is one thing: where a test
for this package would live.

`PackagePair` and `packagePairs` exist only to be scanned like this, and
`GenPackage` is the answer type that would remain.

**Proposal:** `genPackageFor :: PackageName -> Query GenPackage`, which answers
it in one query. **Cost:** a type, a query and a linear scan per package go,
about twenty-five lines. **Risk:** low. The naming convention is the whole of
the pairing, so there is nothing else in `packagePairs` to lose.

## D. Run.hs is four concerns in one file

618 lines, 36 top-level definitions, and four subjects: the commands, the three
phases, the report files, and the byte-level splicing that `annotate` does.

Two of those belong elsewhere and would go without argument:

- **The splicing**, which is `annotateFile`, `splitOnNewline` and `spliceLines`, is
  `Hopinion.Annotation`'s business. It is also the only code in the tool that
  works on bytes rather than text, deliberately, so that a byte the decoder
  replaced is not written back; that reason is worth keeping next to the
  annotation code it serves. Moving it gives `Annotation` its first IO.
- **The report files**, which are `writeReportTo`, `readReportFrom`, `factsFile`,
  `reportDataFile`, `reportTextFile` and `sourcesForReport`, are
  `Hopinion.Report`'s.

What is left is commands and phases, which is what the module's haddock says it
is.

**Cost:** pure code motion, about 150 lines moved. **Risk:** none, though it is
the sort of change that makes a diff look larger than it is.

## E. A two-constructor type for one question, asked once

`NeedsCompiler`, `moduleLayerNeeds` and the case over them are fourteen lines
saying whether any module rule takes the compiler's answer. The house style
prefers a named two-constructor type over a `Bool` for a domain flag, and this
is not a domain flag: it is a question about the contents of the registry, asked
in one place and never stored.

**Proposal:** a `Bool` named `moduleLayerNeedsCompiler`. **Cost:** ten lines.
**Risk:** it argues with the style guide, so it is the one item here I would not
do without you saying so.

## What stays, and why

- **The two `isCommentOnly` tests.** Attachment computes comment-only lines from
  the comment spans, because a block comment's continuation lines start with
  neither dashes nor a brace. Annotation keeps a textual one for choosing an
  insertion line, and it is not the same function: it runs over a file's lines
  with no comment context in hand. Different question, different input.
- **`factsForFile` beside `factsForSource`.** One reads the file, the other
  takes the text, and the second exists so the suite can ask what a reformatted
  module would attach. Both have callers.
- **`Hopinion.Deferred`.** Thirty lines used in one place, which is exactly the
  shape that usually wants inlining. It stays because inlining it puts an
  `MVar` and a comment about exception safety inside a module about `.hie`
  files, and because what it does is worth a name.
- **`--root` and `--rel-prefix` defaults.** Only Nix has to be able to run this
  tool, which would license dropping the defaults that make `hopinion check .`
  work by hand. They stay: `scripts/corpus-run.sh` is a feedback loop and it
  invokes the tool that way, and an editor integration will want the module
  command by hand too.
- **`insertKey` for the envelope and `insert_` for facts.** Two ways to write,
  for the reason `Store.hs` gives: the envelope is an index whose second row is
  a mistake, and a fact is a row.

## Order

A and B first, because they are subtractions with no judgement in them. Then C,
which removes a type. Then D, which is motion. E only if you want it.
