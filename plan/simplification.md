# What went away

A survey of what the tool carried and did not need, made after the store rework,
and then acted on. Every item below is done. As simple as it can be and no
simpler, so the second half of this document is the things that pay for
themselves, with the reasons, so that a later reading does not have to
rediscover why the obvious cut was left uncut.

## A. Two fact fields nothing read

`moduleContextDecls` and `moduleContextExtensions` were written by extraction and
read by nobody. The declarations are used inside extraction to build the comment
context, as a local, and the field was set beside it out of habit.

The README already stated the rule this broke: *"Adding a field nothing reads
would be dead code by the standards the tool enforces."* It lists the fields
deferred for exactly that reason. These two had slipped through the same net, and
are now on the list with the rest.

Dropping the extension field left the parser's own `parsedModuleExtensions`
unread, so that went too. Extension resolution stays, because it is what the
parser is configured with rather than something anyone looks at. The
declaration-order family and `HsFewExtensions` bring these back when they arrive.

## B. Two tables of the same four strings

`lib`, `app`, `test` and `bench` existed twice: once in `Hopinion.Facts`, which
the store writes through, and once as `componentKindOf` in `Hopinion.OptParse`,
which is what `--component` read and the copy a person actually types. The
untested one was the one being typed.

The flag reads through the store's table now, and its metavar is built from the
same table, so the four spellings exist once.

Departure from the proposal, which was to unexport the text functions: they stay
exported, because each of the three enum-shaped columns is a serialisation and
the standards ask for a roundtrip property over one. All three have one now, and
each lookup table runs over every constructor instead of a list written by hand,
so adding a component kind cannot leave one behind.

## C. Every pair, to answer one question

The obligation rule asked `packagePairs` for every main-package and gen-package
pair in the repository, then scanned that list once per package for one answer:
where a test for this package would live.

`genPackageFor` answers it about one package, and `PackagePair` is gone. A store
that never heard of a package now answers that it has nowhere for a test rather
than guessing from the name.

## D. Run.hs was four concerns in one file

618 lines over four subjects: the commands, the three phases, the report files,
and the byte-level splicing that `annotate` does. The last two have moved, and
what is left is commands and phases, which is what the module's haddock says it
is.

- The splicing is `Hopinion.Annotation`'s, along with the reason it works on
  bytes rather than text: a byte the decoder replaced must not be written back.
  That gave `Annotation` its first IO, and the lenient read behind it went to
  `Project`, which is the module that knows how to find a file at all.
- The three names a package's output directory holds are `Hopinion.Report`'s,
  together, because a directory with some of them is a directory the next command
  cannot use.

## E. A two-constructor type for one question, asked once

`NeedsCompiler` is a `Bool` named `moduleLayerNeedsCompiler`. The house style
prefers a named two-constructor type over a `Bool` for a domain flag, and this
was not one: it is a question about what is in the registry, asked in one place
and never stored.

## Beyond the list

Three things the survey did not name, found while doing it:

- **Two columns nothing read.** A module's component kind in the envelope, whose
  component is already in the module reference beside it, and the module an
  obligation was met in, which nothing points at because findings point at the
  made side. The format stamp went up one, which is what it is for.
- **Persistent's filter lists.** Every question the store answered was assembled
  in Haskell out of rows it had fetched. They are esqueleto queries now, and the
  ones that were logic became logic in SQL: whether the store was written by
  another version of the tool, a generator outside a gen package, and where to
  report that a package has nowhere to put a test.
- **Two queries that fetched to count.** Both are existence checks now, and the
  two Template Haskell queries say which side of the join they are about instead
  of taking a component kind that only ever had one value at the call site.

The version stamp also got the test it never had. Both halves of it always agreed
before, because one binary wrote and read them.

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
  a mistake, and a fact is a row. The stamp is the one upsert, because the
  project phase stamps its own store and then merges stores that each carry a
  stamp of their own.
- **`InstanceOrigin` on every instance fact.** Written, and read by no rule yet.
  It stays because obligations.md turns on it: 177 instances in the corpus arrive
  through `DerivingVia`, and an obligation engine that cannot tell how an
  instance arrived cannot say what it is an instance of.
