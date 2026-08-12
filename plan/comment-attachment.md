# Comment attachment

The critical path. Twenty-one comment rules and the entire annotation mechanism
stand on one function, and it fails silently when wrong: a misattached comment
either produces a finding on the wrong declaration or lets an annotation suppress
something it was not written for.

This is why M0 carries a comment rule rather than only a declaration rule.

## What the corpus actually uses

Measured over 20,452 comment lines in both repos, which calibrates how much of
Haskell's comment surface needs real support:

| Form | Occurrences |
|---|---|
| `-- \|` Haddock before a declaration | 2,526 |
| Plain `--` line comment | the bulk |
| Blank `--` line, inside a block | 1,352 |
| Trailing `code -- comment` | 627 |
| `{- ... -}` block comment, not a pragma | 12 |
| `-- ^` Haddock after a declaration | 0 |
| `{-\| ... -}` block Haddock | 0 |

So the algorithm must be excellent at prefix Haddock, plain line comments, blank
continuation lines and trailing comments, and merely correct about block comments
and postfix Haddock. Postfix Haddock appearing zero times in 1030 modules means it
can be handled by the general rule rather than a special case, but it must not
crash or misattach if someone writes one.

## Blocks, not lines

Attachment operates on comment *blocks*, because a reason spanning three lines is
one annotation and a four-line comment is one comment for the purposes of every
rule that reads prose.

A block is a maximal run of comment-only lines where each line has the same
indentation and no blank source line intervenes. A `--` line with no text stays
inside the block, since the corpus has 1,352 of them and they are paragraph
breaks rather than terminators.

Which lines are comment-only comes from the comment spans and never from what a
line's text starts with. The continuation lines of a block comment start with
neither dashes nor a brace, so a textual test reads them as code, and every
comment above one loses its subject. The one place that got this wrong was the
statement span, which stopped climbing at the bottom line of a block comment and
left the statement starting below its own comment.

A suppression is the one exception, in both directions: its marker starts a
block, and an empty `--` line ends one. That is what gives a suppression's
reason a terminator, and it is what keeps a comment written under a suppression
a comment that rules can still see. Ordinary prose keeps its paragraph breaks.
See annotations.md.

A trailing comment is always its own block, never joined to the block on the next
line, because it belongs to the code on its own line.

A change in Haddock style breaks a block. `-- | First` followed by `-- Second` is
two blocks, because the first is a documentation comment and the second is not,
and merging them would let a Haddock rule read non-Haddock prose.

## The algorithm

For each comment block, in this order. First match wins.

1. **Inside a pragma or a string.** Not a comment. Discard.
2. **Inside the export list**, meaning the block's span falls between the module
   header's opening paren and its closing paren. `AttachedToExportList`. This case
   exists solely because `-- * Section` is correct here and wrong in code, and
   corpus.md showed 172 of 261 regex hits were legitimate export-list headers.
3. **Trailing on a line with code.** `AttachedToStatement` with the span of the
   code on that line, or `AttachedToDecl` if that line is the whole declaration.
4. **Immediately above a top-level declaration**, meaning the next non-blank,
   non-comment line begins that declaration and no blank line separates them.
   `AttachedToDecl`.
5. **Immediately above a statement or binding inside a declaration.**
   `AttachedToStatement` with the statement's span.
6. **Immediately below a declaration, in postfix Haddock style.**
   `AttachedToDecl` of the declaration above.
7. **Inside a declaration but not immediately above any statement**, for instance
   at the end of a `do` block. `AttachedToStatement` with the enclosing
   statement's span.
8. **Anything else**, including a block separated by a blank line from everything
   and a block at the end of a file. `Unattached`.

Cases 2 and 3 were the other way round in the first draft, and contact with real
code swapped them. Written the way ormolu formats an export list, a
section header shares its line with the opening paren, so testing trailing
first claimed it and the export-list case never fired for that shape: 18 of
nix-ci's 106 section headers. Nothing is lost by the swap, because an export
list holds no statement and no declaration for a trailing comment to attach to.

Two rules that keep this honest:

A blank line between a comment and the code below it means the comment is not
attached to that code. This is the single most consequential decision in the
algorithm, it is what makes attachment predictable to a person, and it must be
stated in the tool's documentation because it changes where an annotation has to
go.

`Unattached` is a real outcome and not a failure. An unattached comment is
ignored by every rule that needs a subject, and an unattached *annotation* is an
error, reported with the advice to move it against the code it concerns.

## The signature and binding case

The one case that needs calling out, because it is common and ambiguous:

```haskell
-- | The comment
resolveTarget :: Config -> Maybe Target
-- The middle comment
resolveTarget cfg = ...
```

The signature and the binding are two declarations sharing one name. Both
comments attach to the same `ScopeKey`, `ScopeOfDecl "resolveTarget"`, because for
every rule in the set the subject is the definition rather than one of its two
syntactic halves. The precise spans differ, which is what the report shows.

This means an annotation above the signature suppresses a finding in the binding.
That is the right behaviour and it needs to be documented rather than discovered.

## Scope keys, and why findings carry two locations

A `Finding` carries a coarse `ScopeKey` and a precise `Span`. They are not
redundant.

The scope key is portable across the fact boundary, so the project layer can match
findings to annotations with no source in hand. It is only as fine as a
declaration, and that is sufficient because every project-level rule attaches to a
declaration or a file.

The span is precise and is used for the report, for the line a suppression has
to be written above, and for statement-level annotation matching, which only
ever happens at the module level where spans are available.

Matching is therefore:

| Annotation precision | Matched against | Available at |
|---|---|---|
| `PrecisionFile` | the finding's `ScopeKey` module | every level |
| `PrecisionDecl` | the finding's `ScopeKey` | every level |
| `PrecisionStatement` | span containment | module level only |

## The over-suppression hazard

A declaration-scoped annotation covers the whole declaration, so a second
violation of the same rule added to that declaration later is silently suppressed.
That is the defect banned for bare `[allow]`, arriving through the back door.

The resolution: when one annotation suppresses more than one finding, report it.

```
src/Tool/Resolve.hs:118: [allow:HsOneLetPerBinding] suppresses 2 findings
  Place it on the statement instead, or fix one of them.
```

Not an error, because the coarse placement is sometimes what the author wants. It
is reported so the choice is visible, and it is the mechanism that stops
annotations from quietly absorbing new violations.

## What ghc-lib-parser gives, and what it does not

Comments arrive as exact-print annotations with exact spans. That is the whole of
what should be relied on.

Do not rely on which AST node EPA attaches a comment to. That placement serves
exact-printing, so it answers "where must this be reprinted" rather than "what is
this about", and the two differ exactly where it matters. Take the flat list of
comments with spans, take the declaration list with spans, and compute attachment
with the algorithm above. One predictable function, testable in isolation, shared
by the comment rules and the annotation matcher.

This is also the concrete reason to prefer `ghc-lib-parser` over tree-sitter for
this tier, beyond the general fidelity argument: Haddock style, pragma versus
comment, and export-list boundaries are all things GHC's parser knows exactly.

## Test resources

The case list above is the resource list. `hopinion-gen/test_resources/Comment/`
holds one module per case with a golden attachment table, which is the executable
form of this document:

1. Haddock before a top-level function.
2. Haddock before a signature, plain comment between signature and binding.
3. Comment above a `let` inside a `do`.
4. Comment above a `case` alternative.
5. Trailing comment on a `let` binding.
6. Trailing comment on the last line of a declaration.
7. Comment at the end of a `do` block, attached to nothing below it.
8. Comment separated by a blank line from the declaration below.
9. Comment between two declarations, blank lines on both sides.
10. `-- * Section` inside an export list, on its own line and sharing the line
    with the opening paren.
11. `-- * Section` at column zero between declarations.
12. Comment inside a `where` clause.
13. Block comment `{- -}` before a declaration.
14. Postfix `-- ^` after a record field.
15. Blank `--` line inside a block.
16. Two blocks separated by a Haddock style change.
17. Comment inside a string literal, which is not a comment.
18. `LANGUAGE` pragma, which is not a comment.
19. Comment at the very top of a file, before the module header.
20. Comment at the very end of a file.

Cases 7, 8, 9, 16, 17 and 19 are the ones most likely to be wrong in a first
implementation, and 8 is the one whose behaviour most needs documenting.

## Property tests

- **Ormolu invariance.** Attachment is unchanged by reformatting, for every
  module in the directory. This is the strongest available check that attachment is anchored to
  structure rather than to layout.
- **Totality.** Every comment in every corpus module gets exactly one attachment,
  and no comment is dropped. Run over all 1030 corpus modules, asserting only that
  the count of comments in equals the count of attachments out.
- **Annotate round trip.** For every finding, inserting an annotation at
  the position `annotate` chooses produces an annotation that attaches to and
  suppresses that finding. This closes the loop between the two consumers of
  attachment, and it is the test that would catch the class of bug where the
  report says one thing and the matcher does another.
