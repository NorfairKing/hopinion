# Suppression annotations

Every rule is on by default. There is no way to switch a rule off for a project,
a directory, or a glob. The only escape is an annotation at the site of the
finding, and it must say why.

## Grammar

```
annotation  = marker , [ ":file" ] , ":" , rule-id , "]" , reason
marker      = "[allow"
rule-id     = as in rule-triage.md, PascalCase, exact match, no colon
reason      = non-empty prose, running to the end of its comment
```

The marker must be the first thing in the comment, after the comment prefix and
optional whitespace. Prose that happens to contain the marker mid-sentence is
not a suppression.

```haskell
-- [allow:HsLetOverWhere] The guards need to see both bindings.
resolveTarget :: Config -> Text -> Maybe Target
```

A `--` comment is the run of `--` lines, so a reason simply continues onto
them. An empty `--` line ends the comment, which is how a reason is separated
from a comment that follows it:

```haskell
-- [allow:HsLetOverWhere] The guards need to see both bindings, and a let
-- inside each guard would duplicate the lookup.
--
-- An ordinary comment again, which every rule can still see.
resolveTarget :: Config -> Text -> Maybe Target
```

`[allow:...]` does not collide with marginalia (`[check]`, `[check:file]`,
`[check:all p]`, `[check:tag n]`, `[check:ref n]`) or with tagref (`[tag:n]`,
`[ref:n]`), and it reads in the same bracket-colon family as both.

Alternatives considered are in annotation-syntax.md, along with the measurement
that neither other tool notices this form. `[allow:...]` says the
review-relevant thing: permission was granted, by someone, for a reason.

Rules to hold:

- **One rule per annotation.** No comma lists. Two rules at one site means two
  annotations, because the reasons differ.
- **The rule id is mandatory, and PascalCase.** A bare `[allow]` is the exact
  shape of the bare TODO the standards ban, and it would silently absorb rules
  added later. No rule id contains a colon, so the bracket can grow a second
  colon-separated field later without the id ever being where the ambiguity
  lands.
- **An unknown rule id is an error.** This catches typos and rule renames.
- **The reason is mandatory.** A suppression with no reason is a config
  exception with extra steps.
- **Not inside Haddock.** A marker in a `-- |` or `-- ^` comment is an error,
  because a suppression has no business in generated documentation.
- **The reason runs to the end of its comment.** The marker starts a comment,
  so a suppression written under the comment it is about is not swallowed into
  it. An empty `--` line ends one, so a reason has a terminator and the comment
  written under a suppression stays a comment that rules can still see. Only a
  suppression is ended that way: ordinary prose keeps its paragraph breaks.

## Attachment

A finding is `(rule-id, primary location, scope key)`. An annotation suppresses a
finding when the rule ids match and the annotation resolves to the same scope
key. Attachment is by declaration, not by line, so it survives ormolu, renames,
and reordering within a declaration:

| Annotation position | Scope |
|---|---|
| Above a top-level declaration | That declaration and everything inside it |
| Above a statement or binding inside a declaration | That statement |
| Trailing on the same line | The statement on that line |
| `[allow:file:RuleId]` anywhere in the file | The whole file |

Position-attachment is acceptable here even though comments.md bans positional
prose, because the tool re-derives the attachment on every run. It cannot go
stale silently. Marginalia's `[check]` already works this way.

Three cases need saying explicitly, because they are the ones where "annotate at
the finding" is not obvious:

**Obligation findings** fire because code is missing, so there is no offending
line. The annotation goes at the source of the obligation, which is also where
the finding should be reported:

```haskell
instance ToJSON InternalCursor where
  -- [allow:TestJsonSpecPerJsonType] This never crosses a process boundary,
  -- it only exists for the debug endpoint's pretty printer.
```

**Layout and cabal findings** are annotated in the file they are about, using
that file's comment syntax. The tool needs a per-filetype comment prefix table,
which is the same thing marginalia solved with `comments for <pattern>:`.

```yaml
# [allow:HsTestSuiteNaming] Renaming this suite would break the deploy job that
# calls it by name. Tracked in FOO-412.
tests:
  foo-tests:
```

**Repo-level findings** (`HsStackYamlAtRoot`, and only a handful like it)
have the repository itself as their subject. Their annotations live as comments
in the tool's own config file, which is the only place a suppression is not
adjacent to the code it concerns.

There is deliberately no pattern or glob form. `[allow:all src/legacy/**:RuleId]`
would be an exception list wearing an annotation's clothes.

## The keystone: an unused annotation is an error

An `[allow:...]` that suppresses nothing gets reported and fails, exactly like a
violation.

This is what makes on-by-default plus unlimited local escapes safe. Suppressions
cannot accumulate silently: the moment the code is fixed, the rule is renamed, or
the surrounding code moves such that the annotation no longer attaches, the tool
says so. It is weeder's argument applied to exceptions rather than to code, and
it is the mechanical version of "avoid adding exceptions to `weeder.toml`".

It also means a suppression is never load-bearing in a way a reviewer cannot
see. Every one has a location, a reason, and a `git blame`.

## What annotations do not cover

Some rules need parameters, and a parameter is not an exception. Keeping these
separate is what lets on-by-default survive contact with a config file.

| Rule | Parameter |
|---|---|
| `HsFewExtensions` | The allowed extension set |
| `HsInstancePriorityOrder` | The priority list (`Validity`, `NFData`, rest) |
| `HsPreferredLibraries` | The denylist of alternatives |
| The obligation engine | Class set to required combinator table |
| Every tier | Per-filetype comment prefixes |
| `CommentOneSentencePerLine` | The abbreviation exclusion list |

Config carries parameters and repo-level annotations. It carries no rule on/off
switches, no path exclusions, and no baseline counts.

## What this replaces

The three severity tiers I proposed earlier collapse into one. Every finding
fails; the only question is whether you fix it or annotate it. So `error`,
`warn` and `ratchet` stop being runtime settings and become a **pre-ship gate**
on each check, recorded in rule-triage.md as the check's confidence class:

- `error`: expected to reach zero false positives on the repo corpus. Ship
  freely.
- `warn`: needs judgement, so expect a population of annotations. Ship only once
  the false positive rate is low enough that annotating the residue is honest
  rather than noise.
- `ratchet`: high finding volume at adoption. Ship with `--annotate` (below) and
  count the population down.

A check that cannot meet its gate does not ship at all, rather than shipping in
a quieter mode. `CommentRestatesCode` is the one to watch: a codebase littered
with `[allow:CommentRestatesCode]` is worse than the findings it suppresses.

The baseline file idea is dead, and good. An auto-inserted annotation is a diff
you review once, with a location and a blame line, where a baseline count is
invisible and unattributable.

## Adoption

`--annotate` inserts a suppression for every current finding, with the reason
`pre-existing at adoption`. That reason is truthful, greppable, and countable,
so the adoption debt per package is a number the tool can report and that can
only be paid down. This is the ratchet, expressed in the code instead of in a
side file.

Two properties worth keeping: `--annotate` never touches a finding that already
has an annotation, and the generated reason is a fixed string so that a
meta-check can distinguish adoption debt from a considered exception.

## Every finding prints its annotation

A requirement, not a nicety. Whether this mechanism gets used at all depends on
whether the annotation is in front of the reader at the moment they decide to
suppress, so every finding prints the exact line to paste, at the right indent,
with the reason left blank:

```
src/Tool/Resolve.hs:118:1: hs/let-over-where
  A where clause here; prefer a let binding.
  To suppress, put this above the declaration and say why:
    -- [allow:HsLetOverWhere]
```

Nobody should have to look up a rule id, and a rule id that has to be remembered
will be guessed wrong.

## Interaction with the comment rules

The tool's own comment checks will read these annotations, since they are
comments. The split:

- The marker token itself is invisible to the comment checks. No
  `CommentDanglingName` complaint about a rule id.
- The reason is ordinary prose and every comment rule applies to it:
  `CommentOneSentencePerLine`, `CommentWrap80`, `ProseNoEmdash`, `ProseNoVerifyWord`,
  `CommentPositionalReference`.

So a suppression reason is held to the same standard as every other comment,
which is the right outcome and needs no special casing beyond hiding the marker.

## To try out

- That marginalia ignores `[allow:...]` cleanly rather than warning about an
  unrecognised bracket form.
- That a trailing same-line annotation survives ormolu, since ormolu may move a
  trailing comment relative to the statement it follows. If it does not, drop
  the trailing form and require the annotation above.

## Open questions

1. Whether an empty-ish reason should be rejected beyond non-empty. A minimum
   word count would stop `[allow:HsLetOverWhere] fine`, at the cost of being annoying. My
   inclination is to require only non-empty and let review catch weak reasons,
   the same way review catches a weak comment.
2. Whether the file-scope form should be required to appear at the top of the
   file. Recommending it is probably enough.
3. Whether a rule can opt out of being suppressible at all. `ProseNoEmdash`
   has no legitimate exception, and `[allow:ProseNoEmdash]` is more absurd than
   just fixing the character. I lean toward no exemptions, on the grounds that a
   rule with no escape hatch is a rule that will eventually be wrong in a way
   nobody can route around.
