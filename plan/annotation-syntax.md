# Annotation syntax

**Decided: `[allow:RuleId] reason`, with PascalCase rule ids that contain no
colon, and a reason that ends where the comment ends.** annotations.md carries
the grammar. This document is the option list it was chosen from, kept because
the measurements in it stay useful and because the rejected options are the
argument for the accepted one.

The suppression syntax was load-bearing enough to settle before the rule count
grew. It is parsed in `Hopinion/Annotation.hs`, it forces one blocking rule in
`Hopinion/Comment.hs`, `annotate` writes it, fixtures pin it, and 155 instances
of it already sit on nix-ci's `hopinion-bootstrap` branch.

## Measured constraints

Not assumed. Run against `marginalia-0.1.0` and `tagref-1.12.1` on a file
carrying every form below.

**marginalia claims** `[check`, `[check:file`, `[check:all`, `[check:tag` and
`[check:ref`. It ignored every other bracket form silently, with no warning
about an unrecognised bracket. That answers the open question annotations.md
listed under "to try out".

**tagref claims** `[tag:` and `[ref:`. It ignored everything else, including
`[allow:CommentDanglingHaddockRef]`, so a rule id ending in `ref` is safe.

**A pragma form costs a GHC warning.** `{-# OK ... #-}` produces
`[-Wunrecognised-pragmas]`, which this build turns into an error. Any pragma
candidate carries "and disable that warning everywhere" with it.

**Relative indentation inside a comment is currently discarded.** `commentBody`
strips each line, so any candidate whose reason is delimited by indentation
needs that changed first. It is a small change, but it is not free.

So the ruled-out space is exactly: anything beginning `[check`, `[tag:` or
`[ref:`, and anything spelled as a pragma. Every candidate below is clear of
all three.

## The three axes

The candidates are whole syntaxes, because that is what has to be lived with,
but they vary along three axes that can be mixed.

**The marker.** What word, and what brackets.

**Where the rule id goes.** Inside the marker, or after it.

**Where the reason stops.** This is the one the implementation forced, and the
one with a defect in the syntax as written today. Under "the reason continues
onto the following comment lines", this:

```haskell
-- [allow:CommentBareTodo] Because of X.
-- TODO something else
foo = ...
```

is one comment. The reason silently becomes `Because of X.\nTODO something
else`, and the TODO stops existing as a comment any rule can see, so it can
neither be found nor suppressed nor weeded. There is no terminator in the
grammar. Candidates below answer this in four different ways: a closing
bracket, indentation, one line only, or a blank marker line.

## Candidates

Each is shown with a two-line reason, because a one-line reason hides the only
hard part.

### 1. Bracket colon, reason after (today)

```haskell
-- [allow:HsLetOverWhere] The guards need to see both bindings, and a let
-- inside each guard would duplicate the lookup.
resolveTarget :: Config -> Text -> Maybe Target
```

What annotations.md proposes and the bootstrap implements. Same bracket-colon
family as marginalia and tagref. **No terminator**, so it carries the defect
above.

### 2. Bracket colon, reason inside the bracket

```haskell
-- [allow:HsLetOverWhere: The guards need to see both bindings, and a let
-- inside each guard would duplicate the lookup.]
resolveTarget :: Config -> Text -> Maybe Target
```

The closing bracket ends the reason, so a comment written directly underneath
stays its own comment. Costs a closing bracket to remember, and a reason
containing `]` needs care. Confirmed to survive both other tools.

### 3. Bracket colon, indented continuation

```haskell
-- [allow:HsLetOverWhere] The guards need to see both bindings,
--   and a let inside each guard would duplicate the lookup.
-- This line is an ordinary comment again.
resolveTarget :: Config -> Text -> Maybe Target
```

Indentation ends the reason. Reads well and needs no closing bracket. Requires
`commentBody` to stop stripping, and makes the reason sensitive to a formatter
that reflows comments.

### 4. Bracket colon, one line only

```haskell
-- [allow:HsLetOverWhere] The guards need both bindings.
resolveTarget :: Config -> Text -> Maybe Target
```

The simplest rule there is: no terminator needed because there is nothing to
terminate. Costs the ability to write a reason longer than about seventy
characters, which for the rules that need judgement is most of them.

### 5. Bracket colon, reason above

```haskell
-- The guards need to see both bindings, and a let inside each guard would
-- duplicate the lookup.
-- [allow:HsLetOverWhere]
resolveTarget :: Config -> Text -> Maybe Target
```

Inverts the design: the marker is bare and the comment above it is the reason.
No terminator problem, because the marker line ends the annotation. The reason
becomes an ordinary comment that every comment rule already reads, which
annotations.md wants anyway. Costs the ability to tell "a comment that happens
to sit above a suppression" from "the reason", which matters when a declaration
has both a Haddock comment and a suppression.

### 6. Different marker word: allow

```haskell
-- [allow:HsLetOverWhere: The guards need to see both bindings, and a let
-- inside each guard would duplicate the lookup.]
```

annotations.md rejected `allow` for being longer. It does say something `ok`
does not: that permission is being granted, rather than a judgement recorded.

### 7. Different marker word: except

```haskell
-- [except:HsLetOverWhere: The guards need to see both bindings.]
```

The most precise of the words, and the longest. Reads as what it is: an
exception to a rule that is otherwise on.

### 8. Different marker word: reviewed

```haskell
-- [reviewed:HsLetOverWhere: The guards need to see both bindings.]
```

Says the review-relevant fact directly. Risks reading as "this code was
reviewed" rather than "this finding was reviewed".

### 9. Bracket space rather than colon

```haskell
-- [ok HsLetOverWhere] The guards need to see both bindings.
```

Slightly easier to read. Leaves the bracket-colon family that the other two
tools established in these repositories, and makes the file-scope form
ambiguous, since `[ok file hs/...]` reads as three words rather than a scope
and an id.

### 10. Doubled brackets

```haskell
-- [[ok HsLetOverWhere]] The guards need to see both bindings.
```

Cannot ever be confused with either other tool, by construction rather than by
measurement, which stays true if marginalia or tagref grow new forms. Noisier
to read and to type.

### 11. Braces

```haskell
-- {ok:HsLetOverWhere} The guards need to see both bindings.
```

Same isolation argument as doubled brackets, less noise. Braces are already
Haskell's comment and record syntax, so it reads oddly inside a comment, and
`{-` immediately after `--` is a shape people misread.

### 12. Uppercase keyword, no brackets

```haskell
-- OK HsLetOverWhere: The guards need to see both bindings, and a let
-- inside each guard would duplicate the lookup.
```

Follows the `TODO`/`FIXME`/`NOTE` convention every editor already highlights.
No bracket family to belong to or clash with. The cost is that it is not
obviously a machine-read token, and `-- OK` in ordinary prose becomes a parse
question rather than a certainty.

### 13. Marker with an explicit scope word

```haskell
-- [allow:file:ProseNoEmdash] This module quotes an external spec verbatim.
-- [allow:decl:HsLetOverWhere] The guards need both bindings.
-- [allow:stmt:HsOneLetPerBinding] These two are one thought.
```

Makes the reach explicit at every site instead of inferring it from where the
comment landed. A reader never has to know the attachment rules to know what a
suppression covers. Costs a word at every site, and it can now disagree with
where the comment actually is, which is a new error to report.

### 14. Rule id after the bracket

```haskell
-- [ok] HsLetOverWhere: The guards need to see both bindings.
```

Keeps the marker fixed and short. But a bare `[allow]` is exactly the shape
annotations.md bans, because it would silently absorb rules added later, and
here it is the normal case rather than the error, so the ban stops being
expressible.

## What each costs to adopt

| | Marker sweep | Parser | `Comment.hs` | nix-ci churn |
|---|---|---|---|---|
| 1 | none | none | none | none |
| 2 | 155 lines | small | none | 155 lines |
| 3 | none | small | stop stripping indentation | none |
| 4 | none | smaller | none | none |
| 5 | 155 lines | rewrite of the matcher | blocking rule inverts | 155 lines |
| 6 to 8 | 155 lines | one string | none | 155 lines |
| 9 to 12 | 155 lines | small | blocking rule retuned | 155 lines |
| 13 | 155 lines | small, plus a disagreement to report | none | 155 lines |
| 14 | 155 lines | small | none | 155 lines |

The sweep is mechanical in every case, since `annotate` can rewrite what
`annotate` wrote.

## What was chosen, and why not the recommendation

The recommendation below was 2. What was chosen is 6 for the marker word and a
fifth answer to the terminator that none of the fourteen carried: the reason
runs to the end of its comment, where a `--` comment is the whole run of `--`
lines and an empty `--` line ends one. Closest to candidate 3, but the
terminator is a line people already write rather than an indentation rule, and
ordinary prose keeps its paragraph breaks because only a suppression is ended
that way.

## Recommendation, as it stood

**2, on the current marker word.** `[allow:RuleId: reason]`.

It keeps everything annotations.md argued for, stays inside the bracket-colon
family the other two tools established, is measured clear of both, and it is
the only candidate that fixes the terminator defect without either capping the
reason at one line or making prose meaningful by its indentation.

Second choice is **3**, if a closing bracket on a paragraph of prose reads
badly enough to be worth making indentation load-bearing.
