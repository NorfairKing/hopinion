# hopinion

> This is not the law, just my hopinion.

Static analysis that mechanically enforces Haskell code review standards: the
comment, style and testing guides.

Every rule is on by default and every finding can be refused where it is, which
is the whole design. A repository adopting hopinion does not tune a
configuration until the noise stops; it either fixes the code, writes down why
this one is deliberate, or decides the rule is not for it.

## The rules it ships

| Rule | Sees | Asks for |
|---|---|---|
| `CommentBareTodo` | `module` | A TODO carries an issue reference or a URL |
| `HsNoCustomShowRead` | `module` | `Show` and `Read` are derived, not written |
| `HsNoFilePath` | `module` | A path is a `Path`, not a `FilePath` |
| `HsGenValidInGenPackage` | `package` | A `GenValid` instance lives in the gen package |
| `TestGenValidSpecPerGenValid` | `project` | Every `GenValid` instance has a `genValidSpec` |

`scripts/check-readme.sh` holds that table to what the tool actually runs, so a
rule added or removed fails the build until this file says so too.

What a rule sees is how far it can look: one module, one package's modules
together, or every package at once. A rule sees the least it can, because that
is what decides whether it can run in an editor or only in a whole-project
build.

`hopinion list-rules` prints the same list, and `hopinion explain <RuleId>` says
what a rule asks for and why, which is the same text a finding carries.

Every rule fails the run. There is no severity to set: a repository that does
not want a rule's findings turns the rule off, rather than asking for a quieter
kind of failure.

## Running it

```
hopinion check .          # the whole repository
hopinion module Foo.hs    # one file, for an editor or a hook
```

`check` exits non-zero when it has something to say. It reads the repository's
cabal files to find packages and modules, so it needs no build and no compiler.

## Adopting it in a flake

`nix/checks.nix` exports `makeHopinionCheck`, which is what a consuming flake
calls:

```nix
hopinion = pkgs.hopinion.makeHopinionCheck {
  src = ./.;
  packages = builtins.attrNames pkgs.haskellPackages.myPackages;
  haskellPackages = pkgs.haskellPackages;
};
```

That builds one derivation per package, one that merges their facts, and one
that judges the result. Only the judging one fails, so the report survives a
failing run and can be read out of the store.

Changing one package rebuilds that package's facts, the merge and the judge. A
package other packages depend on rebuilds theirs too, so the split makes a leaf
cheap rather than making every change cheap.

## Refusing a finding

Above the code it is about, saying why:

```haskell
-- [allow:HsNoCustomShowRead] The secret must not reach a log line.
instance Show Token where
  show _ = "<token>"
```

A suppression that answers for nothing is an error in its own right: one that
outlived its finding, names a rule nothing answers to, or has no reason fails
the run. That is what makes on-by-default safe, and it is why there is no file
of exceptions that nobody reads.

## Turning a rule off

`hopinion.yaml` at the repository root:

```yaml
disabled-rules:
  - HsNoFilePath
```

One file rather than a flag, so the development loop and CI cannot disagree
about which rules they ran. Every way of getting it wrong is refused rather than
ignored, because each reads as a rule turned off and behaves as a rule still
running.

Turning a rule off is for a standard a repository has not adopted yet. For code
that is deliberately an exception, write the suppression instead: it says which
line is deliberate, where a disabled rule says nothing about any of them.
