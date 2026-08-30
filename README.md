# hopinion

> This is not the law, just my hopinion.

Static analysis that mechanically enforces the Haskell code review standards:
the comment, style, testing and process guides.

## Adding the check to your project

An overlay and one derivation. Building it fails if the repository has anything
to answer for, and leaves the report at its output either way.

```nix
{
  inputs.hopinion.url = "github:NorfairKing/hopinion";
  inputs.hopinion.flake = false;

  outputs = { self, nixpkgs, hopinion }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs {
        inherit system;
        overlays = [
          # Yours, so that pkgs.haskellPackages is the set that builds this
          # repository, and then this one.
          self.overlays.default
          (import (hopinion + "/nix/overlay.nix"))
        ];
      };
    in
    {
      checks.${system}.hopinion = pkgs.hopinion.makeHopinionCheck {
        src = ./.;
        packages = [ "your-package" "your-package-gen" ];
      };
    };
}
```

The package set comes from the overlay, which is what makes it the set that
builds your code. That matters: what a rule can tell about a module which
generates code depends on having what the compiler wrote down about that module,
so the builders take the `.hie` files from the same set that compiled it, and
reader and compiler agree on a version by construction.

`packages` is named rather than discovered: a directory with a `.cabal` file in
it is not the same thing as a package you want checked, and each name is looked
up in the package set anyway. Pass `haskellPackages` to check against a different
set, and `name` to call the derivation something else.

## Turning a rule off

`hopinion.yaml`, at the repository root:

```yaml
disabled-rules:
  - CommentBareTodo
```

A file rather than a flag, and no flag anywhere: `hopinion check` in a
development shell reads the same file the check builders hand to every
derivation, so the cheapest feedback loop and the slowest cannot disagree about
which rules they ran.

A rule that is off does not run, and every `[allow:]` for it is reported so it
goes with the rule rather than sitting there. `hopinion list-rules` says which
rules run and which are off.

## Adding a rule of your own

Rule ids are open, so a rule you write is a rule like any other. Write an
executable that hands `hopinionWith` the rules you want, and point the check at
it:

```haskell
module Main (main) where

import Hopinion (hopinionWith)
import Hopinion.Rule.Registry (builtinRules)

main :: IO ()
main = hopinionWith (builtinRules ++ [myRule])
```

```nix
pkgs.hopinion.makeHopinionCheck {
  src = ./.;
  packages = [ "your-package" ];
  exe = yourTool;
}
```

`Hopinion.Rule` is what a rule is: an id, the sentence it asks for, why it asks,
and a check at one of the three levels. `hopinion-gen`'s `Hopinion.Rule.Gen` has
a worked one, and `nix/e2e.nix` drives both of these through the derivations.

Two rules by one id is refused when the set is built, since an id is what a
suppression names.

A finding is suppressed where it is, with a reason:

```haskell
-- [allow:CommentBareTodo] Tracked in FOO-412, which is where the decision is.
```

A suppression that stops answering for a finding fails the check in its own
right, so they cannot accumulate silently. `hopinion explain <RuleId>` says what
a rule wants and why.

## License

AGPL-3.0-or-later. Everyone can use, modify and contribute. Nobody can make a
proprietary product out of it: if you modify hopinion and distribute it, or
serve it over a network, you have to share your changes under the same terms.
