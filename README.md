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
      checks.${system}.hopinion = pkgs.hopinion.makeHopinionCheck { src = ./.; };
    };
}
```

The package set comes from the overlay, which is what makes it the set that
builds your code. That matters: what a rule can tell about a module which
generates code depends on having what the compiler wrote down about that module,
so the builders take the `.hie` files from the same set that compiled it, and
reader and compiler agree on a version by construction.

Every package with a `.cabal` file is found by walking `src`. Pass `packages` to
name them instead, `haskellPackages` to check against a different set, and `name`
to call the derivation something else.

A finding is suppressed where it is, with a reason:

```haskell
-- [allow:CommentBareTodo] Tracked in FOO-412, which is where the decision is.
```

A suppression that stops answering for a finding fails the check in its own
right, so they cannot accumulate silently. `hopinion explain <RuleId>` says what
a rule wants and why.
