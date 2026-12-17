# hopinion

> This is not the law, just my hopinion.

Static analysis that mechanically enforces Haskell code review standards: the
comment, style and testing guides.

## Adding the check to a flake

Take the overlay, and one derivation checks the whole repository:

```nix
{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs?ref=nixos-25.05";
    hopinion.url = "github:NorfairKing/hopinion";
    hopinion.flake = false;
  };

  outputs = { nixpkgs, hopinion, ... }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs {
        inherit system;
        overlays = [ (import (hopinion + "/nix/overlay.nix")) ];
      };
    in
    {
      checks.${system}.hopinion = pkgs.hopinion.makeHopinionCheck {
        src = ./.;
        packages = [ "foobar" "foobar-gen" ];
      };
    };
}
```

## Adding rules of your own

A rule is a `Rule` value from `hopinion`. Write it in a library of your
own that depends on `hopinion` and `hopinion-rules`, together with a function
that runs them:

```haskell
myHopinion :: IO ()
myHopinion = hopinionWith (builtinRules ++ [myRule])
```

To choose which functions `HsShowTypeApplication` asks a type application of,
pass the rules through `withShowFunctions` from
`Hopinion.Check.Hs.ShowTypeApplication.Rule`.

Give that library an executable whose `main` is `myHopinion` and nothing
else, which is what hopinion's own `HsAppOnlyMain` rule asks of it.

Pass that executable to `makeHopinionCheck` as `exe`.
The rules hopinion ships are written against the same API, so a rule never
needs a change to hopinion itself. A module rule is handed each module's parse
tree, and a package or project rule can ask for each module's `.hie` and `.hi`
contents. Each of those is read once, however many rules ask.
A repository rule reads the repository's files by path, such as the
configuration of the tools it is checked with, and runs in a derivation of its
own over the whole tree.
What it finds is in no module, so no suppression reaches it: a repository that
decides against such a rule turns it off in `hopinion.yaml`.
A file git does not track is not in a flake's source, so such a rule does not
see it under Nix.
A module rule that wants every node of one type, such as every expression, is a
`ModuleCheckOverNodes` and is handed them from one walk of the module shared by
every rule, rather than walking the tree itself.
A package or project rule that wants them for what it writes out of each module
asks the same way, with a `ModuleCarryOverNodes`.
