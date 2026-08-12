# hopinion

> This is not the law, just my hopinion.

Static analysis that mechanically enforces the Haskell code review standards:
the comment, style, testing and process guides.

## Adding the check to your project

One derivation. Building it fails if the repository has anything to answer for,
and leaves the report at its output either way.

```nix
{
  inputs.hopinion.url = "github:NorfairKing/hopinion";

  outputs = { self, nixpkgs, hopinion }:
    let system = "x86_64-linux";
        pkgs = import nixpkgs { inherit system; };
    in {
      checks.${system}.hopinion = hopinion.lib.${system}.makeHopinionCheck {
        src = ./.;
        inherit (pkgs) haskellPackages;
      };
    };
}
```

`src` is the repository. `haskellPackages` is the set that builds it, and it is
not optional: what a rule can tell about a module that generates code depends on
having what the compiler wrote down about that module, so the builders take the
`.hie` files from the same set that built the code. That is also what makes the
reader and the compiler agree on a version by construction.

Every package with a `.cabal` file is found by walking `src`. Pass `packages` to
name them instead, and `name` to call the derivation something else.

A finding is suppressed where it is, with a reason:

```haskell
-- [allow:CommentBareTodo] Tracked in FOO-412, which is where the decision is.
```

A suppression that stops answering for a finding fails the check in its own
right, so they cannot accumulate silently. `hopinion explain <RuleId>` says what
a rule wants and why.
