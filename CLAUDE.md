# hopinion

Static analysis that enforces the code review standards. Read README.md, then
`plan/bootstrap.md` for what the current shape came from.

## Feedback loops

In order of increasing coverage and cost. Use the first that fails.

1. `nix develop --command cabal build all --enable-tests`
2. `nix develop --command cabal test hopinion-test --test-options="--ai-executor"`
3. `nix flake check`
4. `scripts/corpus-run.sh`, which runs the built tool over the real repositories.
   Every number it prints is either explained in `plan/corpus.md` or it is a bug.

When timing a `nix build`, pass `--post-build-hook true` and `--no-substitute`.
Without the first the cache upload is counted as build time, which is seconds;
without the second Nix substitutes what an earlier run uploaded and times a
download. Salt the derivation name to be sure a timed run is a real build.

`./plan/scripts/check-plan.sh` after editing anything under `plan/`. When it
fails, fix the documents rather than the check.

Test resources live under `hopinion-gen/test_resources/`, one directory per
spec: `test_resources/Comment` belongs to `Hopinion.CommentSpec`, and
`Hopinion.TestResourcesSpec` asserts that correspondence in both directions, so
nothing sits there unread. They encode exact layouts and deliberately broken
code, so no formatter or generator may touch them; the flake excludes them from
ormolu, hpack and cabal2nix, and from hlint.
