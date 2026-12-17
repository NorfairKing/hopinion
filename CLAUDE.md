# hopinion

Static analysis that mechanically enforces Haskell code review standards.
Read README.md before doing anything here.

## "Add a rule"

A rule in this repository is a `Rule` value, never a line of prose. Adding one
means a check under `hopinion-rules/src/Hopinion/Check/`, with a `why.txt` and a
`fix.txt` beside its `Rule.hs`, an entry in `Hopinion.Rule.Registry`, and a good
and a bad resource under `hopinion-gen/test_resources/Rule/<RuleId>/`. A
request to add a rule is never a request to edit a style guide, this file, or
the user's global configuration.

A rule is written the way a repository outside this one would write it, so it
never changes the `hopinion` package. A fact only that rule reads goes in an
`Extract.hs` beside it, read from the `ParsedModule` its check is handed. A
rule that wants every node of one type, wherever it is, is a
`ModuleCheckOverNodes` and is handed them, never a `listify` over the module,
so that the module is walked once however many rules there are. What
the compiler wrote down comes from `compiledModuleOf` and
`compiledInterfaceOf`. If a rule seems to need a change to the core, that is a
missing extension point, and it is fixed in the core for every rule before the
rule is written.

A rule about the repository's own files rather than its code, such as a tool's
configuration, is a `RuleImplRepository` under `Check/Repository/`. It reads
files with `readRepositoryFile` and returns `RepositoryFinding`s, which no
suppression reaches. Its good and bad resources are plain directories, run
over directly, so they need no package.

`fix.txt` is what a finding shows: strict instructions, one sentence per line,
exact enough that an agent following them gets it right. Reasons and examples
of why go in `why.txt`, which only `explain` shows.
Keep both terse: the instruction itself, such as "Rename to `pointX`.", with
no hedges, no restating the finding, and no reasons in the fix; `why.txt` is
one or two sentences. A rule that knows which
of the cases in its `fix.txt` a finding is gives that finding the one
instruction for it in `findingFix`, which is shown instead; `fix.txt` is still
required, for `explain` and for findings without one. A `RepositoryFinding`
does not carry a fix of its own yet.

A rule that ships also has to hold here: `nix flake check` runs hopinion on
hopinion, so a new rule means fixing everything it finds in this repository.

## Feedback loops

1. `cabal build all`
2. `cabal test hopinion-gen --test-options='--ai-executor'`
3. `pre-commit run -a`
4. `nix flake check`

They run in the dev shell, so `nix develop --command ...` when direnv is not
loaded. New files have to be `git add`ed before `nix flake check`, which reads
the git tree rather than the working tree.
