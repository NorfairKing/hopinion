# The reusable check builders. Consumable by another flake, which is what makes
# adopting hopinion in a repository an additive change of about fifteen lines.
#
# Every derivation here either produces something or judges it, and only the
# judging one can fail. A derivation that fails takes its output with it, so a
# checker that failed by failing would be a checker whose report you cannot
# read; producing and judging are split so the report survives either way.
{ pkgs, hopinion }:
let
  inherit (pkgs) lib runCommand;
  hie = import ./hie.nix { inherit pkgs; };

  # Every extension a cabal file can name a module through.
  #
  # The preprocessor inputs are here because hopinion has a real answer for
  # them: the module they declare exists and holds no Haskell, so the Haskell
  # rules say nothing about it and it is counted as unread. Filtering them out
  # does not produce that answer, it produces a module the cabal file declares
  # and nothing can find, which the project layer reports as a hole in the facts.
  moduleExtensions = [ ".hs" ".lhs" ".x" ".y" ".hsc" ".chs" ];

  # Only this package's own sources, never the repository root, so that touching
  # an unrelated file invalidates nothing here.
  sourceOf = src: name: lib.cleanSourceWith {
    name = "${name}-source";
    src = src + "/${name}";
    filter = path: type:
      type == "directory"
      || lib.hasSuffix ".cabal" path
      || builtins.any (ext: lib.hasSuffix ext path) moduleExtensions;
  };

  # A package's sources as a directory.
  #
  # A package set holds them either as one or as the sdist tarball that building
  # from an sdist replaces them with, and which of the two is a property of how
  # the set was built rather than anything hopinion should know about.
  sourceDirOf = name: src: runCommand "${name}-hopinion-sources" { } ''
    if [ -d ${src} ]
    then ln -s ${src} $out
    else
      mkdir -p $out
      tar -xzf ${src} -C $out --strip-components=1
    fi
  '';

  # One --hie-directory per component tree, expanded at build time because the
  # components a package has are in its cabal file rather than in anything Nix
  # read. A package's hie output holds one tree per component: see hie.nix for
  # why they are not merged.
  hieArguments = roots: ''
    hieArgs=""
    for root in ${lib.concatStringsSep " " roots}
    do
      for tree in "$root"/*
      do
        if [ -d "$tree" ]
        then hieArgs="$hieArgs --hie-directory $tree"
        fi
      done
    done
  '';

  # The executable these builders run.
  #
  # A path rather than a package, so a repository that has written rules of its
  # own points at its own binary: one that calls `hopinionWith`. Nothing here
  # cares which it is, only that all three derivations of a check run the same
  # one, because they are three processes over one set of facts.
  defaultTool = "${hopinion}/bin/hopinion";

  # The command, with the rules this repository has decided against.
  #
  # Passed to every derivation rather than to the project one alone. The three
  # have to agree: a suppression for a rule the package run has and the project
  # run does not is what the project layer refuses, by design, so disabling a
  # rule in one place and not the other would fail the check rather than shrink
  # it.
  toolCall = { tool ? defaultTool, disabledRules ? [ ] }:
    lib.concatStringsSep " " ([ tool ] ++ map (r: "--disable-rule ${r}") disabledRules);

  # One derivation per package, producing both halves at once: the findings its
  # own modules already yielded, and the facts the rules that can see further
  # asked to carry. There is no separate facts-only build, because this one
  # succeeds whatever it found.
  packageOutputFor = { name, src, hieRoots ? [ ], tool ? defaultTool, disabledRules ? [ ] }:
    runCommand "${name}-hopinion" { } ''
      ${hieArguments hieRoots}
      ${toolCall { inherit tool disabledRules; }} package \
        --root ${src} \
        --rel-prefix ${name} \
        $hieArgs \
        --out $out \
        ${src}
    '';

  packageOutput = src: name: packageOutputFor {
    inherit name;
    src = sourceOf src name;
  };

  # The sources are passed as well as the packages, so that a project finding is
  # shown against the code like every other finding. That costs nothing in
  # rebuilds: a package's output already changes whenever its sources do, so
  # this derivation was already rerun exactly as often.
  #
  # The expected package list is passed explicitly, so a missing package is a
  # loud failure rather than a silently smaller check.
  # The artifacts of every package, because a project rule sees every module and
  # this process has none of the source the package runs read. Without them the
  # project phase would answer a question the package phase answered differently,
  # which is exactly the disagreement the split is asserted not to have.
  projectOutputFor = { subjects, tool ? defaultTool, disabledRules ? [ ] }:
    runCommand "hopinion-project" { } ''
      ${hieArguments (lib.concatMap (s: s.hieRoots or [ ]) subjects)}
      ${toolCall { inherit tool disabledRules; }} project \
        ${lib.concatMapStringsSep " " (s: "--package ${packageOutputFor (s // { inherit tool disabledRules; })}") subjects} \
        ${lib.concatMapStringsSep " " (s: "--source ${s.name}=${s.src}") subjects} \
        $hieArgs \
        --expect-packages ${lib.concatStringsSep "," (map (s: s.name) subjects)} \
        --out $out
    '';

  projectOutput = src: packages:
    projectOutputFor { subjects = map (n: { name = n; src = sourceOf src n; }) packages; };

  # The only derivation that can fail, and it holds no work of its own: what it
  # reads is already built and already readable.
  #
  # The same tool that produced the reports, so a check is made of one
  # executable. Judging needs no rules, since it reads a report rather than the
  # code, but a repository running an executable of its own should not have that
  # executable's reports read back by a different one.
  judge = { name, outputs, tool ? defaultTool }: runCommand name { } ''
    ${tool} judge ${lib.concatStringsSep " " outputs}
    touch $out
  '';

  # One derivation over packages already reduced to a name, a source and
  # whatever artifacts there are.
  #
  # What it produces is the project report, and what it depends on is the judge
  # that reads it, so building this both fails on a finding and leaves the
  # report where a person can read it. The per-package outputs are underneath,
  # pulled in by the project one, which is why changing a single package
  # rebuilds three derivations rather than all of them.
  checkOver = { name, subjects, tool ? defaultTool, disabledRules ? [ ] }:
    let report = projectOutputFor { inherit subjects tool disabledRules; };
    in
    runCommand name
      {
        buildInputs = [ (judge { name = "${name}-judge"; outputs = [ report ]; inherit tool; }) ];
      } ''
      ln -s ${report} $out
    '';
in
{
  # The pieces are exposed as well as the whole, so that the end to end tests
  # can drive them into their failing cases. A builder nothing can make fail on
  # purpose is a builder nobody has watched fail.
  inherit sourceOf sourceDirOf packageOutput packageOutputFor projectOutput projectOutputFor judge checkOver hieArguments;

  # The collection half, which the end to end tests drive directly. The three
  # transforms it composes stay inside hie.nix: they exist to build a package a
  # second way, and nothing outside has wanted one on its own.
  inherit (hie) addHieOutput;

  # makeHopinionCheck { src = ./.; } is what a consuming flake calls, and one
  # derivation is what it gets. Building it fails if the repository has anything
  # to answer for, and succeeds with the report at its output otherwise.
  #
  # The package set is not optional, and that is the point. What a rule can tell
  # about a module that generates code depends on having the compiler's answer
  # about that module, and a rule that abstains is a rule that ran and said
  # nothing. Asking for the set here is what makes every run of these builders a
  # run with the answers in hand.
  #
  # Both halves come from one place. The repository's own tree is what hopinion
  # reads, so that a finding's path is the path its reader has, and the same
  # package built with @-fwrite-ide-info@ is what says what a splice generated.
  # Taking the second from the set that built the code is what makes the reader
  # and the compiler that wrote the files agree on a version by construction.
  #
  # `packages` is named rather than discovered. A directory holding a .cabal file
  # is not the same thing as a package this repository wants checked: test
  # resources are little repositories of their own, and a discovery that walked
  # far enough to find a nested package would find those too. The list also has
  # to agree with the package set, since each name is looked up in it, so naming
  # it once is naming it where it is already needed. A package left off is then a
  # decision somebody wrote down rather than a directory a walk did not reach.
  #
  # The cost is that a check waits for a build, including of the test code, which
  # cabal does not compile unless it is told to and which is where an obligation
  # is met. Nothing here wants the code, so that build is unoptimised and the
  # tests are compiled without being run.
  makeHopinionCheck =
    { name ? "hopinion"
    , src
    , packages
    , haskellPackages ? pkgs.haskellPackages
    , disabledRules ? [ ]
    , tool ? defaultTool
    }:
    let
      built = hie.withArtifacts { inherit haskellPackages packages; };
    in
    checkOver {
      inherit name tool disabledRules;
      subjects = map
        (n: {
          name = n;
          src = sourceOf src n;
          hieRoots = [ built.${n}.hie ];
        })
        packages;
    };
}
