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
  # A package, so a repository that has written rules of its own passes its own
  # one: an executable that calls `hopinionWith`. Accepts a bare path too, since
  # that is what the derivations below interpolate and what a caller with no
  # package to hand can supply.
  #
  # Which executable matters only in that all three derivations of a check run
  # the same one, because they are three processes over one set of facts.
  exeOf = p: if builtins.isString p then p else lib.getExe p;

  # Where the repository says which rules it has decided against.
  #
  # Passed as a path rather than read here and passed as flags, so that one
  # parser reads it. Two parsers for one file is two things to disagree, and
  # this file exists precisely so that the development loop and the derivations
  # cannot disagree about which rules run.
  #
  # Each package derivation is handed one package's subtree, where a file at the
  # repository root is not, which is why it has to be named rather than found.
  choicesArgument = choices:
    if choices == null then "" else "--hopinion-file ${choices}";

  toolCall = { exe, choices }:
    lib.concatStringsSep " " [ (exeOf exe) (choicesArgument choices) ];

  # One derivation per package, producing both halves at once: the findings its
  # own modules already yielded, and the facts the rules that can see further
  # asked to carry. There is no separate facts-only build, because this one
  # succeeds whatever it found.
  packageOutputFor = { name, src, hieRoots ? [ ], exe ? hopinion, choices ? null }:
    runCommand "${name}-hopinion" { } ''
      ${hieArguments hieRoots}
      ${toolCall { inherit exe choices; }} package \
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
  projectOutputFor = { subjects, exe ? hopinion, choices ? null }:
    runCommand "hopinion-project" { } ''
      ${hieArguments (lib.concatMap (s: s.hieRoots or [ ]) subjects)}
      ${toolCall { inherit exe choices; }} project \
        ${lib.concatMapStringsSep " " (s: "--package ${packageOutputFor (s // { inherit exe choices; })}") subjects} \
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
  judge = { name, outputs, exe ? hopinion }: runCommand name { } ''
    ${exeOf exe} judge ${lib.concatStringsSep " " outputs}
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
  checkOver = { name, subjects, exe ? hopinion, choices ? null }:
    let report = projectOutputFor { inherit subjects exe choices; };
    in
    runCommand name
      {
        buildInputs = [ (judge { name = "${name}-judge"; outputs = [ report ]; inherit exe; }) ];
      } ''
      ln -s ${report} $out
    '';
  # Everything a name in `packages` has to be, said before anything is built.
  #
  # These are the two things a caller can get wrong, and both used to say
  # `attribute 'X' missing` with no mention of hopinion, of which list the name
  # came from, or of which of the two lookups failed. A name is used as a
  # directory under `src` and as an attribute of the package set, and knowing
  # which one it failed is most of knowing what to type instead.
  #
  # At evaluation, so the answer arrives in seconds rather than after a build.
  assertPackagesResolve = { src, packages, haskellPackages }:
    let
      cabalDirectoriesIn = dir:
        let entries = builtins.readDir dir;
        in builtins.filter
          (n:
            entries.${n} == "directory"
            && builtins.any (lib.hasSuffix ".cabal")
              (builtins.attrNames (builtins.readDir (dir + "/${n}"))))
          (builtins.attrNames entries);

      present = cabalDirectoriesIn src;
      missingDirectory = builtins.filter (n: !(builtins.pathExists (src + "/${n}"))) packages;
      missingAttribute = builtins.filter (n: !(haskellPackages ? ${n})) packages;

      # A name is much more often mistyped than invented, so the names that are
      # nearly it are worth more than the whole list of what exists.
      nearly = n: builtins.filter (p: lib.strings.levenshteinAtMost 3 n p) present;

      unlines = xs: lib.concatStringsSep "\n" xs;
    in
    if packages == [ ]
    then
      throw ''
        hopinion: makeHopinionCheck was given no packages.
        A check over nothing passes without having checked anything, so it is
        refused. Name the packages to check, as they are called both as
        directories under ${toString src} and in the package set.
        Directories there that hold a .cabal file: ${lib.concatStringsSep " " present}
      ''
    else if missingDirectory != [ ]
    then
      throw ''
        hopinion: makeHopinionCheck was given package names with no directory under ${toString src}.
        ${unlines (map (n: "  ${n}${lib.optionalString (nearly n != [ ]) ", did you mean: ${lib.concatStringsSep ", " (nearly n)}"}") missingDirectory)}
        Every directory there that holds a .cabal file: ${lib.concatStringsSep " " present}
      ''
    else if missingAttribute != [ ]
    then
      throw ''
        hopinion: makeHopinionCheck was given package names that are not in the package set.
        ${unlines (map (n: "  ${n}") missingAttribute)}
        Each name is looked up in `haskellPackages` as well as used as a
        directory, because the check needs what the compiler wrote down about
        that package and only the set that builds it has that. Pass the set that
        builds this repository, or leave the name out.
      ''
    else null;
in
{
  # makeHopinionCheck is the one to call, and checkOver is the way out when a
  # repository's layout is not one it can describe. Everything else is how those
  # two are built and how the end to end tests drive them into their failing
  # cases, which is not a promise to anybody.
  internals = {
    inherit sourceOf sourceDirOf packageOutput packageOutputFor projectOutput projectOutputFor judge hieArguments exeOf;
    inherit (hie) addHieOutput;
  };

  # The way out. A repository whose packages are not one directory each under
  # one root describes its subjects itself and calls this; everything
  # makeHopinionCheck does is work out what to pass here.
  inherit checkOver;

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
  #
  # Which rules run is not an argument here and is not an argument anywhere: a
  # repository writes that in `hopinion.yaml` at its root, where `hopinion
  # check` in a development shell reads it too, so the cheapest feedback loop
  # and the slowest cannot disagree about which rules they ran. This finds the
  # file and hands each derivation its path, because a package derivation is
  # given one package's subtree and the repository root is not in it. Nothing
  # here reads what the file says.
  makeHopinionCheck =
    { name ? "hopinion"
    , src
    , packages
    , haskellPackages ? pkgs.haskellPackages
    , exe ? hopinion
    }:
    let
      resolves = assertPackagesResolve { inherit src packages haskellPackages; };
      built = hie.withArtifacts { inherit haskellPackages packages; };
      choicesAt = src + "/hopinion.yaml";
    in
    lib.seq resolves (checkOver {
      inherit name exe;
      choices = if builtins.pathExists choicesAt then choicesAt else null;
      subjects = map
        (n: {
          name = n;
          src = sourceOf src n;
          hieRoots = [ built.${n}.hie ];
        })
        packages;
    });
}
