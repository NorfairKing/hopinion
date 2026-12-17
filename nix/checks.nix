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
  # The preprocessor inputs are included because hopinion has an answer for
  # them: the module they declare exists and holds no Haskell. Filtering them
  # out instead produces a module the cabal file declares and nothing can find,
  # which the project layer reports as a hole in the facts.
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

  # A package's sources as a directory. A package set holds them either as one
  # or as an sdist tarball, depending on how the set was built.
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
  # A package, so a repository with rules of its own passes an executable that
  # runs a library function calling `hopinionWith`. A bare path works too. What
  # matters is that every derivation of a check runs the same one, since the
  # package and project derivations are processes over one set of facts and the
  # judge reads back what all of them wrote.
  exeOf = p: if builtins.isString p then p else lib.getExe p;

  # Where the repository says which rules it has decided against.
  #
  # Passed as a path rather than read here and turned into flags, so that one
  # parser reads it.
  #
  # Named rather than found, because each package derivation is handed one
  # package's subtree and a file at the repository root is not in it.
  choicesArgument = choices:
    if choices == null then "" else "--hopinion-file ${choices}";

  # The file beside a repository, or null when it has not written one.
  #
  # The derivations are each handed one package rather than the repository, so
  # this is the lookup for them. Named rather than
  # buried in `makeHopinionCheck`, since it is the line connecting what a
  # repository decided to what its check runs.
  choicesIn = src:
    let at = src + "/hopinion.yaml";
    in if builtins.pathExists at then at else null;

  toolCall = { exe, choices }:
    lib.concatStringsSep " " [ (exeOf exe) (choicesArgument choices) ];

  # One derivation per package, producing both halves at once: the findings its
  # own modules already yielded, and the facts the rules that can see further
  # asked to carry. There is no separate facts-only build, because this one
  # succeeds whatever it found.
  packageOutputFor = { name, src, hieRoots, exe ? hopinion, choices ? null }:
    runCommand "${name}-hopinion" { } ''
      ${hieArguments hieRoots}
      ${toolCall { inherit exe choices; }} package \
        --root ${src} \
        --rel-prefix ${name} \
        $hieArgs \
        --out $out \
        ${src}
    '';

  # The sources are passed as well as the packages, so that a project finding is
  # shown against the code like every other finding. That costs nothing in
  # rebuilds: a package's output already changes whenever its sources do.
  #
  # The expected package list is passed explicitly, so a missing package is a
  # loud failure rather than a silently smaller check, and every package's
  # artifacts are too, or the project phase would answer a question differently
  # from how the package phase answered it.
  projectOutputFor = { subjects, exe ? hopinion, choices ? null }:
    runCommand "hopinion-project" { } ''
      ${hieArguments (lib.concatMap (s: s.hieRoots) subjects)}
      ${toolCall { inherit exe choices; }} project \
        ${lib.concatMapStringsSep " " (s: "--package ${packageOutputFor (s // { inherit exe choices; })}") subjects} \
        ${lib.concatMapStringsSep " " (s: "--source ${s.name}=${s.src}") subjects} \
        $hieArgs \
        --expect-packages ${lib.concatStringsSep "," (map (s: s.name) subjects)} \
        --out $out
    '';

  # Every named package as a subject: its own sources, and what the package set
  # that builds it wrote down about it.
  subjectsFor = { src, packages, haskellPackages }:
    let built = hie.withArtifacts { inherit haskellPackages packages; };
    in
    map
      (n: {
        name = n;
        src = sourceOf src n;
        hieRoots = [ built.${n}.hie ];
      })
      packages;

  # The only derivation that can fail, and it holds no work of its own: what it
  # reads is already built and already readable.
  #
  # The same executable that produced the reports. Judging needs no rules, since
  # it reads a report rather than the code, but a repository running an
  # executable of its own should not have its reports read back by a different
  # one.
  judge = { name, outputs, exe ? hopinion }: runCommand name { } ''
    ${judgeCommand { inherit outputs exe; }}
    touch $out
  '';

  # The judging itself, as the line a derivation runs, so that a test can run
  # the very line a check runs and watch it fail.
  judgeCommand = { outputs, exe ? hopinion }:
    "${exeOf exe} judge ${lib.concatStringsSep " " outputs}";

  # The rules about the repository's own files, over the whole tree.
  #
  # A derivation of its own, so that the package and project derivations go on
  # depending on the code alone: editing a README or a lock file reruns this
  # and nothing else. It reads no code, so rerunning it is cheap.
  #
  # The tree as given, links and all, so that a rule reads what a local run
  # reads. What a flake hands over is what git tracks, so a generated file git
  # ignores is not in it.
  repositoryOutputFor = { src, exe ? hopinion, choices ? null }:
    runCommand "hopinion-repository" { } ''
      ${toolCall { inherit exe choices; }} repository \
        --repository ${src} \
        --out $out
    '';

  # One derivation over packages already reduced to a name, a source and
  # whatever artifacts there are, and over the repository they are in.
  #
  # It produces the project report and the repository report and depends on the
  # judge that reads them, so building it both fails on a finding and leaves the
  # reports where a person can read them. The per-package outputs sit
  # underneath, which is why changing a single package rebuilds a handful of
  # derivations rather than all of them.
  #
  # The judge reads the reports through the links this leaves, so what is judged
  # is what a person reading the output finds. The line it runs is passed
  # through as `judgement`, so the end to end checks can run it and watch it
  # fail without this derivation failing with it.
  checkOver = { name, subjects, repository, exe ? hopinion, choices ? null }:
    let
      reports = runCommand "${name}-reports" { } ''
        mkdir $out
        ln -s ${projectOutputFor { inherit subjects exe choices; }} $out/project
        ln -s ${repositoryOutputFor { src = repository; inherit exe choices; }} $out/repository
      '';
      outputs = [ "${reports}/project" "${reports}/repository" ];
    in
    runCommand name
      {
        buildInputs = [ (judge { name = "${name}-judge"; inherit outputs exe; }) ];
        passthru.judgement = judgeCommand { inherit outputs exe; };
      } ''
      ln -s ${reports} $out
    '';
  # Everything a name in `packages` has to be, said before anything is built.
  #
  # A name is used as a directory under `src` and as an attribute of the package
  # set. Those are the two things a caller can get wrong, and bare Nix says only
  # `attribute 'X' missing` for either. At evaluation, so the answer arrives in
  # seconds rather than after a build.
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
    inherit sourceOf sourceDirOf packageOutputFor projectOutputFor subjectsFor judge hieArguments exeOf choicesIn repositoryOutputFor;
    inherit (hie) addHieOutput;
  };

  # The way out. A repository whose packages are not one directory each under
  # one root describes its subjects itself and calls this; everything
  # makeHopinionCheck does is work out what to pass here.
  inherit checkOver;

  # What a consuming flake calls, and one derivation is what it gets. Building
  # it fails if the repository has anything to answer for, and succeeds with the
  # report at its output otherwise.
  #
  # The package set is not optional, and neither is hopinion running here: this
  # is the only way it is run. What a rule can tell about a module that
  # generates code depends on having the compiler's answer about that module. The
  # repository's own tree is what hopinion reads, so that a finding's path is
  # the path its reader has, and the same package built with @-fwrite-ide-info@
  # is what says what a splice generated: taking that from the set that built
  # the code makes the reader and the compiler agree on a version by
  # construction. The cost is that a check waits for a build, including of the
  # test code, which is where an obligation is met.
  #
  # `packages` is named rather than discovered. A directory holding a .cabal
  # file is not the same thing as a package this repository wants checked: test
  # resources are little repositories of their own. Each name is looked up in
  # the package set anyway, so naming the list is naming it where it is already
  # needed, and a package left off is a decision somebody wrote down rather than
  # a directory a walk did not reach.
  #
  # Which rules run is not an argument here or anywhere: a repository writes
  # that in `hopinion.yaml` at its root. This finds the file and hands each
  # derivation its path; nothing here reads what it says.
  makeHopinionCheck =
    { name ? "hopinion"
    , src
    , packages
    , haskellPackages ? pkgs.haskellPackages
    , exe ? hopinion
    }:
    let
      resolves = assertPackagesResolve { inherit src packages haskellPackages; };
    in
    lib.seq resolves (checkOver {
      inherit name exe;
      choices = choicesIn src;
      repository = src;
      subjects = subjectsFor { inherit src packages haskellPackages; };
    });
}
