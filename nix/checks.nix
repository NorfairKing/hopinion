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

  # Every directory holding a .cabal file. Eval-time, so no import-from-derivation.
  discoverPackages = src:
    let
      entries = builtins.readDir src;
      isPkg = name:
        entries.${name} == "directory"
        && builtins.any (lib.hasSuffix ".cabal")
          (builtins.attrNames (builtins.readDir (src + "/${name}")));
    in
    builtins.filter isPkg (builtins.attrNames entries);

  # Only this package's own sources, never the repository root, so that touching
  # an unrelated file invalidates nothing here.
  sourceOf = src: name: lib.cleanSourceWith {
    name = "${name}-source";
    src = src + "/${name}";
    filter = path: type:
      type == "directory"
      || lib.hasSuffix ".hs" path
      || lib.hasSuffix ".lhs" path
      || lib.hasSuffix ".cabal" path;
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

  # The same package with the .hie files its own compilation produced kept in an
  # extra output, which is what lets a rule ask what a splice generated instead
  # of abstaining for it.
  #
  # Optimisation is off because nothing here wants the code, and the .hie files
  # are the same either way.
  addHieOutput = pkg:
    (pkgs.haskell.lib.overrideCabal pkg (old: {
      configureFlags = (old.configureFlags or [ ]) ++ [
        "--ghc-options=-fwrite-ide-info"
        "--ghc-options=-O0"
        "--ghc-options=-fignore-interface-pragmas"
        "--ghc-options=-fomit-interface-pragmas"
      ];
      # Cabal will not be told to write the .hie files into $hie directly, since
      # a configure flag is not expanded against the output variables, so they
      # are collected afterwards from wherever it put them.
      #
      # Rooted where a module's own path starts, and not where Cabal happened to
      # put them, because a module is looked up here by its name: @A.B.C@ is
      # @A/B/C.hie@. Cabal writes one such tree per component, so the trees are
      # merged.
      #
      # Moved and not copied. They are this build's own output, nothing reads
      # them where they were, and a symlink into a build directory that is about
      # to be deleted would dangle.
      postBuild = (old.postBuild or "") + ''
        mkdir -p $hie
        find . -type d -name hie -path '*extra-compilation-artifacts*' | while read -r artifacts
        do
          ( cd "$artifacts"
            find . -name '*.hie' | while read -r found
            do
              mkdir -p "$hie/$(dirname "$found")"
              mv "$found" "$hie/$found"
            done
          )
        done
      '';
    })).overrideAttrs (old: {
      outputs = (old.outputs or [ ]) ++ [ "hie" ];
    });

  # One derivation per package, producing both halves at once: the findings its
  # own modules already yielded, and the facts the rules that can see further
  # asked to carry. There is no separate facts-only build, because this one
  # succeeds whatever it found.
  packageOutputFor = { name, src, hieDirs ? [ ] }: runCommand "${name}-hopinion" { } ''
    ${hopinion}/bin/hopinion package \
      --root ${src} \
      --rel-prefix ${name} \
      ${lib.concatMapStringsSep " " (d: "--hie-directory ${d}") hieDirs} \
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
  projectOutputFor = subjects: runCommand "hopinion-project" { } ''
    ${hopinion}/bin/hopinion project \
      ${lib.concatMapStringsSep " " (s: "--package ${packageOutputFor s}") subjects} \
      ${lib.concatMapStringsSep " " (s: "--source ${s.name}=${s.src}") subjects} \
      ${lib.concatMapStringsSep " " (s: lib.concatMapStringsSep " " (d: "--hie-directory ${d}") (s.hieDirs or [ ])) subjects} \
      --expect-packages ${lib.concatStringsSep "," (map (s: s.name) subjects)} \
      --out $out
  '';

  projectOutput = src: packages:
    projectOutputFor (map (n: { name = n; src = sourceOf src n; }) packages);

  # The only derivation that can fail, and it holds no work of its own: what it
  # reads is already built and already readable.
  judge = name: outputs: runCommand name { } ''
    ${hopinion}/bin/hopinion judge ${lib.concatStringsSep " " outputs}
    touch $out
  '';

  # What every entry point below produces, over packages that have already been
  # reduced to a name, a source and whatever artifacts there are.
  checksOver = subjects:
    lib.listToAttrs
      (map (s: lib.nameValuePair "hopinion-output-${s.name}" (packageOutputFor s)) subjects)
    // {
      hopinion-project-output = projectOutputFor subjects;
      # The project output is the union of everything, so judging it is judging
      # the lot.
      hopinion = judge "hopinion" [ (projectOutputFor subjects) ];
    };
in
{
  # The pieces are exposed as well as the whole, so that the end to end tests
  # can drive them into their failing cases. A builder nothing can make fail on
  # purpose is a builder nobody has watched fail.
  inherit discoverPackages sourceOf sourceDirOf addHieOutput packageOutput packageOutputFor projectOutput judge checksOver;

  # checksFor { src = ./.; inherit (pkgs) haskellPackages; } is what a consuming
  # flake calls.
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
  # The cost is that a check waits for a build. Nothing here wants the code, so
  # that build is unoptimised, and it is a build the repository does anyway.
  checksFor = { src, haskellPackages, packages ? discoverPackages src }:
    checksOver (map
      (n: {
        name = n;
        src = sourceOf src n;
        hieDirs = [ (addHieOutput haskellPackages.${n}).hie ];
      })
      packages);
}
