# Getting a Haskell package to leave its @.hie@ files behind, which is what lets
# a rule ask what a splice generated instead of abstaining for it.
#
# The shape is weeder-nix's, which solves the same problem for the same tool:
# three transforms that compose, so a repository already building with ide info
# can take only the piece it lacks. The difference is that hopinion needs the
# test code as well, always, because that is where an obligation is met.
{ pkgs }:
let
  inherit (pkgs) haskell;
in
rec {
  # Add a 'hie' output holding every .hie file the compilation produced.
  #
  # One directory per component, and that is not tidiness: every component with
  # a main-is declares a module called Main, cabal writes each of them to
  # Main.hie, and merging the trees would leave one file standing for all of
  # them. Eighteen packages in the corpus have more than one such component.
  #
  # Each tree is rooted where a module's own path starts, so that A.B.C is
  # A/B/C.hie, because that is how a module is looked up. Cabal writes them
  # under a per-component extra-compilation-artifacts directory, and a
  # collection that keeps that prefix leaves every lookup missing.
  #
  # Moved and not copied: they are this build's own output, nothing reads them
  # where they were, and a symlink into a build directory that is about to be
  # deleted would dangle.
  addHieOutput = pkg:
    (haskell.lib.overrideCabal pkg (old: {
      configureFlags = (old.configureFlags or [ ]) ++ [ "--ghc-options=-fwrite-ide-info" ];
      # Cabal will not be told to write them into $hie directly, since a
      # configure flag is not expanded against the output variables, so they are
      # collected afterwards from wherever it put them.
      postBuild = (old.postBuild or "") + ''
        mkdir -p $hie
        find . -type d -name hie -path '*extra-compilation-artifacts*' | sort | while read -r artifacts
        do
          component=$(dirname "$artifacts" \
            | sed -e 's|/extra-compilation-artifacts$||' -e 's|^\./dist/build||' -e 's|^/||' -e 's|/|-|g')
          target=$hie/''${component:-lib}
          mkdir -p "$target"
          ( cd "$artifacts"
            find . -name '*.hie' | while read -r found
            do
              mkdir -p "$target/$(dirname "$found")"
              mv "$found" "$target/$found"
            done
          )
        done
      '';
    })).overrideAttrs (old: {
      outputs = (old.outputs or [ ]) ++ [ "hie" ];
    });

  # Compile the test and benchmark code without running it.
  #
  # Cabal does not build test code unless tests are turned on, and a package set
  # that turns them off is the ordinary case. hopinion reads every component's
  # modules, and the test suite is where an obligation is met, so without this a
  # package's whole test tree is missing from its artifacts and every rule that
  # asks about one of those modules is told nothing.
  #
  # Without running it, because nothing here wants the answer, only the files.
  buildTestsWithoutRunning = pkg:
    haskell.lib.overrideCabal pkg (_: {
      doCheck = true;
      doBenchmark = true;
      checkPhase = "";
    });

  # Nothing here wants the code, and the .hie files are the same either way.
  disableOptimisation = pkg:
    haskell.lib.appendConfigureFlags pkg [
      "--ghc-options=-O0"
      "--ghc-options=-fignore-interface-pragmas"
      "--ghc-options=-fomit-interface-pragmas"
    ];

  # The package set, with every package under check built to leave its artifacts
  # behind.
  #
  # The set is extended rather than each package overridden on its own, so that a
  # package depending on another under check builds against the same override
  # instead of against a second build of it.
  withArtifacts = { haskellPackages, packages }:
    haskellPackages.extend (_: super:
      pkgs.lib.listToAttrs (map
        (name: pkgs.lib.nameValuePair name
          (disableOptimisation (buildTestsWithoutRunning (addHieOutput super.${name}))))
        packages));
}
