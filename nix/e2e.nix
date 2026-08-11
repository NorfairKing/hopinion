# End to end tests over the Nix machinery, on example projects.
#
# The Haskell test suite exercises the layers; this exercises the derivations
# that wire them together, which nothing else does. Everything here is specific
# to running under Nix and invisible to `hopinion check`: eval-time package
# discovery, the source filter, `--rel-prefix` turning a store path back into a
# repository-relative one, and `--expect-packages` refusing to run on a fact
# file that was not supplied.
#
# The shape under test is that producing a report always succeeds and only
# judging one fails. So the assertions come in pairs: the report of a dirty
# project is built and read, and the judgement over it is watched failing.
{ pkgs, hopinion, builders, examples, generatingPackage }:
let
  inherit (pkgs) lib runCommand;

  # A derivation that succeeds exactly when the script inside it fails, and
  # whose output holds what the script said so the next test can read it.
  #
  # The script goes to a file first. Redirecting an interpolated script
  # directly would put the redirect on its own line whenever that script spans
  # more than one, and the status read back would then be the redirect's rather
  # than the tool's, which is a green test that ran nothing.
  expectFailure = name: script: runCommand name { } ''
    cat > script.sh <<'HOPINION_E2E_SCRIPT'
    ${script}
    HOPINION_E2E_SCRIPT
    set +e
    bash script.sh > output 2>&1
    status=$?
    set -e
    if [ "$status" = 0 ]; then
      echo "Expected a non-zero exit, got 0. Output was:"
      cat output
      exit 1
    fi
    cp output $out
  '';

  expectOutputContains = name: needle: produced: runCommand name { } ''
    if ! grep -qF ${lib.escapeShellArg needle} ${produced}; then
      echo "Expected the output to contain: ${needle}"
      echo "It was:"
      cat ${produced}
      exit 1
    fi
    touch $out
  '';

  # Every check of a project that is clean must pass, over the builder every
  # entry point goes through.
  #
  # Not 'checksFor', because these example packages are in no package set and are
  # never built: they are the fixture the checks are asserted against, not
  # Haskell anybody compiles. So this is also the one place the builders run with
  # no compiler answers at all, which is the case a repository with an
  # unbuildable package would hit.
  cleanChecks =
    lib.mapAttrs' (n: v: lib.nameValuePair "e2e-clean-${n}" v)
      (builders.checksOver
        (map
          (n: { name = n; src = builders.sourceOf examples.clean n; })
          (builders.discoverPackages examples.clean)));

  dirtyPackages = builders.discoverPackages examples.dirty;

  # Built, not judged, so it exists to be read even though the project it
  # describes is dirty. This is the property the split is for.
  dirtyPackageReport = builders.packageOutput examples.dirty "thing";
  dirtyProjectReport = builders.projectOutput examples.dirty dirtyPackages;

  judgeOf = reports:
    "${hopinion}/bin/hopinion judge ${lib.concatStringsSep " " reports}";
in
cleanChecks // {
  # Eval-time discovery must find the packages a person would name.
  e2e-discovers-every-package = runCommand "e2e-discovers-every-package" { } ''
    found="${lib.concatStringsSep " " (lib.sort (a: b: a < b) dirtyPackages)}"
    if [ "$found" != "lonely thing thing-gen" ]; then
      echo "Discovery found [$found], expected [lonely thing thing-gen]"
      exit 1
    fi
    touch $out
  '';

  # A report of a dirty project is a build that succeeds. Nothing else in this
  # file means anything if that is not true, because every assertion below reads
  # a report that this derivation had to produce.
  e2e-dirty-report-is-readable = runCommand "e2e-dirty-report-is-readable" { } ''
    if [ ! -s ${dirtyPackageReport}/report.txt ]; then
      echo "The report of a dirty package is empty, or not there at all."
      exit 1
    fi
    if [ ! -s ${dirtyProjectReport}/report.json ]; then
      echo "The project report of a dirty project is empty, or not there at all."
      exit 1
    fi
    touch $out
  '';

  e2e-dirty-package-is-judged-failing =
    expectFailure "e2e-dirty-package-is-judged-failing" (judgeOf [ dirtyPackageReport ]);

  e2e-dirty-project-is-judged-failing =
    expectFailure "e2e-dirty-project-is-judged-failing" (judgeOf [ dirtyProjectReport ]);

  # The one thing only a Nix run can get wrong. Each package derivation sees a
  # store path rather than the repository, so without --rel-prefix every
  # reported path would name a store path nobody can navigate to.
  e2e-paths-are-repository-relative =
    expectOutputContains "e2e-paths-are-repository-relative"
      "thing/src/Thing.hs"
      "${dirtyPackageReport}/report.txt";

  # Anywhere in the line, not only at the start of one: a finding's path is
  # indented inside its report, so anchoring would make this pass on any output
  # at all.
  e2e-no-store-paths-in-findings = runCommand "e2e-no-store-paths-in-findings" { } ''
    if grep -q '/nix/store' ${dirtyPackageReport}/report.txt; then
      echo "A finding named a store path:"
      cat ${dirtyPackageReport}/report.txt
      exit 1
    fi
    touch $out
  '';

  # Absent input is an error, never an empty set. Withholding one package's
  # facts while still expecting the package must fail loudly, because the
  # alternative is a project layer that silently concludes an obligation is met
  # by code it never read.
  #
  # It fails by being judged rather than by failing to run, so the message is
  # read out of the report the run produced.
  e2e-withheld-facts-fail =
    let
      # Exactly one package's facts withheld, so the message has to name that
      # one rather than whichever happens to be checked first.
      supplied = lib.filter (n: n != "lonely") dirtyPackages;
      withheld = runCommand "e2e-withheld-facts-report" { } ''
        ${hopinion}/bin/hopinion project \
          ${lib.concatMapStringsSep " " (n: "--package ${builders.packageOutput examples.dirty n}") supplied} \
          --expect-packages ${lib.concatStringsSep "," dirtyPackages} \
          --out $out
      '';
    in
    expectOutputContains "e2e-withheld-facts-fail"
      "No facts for expected package lonely"
      "${withheld}/report.txt";

  # And the project layer refuses to conclude anything from nothing at all.
  e2e-no-packages-is-judged-failing =
    let
      empty = runCommand "e2e-no-packages-report" { } ''
        ${hopinion}/bin/hopinion project --expect-packages "" --out $out
      '';
    in
    expectFailure "e2e-no-packages-is-judged-failing" (judgeOf [ empty ]);

  # The artifact path, watched changing the answer.
  #
  # Nothing else here can catch it going wrong. A --hie-directory holding no
  # file this run recognises is indistinguishable, in every report, from a run
  # given no directory at all: both abstain. So the two runs are made over the
  # same package and their abstentions compared, and a check that reads nothing
  # fails here rather than passing quietly forever.
  #
  # The subject is a real package that generates code, which hopinion's own is:
  # it quasiquotes a persistent schema, which mentions no class any obligation
  # is about.
  e2e-artifacts-discharge-abstentions =
    let
      name = generatingPackage.pname;
      src = builders.sourceDirOf name generatingPackage.src;
      # The abstention is the project phase's, so both runs go all the way
      # through it, which is also the path the check builders take.
      facts = hieRoots: builders.packageOutputFor { inherit name src hieRoots; };
      # The redirect is part of the command and not a line after it. An
      # interpolated script spans lines, so a redirect written outside it lands
      # on its own line and captures nothing, which is a green test that read an
      # empty file.
      statsInto = file: hieRoots: ''
        ${builders.hieArguments hieRoots}
        ${hopinion}/bin/hopinion project \
          --package ${facts hieRoots} \
          --source ${name}=${src} $hieArgs \
          --expect-packages ${name} \
          --out ${file}-out \
          --stats 2>/dev/null > ${file}
      '';
    in
    runCommand "e2e-artifacts-discharge-abstentions" { } ''
      ${statsInto "without.txt" [ ]}
      ${statsInto "with.txt" [ (builders.addHieOutput generatingPackage).hie ]}

      without=$(grep -c 'abstained the module generates code' without.txt || true)
      with=$(grep -c 'abstained the module generates code' with.txt || true)

      if [ "$without" = 0 ]; then
        echo "The source-only run abstained for no module, so this asserts nothing."
        cat without.txt
        exit 1
      fi
      if [ "$with" != 0 ]; then
        echo "The run with .hie files abstained anyway, so they were not read."
        cat with.txt
        exit 1
      fi
      touch $out
    '';

  # A build that covers less than was read from it is a failure, not a quieter
  # check. Without this, the two ways of learning nothing about a module look
  # identical in every report: the build never compiled it, or there was no build
  # at all. The first is a hole and the second is a mode.
  #
  # The hole is made rather than waited for: one module's answer is deleted from
  # a tree that was complete, which is what a package set that does not compile
  # test code, or a collection that lost one of two modules called Main, leaves
  # behind.
  e2e-incomplete-artifacts-are-a-failure =
    let
      name = generatingPackage.pname;
      src = builders.sourceDirOf name generatingPackage.src;
      short = runCommand "hopinion-hie-missing-one" { } ''
        cp -r --no-preserve=mode,ownership ${(builders.addHieOutput generatingPackage).hie} $out
        find $out -name 'Store.hie' -delete
      '';
      report = runCommand "e2e-incomplete-artifacts-report" { } ''
        ${builders.hieArguments [ short ]}
        ${hopinion}/bin/hopinion project \
          --package ${builders.packageOutputFor { inherit name src; hieRoots = [ short ]; }} \
          --source ${name}=${src} $hieArgs \
          --expect-packages ${name} \
          --out $out
      '';
    in
    expectOutputContains "e2e-incomplete-artifacts-are-a-failure"
      "No .hie file for hopinion/src/Hopinion/Store.hs"
      "${report}/report.txt";

  # A source mapping that names nothing is the same silent degradation as a
  # missing fact file, one flag over, so it is a complaint rather than a quiet
  # report with nothing under it.
  e2e-wrong-source-mapping-is-a-complaint =
    let
      misdirected = runCommand "e2e-wrong-source-report" { } ''
        ${hopinion}/bin/hopinion project \
          ${lib.concatMapStringsSep " " (n: "--package ${builders.packageOutput examples.dirty n}") dirtyPackages} \
          --expect-packages ${lib.concatStringsSep "," dirtyPackages} \
          --out $out
      '';
    in
    expectOutputContains "e2e-wrong-source-mapping-is-a-complaint"
      "so it cannot be shown against its code"
      "${misdirected}/report.txt";
}
