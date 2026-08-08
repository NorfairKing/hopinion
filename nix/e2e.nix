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
{ pkgs, hopinion, builders, examples }:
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

  # Every check of a project that is clean must pass, under the real builders a
  # consuming flake calls.
  cleanChecks =
    lib.mapAttrs' (n: v: lib.nameValuePair "e2e-clean-${n}" v)
      ((import ./checks.nix { inherit pkgs hopinion; }).checksFor { src = examples.clean; });

  dirtyPackages = builders.discoverPackages examples.dirty;

  # Built, not judged, so it exists to be read even though the project it
  # describes is dirty. This is the property the split is for.
  dirtyPackageReport = builders.packageReport examples.dirty "thing";
  dirtyProjectReport = builders.projectReport examples.dirty dirtyPackages;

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
          ${lib.concatMapStringsSep " " (n: "--facts ${builders.factsFor examples.dirty n}") supplied} \
          --expect-packages ${lib.concatStringsSep "," dirtyPackages} \
          --report-out $out
      '';
    in
    expectOutputContains "e2e-withheld-facts-fail"
      "No facts for expected package lonely"
      "${withheld}/report.txt";

  # And the project layer refuses to conclude anything from nothing at all.
  e2e-no-packages-is-judged-failing =
    let
      empty = runCommand "e2e-no-packages-report" { } ''
        ${hopinion}/bin/hopinion project --expect-packages "" --report-out $out
      '';
    in
    expectFailure "e2e-no-packages-is-judged-failing" (judgeOf [ empty ]);

  # A source mapping that names nothing is the same silent degradation as a
  # missing fact file, one flag over, so it is a complaint rather than a quiet
  # report with nothing under it.
  e2e-wrong-source-mapping-is-a-complaint =
    let
      misdirected = runCommand "e2e-wrong-source-report" { } ''
        ${hopinion}/bin/hopinion project \
          ${lib.concatMapStringsSep " " (n: "--facts ${builders.factsFor examples.dirty n}") dirtyPackages} \
          --expect-packages ${lib.concatStringsSep "," dirtyPackages} \
          --report-out $out
      '';
    in
    expectOutputContains "e2e-wrong-source-mapping-is-a-complaint"
      "so it cannot be shown against its code"
      "${misdirected}/report.txt";
}
