# End to end tests over the Nix machinery, on example projects.
#
# The Haskell test suite exercises the layers; this exercises the derivations
# that wire them together, which nothing else does. Everything here is specific
# to running under Nix and invisible to `hopinion check`: eval-time package
# discovery, the source filter, `--rel-prefix` turning a store path back into a
# repository-relative one, and `--expect-packages` refusing to run on a fact
# file that was not supplied.
#
# Half of these assert that something fails. A builder nobody has watched fail
# is a builder that might not be able to.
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

  packageCheckOf = src: name:
    "${hopinion}/bin/hopinion package --root ${builders.sourceOf src name} --rel-prefix ${name} ${builders.sourceOf src name}";

  projectCheckOf = src: packages:
    let
      facts = map (builders.factsFor src) packages;
      sources = map (n: "--source ${n}=${builders.sourceOf src n}") packages;
    in
    "${hopinion}/bin/hopinion project ${lib.concatMapStringsSep " " (f: "--facts ${f}") facts} ${lib.concatStringsSep " " sources} --expect-packages ${lib.concatStringsSep "," packages}";

  # Every check of a project that is clean must pass, under the real builders a
  # consuming flake calls.
  cleanChecks =
    lib.mapAttrs' (n: v: lib.nameValuePair "e2e-clean-${n}" v)
      ((import ./checks.nix { inherit pkgs hopinion; }).checksFor { src = examples.clean; });

  dirtyPackages = builders.discoverPackages examples.dirty;

  dirtyPackageFails = expectFailure "e2e-dirty-package-fails"
    (packageCheckOf examples.dirty "thing");

  dirtyProjectFails = expectFailure "e2e-dirty-project-fails"
    (projectCheckOf examples.dirty dirtyPackages);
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

  e2e-dirty-package-fails = dirtyPackageFails;
  e2e-dirty-project-fails = dirtyProjectFails;

  # The one thing only a Nix run can get wrong. Each package derivation sees a
  # store path rather than the repository, so without --rel-prefix every
  # reported path would name a store path nobody can navigate to.
  e2e-paths-are-repository-relative =
    expectOutputContains "e2e-paths-are-repository-relative"
      "thing/src/Thing.hs"
      dirtyPackageFails;

  # Anywhere in the line, not only at the start of one: a finding's path is
  # indented inside its report, so anchoring would make this pass on any
  # output at all.
  e2e-no-store-paths-in-findings = runCommand "e2e-no-store-paths-in-findings" { } ''
    if grep -q '/nix/store' ${dirtyPackageFails}; then
      echo "A finding named a store path:"
      cat ${dirtyPackageFails}
      exit 1
    fi
    touch $out
  '';

  # Absent input is an error, never an empty set. Withholding one package's
  # facts while still expecting the package must fail loudly, because the
  # alternative is a project layer that silently concludes an obligation is met
  # by code it never read.
  e2e-withheld-facts-fail =
    let
      # Exactly one package's facts withheld, so the message has to name that
      # one rather than whichever happens to be checked first.
      supplied = lib.filter (n: n != "lonely") dirtyPackages;
      withheld = expectFailure "e2e-withheld-facts-run" ''
        ${hopinion}/bin/hopinion project \
          ${lib.concatMapStringsSep " " (n: "--facts ${builders.factsFor examples.dirty n}") supplied} \
          --expect-packages ${lib.concatStringsSep "," dirtyPackages}
      '';
    in
    expectOutputContains "e2e-withheld-facts-fail" "No facts for expected package lonely" withheld;

  # And the project layer refuses to run on nothing at all.
  e2e-no-packages-fails = expectFailure "e2e-no-packages-fails" ''
    ${hopinion}/bin/hopinion project --expect-packages ""
  '';
}
