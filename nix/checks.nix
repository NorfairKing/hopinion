# The reusable check builders. Consumable by another flake, which is what makes
# adopting hopinion in a repository an additive change of about fifteen lines.
#
# Every derivation here either produces a report or judges one, and only the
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

  # Facts alone, for the project layer to read. Separate from the report below
  # because the project layer needs a package's facts even when that package has
  # something to answer for.
  factsFor = src: name: runCommand "${name}-hopinion-facts" { } ''
    ${hopinion}/bin/hopinion package \
      --root ${sourceOf src name} \
      --rel-prefix ${name} \
      --facts-only \
      --facts-out $out \
      ${sourceOf src name}
  '';

  packageReport = src: name: runCommand "${name}-hopinion-report" { } ''
    ${hopinion}/bin/hopinion package \
      --root ${sourceOf src name} \
      --rel-prefix ${name} \
      --report-out $out \
      ${sourceOf src name}
  '';

  # The sources are passed as well as the facts, so that a project finding is
  # shown against the code like every other finding. That costs nothing in
  # rebuilds: a fact file already changes whenever its package's sources do, so
  # this derivation was already rerun exactly as often.
  #
  # The expected package list is passed explicitly, so a missing fact file is a
  # loud failure rather than a silently smaller check.
  projectReport = src: packages: runCommand "hopinion-project-report" { } ''
    ${hopinion}/bin/hopinion project \
      ${lib.concatMapStringsSep " " (n: "--facts ${factsFor src n}") packages} \
      ${lib.concatMapStringsSep " " (n: "--source ${n}=${sourceOf src n}") packages} \
      --expect-packages ${lib.concatStringsSep "," packages} \
      --report-out $out
  '';

  # The only derivation that can fail, and it holds no work of its own: every
  # report it reads is already built and already readable.
  judge = name: reports: runCommand name { } ''
    ${hopinion}/bin/hopinion judge ${lib.concatStringsSep " " reports}
    touch $out
  '';
in
{
  # The pieces are exposed as well as the whole, so that the end to end tests
  # can drive them into their failing cases. A builder nothing can make fail on
  # purpose is a builder nobody has watched fail.
  inherit discoverPackages sourceOf factsFor packageReport projectReport judge;

  # checksFor { src = ./.; } is what a consuming flake calls.
  checksFor = { src, packages ? discoverPackages src }:
    let
      reports =
        map (packageReport src) packages
        ++ [ (projectReport src packages) ];
    in
    lib.listToAttrs
      (map (n: lib.nameValuePair "hopinion-report-${n}" (packageReport src n)) packages)
    // {
      hopinion-project-report = projectReport src packages;
      hopinion = judge "hopinion" reports;
    };
}
