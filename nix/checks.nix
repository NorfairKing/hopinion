# The reusable check builders. Consumable by another flake, which is what makes
# adopting hopinion in a repository an additive change of about fifteen lines.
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

  # Facts never fail on findings: the project layer needs them even for a
  # package whose own checks are red.
  factsFor = src: name: runCommand "${name}-hopinion-facts" { } ''
    ${hopinion}/bin/hopinion package \
      --root ${sourceOf src name} \
      --rel-prefix ${name} \
      --facts-only \
      --facts-out $out \
      ${sourceOf src name}
  '';

  packageCheck = src: name: runCommand "${name}-hopinion" { } ''
    ${hopinion}/bin/hopinion package \
      --root ${sourceOf src name} \
      --rel-prefix ${name} \
      ${sourceOf src name}
    touch $out
  '';
in
{
  # The pieces are exposed as well as the whole, so that the end to end tests
  # can drive them into their failing cases. A builder nothing can make fail on
  # purpose is a builder nobody has watched fail.
  inherit discoverPackages sourceOf factsFor packageCheck;

  # checksFor { src = ./.; } is what a consuming flake calls.
  checksFor = { src, packages ? discoverPackages src }:
    let
      facts = map (factsFor src) packages;
    in
    lib.listToAttrs (map (n: lib.nameValuePair "hopinion-${n}" (packageCheck src n)) packages)
    // {
      # The expected package list is passed explicitly, so a missing fact file
      # is a loud failure rather than a silently smaller check.
      #
      # The sources are passed as well as the facts, so that a project finding
      # is shown against the code like every other finding. That costs nothing
      # in rebuilds: a fact file already changes whenever its package's sources
      # do, so this derivation was already rerun exactly as often.
      hopinion-project = runCommand "hopinion-project" { } ''
        ${hopinion}/bin/hopinion project \
          ${lib.concatMapStringsSep " " (f: "--facts ${f}") facts} \
          ${lib.concatMapStringsSep " " (n: "--source ${n}=${sourceOf src n}") packages} \
          --expect-packages ${lib.concatStringsSep "," packages}
        touch $out
      '';
    };
}
