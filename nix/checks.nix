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

  # One derivation per package, producing both halves at once: the findings its
  # own modules already yielded, and the facts the rules that can see further
  # asked to carry. There is no separate facts-only build, because this one
  # succeeds whatever it found.
  packageOutput = src: name: runCommand "${name}-hopinion" { } ''
    ${hopinion}/bin/hopinion package \
      --root ${sourceOf src name} \
      --rel-prefix ${name} \
      --out $out \
      ${sourceOf src name}
  '';

  # The sources are passed as well as the packages, so that a project finding is
  # shown against the code like every other finding. That costs nothing in
  # rebuilds: a package's output already changes whenever its sources do, so
  # this derivation was already rerun exactly as often.
  #
  # The expected package list is passed explicitly, so a missing package is a
  # loud failure rather than a silently smaller check.
  projectOutput = src: packages: runCommand "hopinion-project" { } ''
    ${hopinion}/bin/hopinion project \
      ${lib.concatMapStringsSep " " (n: "--package ${packageOutput src n}") packages} \
      ${lib.concatMapStringsSep " " (n: "--source ${n}=${sourceOf src n}") packages} \
      --expect-packages ${lib.concatStringsSep "," packages} \
      --out $out
  '';

  # The only derivation that can fail, and it holds no work of its own: what it
  # reads is already built and already readable.
  judge = name: outputs: runCommand name { } ''
    ${hopinion}/bin/hopinion judge ${lib.concatStringsSep " " outputs}
    touch $out
  '';
in
{
  # The pieces are exposed as well as the whole, so that the end to end tests
  # can drive them into their failing cases. A builder nothing can make fail on
  # purpose is a builder nobody has watched fail.
  inherit discoverPackages sourceOf packageOutput projectOutput judge;

  # checksFor { src = ./.; } is what a consuming flake calls.
  checksFor = { src, packages ? discoverPackages src }:
    lib.listToAttrs
      (map (n: lib.nameValuePair "hopinion-output-${n}" (packageOutput src n)) packages)
    // {
      hopinion-project-output = projectOutput src packages;
      # The project output is the union of everything, so judging it is judging
      # the lot.
      hopinion = judge "hopinion" [ (projectOutput src packages) ];
    };
}
