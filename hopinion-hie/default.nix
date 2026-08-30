{ mkDerivation, base, containers, ghc, lib, text, validity
, validity-containers, validity-text
}:
mkDerivation {
  pname = "hopinion-hie";
  version = "0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base containers ghc text validity validity-containers validity-text
  ];
  license = lib.licensesSpdx."AGPL-3.0-or-later";
}
