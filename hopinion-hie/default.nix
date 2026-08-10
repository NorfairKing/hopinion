{ mkDerivation, base, containers, ghc, lib, text }:
mkDerivation {
  pname = "hopinion-hie";
  version = "0.0.0";
  src = ./.;
  libraryHaskellDepends = [ base containers ghc text ];
  license = "unknown";
}
