{ mkDerivation, aeson, async, autodocodec, base, bytestring
, Cabal-syntax, conduit, containers, diagnose, esqueleto, filepath
, ghc-lib-parser, ghc-lib-parser-ex, hopinion-hie, http-api-data
, lib, monad-logger, mtl, opt-env-conf, path, path-io, path-pieces
, persistent, persistent-sqlite, prettyprinter, resourcet, text
, unordered-containers, validity, validity-aeson
, validity-containers, validity-path, validity-text, yaml
}:
mkDerivation {
  pname = "hopinion";
  version = "0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson async autodocodec base bytestring Cabal-syntax conduit
    containers diagnose esqueleto filepath ghc-lib-parser
    ghc-lib-parser-ex hopinion-hie http-api-data monad-logger mtl
    opt-env-conf path path-io path-pieces persistent persistent-sqlite
    prettyprinter resourcet text unordered-containers validity
    validity-aeson validity-containers validity-path validity-text yaml
  ];
  executableHaskellDepends = [ base ];
  license = lib.licensesSpdx."AGPL-3.0-or-later";
  mainProgram = "hopinion";
}
