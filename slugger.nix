{ mkDerivation, base, hspec, lib, text, text-icu }:
mkDerivation {
  pname = "slugger";
  version = "0.1.0.2";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [ base text text-icu ];
  executableHaskellDepends = [ base text text-icu ];
  testHaskellDepends = [ base hspec text text-icu ];
  homepage = "https://github.com/rpearce/slugger";
  description = "Clean URI slugs for Haskell";
  license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
  mainProgram = "slugger";
}
