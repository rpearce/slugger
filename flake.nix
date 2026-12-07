{
  description = "slugger: Clean URI slugs for Haskell";

  nixConfig = {
    bash-prompt = "[nix]λ ";
  };

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";
  inputs.flake-utils.url = "github:numtide/flake-utils";

  # Used only by ./shell.nix, to reuse the flake's devShell from non-flake
  # tooling (the VS Code "Nix Env Selector" extension, or a bare `nix-shell`).
  inputs.flake-compat = {
    url = "github:edolstra/flake-compat";
    flake = false;
  };

  outputs = { self, nixpkgs, flake-utils, ... }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs { inherit system; };

        # The library, executable and test suite, built against the Haskell
        # package set that ships with the pinned nixpkgs. The build runs the
        # test suite and Haddock.
        #
        # ./slugger.nix is generated from slugger.cabal; after changing the
        # cabal file's dependencies, regenerate it from the dev shell:
        #   cabal2nix . > slugger.nix
        slugger = pkgs.haskellPackages.callPackage ./slugger.nix { };
      in
      {
        apps.default = flake-utils.lib.mkApp {
          drv = slugger;
          exePath = "/bin/slugger";
        };

        packages = {
          inherit slugger;
          default = slugger;
        };

        # `nix develop` drops you into a shell with a GHC that has slugger's
        # dependencies (so `cabal repl` and `.ghci` work), a Hoogle database
        # for `.ghci`'s :hoogle and :doc, and the usual tooling. It doesn't
        # build slugger itself, so the shell (and HLS through direnv) still
        # loads while the code doesn't compile.
        devShells.default = pkgs.haskellPackages.shellFor {
          packages = _: [ slugger ];
          withHoogle = true;
          nativeBuildInputs = [ pkgs.cabal2nix ] ++ (with pkgs.haskellPackages; [
            cabal-install
            haskell-language-server
            hlint
            ormolu
          ]);
        };

        # `nix fmt` formats the Nix files in this repo.
        formatter = pkgs.nixpkgs-fmt;

        # `nix flake check` builds slugger and runs its tests.
        checks = { inherit slugger; };
      }
    );
}
