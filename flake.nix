{
  description = "HROOT";
  inputs = {
    fficxx.url = "github:wavewave/fficxx/master";
    # Use the versions that fficxx is tested with.
    nixpkgs.follows = "fficxx/nixpkgs";
    flake-utils.follows = "fficxx/flake-utils";
  };
  outputs = { self, nixpkgs, flake-utils, fficxx }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs {
          inherit system;
          config.allowBroken = true;
        };

        haskellOverlay = final: self: super:
          (import ./default.nix {
            pkgs = final;
            inherit (final) root;
          } self super);

        # The package set of fficxx has fficxx, fficxx-runtime and stdcxx.
        hpkgsFor = compiler:
          fficxx.packages.${system}.${compiler}.extend (haskellOverlay pkgs);

        mkPackages = compiler: {
          inherit (hpkgsFor compiler)
            HROOT HROOT-core HROOT-graf HROOT-hist HROOT-io HROOT-math HROOT-net
            HROOT-tree HROOT-RooFit HROOT-RooFit-RooStats;
        };

        mkShellFor = compiler:
          let
            hsenv = withHROOT:
              (hpkgsFor compiler).ghcWithPackages (p:
                [
                  p.fficxx
                  p.fficxx-runtime
                  p.stdcxx
                  p.optparse-applicative
                  p.dotgen
                ] ++ (pkgs.lib.optional withHROOT p.HROOT));
            pyenv = pkgs.python3.withPackages
              (p: [ p.sphinx p.sphinx_rtd_theme p.myst-parser ]);
            shBuildInputs = withHROOT: [
              (hsenv withHROOT)
              pyenv
              pkgs.cabal-install
              pkgs.root
              pkgs.nixfmt
              pkgs.graphviz
              pkgs.ormolu
            ];
            mkShell = withHROOT:
              pkgs.mkShell {
                buildInputs = shBuildInputs withHROOT;
                shellHook = ''
                  export PS1="\n[HROOT:\w]$ \0"
                '' + pkgs.lib.optionalString pkgs.stdenv.isDarwin
                  ''export MACOSX_DEPLOYMENT_TARGET="10.16"'';
              };
          in {
            env = mkShell true;
            dev = mkShell false;
          };
        supportedCompilers = [ "ghc9103" "ghc9142" ];
      in {
        packages =
          pkgs.lib.genAttrs supportedCompilers (compiler: hpkgsFor compiler);

        devShells =
          pkgs.lib.genAttrs supportedCompilers (compiler: mkShellFor compiler);

      });
}
