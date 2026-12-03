{
  description = "cverity development environment";

  inputs = {
    flake-utils.url = "github:numtide/flake-utils";
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";
  };

  outputs =
    {
      flake-utils,
      nixpkgs,
      ...
    }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        ghcPackages = pkgs.haskell.packages.ghc910;

        haskellTools = [
          ghcPackages.ghc
          ghcPackages.cabal-install
          ghcPackages.ghcid
          ghcPackages.haskell-language-server
          ghcPackages.hlint
          pkgs.haskellPackages.fourmolu
        ];

        cTools =
          with pkgs;
          [
            gcc
            clang
            clang-tools
            llvm
          ];
      in
      {
        formatter = pkgs.nixfmt;

        devShells.default = pkgs.mkShell {
          packages = haskellTools ++ cTools;
        };
      }
    );
}
