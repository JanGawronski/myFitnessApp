{
  description = "Haskell development environment";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  };

  outputs = { nixpkgs, ... }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];

      forAllSystems = nixpkgs.lib.genAttrs systems;
    in
    {
      devShells = forAllSystems (system:
        let
          pkgs = import nixpkgs {
            inherit system;
          };

          ghc = pkgs.haskellPackages.ghcWithPackages (hp:
            with hp; [
              cassava
              optparse-applicative
            ]);
        in
        {
          default = pkgs.mkShell {
            packages = [
              ghc
              pkgs.haskellPackages.haskell-language-server
            ];
          };
        }
      );
    };
}
