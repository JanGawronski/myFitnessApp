{
  description = "myFitnessApp";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  };

  outputs = { self, nixpkgs }:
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
      packages = forAllSystems (system:
        let
          pkgs = import nixpkgs {
            inherit system;
          };

          ghc = pkgs.haskellPackages.ghcWithPackages (hp:
            with hp; [
              optparse-applicative
              cassava
            ]);

          myFitnessApp = pkgs.stdenv.mkDerivation {
            pname = "myFitnessApp";
            version = "1.0.0";

            src = self;

            nativeBuildInputs = [
              ghc
              pkgs.installShellFiles
            ];

            buildPhase = ''
              runHook preBuild

              ghc Main.hs -O2 -o myFitnessApp -outputdir out

              runHook postBuild
            '';

            installPhase = ''
              runHook preInstall

              install -Dm755 myFitnessApp "$out/bin/myFitnessApp"

              "$out/bin/myFitnessApp" \
                --bash-completion-script "$out/bin/myFitnessApp" \
                > myFitnessApp.bash

              "$out/bin/myFitnessApp" \
                --zsh-completion-script "$out/bin/myFitnessApp" \
                > _myFitnessApp

              "$out/bin/myFitnessApp" \
                --fish-completion-script "$out/bin/myFitnessApp" \
                > myFitnessApp.fish

              installShellCompletion \
                --bash myFitnessApp.bash \
                --zsh _myFitnessApp \
                --fish myFitnessApp.fish

              install -Dm644 LICENSE "$out/share/licenses/myFitnessApp/LICENSE"

              runHook postInstall
            '';

            meta = {
              description = "Food, meal, exercise and weight tracker";
              homepage = "https://github.com/jangawronski/myFitnessApp";
              license = pkgs.lib.licenses.unlicense;
              platforms = pkgs.lib.platforms.unix;
              mainProgram = "myFitnessApp";
            };
          };
        in
        {
          default = myFitnessApp;
          myFitnessApp = myFitnessApp;
        }
      );

      apps = forAllSystems (system:
        let
          package = self.packages.${system}.default;
        in
        {
          default = {
            type = "app";
            program = "${package}/bin/myFitnessApp";
          };
        }
      );

      devShells = forAllSystems (system:
        let
          pkgs = import nixpkgs {
            inherit system;
          };

          ghc = pkgs.haskellPackages.ghcWithPackages (hp:
            with hp; [
              optparse-applicative
              cassava
            ]);
        in
        {
          default = pkgs.mkShell {
            packages = [
              ghc
              pkgs.haskell-language-server
            ];
          };
        }
      );
    };
}
