{
  description = "Cathedral — the game of the mediaeval city";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
  };

  outputs =
    inputs:
    inputs.flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];

      perSystem =
        { pkgs, config, ... }:
        {
          packages.default = pkgs.stdenv.mkDerivation {
            pname = "churchpositive";
            version = "0.1.0";

            src = pkgs.lib.cleanSourceWith {
              src = ./.;
              filter =
                path: _:
                let
                  base = baseNameOf (toString path);
                in
                !(builtins.elem base [
                  ".git"
                  "elm-stuff"
                  "elm.js"
                  "result"
                ]);
            };

            nativeBuildInputs = [
              pkgs.elmPackages.elm
              pkgs.elmPackages.elm-test
            ];

            buildPhase = ''
              export HOME=$TMPDIR
              ${pkgs.elmPackages.fetchElmDeps {
                elmPackages = import ./elm-srcs.nix;
                elmVersion = "0.19.2";
                registryDat = ./registry.dat;
              }}
              mkdir -p $out
              elm make src/Main.elm --output=$out/elm.js --optimize
            '';

            doCheck = true;
            checkPhase = ''
              runHook preCheck
              elm-test
              runHook postCheck
            '';

            installPhase = ''
              runHook preInstall
              cp index.html style.css $out/
              runHook postInstall
            '';
          };

          devShells.default = pkgs.mkShell {
            packages = [
              pkgs.elmPackages.elm
              pkgs.elmPackages.elm-test
              pkgs.elmPackages.elm-format
              pkgs.python3
            ];
          };

          checks.default = config.packages.default;
        };
    };
}
