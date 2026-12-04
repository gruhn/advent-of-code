{
  description = "Advent of Code 2026";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};

        mkApp = { name, runtimeInputs, script }: {
          type = "app";
          program = "${pkgs.writeShellApplication {
            name = name;
            runtimeInputs = runtimeInputs;
            text = script;
          }}/bin/" + name;
        };
      in
      {
        devShells.default = pkgs.mkShell {
          buildInputs = with pkgs; [
            erlang-language-platform
            rust-analyzer
            cargo
          ];
        };

        apps = {
          day01 = mkApp {
            name = "day01";
            runtimeInputs = [
              pkgs.duckdb
            ];
            script = "cat day01.sql | duckdb";
          };

          day02 = mkApp {
            name = "day02";
            runtimeInputs = [
              pkgs.beam29Packages.erlang
            ];
            script = "erl -noshell -s day02 main -s init stop";
          };

          day03 = mkApp {
            name = "day03";
            runtimeInputs = [
              pkgs.rustc
            ];
            script = "rustc day03.rs && ./day03";
          };
        };
      }
    );
}
