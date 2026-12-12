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
            leanPackages.batteries
            leanPackages.lean4
            racket
            gleam
          ];
        };

        apps = {
          day01 = mkApp {
            name = "day01";
            runtimeInputs = [
              pkgs.duckdb
            ];
            script = "time duckdb < ./src/day01.sql";
          };

          day02 = mkApp {
            name = "day02";
            runtimeInputs = [
              pkgs.beam29Packages.erlang
            ];
            script = "time erl -noshell -pa src -s day02 main -s init stop";
          };

          day03 = mkApp {
            name = "day03";
            runtimeInputs = [
              pkgs.rustc
            ];
            script = "rustc src/day03.rs && time ./src/day03";
          };

          day04 = mkApp {
            name = "day04";
            runtimeInputs = [
              pkgs.leanPackages.batteries
              pkgs.leanPackages.lean4
            ];
            script = "time lake exe day04";
          };

          day05 = mkApp {
            name = "day05";
            runtimeInputs = [
              pkgs.racket
            ];
            script = "time racket src/day05.rkt";
          };

          day06 = mkApp {
            name = "day06";
            runtimeInputs = [
              pkgs.beam29Packages.erlang
              pkgs.gleam
            ];
            script = "time gleam run -m day06";
          };

        };
      }
    );
}
