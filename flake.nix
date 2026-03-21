{
  description = "FStarBeam — F* to Core Erlang extraction backend for the BEAM VM";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    gitlab-ci = {
      url = "gitlab:platonic/gitlab-ci.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = { self, nixpkgs, flake-utils, gitlab-ci }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        ocamlPackages = pkgs.ocaml-ng.ocamlPackages_5_2;

        fstar-beam = ocamlPackages.buildDunePackage {
          pname = "fstar_beam";
          version = "0.1.0";
          src = pkgs.lib.cleanSource ./.;
          duneVersion = "3";

          buildInputs = with ocamlPackages; [
            cmdliner
            alcotest
          ];

          doCheck = true;
        };

        erlangRuntime = pkgs.stdenv.mkDerivation {
          pname = "fstar-beam-runtime";
          version = "0.1.0";
          src = ./runtime;

          nativeBuildInputs = [ pkgs.erlang ];

          buildPhase = ''
            mkdir -p ebin
            for f in src/*.erl; do
              erlc -o ebin "$f"
            done
          '';

          installPhase = ''
            mkdir -p $out/lib/fstar_beam/ebin
            cp ebin/*.beam $out/lib/fstar_beam/ebin/
            cp src/fstar_beam.app.src $out/lib/fstar_beam/ebin/fstar_beam.app
          '';
        };

        wrappedBinary = pkgs.symlinkJoin {
          name = "fstar-beam";
          paths = [ fstar-beam ];
          buildInputs = [ pkgs.makeWrapper ];
          postBuild = ''
            wrapProgram $out/bin/fstar-beam \
              --set FSTAR_BEAM_RUNTIME "${erlangRuntime}/lib/fstar_beam/ebin" \
              --prefix PATH : "${pkgs.erlang}/bin"
          '';
        };

      in {
        packages = {
          default = wrappedBinary;
          runtime = erlangRuntime;
          unwrapped = fstar-beam;
        };

        checks = {
          build = fstar-beam;
          runtime = erlangRuntime;
        };

        apps = {
          default = {
            type = "app";
            program = "${wrappedBinary}/bin/fstar-beam";
          };
        } // (if gitlab-ci.apps ? ${system} then {
          inherit (gitlab-ci.apps.${system}) gitlab-ci;
        } else {});

        devShells.default = pkgs.mkShell {
          inputsFrom = [ fstar-beam ];

          packages = with pkgs; [
            erlang
            ocamlPackages.utop
            ocamlPackages.ocaml-lsp
            ocamlPackages.ocamlformat
          ];
        };
      });
}
