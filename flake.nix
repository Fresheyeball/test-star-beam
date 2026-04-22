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
        # F* ships its OCaml runtime (Prims, FStar_String, FStar_List_Tot_Base,
        # etc.) built against a specific OCaml version; mismatching here means
        # extracted modules can't link. Track the F* package's OCaml.
        ocamlPackages = pkgs.ocaml-ng.ocamlPackages_5_3;

        fstar-beam = ocamlPackages.buildDunePackage {
          pname = "fstar_beam";
          version = "0.1.0";
          src = pkgs.lib.cleanSource ./.;
          duneVersion = "3";

          # [pkgs.fstar] ships both [fstar.exe] (extractor binary, needs
          # to be on PATH at build time => [nativeBuildInputs]) and the
          # OCaml runtime library [fstar.lib] (linked into the extracted
          # [.ml], needs OCAMLPATH entry => [buildInputs]). Listing it in
          # both is the standard dune-in-nix idiom for packages that are
          # simultaneously a tool and a library.
          nativeBuildInputs = [ pkgs.fstar ];

          buildInputs = with ocamlPackages; [
            cmdliner
            alcotest
            bisect_ppx
            pkgs.fstar
          ];

          nativeCheckInputs = [ pkgs.erlang ];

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
            # Let the caller's Erlang toolchain win when one is already on PATH.
            # That keeps BEAM output aligned with the runtime OTP version used by
            # the consuming project, while still providing a fallback here.
            wrapProgram $out/bin/fstar-beam \
              --set FSTAR_BEAM_RUNTIME "${erlangRuntime}/lib/fstar_beam/ebin" \
              --suffix PATH : "${pkgs.erlang}/bin"
          '';
        };

        coverageReport = pkgs.writeShellScriptBin "coverage" ''
          set -euo pipefail
          TOPLEVEL="$(git rev-parse --show-toplevel 2>/dev/null || echo .)"
          exec nix develop "$TOPLEVEL" --command bash -c '
            set -euo pipefail
            cd "'"$TOPLEVEL"'"
            find _build -name "*.coverage" -delete 2>/dev/null || true
            echo "Building with coverage instrumentation..."
            dune clean
            BISECT_ENABLE=yes dune runtest --instrument-with bisect_ppx --force
            echo "Generating coverage report..."
            bisect-ppx-report html \
              --coverage-path=_build/default \
              --source-path=. \
              -o _coverage
            bisect-ppx-report summary \
              --coverage-path=_build/default
            echo ""
            echo "HTML report: _coverage/index.html"
          '
        '';

      in {
        packages = {
          default = wrappedBinary;
          runtime = erlangRuntime;
          unwrapped = fstar-beam;
        };

        checks = {
          build = fstar-beam;
          integration = pkgs.stdenv.mkDerivation {
            pname = "fstar-beam-integration";
            version = "0.1.0";
            src = pkgs.lib.cleanSource ./.;
            nativeBuildInputs = [ wrappedBinary pkgs.fstar pkgs.erlang ];
            dontConfigure = true;
            dontBuild = true;
            doCheck = true;
            checkPhase = ''
              runHook preCheck
              patchShebangs test/integration/run_tests.sh
              FSTAR_BEAM_RUNTIME=${erlangRuntime}/lib/fstar_beam/ebin \
                test/integration/run_tests.sh
              runHook postCheck
            '';
            installPhase = ''
              mkdir -p $out
            '';
          };
          runtime = erlangRuntime;
        };

        apps = {
          default = {
            type = "app";
            program = "${wrappedBinary}/bin/fstar-beam";
          };
          coverage = {
            type = "app";
            program = "${coverageReport}/bin/coverage";
          };
        } // (if gitlab-ci.apps ? ${system} then {
          inherit (gitlab-ci.apps.${system}) gitlab-ci;
        } else {});

        devShells.default = pkgs.mkShell {
          inputsFrom = [ fstar-beam ];

          packages = with pkgs; [
            erlang
            fstar
            ocamlPackages.utop
            ocamlPackages.ocaml-lsp
            ocamlPackages.ocamlformat
            ocamlPackages.bisect_ppx
            ocamlPackages.ppxlib
          ];
        };
      });
}
