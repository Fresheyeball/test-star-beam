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

        # Runtime library modules (fstar_pervasives, fstar_list, fstar_io, …)
        # compiled to BEAM. Emits a canonical OTP application layout:
        #
        #     $out/lib/fstar_beam/ebin/*.beam
        #     $out/lib/fstar_beam/ebin/fstar_beam.app
        #
        # Downstream consumers put `${erlangRuntime}/lib` on ERL_LIBS and the
        # VM discovers the `fstar_beam` application automatically.
        #
        # Parameterised on `erlang` so downstream callers stuck on an older
        # OTP (which can't read BEAM bytecode emitted by a newer erlc) can
        # produce a runtime that matches their VM. Defaults to `pkgs.erlang`.
        mkErlangRuntime = { erlang ? pkgs.erlang }: pkgs.stdenv.mkDerivation {
          pname = "fstar-beam-runtime";
          version = "0.1.0";
          src = ./runtime;

          nativeBuildInputs = [ erlang ];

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

        erlangRuntime = mkErlangRuntime {};

        # Build a downstream project's F* sources into a canonical
        # `fstar_beam` OTP application — runtime beams + user-extracted
        # beams together under a single code-path entry.
        #
        # Arguments:
        #   src       : directory with .fst sources
        #   name      : derivation pname (default "fstar-app")
        #   version   : derivation version (default "0.1.0")
        #   firstBuild: list of .fst filenames that must be built before the
        #               rest (e.g. shared-type modules that everything else
        #               imports). Order is preserved.
        #   skip      : list of .fst filenames to ignore (e.g. KaRaMeL-only
        #               modules that target WASM, not BEAM).
        #   extraInputs: extra nativeBuildInputs (defaults to just erlang).
        #
        # Output layout:
        #
        #     $out/lib/fstar_beam/ebin/*.beam         # runtime + user modules
        #     $out/lib/fstar_beam/ebin/fstar_beam.app # populated module list
        #
        # Consumers set `ERL_LIBS=${buildFstarApp {…}}/lib:…` and every
        # F*-extracted module becomes loadable via `code:ensure_loaded/1` with
        # no further wiring.
        # `erlang` may be overridden so the BEAM bytecode emitted here lines
        # up with the OTP version that runs the consuming application. The
        # `wrappedBinary` falls back to `pkgs.erlang/bin` only when the
        # caller's PATH does not already supply `erlc`, so swapping `erlang`
        # here is what actually selects the codec.
        buildFstarApp = {
          src,
          name ? "fstar-app",
          version ? "0.1.0",
          firstBuild ? [],
          skip ? [],
          extraInputs ? [],
          erlang ? pkgs.erlang,
        }: let
          runtime = mkErlangRuntime { inherit erlang; };
        in pkgs.stdenv.mkDerivation {
          pname = name;
          inherit version src;

          nativeBuildInputs = [ wrappedBinary pkgs.fstar erlang ] ++ extraInputs;

          buildPhase = let
            firstBuildQuoted = pkgs.lib.concatMapStringsSep " "
              (f: pkgs.lib.escapeShellArg f) firstBuild;
          in ''
            mkdir -p ebin

            # Modules that must be compiled before the rest (shared types,
            # etc.). Build them in the caller-specified order.
            ${pkgs.lib.optionalString (firstBuild != []) ''
              for f in ${firstBuildQuoted}; do
                echo "Building (first) $f..."
                fstar-beam build "$f" --output-dir ebin
              done
            ''}

            # Build everything else, excluding already-built and skip-listed.
            for f in *.fst; do
              ${pkgs.lib.optionalString (firstBuild != []) ''
                case "$f" in
                  ${pkgs.lib.concatMapStringsSep "|" (f: pkgs.lib.escapeShellArg f) firstBuild})
                    continue;;
                esac
              ''}
              ${pkgs.lib.optionalString (skip != []) ''
                case "$f" in
                  ${pkgs.lib.concatMapStringsSep "|" (f: pkgs.lib.escapeShellArg f) skip})
                    echo "Skipping $f (in skip list)"
                    continue;;
                esac
              ''}
              echo "Building $f..."
              fstar-beam build "$f" --output-dir ebin
            done
          '';

          # Install into canonical OTP layout. The `.app` file's module list
          # is regenerated from the actual built beams so downstream callers
          # can `application:ensure_all_started(fstar_beam)` and have every
          # user module visible to `application:get_key/2`.
          installPhase = ''
            mkdir -p $out/lib/fstar_beam/ebin
            cp ebin/*.beam $out/lib/fstar_beam/ebin/
            cp ${runtime}/lib/fstar_beam/ebin/*.beam $out/lib/fstar_beam/ebin/

            mods=""
            for b in $out/lib/fstar_beam/ebin/*.beam; do
              base="$(basename "$b" .beam)"
              if [ -z "$mods" ]; then mods="$base"; else mods="$mods, $base"; fi
            done

            cat > $out/lib/fstar_beam/ebin/fstar_beam.app <<EOF
{application, fstar_beam,
 [{description, "FStarBeam runtime + verified modules"},
  {vsn, "${version}"},
  {modules, [$mods]},
  {registered, []},
  {applications, [kernel, stdlib]}]}.
EOF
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

        # Library functions for downstream flakes. Expose the canonical
        # OTP-app builder so consumers don't have to hand-roll the install
        # phase and mis-name the output directory.
        #
        # `mkErlangRuntime { erlang = pkgs.beam.packages.erlang_27.erlang; }`
        # lets a downstream project pick a different OTP without forking the
        # flake input. `buildFstarApp` accepts the same `erlang` argument.
        lib = {
          inherit buildFstarApp erlangRuntime mkErlangRuntime;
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

          # Exercise buildFstarApp on a tiny Factorial module and verify the
          # resulting OTP layout is discoverable via ERL_LIBS. This is the
          # contract downstream projects depend on: put `${app}/lib` on
          # ERL_LIBS and `code:ensure_loaded/1` must find user modules with
          # no extra wiring.
          build-fstar-app = let
            factorialApp = buildFstarApp {
              name = "factorial-app";
              src = ./test/integration;
              # Only build Factorial.fst; everything else lives in integration
              # tests that exercise different codegen paths and aren't needed
              # for this layout check.
              skip = [
                "Adt.fst" "Basic.fst" "HigherOrder.fst" "Lists.fst"
                "RecordFold.fst" "RecordPattern.fst" "Records.fst"
                "Tuple.fst" "ValueBindings.fst"
              ];
            };
          in pkgs.stdenv.mkDerivation {
            pname = "build-fstar-app-check";
            version = "0.1.0";
            dontUnpack = true;
            dontConfigure = true;
            dontBuild = true;
            doCheck = true;
            nativeBuildInputs = [ pkgs.erlang ];
            checkPhase = ''
              runHook preCheck

              # 1. Canonical OTP layout: ebin under app name, .app present.
              test -f ${factorialApp}/lib/fstar_beam/ebin/factorial.beam \
                || { echo "FAIL: factorial.beam missing"; exit 1; }
              test -f ${factorialApp}/lib/fstar_beam/ebin/fstar_pervasives.beam \
                || { echo "FAIL: fstar_pervasives.beam missing"; exit 1; }
              test -f ${factorialApp}/lib/fstar_beam/ebin/fstar_beam.app \
                || { echo "FAIL: fstar_beam.app missing"; exit 1; }

              # 2. .app module list is populated, not empty.
              if ! grep -q 'factorial' ${factorialApp}/lib/fstar_beam/ebin/fstar_beam.app; then
                echo "FAIL: .app does not list 'factorial'"
                cat ${factorialApp}/lib/fstar_beam/ebin/fstar_beam.app
                exit 1
              fi

              # 3. ERL_LIBS discovery actually works — the whole point.
              export ERL_LIBS=${factorialApp}/lib
              result=$(erl -noshell -eval \
                'case code:ensure_loaded(factorial) of
                   {module, factorial} -> io:format("OK~n");
                   E -> io:format("FAIL: ~p~n", [E])
                 end, halt().')
              echo "ensure_loaded result: $result"
              echo "$result" | grep -q '^OK$' \
                || { echo "FAIL: factorial not loadable via ERL_LIBS"; exit 1; }

              runHook postCheck
            '';
            installPhase = "mkdir -p $out";
          };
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
