#!/usr/bin/env bash
# Integration test runner for FStarBeam.
# Requires: fstar.exe, fstar-beam, erlc, erl in PATH.
#
# Each .fst file is:
#   1. Built end-to-end with `fstar-beam build`
#   2. Run with erl and compared against expected output

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
BUILD_DIR="${SCRIPT_DIR}/_build"
EXPECTED_DIR="${SCRIPT_DIR}/expected"
RUNTIME_DIR="${FSTAR_BEAM_RUNTIME:?FSTAR_BEAM_RUNTIME must point at the runtime ebin directory}"

RED='\033[0;31m'
GREEN='\033[0;32m'
NC='\033[0m'

pass=0
fail=0
skip=0

mkdir -p "$BUILD_DIR"

for cmd in fstar.exe fstar-beam erlc erl; do
    if ! command -v "$cmd" &>/dev/null; then
        echo "SKIP: $cmd not found in PATH"
        exit 0
    fi
done

for fst_file in "$SCRIPT_DIR"/*.fst; do
    [ -f "$fst_file" ] || continue
    base=$(basename "$fst_file" .fst)
    expected_file="$EXPECTED_DIR/${base}.expected"

    if [ ! -f "$expected_file" ]; then
        echo -e "  ${RED}SKIP${NC} $base (no expected output)"
        skip=$((skip + 1))
        continue
    fi

    echo -n "  Testing $base... "

    # Isolate each test's output — some test module names clash with
    # Erlang stdlib (e.g. Lists -> `lists`) and would poison later tests
    # if all artefacts shared one directory on the code path.
    test_build="$BUILD_DIR/$base"
    rm -rf "$test_build"
    mkdir -p "$test_build"

    build_log="$test_build/build.log"
    if ! fstar-beam build "$fst_file" --output-dir "$test_build" >"$build_log" 2>&1; then
        echo -e "${RED}FAIL${NC} (build)"
        sed 's/^/      /' "$build_log"
        fail=$((fail + 1))
        continue
    fi

    # Pick the actual module name produced by the build — the mangler
    # prefixes stdlib clashes (e.g. Lists -> m_lists), so we can't just
    # lowercase the filename.
    beam_file=$(ls "$test_build"/*.beam 2>/dev/null | head -n 1)
    if [ -z "$beam_file" ]; then
        echo -e "${RED}FAIL${NC} (no .beam produced)"
        fail=$((fail + 1))
        continue
    fi
    erl_module=$(basename "$beam_file" .beam)
    actual=$(erl -noshell -pa "$test_build" -pa "$RUNTIME_DIR" \
        -eval "${erl_module}:main(ok)" -s init stop 2>&1 || true)
    expected=$(cat "$expected_file")

    if [ "$actual" = "$expected" ]; then
        echo -e "${GREEN}OK${NC}"
        pass=$((pass + 1))
    else
        echo -e "${RED}FAIL${NC} (output mismatch)"
        echo "    expected: $expected"
        echo "    actual:   $actual"
        fail=$((fail + 1))
    fi
done

echo ""
echo "Results: $pass passed, $fail failed, $skip skipped"
[ "$fail" -eq 0 ]
