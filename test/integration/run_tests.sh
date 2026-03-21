#!/usr/bin/env bash
# Integration test runner for FStarBeam.
# Requires: fstar.exe, fstar-beam, erlc, erl in PATH.
#
# Each .fst file is:
#   1. Verified and extracted with fstar.exe
#   2. Translated to Core Erlang with fstar-beam
#   3. Compiled with erlc
#   4. Run with erl and compared against expected output

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
BUILD_DIR="${SCRIPT_DIR}/_build"
EXPECTED_DIR="${SCRIPT_DIR}/expected"
RUNTIME_DIR="${SCRIPT_DIR}/../../_build/erl"

RED='\033[0;31m'
GREEN='\033[0;32m'
NC='\033[0m'

pass=0
fail=0
skip=0

mkdir -p "$BUILD_DIR"

# Check prerequisites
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

    # Step 1: F* extraction
    if ! fstar.exe --codegen Extension --odir "$BUILD_DIR" "$fst_file" 2>/dev/null; then
        echo -e "${RED}FAIL${NC} (F* extraction)"
        fail=$((fail + 1))
        continue
    fi

    # Step 2: Translate to Core Erlang
    ast_file="$BUILD_DIR/${base}.ast"
    if ! fstar-beam compile --input "$ast_file" --output "$BUILD_DIR/${base}.core" 2>/dev/null; then
        echo -e "${RED}FAIL${NC} (translation)"
        fail=$((fail + 1))
        continue
    fi

    # Step 3: Compile with erlc
    if ! erlc -o "$BUILD_DIR" "$BUILD_DIR/${base}.core" 2>/dev/null; then
        echo -e "${RED}FAIL${NC} (erlc)"
        fail=$((fail + 1))
        continue
    fi

    # Step 4: Run and compare
    erl_module=$(echo "$base" | tr '[:upper:]' '[:lower:]')
    actual=$(erl -noshell -pa "$BUILD_DIR" -pa "$RUNTIME_DIR" \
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
