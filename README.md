# FStarBeam

**F\* to Core Erlang compiler for the BEAM VM.**

Write formally verified code in [F\*](https://www.fstar-lang.org/), compile it to [Core Erlang](https://www.it.uu.se/research/group/hipe/cerl/), and run it natively on the BEAM — Erlang's battle-tested runtime with supervision trees, hot code reloading, and per-process garbage collection.

```
F* source (.fst)
    │  fstar.exe --codegen Extension
    ▼
.ast files
    │  fstar-beam compile
    ▼
.core files (Core Erlang)
    │  erlc
    ▼
.beam files → runs on BEAM VM
```

## Quick Start

```bash
# Enter the development shell (includes OCaml, Erlang, F*)
nix develop

# Build the compiler
dune build

# Run the test suite (91 unit tests + 8 BEAM golden tests)
dune runtest
```

## Example: Verified Factorial on the BEAM

Write your F\* module:

```fstar
(* Factorial.fst *)
module Factorial

let rec fac (n : nat) : Tot nat (decreases n) =
  if n = 0 then 1
  else n * fac (n - 1)

let main () : ML unit =
  FStar.IO.print_string (string_of_int (fac 10));
  FStar.IO.print_string "\n"
```

F\* verifies this terminates (via `decreases n`) and type-checks it against the `nat` refinement. Then compile to BEAM:

```bash
# Step 1: F* type-checks and extracts to .ast
fstar.exe --codegen Extension --odir _build Factorial.fst

# Step 2: Translate to Core Erlang
fstar-beam compile _build/Factorial.ast -o _build/factorial.core

# Step 3: Compile to BEAM bytecode
erlc -o _build _build/factorial.core

# Or do it all at once:
fstar-beam build Factorial.fst --output-dir _build
```

The generated Core Erlang:

```erlang
module 'factorial' ['fac'/1, 'main'/1]
    attributes []

'fac'/1 =
    fun (N) ->
          case call 'erlang':'=:=' (N, 0) of
          'true' when 'true' -> 1
          'false' when 'true' ->
              call 'erlang':'*' (N, apply 'fac'/1 (call 'erlang':'-' (N, 1)))
        end

'main'/1 =
    fun (_unit) ->
          do  call 'io':'put_chars' (call 'erlang':'integer_to_list' (apply 'fac'/1 (10)))
        call 'io':'put_chars' ("\n")
end
```

Run it:

```bash
$ erl -noshell -pa _build -eval "factorial:main(ok)" -s init stop
3628800
```

## Calling from Erlang

Every exported F\* function becomes a regular BEAM function. Call it like any other module:

```erlang
%% my_app.erl
-module(my_app).
-export([run/0]).

run() ->
    %% Call the verified factorial function
    Result = factorial:fac(20),
    io:format("20! = ~p~n", [Result]),

    %% Pattern match on ADT constructors (atoms and tagged tuples)
    Color = beam_adt:to_str('Green'),
    io:format("Color: ~s~n", [Color]).
```

```bash
$ erlc my_app.erl
$ erl -noshell -pa _build -eval "my_app:run()" -s init stop
20! = 2432902008176640000
Color: green
```

## Calling from Elixir

BEAM modules are directly callable from Elixir with the `:module` atom syntax:

```elixir
# In an Elixir project, add the .beam files to your code path

# Call verified F* functions directly
iex> :factorial.fac(10)
3628800

iex> :factorial.fac(0)
1

# ADT constructors are atoms (nullary) or tagged tuples (n-ary)
iex> :beam_adt.to_str(:Green)
"green"

iex> :beam_adt.to_str(:Red)
"red"
```

To use in a Mix project, copy the `.beam` files to `priv/` and add to the code path:

```elixir
# config/config.exs or runtime.exs
Code.append_path("priv/fstar_beam")
```

```elixir
# lib/my_app.ex
defmodule MyApp do
  def verified_factorial(n) do
    :factorial.fac(n)
  end
end
```

## Type Encoding

| F\* | BEAM | Example |
|-----|------|---------|
| `unit` | atom `'ok'` | `()` → `'ok'` |
| `bool` | atoms `'true'`/`'false'` | `true` → `'true'` |
| `int` | arbitrary-precision integer | `42` → `42` |
| `string` | charlist | `"hello"` → `"hello"` |
| `(a, b)` | tuple `{A, B}` | `(1, 2)` → `{1, 2}` |
| `list a` | native list `[H \| T]` | `[1;2;3]` → `[1, 2, 3]` |
| `option a` | `{some, V}` / `none` | `Some 1` → `{some, 1}` |
| Nullary constructor | atom | `Red` → `'Red'` |
| N-ary constructor | tagged tuple | `Rgb(1,2,3)` → `{'Rgb', 1, 2, 3}` |
| Records | maps | `{x=1; y=2}` → `#{x => 1, y => 2}` |

## CLI Reference

```
fstar-beam build INPUT [--output-dir DIR]
    Full pipeline: .fst → .ast → .core → .beam

fstar-beam compile INPUT [-o OUTPUT]
    Compile .ast to .core

fstar-beam emit INPUT
    Emit .core to stdout

fstar-beam check INPUT
    Translate and validate with erlc
```

## Project Structure

```
src/             F* source files (verified core logic — source of truth)
lib/             OCaml library (translator, emitter, runtime mapping)
bin/             CLI (thin cmdliner wrapper)
runtime/src/     Erlang support modules (fstar_pervasives, fstar_list, etc.)
test/            91 unit tests + 8 BEAM golden tests
test/golden/     .fst fixtures, .core golden files, .expected stdout
```

### Architecture

The core translation logic lives in `lib/` (OCaml — the live compiler).
Parallel F\* sources in `src/` capture the same algorithms for eventual
verification, but they are **currently out of sync with `lib/`** and are
not yet extracted into the build — treat them as a design reference, not
as executable code.

#### Closure plan: making `src/*.fst` canonical

What it would take to delete the hand-written `lib/*.ml` copies and have
`dune` build the library from extracted F\* output instead.

**1. Feature-parity gaps in `src/` vs `lib/`.** Before extraction is
worth wiring up, `src/*.fst` has to catch up:

- `src/Translate.fst` — missing `value_bindings` tracking and nullary
  auto-application, `arity_of_let_def` + `ld_add_unit`-aware arity,
  saturated / partial / over-application dispatch for non-builtin calls,
  short-circuit `&&`/`||` desugaring and eta-expansion
  (`translate_short_circuit`, `translate_short_circuit_ref`), stdlib-
  clash `m_`-prefix handling, record patterns via `Pat_alias` +
  `maps:get` lets, `Translation_error` instead of sentinel atoms, and
  `Warn_exception_dropped` for `MI_exn`.
- `src/NameMangling.fst` — missing `stdlib_modules` list / `m_` prefix,
  and the leading-`_` / empty-name branches of `mangle_var`.
- `src/Runtime.fst` — missing `is_short_circuit_op`, `PathMap` (O(log n)
  lookup), and roughly half the builtin table (`fstar_list.*`,
  `fstar_string.*`, `fstar_pervasives.fst`/`snd`, `parse_int`, etc.).
- `src/Emit.fst` — missing `escape_atom_char` / non-printable octal
  escaping and the named `i_*` indentation constants.
- No F\* counterpart to `lib/ingest.ml` (881 lines of OCaml-extraction
  parsing) — this one probably stays in OCaml; it's plumbing, not
  verifiable logic.

**2. Extraction pipeline.** Add a `src/dune` with a rule that invokes
`fstar.exe --codegen OCaml --odir . src/*.fst` (the same invocation
`bin/main.ml:74` already uses on user code), feeding the generated
`.ml` into a second `(library ...)` stanza that `fstar_beam` depends
on. Outputs land in `_build/` — never committed (see `Makefile:27`,
which already stubs this out). In `flake.nix`, add `pkgs.fstar` to
`buildInputs` of the `fstar-beam` derivation so the rule has
`fstar.exe` at build time (currently only `checks.integration` pulls
it in).

**3. Cut-over criteria.** Delete a `lib/*.ml` module only after the
full test suite — `dune runtest` (91 unit + 8 BEAM golden) **and**
`nix flake check` (which runs `test/integration/run_tests.sh`) — passes
with its F\*-extracted replacement swapped in. Golden files in
`test/golden/` must match byte-for-byte; any diff means a behavioural
regression, not a cosmetic one.

**4. Minimum viable path.** Start with `src/NameMangling.fst`: it's the
smallest module, pure-`Tot`, zero dependencies on the rest of `src/`.
Extract it, alias the generated module as `Name_mangling` in
`lib/dune`, delete `lib/name_mangling.ml`, and confirm all tests still
pass. That proves the pipeline works end-to-end before tackling
`Translate.fst`.

**5. Known blockers.**

- F\*'s `--codegen OCaml` produces `.ml` that uses
  `Prims.*` / `FStar_List_Tot_Base.*` runtime modules; linking the
  output means either vendoring those (they ship with the F\*
  distribution under `ulib/ml/`) or depending on an installed
  `fstar-tactics-lib` / equivalent — neither is currently in
  `flake.nix`.
- The extracted `.ml` won't match `lib/*.ml` naming (`Translate.ml`
  vs `translate.ml`, capitalised constructors, curried arrows instead
  of tupled arguments). Call-sites in `bin/main.ml` and tests will
  need updating, or a thin shim layer added.
- Several `lib/*.ml` functions raise exceptions (`Translation_error`,
  `Failure`); the F\* counterparts will need either an effectful
  return type (`ML` / `Exn`) or a `result`-style sum — picking which
  determines how much of the call graph has to change.
- `lib/runtime.ml` uses `Map.Make` for O(log n) lookup;
  `src/Runtime.fst` currently does O(n) `List.find`. Either accept
  the perf hit post-extraction or port to `FStar.OrdMap` first.

```
lib/core_erlang.ml     Core Erlang AST types
lib/emit.ml            Core Erlang pretty-printer (100% coverage)
lib/translate.ml       F* AST → Core Erlang translation engine
lib/name_mangling.ml   F* ↔ Erlang naming conventions
lib/runtime.ml         F* stdlib → BEAM builtin mapping (O(log n) lookup)
lib/ingest.ml          .ast deserialization (stub — requires fstar.compiler)
```

## Building

```bash
# Nix (recommended)
nix build                    # Wrapped binary with Erlang runtime
nix build .#runtime          # Compiled Erlang support modules
nix build .#unwrapped        # Bare OCaml binary
nix flake check              # All checks (build + tests + warnings-as-errors)

# Development
nix develop                  # Shell with all tools
dune build                   # Build
dune runtest                 # Run all tests
nix run .#coverage           # Code coverage report (99.12%)

# Regenerate golden files after translator changes
dune exec test/gen_golden.exe
```

## Status

FStarBeam is functional for pure F\* programs. The full pipeline — verify, translate, compile, execute — works end-to-end on the BEAM VM.

**Working:**
- Arithmetic, comparisons, boolean operators
- Recursive and higher-order functions
- Algebraic data types with pattern matching
- Lists and options (native BEAM representation)
- Records (as Erlang maps)
- Local let bindings (non-recursive and recursive)
- Short-circuit `&&`/`||` (case-expression desugaring)
- Erlang runtime support modules
- 99 tests, 99.12% code coverage, warnings-as-errors

**Not yet implemented:**
- `.ast` file deserialization (stub in `ingest.ml`; the `.ml` loader from
  `fstar.exe --codegen OCaml` is the primary path and is fully wired up)
- Mutual recursion across modules
- Exception handling — `MI_exn` declarations are dropped with a warning
- Binary/bitstring types
- Process primitives (spawn, send, receive) — AST nodes exist in
  `core_erlang.ml` and the emitter is tested against erlc, but the
  translator doesn't generate them yet
