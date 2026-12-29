# shsc (Slop Haskell Compiler): a fast Haskell compiler and toolchain

Goal: beat GHC's compile times while growing from Haskell 2010 to `GHC2024`.

## Decisions

| Topic | Decision | Status |
| --- | --- | --- |
| Implementation language | Rust, stable toolchain | chosen as default, can still change |
| Building shsc itself | debug builds may use rustc's Cranelift backend (`./dev`); it must never be needed | chosen |
| Measuring compile speed | always with an optimized (`--release`) build of shsc | chosen |
| Haskell dev builds | Cranelift library, first backend to be built | chosen |
| Haskell optimized builds | generated C compiled with clang; direct LLVM only if nofib shows the C route holds runtime speed back | chosen |
| Compilation unit | whole program: parse and check every module, drop unreachable code, then generate code | chosen for Stage 1 |
| Garbage collector, early stages | bdwgc (conservative, non-moving), linked into compiled programs only and kept behind a small allocation interface in `rts/`. Pointers must stay visible to it, so no tag bits that hide them | chosen |
| Garbage collector, later | our own copying, generational collector behind the same interface | goal |
| Dependencies | none in the compiler apart from a codegen library | rule |
| Dependencies of the toolchain manager (Stage 3) | exception to the rule: `ureq`, `flate2`, `tar` and `sha2`. HTTP, TLS, tar, gzip and SHA-256 are never hand-written | chosen |
| Packages | `shsc.mod` and `shsc.lock` in the project, one read-only store for the machine, a backtracking resolver because Hackage has upper bounds, no code of a package ever run. See `docs/packages.md` | chosen |

## Pipeline

Every pass is a function from one flat, index-based structure to the next. Every
structure has a human-readable dump: `shsc dump <stage> FILE.hs`.

| # | Pass | Crate / module | Input to output | Dump |
| --- | --- | --- | --- | --- |
| 1 | Lexer | `syntax::lexer` | text to `Token[]` | `tokens` |
| 1 | Layout | `syntax::layout` | `Token[]` to tokens with virtual braces | `layout` |
| 2 | Parser | `syntax::parser` | tokens to flat AST | `ast` |
| 3 | Renamer, module resolver | `front::rename` | AST to resolved HIR, binding groups in dependency order | `hir` |
| 4 | Typechecker | `front::typecheck` | HIR to HIR plus type and evidence tables | `types` |
| 5 | Desugarer | `front::desugar` | HIR plus tables to typed Core | `core` |
| 6 | Optimizer | `core::opt` | Core to Core | `core-opt` |
| 7 | STG lowering, codegen, runtime | `back`, `rts/` | Core to STG to object code | `stg` |

### Layout and `parse-error(t)`

`Layout` is pulled by the parser one token at a time. It inserts virtual tokens
from indentation. When the parser cannot continue an implicit block with the
current token, it calls `close_implicit`. This implements the report's
`parse-error(t)` rule without backtracking. `layout::standalone` replaces the
parser with bracket and keyword matching, so the pass can be tested alone.

### Data layout rules

- Nodes live in `Vec`s and refer to each other by `u32` ids. No `Box` trees.
- Names are interned (`Sym`). Types are hash-consed.
- Spans live beside nodes, not in them.

## Interactive prompt

`shsci [-iDIR] [FILE.hs | MODULE]` works like ghci. It is a link to `shsc`, which
starts the prompt under that name; `shsc repl` does the same. `crates/repl` holds it.

- **Two processes.** The prompt compiles; an evaluator (`rt.c` with `repl.c`)
  runs the code. Machine code travels over a socket to addresses that
  `back::live` linked it for. A crash ends the evaluator, not the session.
- **Every input is a module** behind the library and the user's modules. The
  front end runs over all of them for each input (5 to 10 ms). Earlier inputs
  are in scope through `load::Context`, the latest first.
- **Constants live on.** An input brings all code it needs, except for constants
  of user modules and earlier inputs. The evaluator keeps those, and later code
  refers to their addresses (`Op::Live`). So nothing is computed or run twice.
- **Expressions** become three candidates, as in GHC: run it and print the
  result, just run it, print it. The first one that type checks is used.
- The first line of a generated module starts with a form feed and does not
  count, so messages show the user's own lines.
- **Colour** (`syntax::colour`) is painted over finished text, so the text is the
  same without it. Only the terminal's basic colours are used. It is off when the
  output is not a terminal, with `NO_COLOR`, and after `:set color off`. What a
  program prints itself is never coloured. `shsc` colours its errors the same way.
- `tests/repl` has transcripts that were compared with ghci's.
- Not there yet: the debugger (`:break`, `:step`, `:trace`), `:def`, `:cmd`.

## Language server

`shsc lsp` speaks the Language Server Protocol; `crates/lsp` holds it, the small
JSON reader and writer included. Setup is in `docs/editors.md`.

- **No incremental engine.** Every change checks the file and all it imports again.
  That takes 10 to 20 ms, library included, because only the parsed library is kept
  between runs. Measure before adding anything smarter.
- **Broken files.** `parser::parse_recover` leaves `Expr::Bad` in gaps, treats missing
  brackets as there, and drops only the item it cannot read. Names from dropped parts
  (`Ast::lost`) and missing modules are not reported a second time. `parser::parse`
  is the same parser and stops at the first error.
- **Names.** `rename::rename_indexed` also returns every use of a name with its place
  (`Index`). Definition, uses, rename and highlighting all come from it.
- **Rename** checks the program as it would be afterwards, and refuses when a name
  would change its meaning or an error would appear.
- A crash of the compiler costs one answer, not the server. `crates/lsp/src/fuzz.rs`
  damages programs at random; run it longer with
  `FUZZ_ROUNDS=250 tools/capped.sh cargo test -p lsp`.
- **Packages.** The units of a project come from `packages::for_editor`, which neither
  fetches nor writes: the editor never waits for the network.
- `crates/shsc/tests/lsp.rs` plays editor sessions.

## Stages

1. **Haskell 2010 core.** Exit: 100% of the filtered `compile_and_run` Haskell
   2010 tests, and the basic `nofib` spectral programs compile and run.
2. **`GHC2024` subset.** Exit: that subset of `compile_and_run`, and compile time
   at least 2x faster than `ghc -O0` on medium modules.
3. **Toolchain manager.** `build`, `run`, `test`, `fmt`, `pkg`, with
   content-addressed caching, lockfiles and Hackage fetching.
4. **Boss fight.** `TypeFamilies`, `DataKinds`, `CPP`, `TemplateHaskell`,
   `ghc-prim` compatibility, real Hackage libraries.
   Final exit: shsc compiles GHC's own codebase, and the GHC built that way works:
   it compiles programs correctly itself.

A stage is done only when its named suites were run and passed. Results, failures
included, go in `docs/results.md`.

## Working rules

- One pass per commit series. Never change the parser, typechecker and codegen in
  one step.
- Each pass has unit tests and golden snapshots under `tests/golden`. Refresh
  them with `UPDATE_GOLDEN=1 cargo test`, and read the diff.
- An incremental debug build stays under 2 seconds.
