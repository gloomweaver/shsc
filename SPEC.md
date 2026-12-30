# shsc (Slop Haskell Compiler): a fast Haskell compiler and toolchain

Goal: beat GHC's compile times while growing from Haskell 2010 to `GHC2024`.

## Decisions

| Topic | Decision | Status |
| --- | --- | --- |
| Implementation language | Rust, stable toolchain | chosen as default, can still change |
| Building shsc itself | debug builds may use rustc's Cranelift backend (`./dev`); it must never be needed | chosen |
| Measuring compile speed | always with an optimized (`--release`) build of shsc | chosen |
| Haskell dev builds | Cranelift library, first backend to be built | chosen |
| Haskell optimized builds | `shsc build -O`: generated C (`back::c`) compiled with clang 20 or later; direct LLVM only if nofib shows the C route holds runtime speed back | done, being tuned |
| Compilation unit | `--release`: whole program: check every module, drop unreachable code, then generate code. Development builds: optimised code and machine code of one module at a time, kept between builds. What is known of the library and packages after checking is kept for both | used |
| Garbage collector | our own: two generations, mostly copying, in `crates/back/rt/gc.h`. It took the place of bdwgc, which served the early stages | done |
| Dependencies | none in the compiler apart from a codegen library | rule |
| Dependencies of the toolchain manager (Stage 3) | exception to the rule: `ureq`, `flate2`, `tar` and `sha2`. HTTP, TLS, tar, gzip and SHA-256 are never hand-written | chosen |
| Packages | `shsc.toml` and `shsc.lock` in the project, like Cargo's files, in TOML (read and changed with the crate `toml_edit`; `saphyr-parser` reads the YAML of Stack, hpack and older projects), one read-only store for the machine, a backtracking resolver because Hackage has upper bounds, no code of a package ever run. See `docs/packages.md` | chosen |
| Formatter | The style of Ormolu, without options, on the lexer, layout and parser of the compiler; the result is read back and compared before a file is written. See `docs/fmt.md` | chosen |
| Lint | A few rules on renamed modules, so names mean what the compiler means; silent when not sure; the same findings in the editors. See `docs/lint.md` | chosen |
| Reuse of memory in place | Tried with a whole-program analysis instead of reference counts: correct, but nofib stays as fast as before. See `docs/reuse.md` | not used |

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

### Two phases

Every build renames and checks the library and the packages of the store first
(`front::phases`), and then goes on with the program's own modules. What came of the
first phase is saved in `~/.shsc/checked` (`front::saved`), so the next build reads it
instead: 10 to 15 ms rather than 100 to 250 with packages.

- **A saved phase cannot change the result,** because a build without one takes the same
  two steps. Tests compare the programs byte by byte. `SHSC_SAVED=0` does without.
- **Which modules** the first phase has is guessed from lines that start with `import`.
  Once the program is loaded, `phases::wrong` checks the guess. If it was wrong, the
  phase is done again for the right modules: more would bring instances that the program
  does not import. Imports under `#if` make many guesses wrong, so what was right is kept
  too (`Place::better`), and the next build with the same guess starts with it.
- **When it is valid.** The name of the file is a hash of the compiler, the library's
  folder, the packages with their flags, clang, and the modules. Inside are the size, times
  and inode of every file that was read or looked for in vain, other than those of
  packages, which never change. A file that is newer than the build is not trusted, and
  then nothing is saved. Damaged files are noticed and written again.
- **Programs that run splices** are kept as well, under a hash of the compiler, the
  packages, the library files and the text of all own modules that they can reach
  (`Loader::program_key`). If one of these changed, the module is desugared, and the
  program is only made if the definitions that it really uses are other ones
  (`Parts::digest`).
  With C headers or C libraries built from source in play, they are made each time.
- **What splices give** is kept too, under the same hash: the text of the module with the
  splices replaced. It covers all that they can ask the compiler for, as `reify` only shows
  instances of modules that are imported, directly or not. The runtime notes the files that
  the splices read (`hs_looked_at`), and they run again if one is not as it was. Compiled
  code sets `hs_outside` before it calls any C function that is not in `QUIET` in `clif.rs`.
  If that is set, because a splice used the clock, the environment, another program, or
  wrote something, nothing is kept and it runs in each build. A new C function counts as
  one of these until it is put into the list.
- **Own modules** are all parsed, checked and desugared in each build. This takes less than a millisecond for
  small programs.
- `rename::resume` and `typecheck::resume` go on after any module; the prompt and the
  language server use them on what they keep in memory. `syntax::save` writes structures.
  Its macros name every field, so a new one that is forgotten does not compile.
- **Still done each time:** everything after checking. For a program with packages the
  optimizer now takes the most.

### Development builds: one part per module

`--release` optimises the program as a whole. Other builds split it after desugaring
(`mid::parts`), into one part per module, or per cycle of modules. A part has the
definitions that the program can reach, also those of the library and packages. Each is
optimised, lowered and compiled to an object file by itself, on all cores, and kept in
`~/.shsc/checked` as `<hash>.part` and `<hash>.o`.

- **The limit** (`saved::KINDS`) does not count for what was used in the last 20 minutes, as a
  large program needs more than that to be linked.
- **A kept part cannot change the result.** All that a part needs is written down as bytes
  first: its definitions, the types, classes and instances they mention, and what is known
  of the definitions of other parts that they use. The hash of these bytes is the name of
  the files, and the part is made from nothing but the bytes. So equal names mean equal
  code. Tests compare programs byte by byte with those of clean builds.
- **Across parts** small functions are still put in place, and strictness and arity are
  known. For that a part comes after the parts that it uses, and says about each of its
  definitions what others may know (`Fact`, and the body if it is small). If an edit
  leaves that as it was, the parts that use the module are not made again.
- **Names** of definitions in object files are hashes of the package, the module and the
  definition, never of file paths, as generated modules are in folders with varying names.
- **What it costs:** nofib's programs run 4% slower on average than when they are compiled
  as a whole, the worst 1.75 times, as large functions are not specialised for other
  modules. `--release` is not affected.
- **Size.** Four things keep programs small, without them they were up to six times larger:
  - Functions of a part with equal code become one (`back::merge`), under several names.
    Constants that are computed when needed stay apart.
  - A part takes the copies of functions for types and dictionaries that parts before it
    have made (`Core::specs`). It only looks at parts that it depends on, so its code does
    not depend on what else is compiled, or on the order.
  - What only one visible definition of a part needs is in sections with it, and the linker
    drops sections that nothing refers to (`Module::divide` in `back::elf`). On macOS
    the linker drops single functions and objects. On x86-64 Linux all code of an object
    file is in one section, so nothing is dropped.
  - Definitions in the same object file are addressed directly, and programs on Linux are
    linked for a fixed address, so they need no table of addresses.
- **In both kinds of build** objects that are made one after the other are allocated at once
  (`group` in `back::stg`), with one look at how much memory is left. Such a look has its
  own way to the collector, so one for each object made optimized programs 11% larger and
  7% slower.
- `SHSC_LINT=1` checks the types between all passes, and `SHSC_TIME=1` shows how many
  parts were made.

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

## Core

- Core is checked between passes in debug builds and by `shsc dump` (`mid::lint`). Newtypes and GADT
  equalities leave no trace in it: the checker compares types up to unfolding,
  and takes types on trust below a match on a GADT.
- A type variable can be `loose`, which means equal to every type. Copies of
  functions that are specialised to a type that does not matter have those.
- Kinds are inferred to choose instances and equations, not checked: a program with wrong kinds may be accepted. Pattern signatures cannot bind type variables.
- `constants` moves constant expressions, closed local functions and join points
  to the top level. Cheap arithmetic on evaluated numbers is never delayed.
- Dictionaries are passed evaluated.
- Both kinds of build run the same passes (`mid::optimise`), except that
  lambda set specialisation, call-pattern specialisation, lambda lifting and leaving
  out `assert` are for `-O` only. Code for splices runs without those as well.
- `lambdas` (lambda sets) makes copies of small global functions for the functions
  they are given, when that is one known function per call.
- `lift` (lambda lifting) is the last pass. Local functions that are only called become
  global ones that take what they captured, if all of it fits into seven registers and no
  other object has to hold more. Types are not looked at after it.
- `sink` moves bindings into the only branch, join point or lazy binding that uses
  them, and copies slight ones into several branches if another one does without. It
  never moves anything into a function.
- `\x -> /\a -> \y -> e` is a function of two arguments in generated code and for
  the simplifier's arity; Core itself keeps the type binder in between.
- An `INLINE` pragma allows a much larger body to be inlined, once the function has
  as many arguments as its definition has patterns. Phase numbers are read and
  ignored; there are no rewrite rules.
- `unpack` stores a strict field without its box if its type has one constructor
  with one unlifted field, and with an `UNPACK` pragma up to six fields of any
  single-constructor type.
- `fusion` makes one loop of functions that build and consume lists. It works on the
  recursive functions themselves, not through rules.
- `SHSC_KEEP=1 shsc dump opt FILE` optimises and checks every definition of every
  module that is loaded, not only what `main` needs. Run it on programs that import
  whole packages after a change to a pass.

## Runtime

Generated code and `crates/back/rt/rt.c` agree on these.

- **Objects** are a header and fields, pointers first. `gc.h` describes the
  header. Unboxed fields are never taken for pointers, so memory of the
  collector must not be kept in an `Addr#` or `Int#` alone: keep the array.
- **Nursery**: allocation is a bump of `hs_heap.at`, inline, once for a whole
  group of `let`s. It has 4 MB at first, and grows to 16 MB while more than 1/32
  survives. What survives is copied within the nursery once, and to the
  old generation the second time. Otherwise a tail of a lazy list that got old
  would keep everything alive that is produced after it.
- **Old generation**: copied when it has grown to twice what was live, but not
  below 16 MB. Objects above 8 KB never move.
- **Stacks are scanned conservatively**: what a word on a stack may point to or
  into stays in place for that collection. So C code may hold pointers in local
  variables, but not in globals or memory from `malloc`.
- **Every object must be on the stack itself** while code still needs it.
  Cranelift computes `p + constant` again after calls, so addresses within a
  group are block parameters (`alloc_all` in `clif.rs`).
- **C from `back::c`** has one type for all functions, as `musttail` asks for:
  the closure and seven arguments in registers, others in `hs_more`. The calling
  convention is `preserve_none`. With registers that functions save for their
  callers, dead pointers would get to the stack and keep lazy lists alive.
  For the same reason, `back::frames` works out from clang's assembly which words
  of a frame are still needed after each call, and the collector skips the others
  (table `hs_frames`, found by following the frame pointers; AArch64 only. On
  x86-64 `hs_eval` clears the place of the next frames, which costs 8%).
  The C is split into files that are compiled at the same time. Small functions
  are also copied into the files that call them, for inlining only.
- **Stack scan** begins at the frame of `hs_refill`, which saves all registers.
  The frames below it are the collector's own, with addresses of blocks that look
  like pointers to the first object there.
- **Barriers**: `hs_write` after storing a pointer in an object, `hs_update` after
  evaluating a thunk, when these are outside the nursery.
- **Threads** are switched when a timer empties `hs_heap.limit`, so at an
  allocation. Loops without allocation look at `hs_tick`. An asynchronous
  exception arrives at the same places.
- **Finalizers** of weak pointers do not run when the object dies.
- **To test the collector**, `SHSC_GC_STRESS=1` makes a full collection after
  every 64 KB and `SHSC_GC_STRESS=2` a small one. `SHSC_GC_STATS=1` prints totals
  and `SHSC_GC_STATS=2` every collection. Suites pass both settings on.

## Interactive prompt

`shsci [-iDIR] [FILE.hs | MODULE]` works like ghci. It is a link to `shsc`, which
starts the prompt under that name; `shsc repl` does the same. `crates/repl` holds it.

- **Two processes.** The prompt compiles; an evaluator (`rt.c` with `repl.c`)
  runs the code. Machine code travels over a socket to addresses that
  `back::live` linked it for. A crash ends the evaluator, not the session.
- **Every input is a module** behind the library and the user's modules. The
  front end keeps what it knows of those and checks only the new one. Loading again
  keeps the library and packages if the same are needed. Earlier inputs are in scope through `load::Context`, the latest first.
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
- `:doc NAME` shows the comment of a name or module.
- Not there yet: the debugger (`:break`, `:step`, `:trace`), `:def`, `:cmd`.

## Language server

`shsc lsp` speaks the Language Server Protocol; `crates/lsp` holds it, the small
JSON reader and writer included. Setup is in `docs/editors.md`.

- **Two phases,** as in a build. The checked library and packages stay in memory for the
  last three sets of imports; the file and the project's own modules are checked again
  after every change. That takes 1 ms, and 10 to 15 ms with large packages. The fuzz test
  compares every answer with that of a server that keeps nothing.
- **Auto-import** (`lsp::imports`): an index of what modules export, made once for the
  library and once for a project's packages, and again for its own modules when one of
  them changes. Packages are only renamed, not type-checked; the types shown are those of
  their signatures. `shsc fmt` itself places a new import if the others are in its style.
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

## Documentation

Comments in Haddock's form, `-- |` before and `-- ^` after, also in `lib/`.

- **The compiler never reads them.** The lexer skips comments as before. `syntax::docs`
  reads a source text again when somebody asks, and looks between the tokens for the
  comment of a name. So the comments of the library cost no measurable build time.
- It is used by hover and `completionItem/resolve` in the language server and by `:doc`
  at the prompt. For C, the comment next to the declaration in the header is shown.
- **Examples are tests.** `crates/shsc/tests/docs.rs` types every `>>>` in `lib/` at the
  prompt. `SHSC_DOCS_WITH='ghci -v0 -ignore-dot-ghci -package containers -package transformers -package array'` does the same
  with GHC, so that a comment does not describe a mistake of ours.
- In the library: say in a sentence or two what a function does and what surprises
  people, in our own words. Each name gets a signature of its own.

## C libraries

`import C "x.h" as X` reads a header; `shsc link LIB` says where libraries are.
`crates/cimport` holds the first, `pkg::clib` the second. `docs/c.md` has the names and
types; `c-libs` in `shsc.toml` and `shsc.lock` is in `docs/packages.md`. There are no
pragmas for linking. In a project the source files do not say where a library is; a program of
one file can, in the import.

- **clang reads the header** and prints its syntax tree, macros and, in a second run,
  sizes, offsets and values of constants. From that comes a Haskell module, written with
  `lib/Shsc/C.hs`, and a C file with helpers for what a Haskell call cannot do: structs by
  value, `static inline` and variadic functions, macros. Both are kept in
  `~/.cache/shsc/c` until a file that was read changes.
- **The module goes through the front end like any other**, so the type checker, the
  prompt and the language server need little of their own.
- **All functions are in IO**, as a header does not say which are pure. `pureC` takes a
  result out, and lint's `pure-effect` catches the case that is surely wrong.
- **What cannot be translated is left out**, not guessed (`CModule::skipped`).
- **Resolution**: flags given by hand, else pkg-config, else `-lNAME` in the usual places,
  else an error. It happens on each machine; no path is stored.
- **From source** (`pkg::cbuild`): `import C "x.c"` puts the file itself into the helpers.
  Files and folders in `c-libs` are compiled one by one, with the headers that `cc -MMD`
  names as inputs. Projects with a build system (`pkg::ctools`: cmake, Meson, autotools,
  make, or commands from `shsc.toml`) make a static library; its `.pc` files say how to use
  it. An archive does not say which libraries of the system it needs: cmake's graph of
  targets does, and for the others a test link with what the project itself linked. Results
  are in `~/.shsc/c`, keyed by source, options and compiler.
- **make and autotools go through scripts for `cc`** that come first in `PATH`. They add
  `-O2 -fPIC` in front of the project's own flags and write down each call, which gives the
  list of compiled files that cmake and Meson write themselves. The source is a copy: for a
  repository a fresh one with all files from the same time, so that make does not want to
  run autoconf again; for a folder one that is kept and brought up to date.
- **`make install` runs only after `make -n install`** has shown no path in the system or the
  home folder. Else the archives and headers are taken from where they were built.
- **`import C "github.com/USER/REPO@REF/x.h"`** (`pkg::refs`, `load::REMOTE`): the loader asks
  the program for each address and gets the flags, libraries and commit, which stay with the
  module of the header (`Source::remote`). The commit of a ref is remembered in `~/.shsc/refs`,
  in the format of the lockfile, and never next to the source. `shsc lsp` and `shsc lint` get a
  version of the same function that neither fetches nor builds; a quick fix starts
  `shsc fetch ADDRESS` as a process of its own.
- **Git submodules** are not in GitHub's archives. GitHub's API is asked for their commits
  once, when the library is linked; the lockfile keeps them, and all files together are one
  entry of the store with one hash.
- **From Haskell to C in two steps.** Go to Definition opens a Haskell file with the types
  of an `import C` (`cimport::view`), made from the module that the compiler uses, and from
  there the C code. Every jump has one target, so that no editor shows a list. The server
  only looks names up in that file; it does not check it.
- **Bodies of C functions** (`cimport::bodies`), for these jumps: the preprocessor runs
  with the flags of the build and its output is searched for functions, which settles
  `#if`, included files and macros. After the build of a repository this list is kept next
  to the library, with the C files that only the build made. For files that can change it is made when it is needed.
- **The editor builds nothing by itself.** It uses what is there and does not report functions
  of C files in the project as missing.
- **Packages get no say.** Flags come only from the project's own file. What a package
  needs is reported by name for the user to link.
- **C code of Haskell packages** (`cimport::parts`): `c-sources`, `.hsc` files, the headers
  that `configure` fills in, and wrappers for `capi` imports. Every question goes to clang as
  one source that is compiled and not run; answers are errors by line, or constants behind
  a marker in the object file.
- Test: `import C "sqlite3.h"` in a small `Main.hs`, `shsc link sqlite3`, `shsc run` runs
  `SELECT 1 + 1` and prints `2`.

## Stages

1. **Haskell 2010 core.** Exit: 100% of the filtered `compile_and_run` Haskell
   2010 tests, and the basic `nofib` spectral programs compile and run.
2. **`GHC2024` subset.** Exit: that subset of `compile_and_run`, and compile time
   at least 2x faster than `ghc -O0` on medium modules.
3. **Toolchain manager.** `build`, `run`, `test`, `fmt`, `pkg`, `link`, with
   content-addressed caching, lockfiles and Hackage fetching.
4. **Boss fight.** `TypeFamilies`, `DataKinds`, `CPP`, `TemplateHaskell`,
   `ghc-prim` compatibility, real Hackage libraries.
   Final exit: shsc compiles GHC's own codebase, and the GHC built that way works:
   it compiles programs correctly itself.
5. **Last: an experiment.** A low-level language of our own, like GHC's Cmm, that `-O`
   optimizes and turns into machine code without clang (Cranelift can emit it). It is
   compared with the way through C in run time, compile time and size. C stays the way of
   `-O` unless the numbers speak for the other.

A stage is done only when its named suites were run and passed. Results, failures
included, go in `docs/results.md`.

## Working rules

- One pass per commit series. Never change the parser, typechecker and codegen in
  one step.
- Each pass has unit tests and golden snapshots under `tests/golden`. Refresh
  them with `UPDATE_GOLDEN=1 cargo test`, and read the diff.
- An incremental debug build stays under 2 seconds.
