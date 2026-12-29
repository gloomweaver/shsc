# shsc, the Slop Haskell Compiler

A Haskell compiler slopped from scratch in Rust, made to compile fast. One program
holds the compiler, a prompt like ghci, a package manager, a formatter, a linter and
a language server.

```haskell
import qualified Data.Map as M

main :: IO ()
main = do
  text <- getContents
  let counts = M.fromListWith (+) [(w, 1 :: Int) | w <- words text]
  mapM_ print (M.toList counts)
```

```bash
echo "to be or not to be" | shsc run words.hs
```

## Status

Early, and not a replacement for GHC. For recreational coding.

- It handles Haskell 2010 and a growing part of `GHC2024`, with type families,
  `Generic` and [Template Haskell](docs/splices.md).
- **Packages:** 29 of 30 well-known Hackage packages compile completely, such as `text`,
  `vector`, `containers`, `aeson`, `lens`, `megaparsec`, `conduit`, `hspec` and `warp`. Not yet:
  `pandoc`, and `servant-client`, which is not among the 30. Of 150 random packages with few
  dependencies, 117 compile. Measured on 2026-12-30 by importing all modules, not by running the packages' own
  tests.
- **Platforms:** macOS 15 and later on Apple silicon, and Linux on ARM64 and x86-64 with
  glibc 2.35 or later (Ubuntu 22.04 and newer). Developed on Linux on ARM64. Tested
  on both kinds of Linux and on macOS 15, 26 and 27. Not for Macs with Intel processors.

## Install

With [Homebrew](https://brew.sh), on macOS and Linux:

```bash
brew tap gloomweaver/tap && brew trust --formula gloomweaver/tap/shsc && brew install gloomweaver/tap/shsc
```

Or unpack an archive from the
[releases](https://github.com/gloomweaver/shsc/releases/latest) anywhere and run `shsc`
in it. A C compiler and linker (`cc`) must be there when shsc runs: on a Mac they are in
the Command Line Tools (`xcode-select --install`). Optimized builds need clang 20 or
later, and `import C` needs clang. On Linux Homebrew installs that along; on a Mac the one
of the Command Line Tools does; optimized builds need the tools of Xcode 26 or later.

## Speed

Times of 73 programs of the [nofib](https://gitlab.haskell.org/ghc/nofib) benchmarks,
compared with `ghc -O1` (GHC 9.10.3):

| geometric mean of 73 programs | compile time | run time | program size |
| --- | --- | --- | --- |
| `ghc -O0` | 296 ms, 1.3x faster | 132 ms, 3.2x slower | 7.9 MB, about the same |
| `ghc -O1` (baseline) | 394 ms | 41 ms | 7.6 MB |
| `shsc build` | 44 ms, 9.0x faster | 60 ms, 1.5x slower | 0.36 MB, 21x smaller |
| `shsc build -O` | 395 ms, about the same | 49 ms, 1.2x slower | 0.44 MB, 17x smaller |

Each number is the geometric mean over all programs, so the multipliers are the ratios
of the numbers shown. Single programs differ a lot. They include the best and the worst
run time of `shsc build`, relative to `ghc -O1`:

| run time | `ghc -O0` | `ghc -O1` | `shsc build` | `shsc build -O` |
| --- | --- | --- | --- | --- |
| knights | 104 ms, 1.4x slower | 73 ms | 36 ms, 2.0x faster | 30 ms, 2.4x faster |
| queens | 1444 ms, 9.1x slower | 159 ms | 115 ms, 1.4x faster | 82 ms, 1.9x faster |
| nucleic2 | 148 ms, 3.5x slower | 42 ms | 60 ms, 1.4x slower | 38 ms, 1.1x faster |
| rfib | 489 ms, 16x slower | 30 ms | 118 ms, 3.9x slower | 26 ms, 1.2x faster |
| simple | 345 ms, 6.1x slower | 57 ms | 106 ms, 1.9x slower | 98 ms, 1.7x slower |
| dom-lt | 636 ms, 7.3x slower | 87 ms | 331 ms, 3.8x slower | 284 ms, 3.3x slower |
| gen_regexps | 449 ms, 5.5x slower | 81 ms | 338 ms, 4.2x slower | 265 ms, 3.3x slower |
| lambda | 291 ms, 8.1x slower | 36 ms | 59 ms, 1.6x slower | 53 ms, 1.5x slower |
| integrate | 259 ms, 7.8x slower | 33 ms | 180 ms, 5.5x slower | 161 ms, 4.9x slower |

| compile time | `ghc -O0` | `ghc -O1` | `shsc build` | `shsc build -O` |
| --- | --- | --- | --- | --- |
| knights | 313 ms, 1.4x faster | 425 ms | 37 ms, 11x faster | 337 ms, 1.3x faster |
| queens | 215 ms, 1.1x faster | 239 ms | 35 ms, 6.8x faster | 277 ms, 1.2x slower |
| nucleic2 | 824 ms, 1.1x faster | 890 ms | 72 ms, 12x faster | 390 ms, 2.3x faster |
| rfib | 194 ms, 1.1x faster | 223 ms | 47 ms, 4.7x faster | 460 ms, 2.1x slower |
| simple | 565 ms, 2.9x faster | 1654 ms | 85 ms, 19x faster | 941 ms, 1.8x faster |
| dom-lt | 583 ms, 1.3x faster | 782 ms | 57 ms, 14x faster | 599 ms, 1.3x faster |
| gen_regexps | 317 ms, 1.1x slower | 285 ms | 35 ms, 8.1x faster | 281 ms, about the same |
| lambda | 375 ms, 1.1x faster | 400 ms | 38 ms, 11x faster | 332 ms, 1.2x faster |
| integrate | 288 ms, 1.1x slower | 263 ms | 50 ms, 5.3x faster | 565 ms, 2.1x slower |

Measured on 2026-12-30 with version 0.3.1 in a Linux VM on an ARM64 machine, with some
other work in it: the best of 2 full builds and of 3 runs, on nofib's small inputs. All programs, and how it
was measured: [docs/results.md](docs/results.md).

## Build from source

You need stable Rust and what is listed above.

```bash
git clone https://github.com/gloomweaver/shsc && cd shsc
```

```bash
tools/install.sh
```

This puts `shsc` and `shsci` into `~/.local/bin`. Without installing,
`cargo run --release -p shsc -- run FILE.hs` works in the checkout.

## Commands

| | |
| --- | --- |
| `shsc run FILE.hs [ARGS]` | compile and run |
| `shsc build FILE.hs -o OUT` | compile; `-O` optimizes with clang |
| `shsci [FILE.hs]` | the prompt; `:doc NAME` shows documentation |
| `shsc init NAME`, `shsc build`, `shsc run` | start, build and run a project |
| `shsc install [PACKAGE]` | fetch packages from Hackage or GitHub |
| `shsc link LIB` | use a C library |
| `shsc fmt`, `shsc lint` | format in the style of Ormolu; find mistakes |
| `shsc lsp` | the language server |

`shsc --help` lists all of them.

## Projects

```bash
shsc init hello && cd hello && shsc run
```

This makes `src/Main.hs`, a `.gitignore` and a `shsc.yaml` with comments on what else can be
set. `shsc init .` does the same in the current folder. `shsc install split` adds a package,
and `shsc.lock` records the exact versions:

```yaml
name: hello
dependencies:
  split: ^>=0.2.5
```

A program of one file needs no project. Its imports can name packages, and `shsc run` gets
them:

```haskell
import "split@0.2.5" Data.List.Split
```

In a project of Cabal or Stack, `shsc init` makes `shsc.yaml` from what is there, and says
what shsc cannot compile yet.

More in [docs/packages.md](docs/packages.md).

## C libraries

`import C` reads a C header, or a C file of your own; no bindings to write.

```haskell
import C "math.h" as M

main :: IO ()
main = print (pureC (M.hypot 3 4))
```

A program of one file can say in the import where a library is, and `shsc run` gets and
builds it:

```haskell
import C "github.com/raysan5/raylib@6.2/raylib.h" as R
```

`examples/snake.hs` is a small game made like that. More in [docs/c.md](docs/c.md).

## Editors

`shsc lsp` gives types, errors while you type, completion, navigation, renaming and quick
fixes. It also shows the documentation of the library, adds missing imports, and goes from
`import C` names to the C code. The extension for VS Code is `shsc.vsix` in each release,
and there is a setup for Neovim in `editors/nvim`; see [docs/editors.md](docs/editors.md).

## Development

`cargo test --release` runs the tests. [SPEC.md](SPEC.md) describes the design,
[docs/release.md](docs/release.md) the steps of a release.

## Licence

[MIT](LICENSE). The modules in `lib` follow the interfaces of GHC's libraries, and some
short definitions are the same as there: see [lib/NOTICE.md](lib/NOTICE.md). Compiled
programs contain code from `lib`, so that notice goes for them too. The formatter follows
the style of [Ormolu](https://github.com/tweag/ormolu) but none of its code.
