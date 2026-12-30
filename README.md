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
- **Packages:** 279 of 291 popular Hackage packages compile completely, such as `text`,
  `vector`, `aeson`, `lens`, `conduit`, `hspec`, `warp` and `pandoc`. Of 150 random
  packages with few dependencies, 122 compile.
  Measured on 2026-12-30 by importing all modules, not by running the packages' own tests.
- **Platforms:** macOS 15 and later on Apple silicon, and Linux on ARM64 and x86-64 with
  glibc 2.35 or later (Ubuntu 22.04 and newer). Developed on Linux on ARM64. Tested
  on both kinds of Linux and on macOS 15, 26 and 27. Not for Macs with Intel processors.

## Install

With [Homebrew](https://brew.sh), on macOS and Linux:

```bash
brew tap gloomweaver/tap && brew trust --formula gloomweaver/tap/shsc && brew install gloomweaver/tap/shsc
```

That is the newest version. From 0.3.7 on, each version also stays in the tap under a name
of its own, such as `shsc@0.3.7`, which can be installed next to `shsc`:

```bash
brew trust --formula gloomweaver/tap/shsc@0.3.7 && brew install gloomweaver/tap/shsc@0.3.7
```

[How to switch between them](https://github.com/gloomweaver/homebrew-tap#a-certain-version).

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
| `ghc -O0` | 278 ms, 1.3x faster | 122 ms, 3.1x slower | 7.9 MB, about the same |
| `ghc -O1` (baseline) | 349 ms | 39 ms | 7.6 MB |
| `shsc build` | 30 ms, 12x faster | 52 ms, 1.3x slower | 0.32 MB, 24x smaller |
| `shsc build -O` | 274 ms, 1.3x faster | 40 ms, about the same | 0.38 MB, 20x smaller |

Each number is the geometric mean over all programs, so the multipliers are the ratios
of the numbers shown. Single programs differ a lot. They include the best and the worst
run time of `shsc build`, relative to `ghc -O1`:

| run time | `ghc -O0` | `ghc -O1` | `shsc build` | `shsc build -O` |
| --- | --- | --- | --- | --- |
| knights | 113 ms, 1.4x slower | 78 ms | 41 ms, 1.9x faster | 30 ms, 2.6x faster |
| queens | 1326 ms, 9.1x slower | 145 ms | 105 ms, 1.4x faster | 90 ms, 1.6x faster |
| nucleic2 | 142 ms, 3.5x slower | 40 ms | 92 ms, 2.3x slower | 37 ms, 1.1x faster |
| simple | 365 ms, 6.3x slower | 58 ms | 113 ms, 1.9x slower | 102 ms, 1.8x slower |
| dom-lt | 557 ms, 6.8x slower | 82 ms | 183 ms, 2.2x slower | 159 ms, 1.9x slower |
| gen_regexps | 423 ms, 5.8x slower | 73 ms | 163 ms, 2.2x slower | 201 ms, 2.8x slower |
| lambda | 288 ms, 7.2x slower | 40 ms | 61 ms, 1.5x slower | 49 ms, 1.2x slower |
| rfib | 464 ms, 16x slower | 29 ms | 112 ms, 3.9x slower | 27 ms, 1.1x faster |

| compile time | `ghc -O0` | `ghc -O1` | `shsc build` | `shsc build -O` |
| --- | --- | --- | --- | --- |
| knights | 350 ms, 1.4x faster | 480 ms | 35 ms, 14x faster | 268 ms, 1.8x faster |
| queens | 229 ms, 1.1x slower | 207 ms | 21 ms, 9.9x faster | 187 ms, 1.1x faster |
| nucleic2 | 724 ms, 1.1x faster | 789 ms | 87 ms, 9.1x faster | 346 ms, 2.3x faster |
| simple | 611 ms, 2.8x faster | 1732 ms | 37 ms, 47x faster | 643 ms, 2.7x faster |
| dom-lt | 417 ms, 1.9x faster | 772 ms | 32 ms, 24x faster | 456 ms, 1.7x faster |
| gen_regexps | 252 ms, about the same | 252 ms | 27 ms, 9.3x faster | 201 ms, 1.3x faster |
| lambda | 383 ms, 1.2x faster | 464 ms | 31 ms, 15x faster | 287 ms, 1.6x faster |
| rfib | 167 ms, 1.2x faster | 196 ms | 25 ms, 7.8x faster | 385 ms, 2.0x slower |

Measured on 2026-12-30 with version 0.3.7 in a Linux VM on an ARM64 machine, with some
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

This makes `src/Main.hs`, a `.gitignore` and a `shsc.toml` with comments on what else can be
set. `shsc init .` does the same in the current folder. `shsc install split` adds a package,
and `shsc.lock` records the exact versions:

```toml
name = "hello"

[dependencies]
split = "^>=0.2.5"
```

A program of one file needs no project. Its imports can name packages, and `shsc run` gets
them:

```haskell
import "split@0.2.5" Data.List.Split
```

In a project of Cabal or Stack, `shsc init` makes `shsc.toml` from what is there, and says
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
