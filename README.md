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
  `Generic` and Template Haskell quotes. Template Haskell splices (`$(...)`) are missing.
- **Packages:** 23 of 30 well-known Hackage packages compile completely, such as `text`,
  `vector`, `containers`, `megaparsec`, `conduit` and `QuickCheck`. Not yet: `aeson`, `lens`,
  `servant`, `hspec`, `http-client`, `warp` and `pandoc`. Of 150 random packages with few
  dependencies, 113 compile. Measured on 2026-12-29 by
  importing all modules, not by running the packages' own tests.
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
| `ghc -O0` | 271 ms, 1.3x faster | 127 ms, 3.2x slower | 7.9 MB, about the same |
| `ghc -O1` (baseline) | 350 ms | 40 ms | 7.6 MB |
| `shsc build` | 44 ms, 8.0x faster | 71 ms, 1.8x slower | 0.33 MB, 23x smaller |
| `shsc build -O` | 338 ms, about the same | 63 ms, 1.6x slower | 0.44 MB, 17x smaller |

Each number is the geometric mean over all programs, so the multipliers are the ratios
of the numbers shown. Single programs differ a lot. They include the best and the worst
run time of `shsc build`, relative to `ghc -O1`:

| run time | `ghc -O0` | `ghc -O1` | `shsc build` | `shsc build -O` |
| --- | --- | --- | --- | --- |
| knights | 107 ms, 1.4x slower | 75 ms | 39 ms, 1.9x faster | 31 ms, 2.4x faster |
| queens | 1319 ms, 9.0x slower | 147 ms | 149 ms, about the same | 139 ms, 1.1x faster |
| nucleic2 | 143 ms, 3.7x slower | 39 ms | 67 ms, 1.7x slower | 49 ms, 1.3x slower |
| rfib | 481 ms, 17x slower | 29 ms | 114 ms, 3.9x slower | 28 ms, about the same |
| simple | 326 ms, 7.6x slower | 43 ms | 105 ms, 2.4x slower | 99 ms, 2.3x slower |
| dom-lt | 617 ms, 6.8x slower | 91 ms | 450 ms, 4.9x slower | 374 ms, 4.1x slower |
| gen_regexps | 399 ms, 6.0x slower | 67 ms | 318 ms, 4.7x slower | 288 ms, 4.3x slower |
| lambda | 267 ms, 7.2x slower | 37 ms | 185 ms, 5.0x slower | 150 ms, 4.1x slower |

| compile time | `ghc -O0` | `ghc -O1` | `shsc build` | `shsc build -O` |
| --- | --- | --- | --- | --- |
| knights | 286 ms, 1.4x faster | 395 ms | 37 ms, 11x faster | 325 ms, 1.2x faster |
| queens | 169 ms, 1.2x faster | 206 ms | 35 ms, 5.9x faster | 227 ms, 1.1x slower |
| nucleic2 | 696 ms, 1.1x faster | 733 ms | 70 ms, 10x faster | 475 ms, 1.5x faster |
| rfib | 207 ms, 1.1x slower | 190 ms | 42 ms, 4.5x faster | 397 ms, 2.1x slower |
| simple | 614 ms, 2.3x faster | 1408 ms | 82 ms, 17x faster | 887 ms, 1.6x faster |
| dom-lt | 439 ms, 1.9x faster | 815 ms | 65 ms, 13x faster | 542 ms, 1.5x faster |
| gen_regexps | 210 ms, 1.2x faster | 247 ms | 42 ms, 5.9x faster | 188 ms, 1.3x faster |
| lambda | 339 ms, 1.2x faster | 394 ms | 42 ms, 9.4x faster | 325 ms, 1.2x faster |

Measured on 2026-12-29 in a Linux VM on an ARM64 machine with some other work in it: the
best of 2 full builds and of 3 runs, on nofib's small inputs. All programs, and how it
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
