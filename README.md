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

## It can bootstrap GHC

The `ghc` that shsc compiled has built GHC 9.10.3 from its source, with GHC's own build
system. In the final stage, all 1,885 object files are byte for byte the same as those of a
build that started from a normal GHC.

That was the quickest build setting of GHC, without optimization. As in every bootstrap, the
first stage used the libraries, the runtime and some tools of an installed GHC.

## Status

Early, and not a replacement for GHC. For recreational coding.

- **Language:** Haskell 2010 and most of `GHC2024`, also GADTs, type families, `Generic`,
  [Template Haskell](docs/splices.md), `forall a ->` and impredicative types. Of 348 of
  GHC's own test programs, 341 pass.
- **Packages:** 279 of 291 popular Hackage packages compile completely, such as `text`,
  `vector`, `aeson`, `lens`, `conduit`, `servant`, `warp` and `pandoc`. Of 150 random
  packages with few dependencies, 122 compile. Measured on 2026-12-30 by importing all
  modules, not by running the packages' own tests.
- **Platforms:** macOS 15 and later on Apple silicon, and Linux on ARM64 and x86-64 with
  glibc 2.35 or later (Ubuntu 22.04 and newer). Developed on Linux on ARM64. Not for Macs
  with Intel processors.

What does not work:

- Packages that need GHC's own API, such as `doctest`, and C code inside of splices.
- Linear types are read but not checked, and some wrong programs with type families or kinds
  are accepted.
- `TransformListComp`, and a debugger in the prompt.

## Install

With [Homebrew](https://brew.sh), on macOS and Linux:

```bash
brew tap gloomweaver/tap && brew trust --formula gloomweaver/tap/shsc && brew install gloomweaver/tap/shsc
```

That is the newest version, and `brew update && brew upgrade gloomweaver/tap/shsc` updates
it. From 0.3.7 on, each version also stays in the tap under a name of its own, such as
`shsc@0.3.7`, which can be installed next to `shsc`:

```bash
brew trust --formula gloomweaver/tap/shsc@0.3.7 && brew install gloomweaver/tap/shsc@0.3.7
```

[How to switch between them](https://github.com/gloomweaver/homebrew-tap#a-certain-version).

Or unpack an archive from the
[releases](https://github.com/gloomweaver/shsc/releases/latest) anywhere and run `shsc`
in it.

shsc needs a C compiler and linker (`cc`) when it runs, clang for `import C`, and clang 20 or
later for optimized builds:

- On a Mac, all of that is in the Command Line Tools (`xcode-select --install`), for optimized
  builds in those of Xcode 26 or later.
- On Linux, `cc` and the C headers come from the system. Homebrew installs clang along.

## Speed

The [nofib](https://gitlab.haskell.org/ghc/nofib) benchmarks, compared with `ghc -O1`
(GHC 9.10.3):

| geometric mean | compile time | run time | program size |
| --- | --- | --- | --- |
| `ghc -O0` | 412 ms, 1.2x faster | 187 ms, 3.4x slower | 7.9 MB, about the same |
| `ghc -O1` (baseline) | 514 ms | 55 ms | 7.6 MB |
| `shsc build` | 46 ms, 11x faster | 71 ms, 1.3x slower | 0.30 MB, 25x smaller |
| `shsc build -O` | 452 ms, 1.1x faster | 51 ms, 1.1x faster | 0.32 MB, 24x smaller |

Each number is the geometric mean over the programs: 73 for compile time and size, and for run
time those that take more than 10 ms. Single programs differ a lot. These include the best and
the worst run time of `shsc build`:

| run time | `ghc -O0` | `ghc -O1` | `shsc build` | `shsc build -O` |
| --- | --- | --- | --- | --- |
| knights | 120 ms, 1.6x slower | 74 ms | 42 ms, 1.8x faster | 32 ms, 2.3x faster |
| queens | 1489 ms, 9.4x slower | 158 ms | 123 ms, 1.3x faster | 91 ms, 1.7x faster |
| nucleic2 | 177 ms, 3.8x slower | 47 ms | 108 ms, 2.3x slower | 40 ms, 1.2x faster |
| rfib | 512 ms, 16x slower | 33 ms | 114 ms, 3.5x slower | 31 ms, 1.1x faster |
| simple | 409 ms, 6.3x slower | 65 ms | 123 ms, 1.9x slower | 110 ms, 1.7x slower |
| dom-lt | 821 ms, 6.6x slower | 124 ms | 212 ms, 1.7x slower | 162 ms, 1.3x slower |
| gen_regexps | 476 ms, 6.7x slower | 71 ms | 154 ms, 2.2x slower | 131 ms, 1.8x slower |
| lambda | 320 ms, 7.3x slower | 44 ms | 69 ms, 1.6x slower | 53 ms, 1.2x slower |
| integrate | 271 ms, 8.0x slower | 34 ms | 187 ms, 5.5x slower | 71 ms, 2.1x slower |

| compile time | `ghc -O0` | `ghc -O1` | `shsc build` | `shsc build -O` |
| --- | --- | --- | --- | --- |
| knights | 390 ms, 1.8x faster | 688 ms | 42 ms, 16x faster | 549 ms, 1.3x faster |
| queens | 265 ms, 1.1x faster | 290 ms | 33 ms, 8.8x faster | 298 ms, about the same |
| nucleic2 | 731 ms, about the same | 748 ms | 53 ms, 14x faster | 275 ms, 2.7x faster |
| rfib | 232 ms, 1.1x faster | 261 ms | 38 ms, 6.9x faster | 504 ms, 1.9x slower |
| simple | 701 ms, 2.7x faster | 1913 ms | 41 ms, 47x faster | 835 ms, 2.3x faster |
| dom-lt | 694 ms, 1.3x faster | 913 ms | 43 ms, 21x faster | 667 ms, 1.4x faster |
| gen_regexps | 648 ms, 1.2x faster | 789 ms | 103 ms, 7.7x faster | 459 ms, 1.7x faster |
| lambda | 450 ms, 1.5x faster | 664 ms | 37 ms, 18x faster | 415 ms, 1.6x faster |
| integrate | 556 ms, 1.2x faster | 695 ms | 100 ms, 6.9x faster | 892 ms, 1.3x slower |

Measured on 2026-12-30 with version 0.3.8 in a Linux VM on an ARM64 machine, with some other
work in it, on nofib's small inputs. Run times are CPU time, the best of 9 runs in turns with
the other compilers. Compile times are the best of 2 full builds. All programs, and how it was
measured: [docs/results.md](docs/results.md).

Programs with many packages, built again after an edit in their own module:

| | `shsc build` | size | `shsc build -O` | size |
| --- | --- | --- | --- | --- |
| web server and client with tests (`warp`, `http-client`, `hspec`) | 0.9 s | 5.6 MB | 7 s | 6.2 MB |
| typed web API (`servant`, `aeson`) | 1.5 s | 4.0 MB | 6 s | 4.8 MB |
| Markdown to HTML (`pandoc`) | 7.1 s | 32.0 MB | 1 to 2.5 min | 36.0 MB |

Packages are compiled once for each machine and kept. How long `-O` takes for a very large program
depends on the free memory.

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
| `shsc build FILE.hs -o OUT` | compile; `-O` or `--release` optimizes with clang |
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

With `shsc-version = "0.3.8"` at the top, an older shsc says that it is too old instead of
failing in some other way. Projects from before 0.3.7 have a `shsc.yaml`; the first command
that needs it makes `shsc.toml` from it.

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
