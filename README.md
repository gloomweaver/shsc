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

- It handles Haskell 2010 and a growing part of `GHC2024`. The largest gap is generics;
  type families work in part.
- **Packages:** all of 30 well-known Hackage packages resolve and download, but only 2 of
  them (`split` and `void`) compile completely. Of 150 random packages with few
  dependencies, 60 do. Measured on 2026-12-29.
- **Platforms:** macOS 15 and later on Apple silicon, and Linux on ARM64 and x86-64 with
  glibc 2.35 or later (Ubuntu 22.04 and newer). Developed on Linux on ARM64; the tests
  run on all of them. Not for Macs with Intel processors.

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
of the Command Line Tools does.

## Speed

73 programs of the [nofib](https://gitlab.haskell.org/ghc/nofib) benchmarks against GHC
9.10.3, as the geometric mean of time relative to GHC. Below 1, shsc is faster.

| | compile time | run time |
| --- | --- | --- |
| `shsc build` against `ghc -O0` | 0.16 | 0.57 |
| `shsc build` against `ghc -O1` | 0.12 | 1.80 |
| `shsc build -O` against `ghc -O0` | 1.33 | 0.49 |
| `shsc build -O` against `ghc -O1` | 1.04 | 1.55 |

So normal builds take about a sixth of the time of `ghc -O0`, and programs optimized by
`ghc -O1` still run faster than those of shsc, in the worst case 8 times. Measured on
2026-12-29 in a Linux VM on an ARM64 machine, with other work going on in it: the best
of 2 full builds with linking and of 3 runs, with nofib's small FAST inputs. Details and
all programs are in [docs/results.md](docs/results.md).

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
| `shsci [FILE.hs]` | the prompt |
| `shsc init`, `shsc build`, `shsc run` | start, build and run a project |
| `shsc install [PACKAGE]` | fetch packages from Hackage or GitHub |
| `shsc link LIB` | use a C library |
| `shsc fmt`, `shsc lint` | format in the style of Ormolu; find mistakes |
| `shsc lsp` | the language server |

`shsc --help` lists all of them.

## Projects

A project has a `shsc.yaml`, and `shsc.lock` records the exact versions:

```yaml
name: hello
dependencies:
  split: ^>=0.2.5
```

More in [docs/packages.md](docs/packages.md).

## C libraries

`import C` reads a C header, or a C file of your own; no bindings to write.

```haskell
import C "math.h" as M

main :: IO ()
main = print (pureC (M.hypot 3 4))
```

More in [docs/c.md](docs/c.md).

## Editors

`shsc lsp` gives types, errors while you type, completion, navigation, renaming and quick
fixes. The extension for VS Code is `shsc.vsix` in each release, and there is a setup for Neovim in
`editors/nvim`; see [docs/editors.md](docs/editors.md).

## Development

`cargo test --release` runs the tests. [SPEC.md](SPEC.md) describes the design,
[docs/release.md](docs/release.md) the steps of a release.

## Licence

[MIT](LICENSE). The modules in `lib` follow the interfaces of GHC's libraries, and some
short definitions are the same as there: see [lib/NOTICE.md](lib/NOTICE.md). Compiled
programs contain code from `lib`, so that notice goes for them too. The formatter follows
the style of [Ormolu](https://github.com/tweag/ormolu) but none of its code.
