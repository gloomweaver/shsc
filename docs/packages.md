# Projects and packages

```
shsc init [FOLDER]                     start a project here, or in a new folder
shsc install                           fetch the packages in shsc.lock
shsc install --locked                  the same, but fail if shsc.lock would have to change
shsc install --update    or  -u        ignore shsc.lock, take the newest that shsc.toml allows
shsc install split                     add the newest version from Hackage
shsc install split@0.2.3    or  "split@>=0.2 && <1"   a version, or a range
shsc install https://hackage.haskell.org/package/split-0.2.5
shsc install github.com/user/repo[/dir][@ref]         a tag, branch or commit
shsc install ../core                    a package in a folder
shsc install split@none                remove it
shsc link LIB[@RANGE]                  use a C library, see c.md
shsc fetch FILE.hs | PACKAGE [--update]  get what imports name: packages, see "Single files",
                                       and C libraries, see c.md
shsc unlink LIB                        no longer
shsc build        shsc run [ARGS]      see "Programs and profiles"
shsc pkg list | why P | modules P | verify | update | clean
```

## Starting a project

`shsc init hello` makes a folder with a project that runs at once:

```
hello/
  shsc.toml        the settings, with the less common ones as comments
  src/Main.hs      a program that says hello
  .gitignore       for what `shsc build` writes
```

`shsc init` and `shsc init .` do this in the current folder, and `shsc init ../hello`
works too. The project gets the name of the folder, with `-` for characters that a
package cannot have.

Files that exist are never changed. If there is Haskell code already, `shsc.toml` lists the
programs and module folders that shsc finds in the folder itself, `src`, `app`, `exe` and
`lib`, and no `Main.hs` is added. If there is a project of Cabal or Stack, see below.

`shsc install PACKAGE` in a directory without a project writes only `shsc.toml`.

## Single files

A program of one file needs no project. Its imports can name packages, with versions:

```haskell
import "split@0.2.5" Data.List.Split
import "github.com/user/repo@v1.2" Some.Module

main :: IO ()
main = print (splitOn "," "a,b")
```

`shsc run script.hs` fetches what is missing. The string is GHC's `PackageImports`, only the
version is new; it can be all that `shsc install` takes behind `@`: a version, a range, a
tag, branch or commit.

- One import with the version is enough. Others can leave it out, or the whole string, also
  in modules next to the file. Two different versions are an error that shows both places.
- Without any version it is the newest that fits, and shsc says which. That and the versions
  of all other packages are remembered in `~/.shsc/files`, so the program stays the same on
  this machine. There is no lockfile, and nothing is written next to the file. On another
  machine, versions that the file does not name can be others.
- `shsc fetch script.hs` only fetches, and with `--update` it chooses versions again.
- In a project `shsc.toml` decides. An import that asks for another version, or for a
  package that is not listed, is an error.
- At the prompt such imports work as well. Editors and `shsc lint` do not fetch anything;
  editors offer to do it.

## From Cabal or Stack

In a folder with `cabal.project`, `stack.yaml`, `package.yaml` or a `.cabal` file,
`shsc init` writes `shsc.toml` from them. It only reads those files, so Cabal and Stack
work as before.

- **Taken over**: name, version, module folders, programs with their own folders and
  extensions, default extensions, dependencies with their ranges, `cpp-options`,
  `include-dirs`, `data-dir`, flags, C sources, `extra-libraries` and `pkgconfig-depends`, and
  `source-repository-package`, `extra-deps`, `allow-newer` and `index-state` of the whole project.
- **Several packages**: each gets its own `shsc.toml` and `shsc.lock`, and those that need
  each other do so by `path`. Start `shsc init` in the folder with the project file.
- **Versions**: those in `cabal.project.freeze`, `stack.yaml` and its Stackage snapshot
  are tried first. It says which it could not keep. `base` is always the one of shsc. If
  no versions fit it, `allow-newer` is added, first for the project's own ranges and only
  then for all packages, with a note.
- **Old projects**: many do not say which versions they need, and the newest packages no
  longer have what they use. Without a freeze file, snapshot or `index-state`, and with
  no commit for half a year, `shsc init` sets `index-state` to the day of the last commit.
  Where versions of then do not allow the `base` of shsc, it takes newer ones, unless the
  project's own code only compiles with the old ones. In the same way it asks for `mtl`
  before 2.3 if the code needs that. It says what it did, and all of it is in `shsc.toml`.
- **Settled once**: `shsc.toml` has no conditions. Those on the system, the compiler and
  flags are decided for this machine and listed.
- **Not taken over**: test suites, benchmarks, code made by `Setup.hs`
  or c2hs, and options for GHC. What there is of this is listed.

At the end shsc checks all modules and lists the packages that it cannot compile yet, with
the first reason for each. An existing `shsc.toml` is kept.

## shsc.toml

People write this file. `shsc install PACKAGE` only touches the entry of that package;
comments and order stay. Only `name` has to be there.

```toml
name = "hello"
version = "0.1.0"                # of this project
shsc-version = "0.3.7"           # the oldest shsc that will do
source = "src"                   # folder with modules, or a list; if not src and the top one
extensions = ["LambdaCase", "CPP"]  # on in every module
cpp-options = ["-DDEBUG=1"]      # only -D
include-dirs = ["include"]       # for #include with CPP
data-dir = "data"                # where `getDataFileName` of Paths_hello looks; if not the top folder

allow-newer = ["text", "aeson:base"]  # no upper bounds for text, and for base in aeson
index-state = 2018-05-01         # only versions that were on Hackage then

[[bins]]                         # if not Main.hs, app/Main.hs or src/Main.hs
name = "server"
main = "app/Server.hs"

[[bins]]
name = "cli"
main = "app/Cli.hs"
source = "cli"                   # more module folders, only for this program
extensions = ["GADTs"]           # instead of those above, in its own modules

[dependencies]
split = "^>=0.2.5"               # a version range as in .cabal files
random = ">=1.2 && <1.4"
"github.com/user/repo" = "v1.2"  # a tag, branch or commit
core = {path = "../core"}        # a folder with a shsc.toml, package.yaml or .cabal file

[flags]                          # cabal flags of packages, direct or not
split = {fast = true}

[c-libs]                         # C libraries of the system, for `import C`
sqlite3 = ">=3.40"
raylib = "*"                     # any version
vec = {sources = ["cbits/vec.c"]}  # built from source, see c.md
geo = {path = "vendor/geo"}

[c-libs.mine]                    # not looked for, but where this says
cflags = "-I/opt/mine/include"
libs = "-L/opt/mine/lib -lmine"

[c-libs."github.com/raysan5/raylib"]  # or, above, `"github.com/raysan5/raylib" = "5.5"`
ref = "5.5"
cmake = {PLATFORM = "Desktop"}   # or meson, configure, make, commands, see c.md

[profiles.dev]                   # these are the defaults
optimize = false

[profiles.release]
optimize = true
```

The file is [TOML](https://toml.io). Settings without a table, such as `extensions`, have to
come before the first `[table]`. An unknown key or a wrong value is an error with its line.

With `shsc-version`, like `rust-version` of Cargo, an older shsc does nothing with the
project, or with one that uses it as a package, but says which version is needed and how to
get it. Versions up to 0.3.6 do not know `shsc.toml` at all.

## Programs and profiles

`shsc build` builds all programs of the project, each to a file with its name in the
current directory; `--bin NAME` builds one, and `-o OUT` says where to. `shsc run` needs
`--bin NAME` when there are several. Options for `shsc run` come before the program's own
arguments, `--` ends them.

There are two profiles, `dev` for a normal build and `release` for `--release` or `-O`,
with one setting. `optimize = false` makes machine code directly, with Cranelift: fast to
compile. `optimize = true` goes through C and clang at `-O2`: slower to compile, and
clang has to be installed. There are no levels between, because nothing would differ.
Passes before code generation are the same in both.

## shsc.lock

shsc writes this file, in the shape of `Cargo.lock`: one entry for every package, direct
or not, sorted by name.

```toml
version = 1
dependencies = [                 # what shsc.toml asks for
  "split",
]

[[packages]]
name = "split"
version = "0.2.5"
source = "hackage"
checksum = "52bb…"               # SHA-256 of the archive
revision = 1                     # of the .cabal file on Hackage, with its hash
cabal-checksum = "3b6d…"
```

Those in folders have `source: path` and no checksum: what is there now counts.
Packages from GitHub have `source`, `ref`, `commit` and a checksum of all files. Entries
also have `flags` and `dependencies` where there are any. Keep both files in version
control.

`install`, `build` and `run` start the same way. If the locked versions are ones that
`shsc.toml` accepts, they are used as they are, without an index or any decision. If
not, or without a lockfile, versions are chosen, those in the lockfile are kept where
possible, and shsc says what it changed and why. With `--locked` it fails instead,
which is meant for CI.

Up to version 0.3.6 the file was `shsc.yaml`. In such a project, the first `shsc install`,
`build`, `run` or other command that needs it writes a `shsc.toml` with the same settings
and comments, and the lockfile again with the same versions. The old file stays; delete it
when you have seen the new one. While both are there, `shsc.toml` counts, and shsc says so.
Packages that still have only a `shsc.yaml` can be used as they are.

### C libraries

shsc cannot install libraries of the system, so machines differ. The lockfile only
records what the project was linked with. Those built from GitHub are pinned like
packages, and those in the project itself are not listed.

```toml
[[c-libs]]
name = "raylib"
version = "unknown"              # pkg-config does not know it
source = "linker"

[[c-libs]]
name = "sqlite3"
version = "3.45.1"
source = "pkg-config"            # or `linker', or `flags' for those given by hand

[[c-libs]]
name = "raymath"
source = "github.com/user/raymath"
ref = "v1.2"
commit = "c1ab645c…"
checksum = "9d1bbce5…"           # of all files, with those of submodules
[c-libs.submodules]              # if it has any
"deps/x" = "github.com/user/x@4ef89209…"
```

- If this machine has another version, that is a note, also with `--locked`, and the
  lockfile stays as it is. `shsc link sqlite3` and `shsc install --update` write down
  the version that is here.
- The range in `shsc.toml` is enforced: `build`, `run` and `install` fail if the version
  does not fit, or if there is a range and the version is unknown.
- Ranges are `>=`, `>`, `<=`, `<` and `==`, joined with `&&`. Versions are compared the way
  pkg-config does, so 1.1.1w is newer than 1.1.1k.
- No paths and no hashes of system files are recorded.

## One copy on each machine

Everything is in `~/.shsc` (or `SHSC_HOME`). A package is unpacked once into
`store/NAME-VERSION-HASH`, read-only, and all projects read it from there. The hash
is of the files, so an entry never changes and the same files are never there twice.
Finished entries appear by renaming, so stopping a download, or two at the same time,
does no harm. `shsc pkg verify` hashes everything again.

## What is trusted

- Connections are HTTPS only. The Hackage index must have the hash in
  `snapshot.json`, and that file the hash in `timestamp.json`. Hackage signs these
  with ed25519; **shsc does not check the signatures**, because that needs another
  crate. So the trust is in TLS and hackage.haskell.org, not in Hackage's keys.
- An archive must have the SHA-256 that the index states. It is checked before the
  archive is opened.
- GitHub publishes no hashes. The first fetch is trusted; from then on the files must
  have the hash in the lockfile.
- Archives cannot write outside of their directory, no links are ever created, and
  size and number of files are limited.
- No script of a package runs when it is fetched or built: no `Setup.hs`, no `configure`.
  `shsc install` says when a package has them. See [C code in packages](#c-code-in-packages)
  for what happens instead.
- Three things do run in a build. Two are programs that shsc picks itself, alex and happy, see
  [Lexers and parsers](#lexers-and-parsers). The third are Template Haskell splices, see
  [Template Haskell](splices.md#splices-run-code-while-compiling).

## Lexers and parsers

A module can be written as `Lexer.x` for alex, or as `Parser.y` or `Parser.ly` for happy. shsc
runs these two when a project or a package has such a file; nothing has to be installed or
listed in `shsc.toml`.

- Always the same releases are used, alex 3.5.4.0 and happy 2.1.7. Their hashes, and those of
  everything that they are made of, are part of shsc. A version that a package asks for is
  not looked at.
- shsc compiles them itself, once for each machine, when the first such file is met. That needs
  the network and takes some seconds. They are kept in `~/.shsc/tools`.
- What they write is kept there too, and is written again when the file changes.
- If there is a `Lexer.hs` next to `Lexer.x`, that one is taken and alex does not run.
- The options are those that Cabal gives them for GHC, `-g` and `-agc`.
- Errors in the written code are shown at lines of the written file. The editor and `shsc lint`
  do not run the two; they use what `shsc build` or `shsc run` has left there.

## C code in packages

Packages such as unix, network and time need a C compiler, and shsc uses clang for it. It
does without the scripts that Cabal would run:

- **`c-sources`** are compiled and linked. Of `cc-options`, those for macros, warnings, the
  standard, `-m` and `-f` are used, and none that load code or write files.
- **`.hsc` files** are read by shsc itself. clang compiles the constants, sizes and offsets
  that they ask for, and the values are read from the object file, so nothing runs.
- **Headers that `configure` writes** are filled in from their templates (`config.h.in`): for each
  macro, clang is asked whether the header, function, type or field exists.
  A macro that means something else stays undefined.
- **`foreign import capi`** becomes a small C function, so macros and constants work.

The results are kept in `~/.cache/shsc/c`. The editor and `shsc lint` do not start this
work; they use what `shsc build` or `shsc run` has left there.

Template Haskell splices in a package's modules do run while compiling, see
[Template Haskell](splices.md#splices-run-code-while-compiling).

## Choosing versions

Go takes the lowest version that everyone accepts. It needs no search, because Go
modules have no upper bounds. Hackage packages have them, so the lowest version for
one can be too high for another, and lower bounds are rarely tested. shsc therefore
searches, newest first, with conflict-directed backjumping. Stability comes from the
lockfile: versions in it are kept until someone asks for others.

- There is one version of each package in a program.
- Automatic flags are part of the search, manual ones are not. `flags` sets either.
- `base`, `ghc-prim` and the like come with shsc, with the versions of GHC 9.10.3,
  which is also what `impl(ghc)` and `__GLASGOW_HASKELL__` say. `containers`, `array`
  and `pretty` do too, unless some package needs another version.

`index-state` leaves out versions that were published later, as in Cabal. A date is that
whole day; `2018-05-01T12:00:00Z` is also possible, always in UTC. Versions that come with
GHC 9.10.3 count in any case, since older ones of `bytestring` and others do not compile
with its `base`. For `mtl` and `transformers`, which do, the older ones come first.
Corrections of version ranges on Hackage count even if they are newer. Packages from
GitHub are not affected. A changed date is a reason to choose again, but versions that are
still allowed stay; `shsc install --update` chooses all of them again.

`tools/cabal-check.py` compares the resolver with cabal's.

## What is compiled when

With `--release`, shsc compiles whole programs, so there is no compiled form of a single
package to share. Three things are.

`checked/` has what shsc knows of the library and packages once they are parsed and
type-checked. After a change to your program only your own modules are checked again.
It is made anew when the compiler, a package, its flags or the modules that you import
from packages change; each such set takes up to about 50 MB. Those not used for a month
are removed, and the oldest when there is more than 1 GB, or 400 MB of programs that run
splices. `SHSC_SAVED=0` does without.

Development builds also keep the machine code of each module there, up to 500 MB. After a
change, only modules whose code can come out differently are compiled again.

`build/` has the finished program, keyed by the compiler, the
options, the packages with their flags, and the contents of every file that was read
or looked for. Nothing changed means the program is copied. Programs that were not
used for a month are removed, and the oldest when there is more than 1 GB.
